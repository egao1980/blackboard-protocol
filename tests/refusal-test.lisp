(in-package #:capability-protocol/tests)

;;; blackboard-protocol#33: what a policy refuses must not run, whichever
;;; thread runs it. OPERATION-RUNS counts the bodies that ran.

(defgeneric guarded-operation (cap &rest args))

(defclass counting-cap (capability)
  ((runs :initform 0 :accessor operation-runs)
   (lock :initform (bordeaux-threads-2:make-lock :name "counting-cap") :reader counting-cap-lock)))

(defmethod capability-operations ((cap counting-cap))
  (list (make-capability-operation :name 'guarded-operation)))

(defmethod guarded-operation ((cap counting-cap) &rest args)
  (bordeaux-threads-2:with-lock-held ((counting-cap-lock cap))
    (incf (operation-runs cap)))
  args)

(defun %counting-cap ()
  (make-instance 'counting-cap :name :counting))

(defun %deny-chain (&rest initargs)
  (apply #'make-policy-chain :interceptors (list (%deny-interceptor)) initargs))

(defun %invoking-board (cap)
  "A board that invokes GUARDED-OPERATION on CAP when :GO is written."
  (let ((bb (make-blackboard)))
    (watch bb :id 'invoke :requires '(:go)
              :handler (lambda (board ksar)
                         (declare (ignore board ksar))
                         (invoke-operation cap 'guarded-operation 1)))
    bb))

(defun %refused-p (cap chain bb)
  "The body did not run, the denial is on record, the KSAR failed with it."
  (and (zerop (operation-runs cap))
       (equal '(:deny) (mapcar #'decision-kind (policy-chain-log chain)))
       (= 1 (length (blackboard-errors bb)))))

(deftest chain-around-the-drain-reaches-the-worker
  (let* ((cap (%counting-cap)) (chain (%deny-chain)) (bb (%invoking-board cap)))
    (with-policy-chain chain
      (write-section bb :go 1)
      (run-scheduler bb :until-empty t))
    (ok (%refused-p cap chain bb))))

(deftest chain-where-queued-reaches-the-worker
  (let* ((cap (%counting-cap)) (chain (%deny-chain)) (bb (%invoking-board cap)))
    (with-policy-chain chain
      (write-section bb :go 1))
    (run-scheduler bb :until-empty t)
    (ok (%refused-p cap chain bb))))

(deftest chain-where-drained-reaches-the-worker
  (let* ((cap (%counting-cap)) (chain (%deny-chain)) (bb (%invoking-board cap)))
    (write-section bb :go 1)
    (with-policy-chain chain
      (run-scheduler bb :until-empty t))
    (ok (%refused-p cap chain bb))))

(deftest chain-reaches-workers-of-a-background-scheduler
  (testing "bound where the scheduler was started"
    (let* ((cap (%counting-cap)) (chain (%deny-chain)) (bb (%invoking-board cap)))
      (with-policy-chain chain
        (start-scheduler bb))
      (unwind-protect
           (progn (write-section bb :go 1)
                  (wait-until-idle bb))
        (stop-scheduler bb))
      (ok (%refused-p cap chain bb))))
  (testing "bound where the KSAR was queued"
    (let* ((cap (%counting-cap)) (chain (%deny-chain)) (bb (%invoking-board cap)))
      (start-scheduler bb)
      (unwind-protect
           (progn (with-policy-chain chain
                    (write-section bb :go 1))
                  (wait-until-idle bb))
        (stop-scheduler bb))
      (ok (%refused-p cap chain bb)))))

(deftest chain-follows-work-queued-by-a-handler
  (testing "a watcher triggered in a worker"
    (let* ((cap (%counting-cap)) (chain (%deny-chain)) (bb (%invoking-board cap)))
      (watch bb :id 'first :requires '(:start)
                :handler (lambda (board ksar)
                           (declare (ignore ksar))
                           (write-section board :go 1)))
      (with-policy-chain chain
        (write-section bb :start 1))
      (run-scheduler bb :until-empty t)
      (ok (%refused-p cap chain bb))))
  (testing "a continuation, requeued in the handler or later from outside"
    (dolist (later '(nil t))
      (let* ((cap (%counting-cap)) (chain (%deny-chain)) (bb (make-blackboard)) (first nil))
        (watch bb :id 'steps :requires '(:start)
                  :handler (lambda (board ksar)
                             (cond ((plusp (ksar-step ksar))
                                    (invoke-operation cap 'guarded-operation 1))
                                   (later (setf first ksar))
                                   (t (requeue-ksar board ksar)))))
        (with-policy-chain chain
          (write-section bb :start 1))
        (run-scheduler bb :until-empty t)
        (when later
          (requeue-ksar bb first)
          (run-scheduler bb :until-empty t))
        (ok (%refused-p cap chain bb))))))

(deftest every-denial-of-parallel-workers-is-on-record
  (let* ((cap (%counting-cap)) (chain (%deny-chain)) (n 200)
         (bb (make-blackboard :max-concurrency 8)))
    (with-policy-chain chain
      (dotimes (i n)
        (enqueue-ksar bb (make-ksar :watcher-id i :blackboard bb
                                    :workspace (fork-workspace bb (format nil "w~D" i))
                                    :handler (lambda (board ksar)
                                               (declare (ignore board ksar))
                                               (invoke-operation cap 'guarded-operation 1)))))
      (run-scheduler bb :until-empty t :timeout 60))
    (ok (zerop (operation-runs cap)))
    (ok (= n (length (policy-chain-log chain))))))

(deftest no-chain-anywhere-still-runs
  (let* ((cap (%counting-cap)) (bb (%invoking-board cap)))
    (write-section bb :go 1)
    (run-scheduler bb :until-empty t)
    (ok (= 1 (operation-runs cap)))))

(deftest decision-interceptor-refuses-without-a-probability
  (dolist (mass '(nil ((:good . 1.0))))
    (flet ((chain (mode)
             (make-policy-chain
              :mode mode
              :interceptors (list (make-decision-interceptor
                                   :question-id :risk :outcome-key :bad
                                   :deny-at 0.8 :ask-at 0.5
                                   :lookup (constantly mass))))))
      (testing (format nil "mass ~S" mass)
        (let ((cap (%counting-cap)) (chain (chain :enforce)))
          (ok (signals (with-policy-chain chain (invoke-operation cap 'guarded-operation 1))
                       'policy-denied))
          (ok (zerop (operation-runs cap)))
          (ok (equal '(:deny) (mapcar #'decision-kind (policy-chain-log chain)))))
        (let ((cap (%counting-cap)) (chain (chain :log-only)))
          (with-policy-chain chain (invoke-operation cap 'guarded-operation 1))
          (ok (= 1 (operation-runs cap)))
          (ok (equal '(:deny) (mapcar #'decision-kind (policy-chain-log chain)))))))))

(deftest a-failing-check-refuses
  (dolist (pre (list (lambda (inv) (declare (ignore inv)) (error "no answer"))
                     (lambda (inv) (declare (ignore inv)) :deny)))
    (let ((cap (%counting-cap))
          (chain (make-policy-chain :interceptors (list (make-interceptor :name :broken :pre pre)))))
      (ok (signals (with-policy-chain chain (invoke-operation cap 'guarded-operation 1)) 'error))
      (ok (zerop (operation-runs cap))))))
