(in-package #:capability-protocol/tests)

;;; blackboard-protocol#18: the decision interceptor's p-cuts run on
;;; policy-protocol (real thresholds, logic-protocol 0.6.0). The table
;;; compares every decision with the mapping as it was before the move.

(defun %old-threshold-kind (p deny-at ask-at)
  "The mapping before blackboard-protocol#18, kept as the reference."
  (cond
    ((and deny-at (>= p deny-at)) :deny)
    ((and ask-at (>= p ask-at)) :ask)
    (t :allow)))

(defun %neighbours (x)
  "X and the doubles right below and above it."
  (let ((d (float x 1d0)))
    (list x d
          (- d (* d double-float-epsilon))
          (+ d (* d double-float-epsilon)))))

(defparameter *threshold-pairs*
  '((0.8 0.4) (0.9d0 0.33d0) (nil 0.5) (0.7 nil) (nil nil) (9/10 1/3) (1 0) (0.5d0 0.5d0)))

(defun %interceptor-kind (p deny-at ask-at)
  (let ((i (make-decision-interceptor
            :outcome-key t :deny-at deny-at :ask-at ask-at
            :lookup (lambda (inv) (declare (ignore inv)) (list (cons t p))))))
    (decision-kind (interceptor-pre i nil))))

(deftest-parametrize threshold-policy-matches-old-mapping
    ((deny-at ask-at) :rows *threshold-pairs*)
  (let ((ps (remove-duplicates
             (append '(0 0d0 0.1 0.12 0.32999999999999996d0 0.33d0 1/3 0.4 0.55 0.79999
                       0.8 0.8000001 0.9 0.91 0.99 1 1d0)
                     (and deny-at (%neighbours deny-at))
                     (and ask-at (%neighbours ask-at))))))
    (dolist (p ps)
      (let ((pd (float p 1d0)))         ; MASS-PROBABILITY hands the policy a double
        (ok (eq (%interceptor-kind p deny-at ask-at)
                (%old-threshold-kind pd deny-at ask-at))
            (format nil "p=~S deny-at=~S ask-at=~S" p deny-at ask-at))))))

(deftest threshold-policy-explains-the-decision
  (let* ((journal nil)
         (i (make-decision-interceptor
             :question-id :risk :outcome-key t :deny-at 0.9d0 :ask-at 0.33d0
             :lookup (lambda (inv) (declare (ignore inv)) (values '((t . 0.95d0)) "m1"))
             :on-decide (lambda (&rest args) (push args journal))))
         (d (interceptor-pre i nil))
         (evidence (decision-evidence d)))
    (ok (eq :deny (decision-kind d)))
    (ok (typep evidence 'policy-protocol:decision))
    (ok (eq :forbid (policy-protocol:decision-effect evidence)))
    (ok (equal "deny-at" (policy-protocol:policy-rule-id (policy-protocol:decision-rule evidence))))
    (let ((text (policy-protocol:policy-explain evidence)))
      (ok (search "(>= (p outcome) 0.9)" text) text))
    (let ((proof (policy-protocol:policy-proof-text evidence)))
      (ok (search "check (>= 0.95 0.9)" proof) proof))
    (ok (eq evidence (getf (first journal) :evidence)) "the journal gets it too")
    (ok (equal "p(T)=0.9500 question=:RISK model=\"m1\"" (decision-reason d))
        "the reason text is unchanged"))
  (let ((d (interceptor-pre (make-decision-interceptor
                             :outcome-key t :deny-at 0.9d0 :ask-at 0.33d0
                             :lookup (lambda (inv) (declare (ignore inv)) '((t . 0.1d0))))
                            nil)))
    (ok (eq :allow (decision-kind d)))
    (ok (null (policy-protocol:decision-why-not (decision-evidence d) "allow")))
    (ok (eq :condition (policy-protocol:policy-why-not-reason
                        (policy-protocol:decision-why-not (decision-evidence d) "ask-at")))
        "why not ask: the condition does not hold")))

(deftest threshold-policy-checks-stay
  (ok (signals (make-decision-interceptor :lookup #'identity :deny-at 0.4 :ask-at 0.8)
               'capability-error))
  (ok (signals (make-decision-interceptor :deny-at 0.4) 'capability-error)))
