(in-package #:capability-protocol)

;;; Invoke-time interceptor that consumes a probability mass, never a
;;; derived "confidence" concentration. Thresholds are p-cuts on a named
;;; outcome key. Journal via ON-DECIDE.

(defun mass-probability (mass key)
  "P(KEY) from MASS (alist). Missing key → 0. Signals if a p is non-finite."
  (check-type mass list)
  (let ((pair (assoc key mass :test #'eql)))
    (unless pair
      (setf pair (assoc key mass :test #'equal)))
    (let ((p (if pair (cdr pair) 0)))
      (unless (and (realp p) (not (complexp p)))
        (error 'capability-error
               :message (format nil "mass probability for ~s is not real: ~s" key p)))
      (float p 1d0))))

(defun %threshold-policy (deny-at ask-at)
  "The p-cuts as a policy-protocol policy (blackboard-protocol#18): forbid
when (p outcome) >= DENY-AT, ask when >= ASK-AT, else permit. Under
:forbid-overrides forbid beats ask beats permit. A NIL threshold leaves its
rule out. Thresholds and p are reals, compared exactly (floats are read as
rationals, logic-protocol 0.6.0), so the answer is the one >= gives on the
numbers. The program is compiled here, on the caller's logic backend or a
Datalog one, so evaluating needs no backend bound."
  (let ((policy (policy-protocol:make-policy
                 :name "decision-interceptor"
                 :combining :forbid-overrides
                 :rules (append
                         (and deny-at `((forbid :id "deny-at" :when (>= (p outcome) ,deny-at))))
                         (and ask-at `((ask :id "ask-at" :when (>= (p outcome) ,ask-at))))
                         '((permit :id "allow"))))))
    (let ((logic-protocol:*logic-backend*
            (or logic-protocol:*logic-backend* (logic-backend-datalog:make-datalog-backend))))
      (policy-protocol:policy-program policy))
    policy))

(defun %threshold-decision (policy p)
  "POLICY's decision (a policy-protocol DECISION) for probability P."
  (policy-protocol:evaluate-policy
   policy (policy-protocol:make-policy-request :action "invoke"
                                               :context `((p outcome ,p)))))

(defun %decision-kind (evidence)
  "The interceptor kind for policy-protocol DECISION EVIDENCE."
  (ecase (policy-protocol:decision-effect evidence)
    (:forbid :deny)
    (:ask :ask)
    (:permit :allow)))

(defclass decision-interceptor (interceptor)
  ((question-id :initarg :question-id :reader decision-interceptor-question-id
                :initform nil)
   (outcome-key :initarg :outcome-key :reader decision-interceptor-outcome-key
                :initform t)
   (lookup :initarg :lookup :reader decision-interceptor-lookup
           :initform nil)
   (deny-at :initarg :deny-at :reader decision-interceptor-deny-at
            :initform nil)
   (ask-at :initarg :ask-at :reader decision-interceptor-ask-at
           :initform nil)
   (on-decide :initarg :on-decide :reader decision-interceptor-on-decide
              :initform nil)
   (policy :reader decision-interceptor-policy
           :documentation "The p-cuts as a policy-protocol POLICY (%THRESHOLD-POLICY)."))
  (:documentation
   "LOOKUP is (lambda invocation) → (values mass model-version).
    Act on P(OUTCOME-KEY): ≥ DENY-AT → :deny, ≥ ASK-AT → :ask, else :allow,
    decided by a policy-protocol policy; the decision's DECISION-EVIDENCE
    is that policy's decision (POLICY-EXPLAIN, POLICY-PROOF-TEXT).
    Concentration / Jev confidence is not an input."))

(defmethod initialize-instance :after ((i decision-interceptor) &key)
  (setf (slot-value i 'policy)
        (%threshold-policy (decision-interceptor-deny-at i) (decision-interceptor-ask-at i))))

(defun make-decision-interceptor (&key name question-id (outcome-key t)
                                    lookup deny-at ask-at on-decide)
  (unless (functionp lookup)
    (error 'capability-error :message "decision-interceptor needs :lookup function"))
  (check-type deny-at (or null real))
  (check-type ask-at (or null real))
  (when (and deny-at ask-at (> ask-at deny-at))
    (error 'capability-error
           :message "ASK-AT must be ≤ DENY-AT when both are set"))
  (make-instance 'decision-interceptor
                 :name (or name :decision)
                 :question-id question-id
                 :outcome-key outcome-key
                 :lookup lookup
                 :deny-at deny-at
                 :ask-at ask-at
                 :on-decide on-decide))

(defun %lookup-mass (interceptor invocation)
  (funcall (decision-interceptor-lookup interceptor) invocation))

(defmethod interceptor-pre ((interceptor decision-interceptor) invocation)
  (multiple-value-bind (mass model)
      (%lookup-mass interceptor invocation)
    (let* ((key (decision-interceptor-outcome-key interceptor))
           (p (mass-probability mass key))
           (evidence (%threshold-decision (decision-interceptor-policy interceptor) p))
           (kind (%decision-kind evidence))
           (reason (format nil "p(~s)=~,4f question=~s model=~s"
                           key p
                           (decision-interceptor-question-id interceptor)
                           model))
           (decision (make-decision kind :reason reason :evidence evidence)))
      (let ((hook (decision-interceptor-on-decide interceptor)))
        (when hook
          (funcall hook :kind kind :mass mass :probability p
                        :model model
                        :question-id (decision-interceptor-question-id interceptor)
                        :outcome-key key
                        :deny-at (decision-interceptor-deny-at interceptor)
                        :ask-at (decision-interceptor-ask-at interceptor)
                        :invocation invocation
                        :evidence evidence)))
      decision)))
