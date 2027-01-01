(in-package #:blackboard-protocol)

(defclass workspace ()
  ((name :initarg :name :reader workspace-name)
   (parent :initarg :parent :reader workspace-parent :initform nil)
   (blackboard :initarg :blackboard :reader workspace-blackboard)
   (status :initform :active :accessor workspace-status)
   (max-steps :initarg :max-steps :reader workspace-max-steps :initform nil)
   (step-count :initform 0 :accessor workspace-step-count)))

(defvar *cow-removed* (make-symbol "REMOVED")
  "Override value for a section REMOVE-SECTION dropped in a workspace: hides
   the inherited value and is applied to the parent on merge.")

(defclass cow-blackboard (blackboard)
  ((parent-bb :initarg :parent-bb :reader cow-parent)
   (overrides :initform (make-hash-table :test 'eq) :reader cow-overrides)
   (root-bb :initarg :root-bb :reader cow-root-bb :initform nil)))

(defmethod find-root-bb ((bb cow-blackboard))
  (or (cow-root-bb bb)
      (find-root-bb (cow-parent bb))))

(defmethod read-section ((bb cow-blackboard) key &key default)
  (bt2:with-lock-held ((blackboard-lock bb))
    (multiple-value-bind (val found) (gethash key (cow-overrides bb))
      (cond ((not found) (read-section (cow-parent bb) key :default default))
            ((eq val *cow-removed*) default)
            (t val)))))

(defmethod section-bound-p ((bb cow-blackboard) key)
  (multiple-value-bind (val found)
      (bt2:with-lock-held ((blackboard-lock bb))
        (gethash key (cow-overrides bb)))
    (if found
        (not (eq val *cow-removed*))
        (section-bound-p (cow-parent bb) key))))

(defmethod %lookup-section ((bb cow-blackboard) key)
  (bt2:with-lock-held ((blackboard-lock bb))
    (%lookup-held bb key)))

(defmethod %lookup-held ((bb cow-blackboard) key)
  ;; Local override, else inherited (child -> parent lock order, as in
  ;; READ-SECTION).
  (multiple-value-bind (val found) (gethash key (cow-overrides bb))
    (cond ((not found) (%lookup-section (cow-parent bb) key))
          ((eq val *cow-removed*) (values nil nil))
          (t (values val t)))))

(defmethod %store-held ((bb cow-blackboard) key value)
  (setf (gethash key (cow-overrides bb)) value))

(defmethod %remove-held ((bb cow-blackboard) key)
  (setf (gethash key (cow-overrides bb)) *cow-removed*))

(defmethod %list-held ((bb cow-blackboard))
  (let ((keys (list-sections (cow-parent bb))))
    (maphash (lambda (k v)
               (if (eq v *cow-removed*)
                   (setf keys (delete k keys))
                   (pushnew k keys)))
             (cow-overrides bb))
    keys))

(defgeneric fork-workspace (bb name &key parent max-steps))
(defgeneric merge-workspace (ws &key strategy)
  (:documentation
   "Apply the writes and removals of workspace WS to its parent board as one
    UPDATE-SECTIONS: all of them or none, the parent's watchers fire once
    each, and the section-write interceptors see one update.

    STRATEGY is :OVERWRITE (default), :UNION or :FAIL-ON-CONFLICT. With
    :FAIL-ON-CONFLICT a section bound to another value in the parent signals
    WORKSPACE-MERGE-CONFLICT with the restarts USE-PARENT, USE-CHILD and
    USE-VALUE; the handler runs outside the parent's lock and may read the
    parent. An answer is committed only while the parent still has the value
    the conflict showed; if it moved, the conflicts are raised again.
    A non-local exit merges nothing and leaves WS as it was."))
(defgeneric discard-workspace (ws))
(defgeneric cancel-workspace (ws &key reason))
(defgeneric list-workspaces (bb &key status))
(defgeneric get-workspace (bb name))

(defmethod fork-workspace ((bb blackboard) name &key parent max-steps)
  (let* ((root (find-root-bb bb))
         (cow (make-instance 'cow-blackboard :parent-bb bb :root-bb root
                                            :max-concurrency (blackboard-max-concurrency root)))
         (ws (make-instance 'workspace :name name :blackboard cow
                                      :parent parent :max-steps max-steps)))
    (setf (blackboard-capabilities cow) (blackboard-capabilities bb)
          (blackboard-ks-registry cow) (blackboard-ks-registry bb)
          (blackboard-owning-workspace cow) ws)
    (bt2:with-lock-held ((blackboard-lock root))
      (setf (gethash name (blackboard-workspaces root)) ws))
    ws))

(defun %union-values (parent-val child-val)
  (cond
    ((and (listp parent-val) (listp child-val)
          (not (and parent-val (symbolp (first parent-val))
                    (char= #\: (char (symbol-name (first parent-val)) 0)))))
     (append parent-val (remove-if (lambda (x) (member x parent-val :test #'equal))
                                   child-val)))
    ((and (hash-table-p parent-val) (hash-table-p child-val))
     (let ((out (make-hash-table :test (hash-table-test parent-val))))
       (maphash (lambda (k v) (setf (gethash k out) v)) parent-val)
       (maphash (lambda (k v) (setf (gethash k out) v)) child-val)
       out))
    (t parent-val)))

(defun %workspace-overrides (cow)
  "(values PAIRS REMOVED): the (key . value) writes and the removed keys of COW."
  (let ((pairs nil)
        (removed nil))
    (bt2:with-lock-held ((blackboard-lock cow))
      (maphash (lambda (k v)
                 (if (eq v *cow-removed*)
                     (push k removed)
                     (push (cons k v) pairs)))
               (cow-overrides cow)))
    (values (nreverse pairs) removed)))

(defgeneric workspace-changes (ws)
  (:documentation
   "What workspace WS itself changed, a list of (:WRITE key value) and (:REMOVE
    key), read at one moment and in no order. Inherited sections are not in it, a
    write of the value the parent has is. It is the list UPDATE-SECTIONS takes, for
    a caller that merges by rules of its own."))

(defmethod workspace-changes ((ws workspace))
  (multiple-value-bind (pairs removed)
      (%workspace-overrides (workspace-blackboard ws))
    (nconc (loop for (key . value) in pairs
                 collect (list :write key value))
           (loop for key in removed
                 collect (list :remove key)))))

(defun %resolve-merge-conflicts (parent pairs)
  "Outside PARENT's lock: for each pair a list (KEY SEEN SEEN-BOUND-P DECISION),
   where SEEN is the parent's value the decision was made against and
   DECISION is :PARENT (leave it) or (:VALUE . value-to-write)."
  (loop for (key . child) in pairs
        collect (multiple-value-bind (seen bound) (%lookup-section parent key)
                  (list key seen bound
                        (if (and bound (not (equal seen child)))
                            (restart-case
                                (error 'workspace-merge-conflict
                                       :key key
                                       :parent-value seen
                                       :child-value child)
                              (use-parent ()
                                :report "Keep the parent value"
                                :parent)
                              (use-child ()
                                :report "Overwrite with the child value"
                                (cons :value child))
                              (use-value (value)
                                :report "Use a supplied section value"
                                (cons :value value)))
                            (cons :value child))))))

(defun %commit-resolved-merge (parent plan removed)
  "Commit PLAN (from %RESOLVE-MERGE-CONFLICTS) and REMOVED as one update.
   True when done; NIL, with nothing written, when PARENT no longer has a
   value a decision was made against."
  (update-sections
   parent
   (lambda (update)
     (flet ((currentp (item)
              (destructuring-bind (key seen bound decision) item
                (declare (ignore decision))
                (multiple-value-bind (now now-bound) (%update-lookup update key)
                  (and (eq (and bound t) (and now-bound t))
                       (equal seen now))))))
       (when (every #'currentp plan)
         (dolist (key removed)
           (remove-section update key))
         (loop for (key nil nil decision) in plan
               unless (eq decision :parent)
                 do (write-section update key (cdr decision)))
         t)))))

(defun %merge-pairs (ws strategy)
  (let* ((cow (workspace-blackboard ws))
         (parent (cow-parent cow)))
    ;; The child's lock is released before the parent's is taken: readers go
    ;; child -> parent.
    (multiple-value-bind (pairs removed) (%workspace-overrides cow)
      (ecase strategy
        (:overwrite
         (update-sections
          parent
          (lambda (update)
            (dolist (key removed)
              (remove-section update key))
            (loop for (key . child) in pairs
                  do (write-section update key child)))))
        (:union
         (update-sections
          parent
          (lambda (update)
            (dolist (key removed)
              (remove-section update key))
            (loop for (key . child) in pairs
                  do (multiple-value-bind (parent-val bound) (%update-lookup update key)
                       (cond ((not bound)
                              (write-section update key child))
                             ((not (equal parent-val child))
                              (write-section update key (%union-values parent-val child)))))))))
        (:fail-on-conflict
         (loop for plan = (%resolve-merge-conflicts parent pairs)
               until (%commit-resolved-merge parent plan removed)))))
    ws))

(defmethod merge-workspace ((ws workspace) &key (strategy :overwrite))
  (let ((cow (workspace-blackboard ws)))
    (unless (typep cow 'cow-blackboard)
      (error 'workspace-error :message "not a COW workspace"))
    (let ((status (workspace-status ws)))
      (when (member status '(:failed :cancelled :discarded :exhausted))
        (restart-case
            (error 'workspace-error
                   :message (format nil "workspace ~S is ~(~A~); not merged"
                                    (workspace-name ws) status))
          (continue ()
            :report "Merge the stopped workspace anyway"
            nil))))
    (%merge-pairs ws strategy)
    (setf (workspace-status ws) :completed)
    ws))

(defmethod discard-workspace ((ws workspace))
  (let* ((cow (workspace-blackboard ws))
         (root (find-root-bb cow)))
    (when (typep cow 'cow-blackboard)
      (bt2:with-lock-held ((blackboard-lock cow))
        (clrhash (cow-overrides cow)))
      (bt2:with-lock-held ((bb-watchers-lock cow))
        (clrhash (bb-watchers cow))
        (setf (bb-watchers-order cow) nil)
        (%refresh-watcher-list-held cow)))
    (bt2:with-lock-held ((blackboard-lock root))
      (remhash (workspace-name ws) (blackboard-workspaces root)))
    (setf (workspace-status ws) :discarded)
    ws))

(defmethod cancel-workspace ((ws workspace) &key reason)
  (declare (ignore reason))
  (setf (workspace-status ws) :cancelled)
  (let ((root (find-root-bb (workspace-blackboard ws))))
    (bt2:with-lock-held ((bb-agenda-lock root))
      (pqueue-delete-if (bb-agenda root)
                        (lambda (ksar)
                          (eq (ksar-workspace ksar) ws)))
      (bt2:condition-notify (bb-agenda-cv root))))
  ws)

(defmethod list-workspaces ((bb blackboard) &key status)
  (let ((root (find-root-bb bb)))
    (bt2:with-lock-held ((blackboard-lock root))
      (loop for ws being the hash-values of (blackboard-workspaces root)
            when (or (null status) (eq (workspace-status ws) status))
              collect ws))))

(defmethod get-workspace ((bb blackboard) name)
  (let ((root (find-root-bb bb)))
    (bt2:with-lock-held ((blackboard-lock root))
      (gethash name (blackboard-workspaces root)))))
