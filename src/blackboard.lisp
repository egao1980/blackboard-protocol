(in-package #:blackboard-protocol)

(defun make-bb-lock (&optional name)
  "Portable lock ctor: BT2 uses &key NAME; classic BT uses an optional name."
  (handler-case (apply #'bt2:make-lock (and name (list :name name)))
    (error ()
      (if name (bt2:make-lock name) (bt2:make-lock)))))

(defun make-bb-cv (&optional name)
  "Portable condition-variable ctor."
  (handler-case (apply #'bt2:make-condition-variable (and name (list :name name)))
    (error ()
      (bt2:make-condition-variable))))

(defvar *ksar-counter* 0)

(defclass watcher ()
  ((id :initarg :id :accessor watcher-id)
   (requires :initarg :requires :accessor watcher-requires :initform nil)
   (handler :initarg :handler :accessor watcher-handler :initform nil)
   (priority :initarg :priority :accessor watcher-priority :initform 0)
   (one-shot-p :initarg :one-shot-p :accessor watcher-one-shot-p :initform nil)))

;;; KSAR handlers run on worker threads, which see only the global values of
;;; special variables. A KSAR carries the declared ones to its worker.

(defvar *ksar-dynamic-variables* '()
  "Symbols of the special variables a KSAR carries to its worker thread. A
library adds its own with PUSHNEW at load time. The worker binds each to the
value it had where the KSAR was queued, else to the value where the KSAR it
continues was queued, else to the value where the scheduler was started. NIL
counts as no value.")

(defun %dynamic-values ()
  "Alist (symbol . value) of the non-NIL *KSAR-DYNAMIC-VARIABLES*, as bound here."
  (loop for symbol in *ksar-dynamic-variables*
        for value = (and (boundp symbol) (symbol-value symbol))
        when value collect (cons symbol value)))

(defun %merge-dynamic-values (values defaults)
  "VALUES, plus the entries of DEFAULTS for symbols VALUES does not have."
  (append values (remove-if (lambda (entry) (assoc (car entry) values)) defaults)))

(defclass ksar ()
  ((id :initarg :id :accessor ksar-id)
   (watcher-id :initarg :watcher-id :accessor ksar-watcher-id :initform nil)
   (workspace :initarg :workspace :accessor ksar-workspace :initform nil)
   (blackboard :initarg :blackboard :accessor ksar-blackboard :initform nil)
   (handler :initarg :handler :accessor ksar-handler :initform nil)
   (triggered-key :initarg :triggered-key :accessor ksar-triggered-key :initform nil)
   (priority :initarg :priority :accessor ksar-priority :initform 0)
   (context :initarg :context :accessor ksar-context :initform nil)
   (status :initarg :status :accessor ksar-status :initform :pending)
   (step :initarg :step :accessor ksar-step :initform 0)
   (continuation :initarg :continuation :accessor ksar-continuation :initform nil)
   (dynamic-values :initform (%dynamic-values) :accessor ksar-dynamic-values)))

(defun make-ksar (&rest initargs)
  (apply #'make-instance 'ksar
         :id (or (getf initargs :id) (incf *ksar-counter*))
         initargs))

(defstruct pqueue
  (items nil :type list))

(defun pqueue-push (pq ksar)
  "Insert KSAR by descending priority, FIFO tiebreak."
  (let ((pri (ksar-priority ksar)))
    (if (or (null (pqueue-items pq))
            (> pri (ksar-priority (first (pqueue-items pq)))))
        (push ksar (pqueue-items pq))
        (loop for cell on (pqueue-items pq)
              when (or (null (cdr cell))
                       (> pri (ksar-priority (cadr cell))))
                do (setf (cdr cell) (cons ksar (cdr cell)))
                   (return)))))

(defun pqueue-pop (pq)
  (pop (pqueue-items pq)))

(defun pqueue-remove (pq predicate)
  "Remove and return the first item matching PREDICATE, or NIL."
  (let ((items (pqueue-items pq)))
    (cond
      ((null items) nil)
      ((funcall predicate (first items))
       (prog1 (first items)
         (setf (pqueue-items pq) (rest items))))
      (t
       (loop for cell on items
             for next = (cadr cell)
             when (and next (funcall predicate next))
               do (setf (cdr cell) (cddr cell))
                  (return next))))))

(defun pqueue-delete-if (pq predicate)
  (setf (pqueue-items pq) (delete-if predicate (pqueue-items pq))))

(defun pqueue-size (pq)
  (length (pqueue-items pq)))

(defun pqueue-contents (pq)
  (copy-list (pqueue-items pq)))

(defclass blackboard ()
  ((sections :initform (make-hash-table :test 'eq) :reader blackboard-sections)
   (lock :initform (make-bb-lock "blackboard") :reader blackboard-lock)
   (capabilities :initform (make-hash-table :test 'eq) :accessor blackboard-capabilities)
   (workspaces :initform (make-hash-table :test 'equal) :accessor blackboard-workspaces)
   (ks-registry :initform (make-hash-table :test 'equal) :accessor blackboard-ks-registry)
   (watchers :initform (make-hash-table :test 'eq) :accessor bb-watchers)
   (watchers-order :initform nil :accessor bb-watchers-order)
   ;; The watchers in order, as a list that is replaced, never changed: an
   ;; update reads it under the board lock without the watchers lock.
   (watcher-list :initform nil :accessor bb-watcher-list)
   (watchers-lock :initform (make-bb-lock "bb-watchers") :reader bb-watchers-lock)
   ;; Alist (id . function) in order, used on the root only; replaced, never
   ;; changed (guarded by watchers-lock for writers).
   (section-write-interceptors :initform nil
                               :accessor bb-section-write-interceptors)
   (agenda :initform (make-pqueue) :accessor bb-agenda)
   (agenda-lock :initform (make-bb-lock "bb-agenda") :reader bb-agenda-lock)
   (agenda-cv :initform (make-bb-cv "bb-agenda-cv")
              :reader bb-agenda-cv)
   (scheduler-running :initform nil :accessor scheduler-running-p)
   (scheduler-thread :initform nil :accessor bb-scheduler-thread)
   (max-concurrency :initarg :max-concurrency :initform 4
                    :accessor blackboard-max-concurrency)
   (active-count :initform 0 :accessor bb-active-count)
   (active-lock :initform (make-bb-lock "bb-active") :reader bb-active-lock)
   (active-cv :initform (make-bb-cv "bb-active-cv")
              :reader bb-active-cv)
   (running-workspaces :initform (make-hash-table :test 'eq)
                       :reader bb-running-workspaces)
   ;; KSAR worker threads not yet joined (guarded by agenda-lock). Lives on
   ;; the root so a drain after a timed-out drain still joins them.
   (worker-threads :initform nil :accessor bb-worker-threads)
   ;; Which runnable KSAR the scheduler takes, used on the root only; asked
   ;; with the dispatch lock held and no other.
   (ksar-chooser :initform nil :accessor %bb-ksar-chooser)
   (dispatch-lock :initform (make-bb-lock "bb-dispatch") :reader bb-dispatch-lock)
   (errors :initform nil :accessor %bb-errors)
   (owning-workspace :initform nil :accessor blackboard-owning-workspace)))

(defun make-blackboard (&key (max-concurrency 4))
  (make-instance 'blackboard :max-concurrency max-concurrency))

(defgeneric read-section (bb key &key default))
(defgeneric write-section (bb key value &key merge-fn)
  (:documentation
   "Bind section KEY of BB to VALUE and return the value stored. One write is
    one UPDATE-SECTIONS: atomic, seen by the section-write interceptors, and
    watchers fire only when the value changed (binding an absent key, even to
    NIL, is a change; an EQUAL rewrite is not).

    MERGE-FN, a function of the old and the new value, gives the value to
    store when KEY is bound. It is not called for an unbound KEY: there is no
    old value to merge onto, and VALUE is stored as it is."))
(defgeneric remove-section (bb key)
  (:documentation
   "Unbind section KEY of BB and return KEY. One removal is one
    UPDATE-SECTIONS: seen by the section-write interceptors, also when KEY was
    not bound. A removal fires no watcher."))
(defgeneric list-sections (bb))
(defgeneric section-bound-p (bb key))

(defgeneric update-sections (bb update)
  (:documentation
   "Read, write and remove several sections of BB as one step.

    UPDATE is a function, called once with an update object, while the lock of
    BB is held. READ-SECTION, SECTION-BOUND-P, LIST-SECTIONS, WRITE-SECTION
    and REMOVE-SECTION on that object read the board with the update's own
    writes on top, and stage writes and removals. When the function returns,
    the section-write interceptors see the staged changes and then all of them
    are committed together; UPDATE-SECTIONS returns the function's values. A
    non-local exit from the function or from an interceptor commits nothing.

    Or UPDATE is a list of changes, (:WRITE key value) and (:REMOVE key),
    staged in that order; UPDATE-SECTIONS returns T. A malformed change
    signals BLACKBOARD-ERROR and nothing is written. This form also fits a
    board in another process, which cannot be given a function.

    No other thread reads or writes BB between the first read and the commit.
    After the lock is released, each watcher that requires a changed section
    (and has all its sections bound) fires once, with the first changed
    section it requires as the triggered key and a context read at the commit.

    Inside the function use only the update object, which is valid until the
    function returns. A write to BB itself from inside its update signals
    BLACKBOARD-ERROR; a read of BB itself blocks or fails, as the
    implementation's lock does. Keep the function short: it holds the board.
    On a workspace board the update holds that board's lock only."))

(defmethod read-section ((bb blackboard) key &key default)
  (bt2:with-lock-held ((blackboard-lock bb))
    (gethash key (blackboard-sections bb) default)))

(defmethod section-bound-p ((bb blackboard) key)
  (bt2:with-lock-held ((blackboard-lock bb))
    (nth-value 1 (gethash key (blackboard-sections bb)))))

(defun %section-bound-unlocked (bb key)
  (nth-value 1 (gethash key (blackboard-sections bb))))

(defgeneric %lookup-section (bb key)
  (:documentation "Effective (values VALUE PRESENT-P) of KEY on BB.")
  (:method ((bb blackboard) key)
    (bt2:with-lock-held ((blackboard-lock bb))
      (gethash key (blackboard-sections bb)))))

(defun %merged-write (old found value merge-fn)
  "New value and change flag. Merge only onto a bound OLD; absent -> bound
   (even to NIL) is a change, an equal rewrite is not."
  (let ((new-val (if (and merge-fn found) (funcall merge-fn old value) value)))
    (values new-val (or (not found) (not (equal old new-val))))))

;;; --- update-sections ---------------------------------------------------------
;;;
;;; The %...-HELD generics are the board's storage as seen by a thread that
;;; holds (BLACKBOARD-LOCK BB). A workspace board has its own methods.

(defgeneric %lookup-held (bb key)
  (:documentation "Effective (values VALUE PRESENT-P) of KEY; BB's lock is held.")
  (:method ((bb blackboard) key)
    (gethash key (blackboard-sections bb))))

(defgeneric %store-held (bb key value)
  (:method ((bb blackboard) key value)
    (setf (gethash key (blackboard-sections bb)) value)))

(defgeneric %remove-held (bb key)
  (:method ((bb blackboard) key)
    (remhash key (blackboard-sections bb))))

(defgeneric %list-held (bb)
  (:documentation "Fresh list of the bound keys; BB's lock is held.")
  (:method ((bb blackboard))
    (loop for k being the hash-keys of (blackboard-sections bb)
          collect k)))

(defstruct (section-change
            (:constructor %make-section-change
                          (kind key value old-value old-bound-p))
            (:copier nil)
            (:predicate nil))
  "What one update does to one section, as a section-write interceptor sees
   it. KIND is :WRITE or :REMOVE; VALUE is the value to be stored (NIL for a
   removal); OLD-VALUE and OLD-BOUND-P are the section before the update."
  (kind :write :type (member :write :remove) :read-only t)
  (key nil :read-only t)
  (value nil :read-only t)
  (old-value nil :read-only t)
  (old-bound-p nil :read-only t))

(defun make-section-change (kind key &key value old-value old-bound-p)
  "A SECTION-CHANGE, for code that reports changes this board did not make:
   a stand-in for a board in another process, a test."
  (check-type kind (member :write :remove))
  (%make-section-change kind key value old-value old-bound-p))

(define-condition section-write-refused (blackboard-error)
  ((changes :initarg :changes :initform nil
            :reader section-write-refused-changes))
  (:documentation
   "For a section-write interceptor to signal when it refuses an update.
    CHANGES are the SECTION-CHANGE objects it objects to. No restart: the
    update is not committed.")
  (:report (lambda (c s)
             (format s "Section write refused~@[ (~{~S~^, ~})~]~@[: ~A~]"
                     (mapcar #'section-change-key
                             (section-write-refused-changes c))
                     (blackboard-error-message c)))))

(defvar *section-removed* (make-symbol "REMOVED")
  "Staged value of a section an update removes.")

(defvar *boards-in-update* nil
  "The boards this thread is inside an UPDATE-SECTIONS of.")

(defclass section-update ()
  ((blackboard :initarg :blackboard :reader section-update-blackboard)
   ;; Alist (key . value-or-*section-removed*), last staged key first.
   (staged :initform nil :accessor section-update-staged))
  (:documentation "The object UPDATE-SECTIONS passes to its function."))

(defun %update-lookup (update key)
  "(values VALUE PRESENT-P) of KEY as UPDATE sees it."
  (let ((entry (assoc key (section-update-staged update) :test #'eq)))
    (cond ((null entry)
           (%lookup-held (section-update-blackboard update) key))
          ((eq (cdr entry) *section-removed*) (values nil nil))
          (t (values (cdr entry) t)))))

(defun %update-stage (update key value)
  (let ((entry (assoc key (section-update-staged update) :test #'eq)))
    (if entry
        (setf (cdr entry) value)
        (push (cons key value) (section-update-staged update)))
    value))

(defmethod read-section ((update section-update) key &key default)
  (multiple-value-bind (value found) (%update-lookup update key)
    (if found value default)))

(defmethod section-bound-p ((update section-update) key)
  (nth-value 1 (%update-lookup update key)))

(defmethod write-section ((update section-update) key value &key merge-fn)
  (multiple-value-bind (old found) (%update-lookup update key)
    (%update-stage update key (%merged-write old found value merge-fn))))

(defmethod remove-section ((update section-update) key)
  (%update-stage update key *section-removed*)
  key)

(defmethod list-sections ((update section-update))
  (let ((keys (%list-held (section-update-blackboard update))))
    (loop for (key . value) in (section-update-staged update)
          do (if (eq value *section-removed*)
                 (setf keys (delete key keys))
                 (pushnew key keys)))
    keys))

(defun %update-changes (update)
  "The staged work of UPDATE as SECTION-CHANGE objects, first staged key first."
  (let ((bb (section-update-blackboard update)))
    (loop for (key . value) in (reverse (section-update-staged update))
          collect (multiple-value-bind (old found) (%lookup-held bb key)
                    (if (eq value *section-removed*)
                        (%make-section-change :remove key nil old found)
                        (%make-section-change :write key value old found))))))

(defun %section-change-changed-p (change)
  "True when CHANGE is a write watchers fire for."
  (and (eq (section-change-kind change) :write)
       (or (not (section-change-old-bound-p change))
           (not (equal (section-change-old-value change)
                       (section-change-value change))))))

(defun %watcher-context-held (bb requires)
  "(values CONTEXT ALL-PRESENT-P) for REQUIRES; BB's lock is held."
  (let ((all-present t))
    (values (loop for key in requires
                  collect (multiple-value-bind (value found) (%lookup-held bb key)
                            (unless found (setf all-present nil))
                            (cons key value)))
            all-present)))

(defun %commit-changes (bb changes)
  "Store CHANGES; BB's lock is held. Returns the watchers to fire as a list
   of (WATCHER TRIGGERED-KEY CONTEXT), in watcher order."
  (dolist (change changes)
    (if (eq (section-change-kind change) :remove)
        (%remove-held bb (section-change-key change))
        (%store-held bb (section-change-key change) (section-change-value change))))
  (let ((changed-keys (mapcar #'section-change-key
                              (remove-if-not #'%section-change-changed-p changes))))
    (when changed-keys
      (loop for w in (bb-watcher-list bb)
            for requires = (watcher-requires w)
            for triggered-key = (find-if (lambda (key) (member key requires :test #'eq))
                                         changed-keys)
            when triggered-key
              append (multiple-value-bind (context all-present)
                         (%watcher-context-held bb requires)
                       (and all-present
                            (list (list w triggered-key context))))))))

(defun %claim-watcher (bb w)
  "True when W may fire now. A one-shot watcher is removed here, so that it
   fires for one update only."
  (or (not (watcher-one-shot-p w))
      (bt2:with-lock-held ((bb-watchers-lock bb))
        (when (eq w (gethash (watcher-id w) (bb-watchers bb)))
          (%remove-watcher-held bb (watcher-id w))
          t))))

(defmethod update-sections ((bb blackboard) function)
  (when (member bb *boards-in-update* :test #'eq)
    (error 'blackboard-error
           :message "a board is written inside its own update; use the update object"))
  (let ((results nil)
        (firing nil))
    (bt2:with-lock-held ((blackboard-lock bb))
      (let* ((*boards-in-update* (cons bb *boards-in-update*))
             (update (make-instance 'section-update :blackboard bb)))
        (setf results (multiple-value-list (funcall function update)))
        (let ((changes (%update-changes update)))
          (when changes
            (loop for (nil . interceptor)
                    in (bb-section-write-interceptors (find-root-bb bb))
                  do (funcall interceptor bb changes))
            (setf firing (%commit-changes bb changes))))))
    (loop for (w triggered-key context) in firing
          when (%claim-watcher bb w)
            do (enqueue-from-watcher bb w triggered-key context))
    (values-list results)))

(defun %check-listed-change (change)
  (unless (and (consp change)
               (listp (rest change))
               (null (cdr (last change)))
               (case (first change)
                 (:write (= 3 (length change)))
                 (:remove (= 2 (length change)))))
    (error 'blackboard-error
           :message "a listed change is (:write key value) or (:remove key)")))

(defmethod update-sections ((bb blackboard) (changes list))
  (mapc #'%check-listed-change changes)
  (update-sections bb (lambda (update)
                        (loop for (kind key value) in changes
                              do (if (eq kind :write)
                                     (write-section update key value)
                                     (remove-section update key)))
                        t)))

;;; --- section-write interceptors ---------------------------------------------

(defun add-section-write-interceptor (bb id function)
  "Have FUNCTION see every section write and removal on BB's root board and
   on its workspaces, before it is committed. Returns ID.

   FUNCTION is called as (FUNCTION BOARD CHANGES) once per update
   (UPDATE-SECTIONS, WRITE-SECTION, REMOVE-SECTION, the commit of
   MERGE-WORKSPACE): BOARD is the board written, CHANGES a list of
   SECTION-CHANGE, one per section. It returns to let the update through; it
   refuses by a non-local exit, usually (error 'section-write-refused ...),
   and then no section changes and no watcher fires.

   Interceptors run in the order they were added, in the writing thread, with
   the board's lock held: they must be quick and must not read or write the
   board (CHANGES has the old and the new values). An ID already there is
   replaced in place; compare ids with EQL."
  (check-type function (or function symbol))
  (let ((root (find-root-bb bb)))
    (bt2:with-lock-held ((bb-watchers-lock root))
      (let ((interceptors (bb-section-write-interceptors root)))
        (setf (bb-section-write-interceptors root)
              (if (assoc id interceptors)
                  (loop for entry in interceptors
                        collect (if (eql id (car entry)) (cons id function) entry))
                  (append interceptors (list (cons id function))))))))
  id)

(defun remove-section-write-interceptor (bb id)
  "Remove the section-write interceptor ID from BB's root. Returns ID."
  (let ((root (find-root-bb bb)))
    (bt2:with-lock-held ((bb-watchers-lock root))
      (setf (bb-section-write-interceptors root)
            (remove id (bb-section-write-interceptors root) :key #'car))))
  id)

(defun list-section-write-interceptors (bb)
  "The ids of the section-write interceptors of BB's root, in call order."
  (mapcar #'car (bb-section-write-interceptors (find-root-bb bb))))

(defmethod write-section ((bb blackboard) key value &key merge-fn)
  (update-sections bb (lambda (update)
                        (write-section update key value :merge-fn merge-fn))))

(defmethod remove-section ((bb blackboard) key)
  (update-sections bb (lambda (update) (remove-section update key))))

(defmethod list-sections ((bb blackboard))
  (bt2:with-lock-held ((blackboard-lock bb))
    (%list-held bb)))

(defgeneric watch (bb &key id requires handler priority one-shot))
(defgeneric unwatch (bb id))
(defgeneric get-watcher (bb id))
(defgeneric list-watchers (bb))

(defun %make-watcher (&key id requires handler (priority 0) one-shot)
  (make-instance 'watcher :id id :requires requires :handler handler
                          :priority priority :one-shot-p one-shot))

(defun all-requires-present-p (bb requires)
  (every (lambda (key) (section-bound-p bb key)) requires))

(defun snapshot-context (bb requires)
  (loop for key in requires
        collect (cons key (read-section bb key))))

(defun owning-workspace (bb)
  (blackboard-owning-workspace bb))

(defun enqueue-from-watcher (bb w triggered-key
                             &optional (context (snapshot-context bb (watcher-requires w))))
  (let ((root (find-root-bb bb))
        (ksar (make-ksar :watcher-id (watcher-id w)
                         :workspace (owning-workspace bb)
                         :blackboard bb
                         :handler (watcher-handler w)
                         :triggered-key triggered-key
                         :priority (watcher-priority w)
                         :context context)))
    (enqueue-ksar root ksar)
    ksar))

(defun %refresh-watcher-list-held (bb)
  "Rebuild the list updates read; BB's watchers lock is held."
  (setf (bb-watcher-list bb)
        (loop for id in (bb-watchers-order bb)
              collect (gethash id (bb-watchers bb)))))

(defun %remove-watcher-held (bb id)
  (remhash id (bb-watchers bb))
  (setf (bb-watchers-order bb) (delete id (bb-watchers-order bb)))
  (%refresh-watcher-list-held bb))

(defmethod watch ((bb blackboard) &key id requires handler (priority 0) one-shot)
  (let ((w (%make-watcher :id id :requires requires :handler handler
                          :priority priority :one-shot one-shot)))
    (bt2:with-lock-held ((bb-watchers-lock bb))
      (unless (gethash id (bb-watchers bb))
        (setf (bb-watchers-order bb)
              (nconc (bb-watchers-order bb) (list id))))
      (setf (gethash id (bb-watchers bb)) w)
      (%refresh-watcher-list-held bb))
    (when (all-requires-present-p bb requires)
      (enqueue-from-watcher bb w :initial)
      (when one-shot
        (unwatch bb id)))
    w))

(defmethod unwatch ((bb blackboard) id)
  (bt2:with-lock-held ((bb-watchers-lock bb))
    (%remove-watcher-held bb id)))

(defmethod get-watcher ((bb blackboard) id)
  (bt2:with-lock-held ((bb-watchers-lock bb))
    (gethash id (bb-watchers bb))))

(defmethod list-watchers ((bb blackboard))
  (bt2:with-lock-held ((bb-watchers-lock bb))
    (loop for w being the hash-values of (bb-watchers bb)
          collect w)))

(defgeneric find-root-bb (bb)
  (:method ((bb blackboard)) bb))

(defgeneric enqueue-ksar (bb ksar))

(defmethod enqueue-ksar ((bb blackboard) ksar)
  (let ((root (find-root-bb bb)))
    (setf (ksar-dynamic-values ksar)
          (%merge-dynamic-values (%dynamic-values) (ksar-dynamic-values ksar)))
    (bt2:with-lock-held ((bb-agenda-lock root))
      (pqueue-push (bb-agenda root) ksar)
      (bt2:condition-notify (bb-agenda-cv root))
      (bt2:condition-notify (bb-active-cv root))))
  ksar)

(defun agenda-contents (bb)
  (let ((root (find-root-bb bb)))
    (bt2:with-lock-held ((bb-agenda-lock root))
      (pqueue-contents (bb-agenda root)))))

(defun agenda-size (bb)
  (let ((root (find-root-bb bb)))
    (bt2:with-lock-held ((bb-agenda-lock root))
      (pqueue-size (bb-agenda root)))))

(defvar *blackboard-error-limit* 100
  "Most handler errors kept in a root blackboard's log (NIL: no limit).")

(defun record-bb-error (bb ksar condition)
  "Push an entry on the root's error log (not a section), newest first,
   keeping at most *BLACKBOARD-ERROR-LIMIT* entries."
  (let ((entry (list :time (get-universal-time)
                     :condition (format nil "~A" condition)
                     :type (type-of condition)
                     :ksar-id (and ksar (ksar-id ksar))
                     :watcher-id (and ksar (ksar-watcher-id ksar))))
        (root (find-root-bb bb))
        (limit *blackboard-error-limit*))
    (ignore-errors
      (bt2:with-lock-held ((blackboard-lock root))
        (let ((log (cons entry (%bb-errors root))))
          (when (and limit (> (length log) limit))
            (setf log (subseq log 0 limit)))
          (setf (%bb-errors root) log))))))

(defun blackboard-errors (bb)
  "Handler errors recorded on BB's root, newest first: plists with :TIME,
   :CONDITION (its printed text), :TYPE, :KSAR-ID and :WATCHER-ID."
  (let ((root (find-root-bb bb)))
    (bt2:with-lock-held ((blackboard-lock root))
      (copy-list (%bb-errors root)))))
