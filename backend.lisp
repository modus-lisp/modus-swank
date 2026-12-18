;;;; backend.lisp -- the swank backend for Modus.  Read into the host's backend package
;;;; (micros/backend or swank/backend, chosen by the prelude), so every name below is the host's.
;;;;
;;;; Modus offers SBCL's surface where it can (SB-BSD-SOCKETS, SB-THREAD, SB-GRAY, SB-POSIX), on
;;;; hosted images and on bare metal alike, and this leans on it.  What Modus does not have yet is
;;;; said where it matters: backtraces are frame NAMES (no frame objects, so no locals), and
;;;; lambda lists and source locations are recorded only for generic functions.

(in-package #.modus-swank:*backend-package*)

(defun %sym (name package)
  "NAME in PACKAGE, found when called: a package may be absent where this file is read."
  (let ((p (find-package package)))
    (and p (find-symbol name p))))

(defun %call (name package &rest args)
  (apply (symbol-function (%sym name package)) args))

;;;; Identity

(defimplementation gray-package-name () "SB-GRAY")

(defimplementation lisp-implementation-type-name () "modus")

(defimplementation lisp-implementation-program () nil)

(defimplementation getpid ()
  (let ((f (%sym "GETPID" "SB-POSIX")))
    (if (and f (fboundp f)) (funcall f) 0)))

;;;; Threads -- SB-THREAD's surface.  Where threads have heaps of their own (hosted Modus), a
;;;; value cannot be handed from one to another, so the server runs in the caller's thread.

(defun %threads-share-heap-p ()
  "Whether one thread can use another's objects: not where the image runs coroutines instead
   (hosted Modus, where each thread has its own heap)."
  (let ((f (%sym "COROUTINES-START" "COMMON-LISP-USER")))
    (not (and f (fboundp f)))))

(defimplementation preferred-communication-style ()
  (if (%threads-share-heap-p) :spawn nil))

(defvar *thread-ids* (make-hash-table :test 'eq))
(defvar *threads-by-id* (make-hash-table))
(defvar *next-thread-id* 0)
(defvar *thread-ids-lock* (sb-thread:make-mutex :name "swank thread ids"))

(defimplementation spawn (fn &key name)
  (sb-thread:make-thread fn :name (if name (princ-to-string name) "swank")))

(defimplementation thread-id (thread)
  (sb-thread:with-mutex (*thread-ids-lock*)
    (or (gethash thread *thread-ids*)
        (let ((id (incf *next-thread-id*)))
          (setf (gethash thread *thread-ids*) id
                (gethash id *threads-by-id*) thread)
          id))))

(defimplementation find-thread (id)
  (sb-thread:with-mutex (*thread-ids-lock*)
    (gethash id *threads-by-id*)))

(defimplementation thread-name (thread) (princ-to-string (sb-thread:thread-name thread)))

(defimplementation thread-status (thread)
  (if (sb-thread:thread-alive-p thread) "Running" "Stopped"))

;; also installed by PRELUDE (package.lisp), for the locks the host makes while it loads
(defimplementation make-lock (&key name) (sb-thread:make-mutex :name name))

(defimplementation call-with-lock-held (lock function)
  (sb-thread:with-recursive-lock (lock) (funcall function)))

(defimplementation current-thread () sb-thread:*current-thread*)

(defimplementation all-threads () (sb-thread:list-all-threads))

(defimplementation interrupt-thread (thread fn) (sb-thread:interrupt-thread thread fn))

(defimplementation kill-thread (thread) (sb-thread:terminate-thread thread))

(defimplementation thread-alive-p (thread) (sb-thread:thread-alive-p thread))

;; Named threads (micros' "Swank Sentinel").  Without these every CREATE-SERVER started
;; another sentinel and none exited: a thread slot each, on a desk that has a dozen.
(defvar *registered-threads* '())
(defvar *registered-threads-lock* (sb-thread:make-mutex :name "registered threads"))

(defimplementation register-thread (name thread)
  (check-type name symbol)
  (sb-thread:with-mutex (*registered-threads-lock*)
    (setf *registered-threads* (remove name *registered-threads* :key #'car))
    (when thread (push (cons name thread) *registered-threads*)))
  nil)

(defimplementation find-registered (name)
  (sb-thread:with-mutex (*registered-threads-lock*)
    (let ((thread (cdr (assoc name *registered-threads*))))
      (and thread (sb-thread:thread-alive-p thread) thread))))

;;; Mailboxes, as the SBCL backend keeps them: a queue per thread under a mutex and a waitqueue.

(defstruct (mailbox (:conc-name mailbox.))
  thread
  (mutex (sb-thread:make-mutex :name "mailbox"))
  (waitqueue (sb-thread:make-waitqueue))
  (queue '() :type list))

(defvar *mailbox-lock* (sb-thread:make-mutex :name "mailboxes"))
(defvar *mailboxes* '())

(defun mailbox (thread)
  (sb-thread:with-mutex (*mailbox-lock*)
    (or (find thread *mailboxes* :key #'mailbox.thread)
        (let ((mb (make-mailbox :thread thread)))
          (push mb *mailboxes*)
          mb))))

(defimplementation wake-thread (thread)
  (let ((mb (mailbox thread)))
    (sb-thread:with-recursive-lock ((mailbox.mutex mb))
      (sb-thread:condition-broadcast (mailbox.waitqueue mb)))))

(defimplementation send (thread message)
  (let ((mb (mailbox thread)))
    (sb-thread:with-mutex ((mailbox.mutex mb))
      (setf (mailbox.queue mb) (nconc (mailbox.queue mb) (list message)))
      (sb-thread:condition-broadcast (mailbox.waitqueue mb)))))

(defimplementation receive-if (test &optional timeout)
  (let* ((mb (mailbox (current-thread)))
         (mutex (mailbox.mutex mb)))
    (assert (or (not timeout) (eq timeout t)))
    (loop
      (check-slime-interrupts)
      (sb-thread:with-mutex (mutex)
        (let* ((q (mailbox.queue mb))
               (tail (member-if test q)))
          (when tail
            (setf (mailbox.queue mb) (nconc (ldiff q tail) (cdr tail)))
            (return (car tail))))
        (when (eq timeout t) (return (values nil t)))
        (sb-thread:condition-wait (mailbox.waitqueue mb) mutex)))))

;;;; Sockets -- SB-BSD-SOCKETS.  On bare metal a connection to 127.x or the board's own address
;;;; is a loopback pair, so an editor in the image can talk to its own server.

(defimplementation create-socket (host port &key backlog)
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (setf (sb-bsd-sockets:sockopt-reuse-address socket) t)
    (sb-bsd-sockets:socket-bind socket (sb-bsd-sockets:make-inet-address
                                        (if (equal host "localhost") "127.0.0.1" host))
                                port)
    (sb-bsd-sockets:socket-listen socket (or backlog 5))
    socket))

(defimplementation local-port (socket)
  (nth-value 1 (sb-bsd-sockets:socket-name socket)))

(defimplementation close-socket (socket)
  (sb-bsd-sockets:socket-close socket))

(defimplementation accept-connection (socket &key external-format buffering timeout)
  (declare (ignore timeout buffering))
  (let ((client (loop (let ((c (sb-bsd-sockets:socket-accept socket))) (when c (return c))))))
    (sb-bsd-sockets:socket-make-stream client :input t :output t
                                              :element-type (if external-format
                                                                'character
                                                                '(unsigned-byte 8)))))

;; Emacs coding-system names to Modus external formats.  The wire is octets either way (micros
;; frames and decodes UTF-8 itself); this is what CONNECTION-INFO offers and what a file is
;; compiled or loaded in.
(defparameter *external-formats*
  '((:utf-8 "utf-8-unix" "utf-8") (:latin-1 "iso-latin-1-unix" "iso-latin-1" "latin-1")))

(defimplementation find-external-format (coding-system)
  (loop for (format . names) in *external-formats*
        when (member coding-system names :test #'string-equal) return format))

(defimplementation socket-fd (socket)
  (etypecase socket
    (fixnum socket)
    (sb-bsd-sockets:socket (sb-bsd-sockets:socket-file-descriptor socket))))

(defimplementation wait-for-input (streams &optional timeout)
  "The STREAMS with input ready (LISTEN; on Modus a socket at end of file also answers, so a
   closed connection is seen), polled every 20 ms; NIL at once when TIMEOUT is true and none is
   ready; :INTERRUPT when an interrupt is queued."
  (loop
    (let ((ready (remove-if-not (lambda (s) (ignore-errors (listen s))) streams)))
      (when ready (return ready)))
    (when (check-slime-interrupts) (return :interrupt))
    (when timeout (return nil))
    (sleep 0.02)))

;;;; Compiling.  Modus compiles a form when it evaluates it, so a string is read and each form
;;;; evaluated, with the conditions on the way collected as swank's COMPILER-CONDITIONs.

(defvar *buffer-name* nil)
(defvar *buffer-offset* 0)
(defvar *buffer-substring* nil)

(defun %signal-compiler-condition (condition severity)
  (signal 'compiler-condition
          :original-condition condition
          :severity severity
          :message (princ-to-string condition)
          :location (if *buffer-name*
                        (make-location (list :buffer *buffer-name*)
                                       (list :offset *buffer-offset* 0))
                        (list :error "No location"))))

(defimplementation call-with-compilation-hooks (function)
  (handler-bind ((style-warning (lambda (c) (%signal-compiler-condition c :style-warning)))
                 (warning (lambda (c)
                            (unless (typep c 'style-warning)
                              (%signal-compiler-condition c :warning)))))
    (funcall function)))

(defimplementation swank-compile-string (string &key buffer position filename line column policy)
  (declare (ignore filename line column policy))
  (let ((*buffer-name* buffer)
        (*buffer-offset* position)
        (*buffer-substring* string))
    (with-compilation-hooks ()
      (let ((ok t))
        (handler-case
            (with-input-from-string (s string)
              (loop with eof = (cons nil nil)
                    for form = (read s nil eof)
                    until (eq form eof)
                    do (funcall (compile nil `(lambda () ,form)))))
          (error (c)
            (setf ok nil)
            (%signal-compiler-condition c :error)))
        ok))))

(defimplementation swank-compile-file (input-file output-file load-p external-format
                                       &key policy)
  (declare (ignore external-format policy))
  (with-compilation-hooks ()
    (multiple-value-bind (fasl warnings-p failure-p)
        (handler-case (compile-file input-file :output-file output-file)
          (error (c)
            (%signal-compiler-condition c :error)
            (values nil t t)))
      (values fasl warnings-p
              (or failure-p
                  (and load-p fasl (not (load fasl))))))))

;;;; Introspection

(defimplementation macroexpand-all (form &optional env)
  (declare (ignore env))
  ;; Modus has no code walker of its own yet: expand the head until it is no macro
  (macroexpand form))

(defimplementation describe-symbol-for-emacs (symbol)
  (let ((result '()))
    (flet ((doc (kind) (or (documentation symbol kind) :not-documented))
           (maybe-push (property value)
             (when value (setf result (list* property value result)))))
      (maybe-push :variable (when (boundp symbol) (doc 'variable)))
      (maybe-push :function (when (and (fboundp symbol)
                                       (not (macro-function symbol))
                                       (not (typep (fdefinition symbol) 'generic-function)))
                              (doc 'function)))
      (maybe-push :generic-function (when (and (fboundp symbol)
                                               (typep (fdefinition symbol) 'generic-function))
                                      (doc 'function)))
      (maybe-push :macro (when (macro-function symbol) (doc 'function)))
      (maybe-push :class (when (find-class symbol nil) (doc 'type)))
      result)))

(defimplementation describe-definition (symbol type)
  (case type
    ((:variable :function :macro :generic-function) (describe symbol))
    (:class (describe (find-class symbol)))))

(defimplementation arglist (fname)
  (let ((f (if (functionp fname) fname (and (fboundp fname) (fdefinition fname)))))
    (cond ((null f) :not-available)
          ((typep f 'generic-function) (%call "GENERIC-FUNCTION-LAMBDA-LIST" "SB-MOP" f))
          (t :not-available))))

(defimplementation function-name (f)
  (nth-value 2 (function-lambda-expression f)))

(defimplementation find-definitions (name)
  (declare (ignore name))
  '())

;;;; The debugger.  Modus's backtrace is a list of frame names, newest first.

(defvar *sldb-stack* nil "The backtrace at the debugger's entry, as frame name strings.")

(defparameter *debugger-entry-frames*
  '("%MAYBE-CALL-DEBUGGER-HOOKS" "%CALL-DEBUGGER-HOOKS" "INVOKE-DEBUGGER")
  "Frames that are Modus calling the debugger hook.  The stack shown starts below the last of
   them, at ERROR (or whatever signalled), as SBCL's does: the frames above are the hook,
   micros' debugger and this function.")

(defun user-frames (frames)
  (let ((last (position-if (lambda (f)
                             (some (lambda (p) (eql 0 (search p (princ-to-string f))))
                                   *debugger-entry-frames*))
                           frames :from-end t)))
    (if last (nthcdr (1+ last) frames) frames)))

(defimplementation call-with-debugging-environment (debugger-loop-fn)
  (let ((*sldb-stack* (ignore-errors (user-frames (rest (sb-debug:list-backtrace))))))
    (funcall debugger-loop-fn)))

(defimplementation compute-backtrace (start end)
  (subseq *sldb-stack* (min start (length *sldb-stack*))
          (min (or end (length *sldb-stack*)) (length *sldb-stack*))))

(defimplementation print-frame (frame stream)
  (princ frame stream))

(defimplementation frame-locals (index)
  (declare (ignore index))
  '())

(defimplementation frame-catch-tags (index)
  (declare (ignore index))
  '())

(defimplementation frame-source-location (index)
  (declare (ignore index))
  (list :error "Modus does not record frame source locations"))

(defimplementation eval-in-frame (form index)
  (declare (ignore index))
  (eval form))

(defimplementation disassemble-frame (index)
  (declare (ignore index))
  (format t "No disassembly of frames on Modus.~%"))

;;;; The rest

(defimplementation quit-lisp ()
  (let ((exit (%sym "EXIT" "SB-EXT")))
    (if (and exit (fboundp exit)) (funcall exit) (cl-user::quit))))

(defimplementation toggle-trace (spec)
  (if (member spec (eval '(trace)) :test #'equal)
      (progn (eval `(untrace ,spec)) (format nil "~S is now untraced." spec))
      (progn (eval `(trace ,spec)) (format nil "~S is now traced." spec))))

;;; The host's MOP names Modus has no function for (the prelude imported the rest): answers that
;;; say "none" rather than undefined functions.  Only where the name is still unbound.
(let ((mop (find-package modus-swank:*mop-package*)))
  (flet ((default (name fn)
           (let ((s (find-symbol name mop)))
             (when (and s (not (fboundp s))) (setf (fdefinition s) fn)))))
    (default "GENERIC-FUNCTION-ARGUMENT-PRECEDENCE-ORDER"
             (lambda (gf) (let ((ll (%call "GENERIC-FUNCTION-LAMBDA-LIST" "SB-MOP" gf)))
                            (loop for a in ll until (member a lambda-list-keywords) collect a))))
    (default "GENERIC-FUNCTION-DECLARATIONS" (lambda (gf) (declare (ignore gf)) '()))
    (default "GENERIC-FUNCTION-METHOD-CLASS" (lambda (gf) (declare (ignore gf)) (find-class 'standard-method)))
    (default "GENERIC-FUNCTION-METHOD-COMBINATION" (lambda (gf) (declare (ignore gf)) nil))
    (default "SPECIALIZER-DIRECT-METHODS" (lambda (s) (declare (ignore s)) '()))
    (default "SLOT-DEFINITION-DOCUMENTATION" (lambda (slot) (declare (ignore slot)) nil))
    (default "EQL-SPECIALIZER-OBJECT" (lambda (s) (if (consp s) (second s) s)))))

;;; What micros.asd's LOAD-OP :AFTER would do; an ASDF that runs no PERFORM methods skips it.
(when (string= modus-swank:*backend-package* "MICROS/BACKEND")
  (pushnew :micros *features*))
