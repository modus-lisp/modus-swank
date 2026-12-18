;;;; package.lisp -- choosing the backend package backend.lisp is read into.

(defpackage :modus-swank
  (:use :cl)
  (:export #:*backend-package* #:*mop-package* #:prelude))
(in-package :modus-swank)

(defvar *mop-package* nil "The name of the host's MOP package (\"MICROS/MOP\", \"SWANK-MOP\").")

(defvar *backend-package* nil
  "The name of the host's backend package (\"MICROS/BACKEND\", \"SWANK/BACKEND\"): backend.lisp
   is read into it.")

(defparameter *mop-names*
  '("STANDARD-GENERIC-FUNCTION" "STANDARD-SLOT-DEFINITION" "STANDARD-METHOD" "STANDARD-CLASS"
    "EQL-SPECIALIZER" "EQL-SPECIALIZER-OBJECT"
    "CLASS-DEFAULT-INITARGS" "CLASS-DIRECT-DEFAULT-INITARGS" "CLASS-DIRECT-SLOTS"
    "CLASS-DIRECT-SUBCLASSES" "CLASS-DIRECT-SUPERCLASSES" "CLASS-FINALIZED-P" "CLASS-NAME"
    "CLASS-PRECEDENCE-LIST" "CLASS-PROTOTYPE" "CLASS-SLOTS" "SPECIALIZER-DIRECT-METHODS"
    "GENERIC-FUNCTION-ARGUMENT-PRECEDENCE-ORDER" "GENERIC-FUNCTION-DECLARATIONS"
    "GENERIC-FUNCTION-LAMBDA-LIST" "GENERIC-FUNCTION-METHODS" "GENERIC-FUNCTION-METHOD-CLASS"
    "GENERIC-FUNCTION-METHOD-COMBINATION" "GENERIC-FUNCTION-NAME"
    "METHOD-GENERIC-FUNCTION" "METHOD-FUNCTION" "METHOD-LAMBDA-LIST" "METHOD-SPECIALIZERS"
    "METHOD-QUALIFIERS"
    "SLOT-DEFINITION-ALLOCATION" "SLOT-DEFINITION-DOCUMENTATION" "SLOT-DEFINITION-INITARGS"
    "SLOT-DEFINITION-INITFORM" "SLOT-DEFINITION-INITFUNCTION" "SLOT-DEFINITION-NAME"
    "SLOT-DEFINITION-TYPE" "SLOT-DEFINITION-READERS" "SLOT-DEFINITION-WRITERS"
    "SLOT-BOUNDP-USING-CLASS" "SLOT-VALUE-USING-CLASS" "SLOT-MAKUNBOUND-USING-CLASS"
    "COMPUTE-APPLICABLE-METHODS-USING-CLASSES" "FINALIZE-INHERITANCE")
  "The names swank's MOP package exports (micros/mop, swank-mop).")

(defun %mop-symbol (name)
  "The symbol Modus's MOP has for NAME: exported from SB-MOP, or CL's, or the one MODUS-INT
   defines (SB-MOP does not export every AMOP name Modus implements), or NIL."
  (flet ((ext (pkg)
           (let ((p (find-package pkg)))
             (when p
               (multiple-value-bind (s status) (find-symbol name p)
                 (and s (eq status :external) s))))))
    (or (ext "SB-MOP") (ext "COMMON-LISP")
        (let* ((p (find-package "MODUS-INT")) (s (and p (find-symbol name p))))
          (and s (eq (symbol-package s) p) (or (fboundp s) (find-class s nil)) s)))))

(defun %mop-package (package-name names)
  "Make PACKAGE-NAME, the host's MOP package, holding Modus's own symbol for each of NAMES it
   has: code that says micros/mop:class-slots then calls Modus's CLASS-SLOTS.  The host's
   DEFPACKAGE, coming after, exports them.  Each backend of the host does this right after the
   host's packages are made; here the packages come first."
  (let ((p (or (find-package package-name) (make-package package-name :use '()))))
    (dolist (n names p)
      (let ((s (%mop-symbol n)))
        (when s (shadowing-import (list s) p))))))

(defun prelude (package-name mop-package-name)
  "Make the host's backend package (PACKAGE-NAME) and its MOP package (MOP-PACKAGE-NAME) before
   the host does -- its DEFPACKAGEs then only add to them -- and install what the host asks of
   the backend while it loads."
  (setf *backend-package* package-name *mop-package* mop-package-name)
  (let ((p (or (find-package package-name) (make-package package-name :use '(:cl)))))
    ;; DEFIMPLEMENTATION puts the function on the name under the backend's own IMPLEMENTATION
    (flet ((install (name fn) (setf (get (intern name p) (intern "IMPLEMENTATION" p)) fn)))
      ;; read at read time by gray.lisp
      (install "GRAY-PACKAGE-NAME" (lambda () "SB-GRAY"))
      ;; called at load time: the host's DEFVARs of locks (micros.lisp's request-table and
      ;; printed-object locks) would otherwise keep the interface's :NULL-LOCK placeholder
      (install "MAKE-LOCK" (lambda (&key name) (sb-thread:make-mutex :name name)))
      (install "CALL-WITH-LOCK-HELD"
               (lambda (lock function) (sb-thread:with-recursive-lock (lock) (funcall function)))))
    (%mop-package mop-package-name *mop-names*)
    p))
