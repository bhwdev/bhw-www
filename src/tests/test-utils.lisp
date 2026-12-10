;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/tests/test-utils
  (:use #:common-lisp)
  (:import-from #:cl-falsify #:make-generator #:prng-below #:prng-float)
  (:export #:with-mocked-functions
           #:with-temp-data-root
           #:enter-temp-data-root
           #:leave-temp-data-root
           #:generator
           #:*prng*
           #:below
           #:chance
           #:pick)
  (:documentation
   "Helpers shared by the bhw-www test packages."))

(in-package #:bhw/tests/test-utils)

(defmacro with-mocked-functions (bindings &body body)
  "Temporarily replace global function definitions while BODY runs.

BINDINGS is a list of (FUNCTION-NAME LAMBDA-FORM) pairs.  Each LAMBDA-FORM is
evaluated and installed as the SYMBOL-FUNCTION of FUNCTION-NAME before BODY
runs; the original definitions are restored on exit, normally or not.  This
replaces the SYMBOL-FUNCTION/UNWIND-PROTECT boilerplate used to stub network
calls (READ-RANGE, WRITE-RANGE, POST-SLACK-MESSAGE, ...) in tests.

  (with-mocked-functions ((vb::read-range (lambda (range &key sheet-name) ...)))
    (vb:book ...))"
  (let ((saved (loop for binding in bindings
                     collect (gensym (format nil "ORIGINAL-~A-" (first binding))))))
    `(let ,(loop for (name nil) in bindings
                 for var in saved
                 collect `(,var (symbol-function ',name)))
       (unwind-protect
            (progn
              ,@(loop for (name fn) in bindings
                      collect `(setf (symbol-function ',name) ,fn))
              ,@body)
         ,@(loop for (name nil) in bindings
                 for var in saved
                 collect `(setf (symbol-function ',name) ,var))))))

;;; A data root of its own

(defun enter-temp-data-root ()
  "Point BHW_WWW_DATA at a fresh temporary directory.  Returns the directory
and what BHW_WWW_DATA was, for LEAVE-TEMP-DATA-ROOT.  For a test's or an
experiment's hooks, which cannot wrap what they set up in a form: elsewhere
WITH-TEMP-DATA-ROOT."
  (let ((root (uiop:subpathname (uiop:temporary-directory)
                                (format nil "bhw-www-test-~36R/"
                                        (random (expt 36 8) (make-random-state t)))))
        (saved (uiop:getenv "BHW_WWW_DATA")))
    (setf (uiop:getenv "BHW_WWW_DATA") (namestring root))
    (values root saved)))

(defun leave-temp-data-root (root saved)
  "Point BHW_WWW_DATA back at SAVED, and delete ROOT, from ENTER-TEMP-DATA-ROOT.
Stores opened there must be closed by now."
  (setf (uiop:getenv "BHW_WWW_DATA") (or saved ""))
  (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))

(defmacro with-temp-data-root ((&optional (root (gensym "ROOT"))) &body body)
  "Run BODY with BHW_WWW_DATA pointing at a fresh temporary directory,
bound to ROOT, and delete that directory afterwards.  Stores BODY opens there
must be closed by the time it returns."
  (let ((saved (gensym "SAVED")))
    `(multiple-value-bind (,root ,saved) (enter-temp-data-root)
       (unwind-protect (progn ,@body)
         (leave-temp-data-root ,root ,saved)))))

;;; Generators

(defvar *prng* nil
  "The cl-falsify PRNG that BELOW, CHANCE and PICK draw from: a trial's,
bound by GENERATOR's body while it draws a value.")

(defmacro generator (description &body body)
  "A cl-falsify generator whose value is BODY's, which draws with BELOW,
CHANCE and PICK (and functions that call them) from the PRNG the generator
is given: the trial's, so that the trial's seed decides the value.  For
WITH-FACTORS and DRAW.  DESCRIPTION, a string, says what it makes."
  (let ((prng (gensym "PRNG")))
    `(make-generator (lambda (,prng)
                       (let ((*prng* ,prng))
                         ,@body))
                     ,description)))

(defun below (n)
  "An integer from 0 below N, uniformly; 0 when N is not positive."
  (if (plusp n) (prng-below *prng* n) 0))

(defun chance (p)
  "True with probability P."
  (< (prng-float *prng*) p))

(defun pick (sequence)
  "An element of SEQUENCE, a non-empty one, uniformly."
  (elt sequence (below (length sequence))))
