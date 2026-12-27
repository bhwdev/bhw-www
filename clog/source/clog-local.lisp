;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; CLOG - The Common Lisp Omnificent GUI                                 ;;;;
;;;;                                                                       ;;;;
;;;; clog-local.lisp: this fork's own                                      ;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;; Pages that go on without the server.
;;;
;;; A page of CLOG's is drawn by the server, and is dead when the connection
;;; is.  A route may have a local page as well (SERVE-LOCALLY): three
;;; functions, START, UPDATE and VIEW, that the browser runs itself while it
;;; has no connection, and a service worker that keeps what they need, so that
;;; the page opens without one too.  static-files/js/local.js says when it
;;; takes over and how it gives back; the server is told what changed
;;; meanwhile (CLOG:SET-ON-LOCAL).
;;;
;;; The functions are Lisp.  DEFINE-LOCAL-FUNCTION defines a function for this
;;; image, as DEFUN, and compiles it to JavaScript for the browser, so the
;;; server and the page run one definition.  What it takes is a part of Common
;;; Lisp without assignment: IF, COND, CASE, WHEN, UNLESS, AND, OR, NOT, LET,
;;; LET*, LAMBDA and #' of functions, the application's own macros, other
;;; local functions, and the functions in *OPERATORS*.  Anything else is an
;;; error when the file is compiled.
;;;
;;; Values are integers, strings, keywords, T, NIL and proper lists of them.
;;; In the browser a list is an array, NIL is null (never an empty array nor
;;; false), and a keyword :NAME the string ":name"; WRITE-VALUE and READ-VALUE
;;; are that form as JSON, so what is read back has strings for its keywords
;;; (FIELD looks one up).

(defpackage #:clog-local
  (:documentation "Pages that go on without the server, and the part of
Common Lisp they are written in.")
  (:use #:cl)
  (:export
   #:define-local-function
   #:define-local-copies
   #:local-form-script
   #:local-functions-script
   ;; Functions for both sides, where Common Lisp's take keywords or
   ;; characters, which this part of the language has not.
   #:put #:cat #:cat-all #:pad #:fields #:trim #:whole-number
   #:place-of #:holds-p #:assoc-equal #:enumerate #:escape-text
   ;; Values as JSON
   #:write-value #:value-text #:read-value #:field
   ;; Pages
   #:local-page #:make-local-page
   #:local-page-path #:local-page-script #:worker-script))

(in-package #:clog-local)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Functions for both sides  ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun put (plist key value)
  "PLIST with VALUE for KEY; PLIST itself is not changed."
  (cond ((endp plist) (list key value))
        ((eq (first plist) key) (list* key value (cddr plist)))
        (t (list* (first plist) (second plist) (put (cddr plist) key value)))))

(defun cat-all (parts)
  "The strings and integers of the list PARTS written one after the other;
NIL is nothing."
  (with-output-to-string (out)
    (dolist (part parts)
      (when part (princ part out)))))

(defun cat (&rest parts)
  "PARTS, as CAT-ALL."
  (cat-all parts))

(defun pad (n)
  "The integer N in at least two digits."
  (format nil "~2,'0D" n))

(defun fields (string separators)
  "The parts of STRING between the characters of the string SEPARATORS, empty
ones too."
  (loop with start = 0
        for end = (position-if (lambda (char) (find char separators)) string :start start)
        collect (subseq string start end)
        while end do (setf start (1+ end))))

(defun trim (string)
  "STRING without the spaces, tabs and line ends around it."
  (string-trim '(#\Space #\Tab #\Newline #\Return) string))

(defun whole-number (string)
  "The integer STRING writes in one to nine digits, 0 to 9, or NIL."
  (and (<= 1 (length string) 9)
       (every (lambda (char) (char<= #\0 char #\9)) string)
       (parse-integer string)))

(defun place-of (item list)
  "Where LIST first has ITEM (EQUAL), or NIL."
  (position item list :test #'equal))

(defun holds-p (item list)
  "True when LIST has ITEM (EQUAL)."
  (and (member item list :test #'equal) t))

(defun assoc-equal (key alist)
  "The first of the lists ALIST that starts with KEY (EQUAL), or NIL."
  (assoc key alist :test #'equal))

(defun enumerate (list)
  "LIST's elements each as (place element)."
  (loop for element in list for place from 0 collect (list place element)))

(defun escape-text (string)
  "STRING with & < > \" ' as character references, for HTML; NIL as \"\"."
  (with-output-to-string (out)
    (loop for char across (or string "")
          do (case char
               (#\& (write-string "&amp;" out))
               (#\< (write-string "&lt;" out))
               (#\> (write-string "&gt;" out))
               (#\" (write-string "&quot;" out))
               (#\' (write-string "&#39;" out))
               (t (write-char char out))))))

;;;;;;;;;;;;
;; Values ;;
;;;;;;;;;;;;

(defun keyword-text (keyword)
  (format nil ":~(~A~)" (symbol-name keyword)))

(defun write-value (value stream)
  "Write VALUE to STREAM as the browser has it, which is JSON, and an
expression of JavaScript."
  (etypecase value
    (null (write-string "null" stream))
    ((eql t) (write-string "true" stream))
    (integer (format stream "~D" value))
    (string (clog-connection::write-json-string value stream))
    (keyword (clog-connection::write-json-string (keyword-text value) stream))
    (cons (write-char #\[ stream)
     (loop for (element . more) on value
           do (write-value element stream)
              (check-type more list "the rest of a proper list")
              (when more (write-char #\, stream)))
     (write-char #\] stream)))
  value)

(defun value-text (value)
  "VALUE as WRITE-VALUE writes it, in a string."
  (with-output-to-string (out) (write-value value out)))

(defparameter *max-depth* 16
  "How deep the lists READ-VALUE reads may go.")

(defun read-value (text)
  "The value the JSON TEXT writes, which the browser sent: null, false and []
are NIL, a number an integer.  An error when TEXT is not such a value: an
object, a fraction, lists deeper than *MAX-DEPTH*, or no JSON at all."
  (let ((at 0) (end (length text)))
    (labels ((fail () (error "Not a value a page may send, at ~D." at))
             (peek () (if (< at end) (char text at) (fail)))
             (skip ()
               (loop while (and (< at end)
                                (member (char text at) '(#\Space #\Tab #\Newline #\Return)))
                     do (incf at)))
             (name (name value)
               (let ((stop (+ at (length name))))
                 (if (and (<= stop end) (string= name text :start2 at :end2 stop))
                     (progn (setf at stop) value)
                     (fail))))
             (code ()
               ;; The four digits of a \u.
               (let ((stop (+ at 4)))
                 (unless (and (<= stop end)
                              (loop for i from at below stop
                                    always (digit-char-p (char text i) 16)))
                   (fail))
                 (prog1 (parse-integer text :start at :end stop :radix 16)
                   (setf at stop))))
             (escaped ()
               (let ((char (peek)))
                 (incf at)
                 (case char
                   (#\n #\Newline) (#\t #\Tab) (#\r #\Return)
                   (#\b #\Backspace) (#\f #\Page)
                   ((#\" #\\ #\/) char)
                   (#\u (let ((code (code)))
                          (cond ((and (<= #xD800 code #xDBFF)
                                      (< (1+ at) end)
                                      (string= "\\u" text :start2 at :end2 (+ at 2)))
                                 (incf at 2)
                                 (let ((low (code)))
                                   (if (<= #xDC00 low #xDFFF)
                                       (code-char (+ #x10000 (ash (- code #xD800) 10)
                                                     (- low #xDC00)))
                                       (fail))))
                                ;; Half a character, which nothing can store.
                                ((<= #xD800 code #xDFFF) (code-char #xFFFD))
                                (t (code-char code)))))
                   (t (fail)))))
             (text ()
               (incf at)
               (with-output-to-string (out)
                 (loop for char = (peek)
                       do (incf at)
                          (case char
                            (#\" (return))
                            (#\\ (write-char (escaped) out))
                            (t (write-char char out))))))
             (number ()
               (let ((stop (or (position-if-not (lambda (char) (or (char<= #\0 char #\9)
                                                                   (char= char #\-)))
                                                text :start at)
                               end)))
                 (when (or (= stop at) (> (- stop at) 16)
                           (and (< stop end) (find (char text stop) ".eE")))
                   (fail))
                 (prog1 (or (ignore-errors (parse-integer text :start at :end stop)) (fail))
                   (setf at stop))))
             (elements (depth)
               (when (zerop depth) (fail))
               (incf at)
               (skip)
               (if (char= (peek) #\])
                   (progn (incf at) nil)
                   (loop collect (value (1- depth))
                         do (skip)
                         while (case (peek)
                                 (#\, (incf at) t)
                                 (#\] (incf at) nil)
                                 (t (fail))))))
             (value (depth)
               (skip)
               (case (peek)
                 (#\n (name "null" nil))
                 (#\f (name "false" nil))
                 (#\t (name "true" t))
                 (#\" (text))
                 (#\[ (elements depth))
                 (t (number)))))
      (prog1 (value *max-depth*)
        (skip)
        (when (< at end) (fail))))))

(defun field (value key)
  "What the plist VALUE, from READ-VALUE, has for the keyword KEY.  NIL when
VALUE is no such list: the browser chose what it sent."
  (and (listp value)
       (loop with name = (keyword-text key)
             for (indicator . more) on value by #'cddr
             when (equal indicator name)
               return (first more))))

;;;;;;;;;;;;;;;;;;;;;;;;
;; Lisp to JavaScript ;;
;;;;;;;;;;;;;;;;;;;;;;;;

(defparameter *operators*
  (let ((table (make-hash-table :test #'eq)))
    (loop for (kind . operators) in
          ;; Kinds: :INFIX and :COMPARE operators of JavaScript's, :CALL a
          ;; function of local.js's L, :TEST one that gives a boolean of
          ;; JavaScript's.  An operator is a symbol or (SYMBOL SCRIPT).
          '((:infix + - *)
            (:compare < <= > >= (= "===") (eq "===") (eql "===") (string= "==="))
            (:test equal not (null "not") consp (atom "atom") integerp stringp
             zerop plusp minusp endp (holds-p "holds")
             every some)
            (:call (1+ "inc") (1- "dec") mod floor max min
             car (first "car") second third cdr (rest "cdr") cons list append reverse
             nth nthcdr length subseq getf (assoc-equal "assoc")
             mapcar (mapcan "mapcan") (remove-if "remove_if") (remove-if-not "keep")
             (find-if "find_if") (position-if "position_if")
             (string-downcase "downcase") (string-upcase "upcase") search
             put cat (cat-all "cat_all") pad fields trim (whole-number "whole_number")
             (place-of "place_of") enumerate (escape-text "escape_text")))
          do (loop for operator in operators
                   for (symbol script) = (if (consp operator)
                                             operator
                                             (list operator (string-downcase operator)))
                   do (setf (gethash symbol table) (list kind script))))
    table)
  "What the browser has of Common Lisp and of this package, by symbol: (KIND
SCRIPT).")

(defvar *calls* '()
  "While a function is compiled, the local functions it calls.")

(defun script-name (symbol)
  "The name in JavaScript of the local function SYMBOL."
  (format nil "f_~(~A~)" (substitute-if-not #\_ (lambda (char)
                                                  (and (alphanumericp char)
                                                       (< (char-code char) 128)))
                                            (symbol-name symbol))))

(defun variable-names (variables environment)
  "ENVIRONMENT, an a-list of variables to their names in JavaScript, with
VARIABLES on it."
  (dolist (variable variables environment)
    (push (cons variable (format nil "~A_~D" (subseq (script-name variable) 2)
                                 (length environment)))
          environment)))

(defun arguments (forms environment)
  (format nil "~{~A~^,~}" (mapcar (lambda (form) (expression form environment)) forms)))

(defun body-expression (body environment)
  "BODY's value: its one form, after a docstring and declarations."
  (loop while (and (rest body)
                   (or (stringp (first body))
                       (and (consp (first body)) (eq (first (first body)) 'declare))))
        do (pop body))
  (when (rest body)
    (error "A local function has no side effects, so nothing for ~S to do before ~S."
           (first body) (second body)))
  (expression (first body) environment))

(defun function-expression (lambda-list body environment)
  "An arrow function of LAMBDA-LIST, variables and perhaps &OPTIONAL ones."
  (let ((variables (remove '&optional lambda-list)))
    (unless (every (lambda (variable) (and variable (symbolp variable)
                                           (not (member variable lambda-list-keywords))))
                   variables)
      (error "A local function takes variables and &OPTIONAL ones without defaults, not ~S."
             lambda-list))
    (let ((environment (variable-names variables environment))
          (optional (rest (member '&optional lambda-list))))
      (format nil "((~{~A~^,~})=>~A)"
              (mapcar (lambda (variable)
                        (format nil "~A~:[~;=null~]" (cdr (assoc variable environment))
                                (member variable optional)))
                      variables)
              (body-expression body environment)))))

(defun operator-test (form environment)
  "JavaScript's boolean of FORM when it is a call that has one, or NIL."
  (when (and (consp form) (symbolp (first form)))
    (destructuring-bind (&optional kind script) (gethash (first form) *operators*)
      (case kind
        (:compare
         (unless (= 2 (length (rest form)))
           (error "~S compares two things here: ~S." (first form) form))
         (format nil "(~A~A~A)" (expression (second form) environment) script
                 (expression (third form) environment)))
        (:test (format nil "L.~A(~A)" script (arguments (rest form) environment)))))))

(defun test (form environment)
  "A boolean of JavaScript's, true when FORM is not NIL."
  (or (operator-test form environment)
      (case (and (consp form) (first form))
        (and (if (rest form)
                 (format nil "(~{~A~^&&~})"
                         (mapcar (lambda (form) (test form environment)) (rest form)))
                 "true"))
        (or (if (rest form)
                (format nil "(~{~A~^||~})"
                        (mapcar (lambda (form) (test form environment)) (rest form)))
                "false"))
        (t (format nil "(~A!==null)" (expression form environment))))))

(defun function-designator (form environment)
  "The function that FORM, the X of #'X, names."
  (cond ((and (consp form) (eq (first form) 'lambda))
         (function-expression (second form) (cddr form) environment))
        ((gethash form *operators*)
         (destructuring-bind (kind script) (gethash form *operators*)
           (ecase kind
             (:call (format nil "L.~A" script))
             (:test (format nil "L.as_value(L.~A)" script))
             ((:infix :compare)
              (function-expression '(a b) `((,form a b)) environment)))))
        ((symbolp form)
         (pushnew form *calls*)
         (script-name form))
        (t (error "~S names no function." form))))

(defun expression (form environment)
  "The expression of JavaScript for FORM, its variables named in ENVIRONMENT."
  (flet ((again (form) (expression form environment)))
    (cond
      ((and (integerp form) (minusp form)) (format nil "(~D)" form))
      ((or (null form) (eq form t) (integerp form) (stringp form) (keywordp form))
       (value-text form))
      ((symbolp form)
       (or (cdr (assoc form environment))
           (error "~S is no variable of this local function." form)))
      ((atom form) (error "~S is not a value of a local function's." form))
      ((operator-test form environment)
       (format nil "(~A?true:null)" (operator-test form environment)))
      (t
       (destructuring-bind (operator . rest) form
         (case operator
           (quote (value-text (first rest)))
           (function (function-designator (first rest) environment))
           (lambda (function-designator form environment))
           (if (format nil "(~A?~A:~A)" (test (first rest) environment)
                       (again (second rest)) (again (third rest))))
           (when (again `(if ,(first rest) (progn ,@(rest rest)) nil)))
           (unless (again `(if ,(first rest) nil (progn ,@(rest rest)))))
           (progn (body-expression rest environment))
           (cond (if (null rest)
                     "null"
                     (destructuring-bind ((test . body) . more) rest
                       (again (cond ((null body) `(or ,test (cond ,@more)))
                                    ((eq test t) `(progn ,@body))
                                    (t `(if ,test (progn ,@body) (cond ,@more))))))))
           (case (let ((variable (gensym "KEY")))
                   (again `(let ((,variable ,(first rest)))
                             (cond ,@(loop for (keys . body) in (rest rest)
                                           collect `(,(cond ((member keys '(t otherwise)) t)
                                                            ((listp keys)
                                                             `(or ,@(loop for key in keys
                                                                          collect `(eql ,variable ',key))))
                                                            (t `(eql ,variable ',keys)))
                                                     ,@body)))))))
           (and (if (rest rest)
                    (again `(if ,(first rest) (and ,@(rest rest)) nil))
                    (again (if rest (first rest) t))))
           (or (cond ((null rest) "null")
                     ((null (rest rest)) (again (first rest)))
                     (t (format nil "(~A??~A)" (again (first rest)) (again `(or ,@(rest rest)))))))
           (let (let ((bindings (mapcar #'alexandria:ensure-list (first rest))))
                  (format nil "~A(~A)"
                          (function-expression (mapcar #'first bindings) (rest rest) environment)
                          (arguments (mapcar #'second bindings) environment))))
           (let* (if (first rest)
                     (again `(let (,(first (first rest)))
                               ,(if (rest (first rest))
                                    `(let* ,(rest (first rest)) ,@(rest rest))
                                    `(progn ,@(rest rest)))))
                     (body-expression rest environment)))
           (t
            (destructuring-bind (&optional kind script)
                (and (symbolp operator) (gethash operator *operators*))
              (cond
                ((eq kind :infix)
                 (cond ((null rest) (error "~S of nothing." operator))
                       ((rest rest)
                        (format nil (format nil "(~~{~~A~~^~A~~})" script) (mapcar #'again rest)))
                       ((eq operator '-) (format nil "(-~A)" (again (first rest))))
                       (t (again (first rest)))))
                ((eq kind :call)
                 (format nil "L.~A(~A)" script (arguments rest environment)))
                ((not (symbolp operator)) (error "~S is not a call." form))
                ((eq (symbol-package operator) (find-package :common-lisp))
                 (error "~S is not in the part of Common Lisp that local functions are ~
written in (CLOG-LOCAL::*OPERATORS*)." operator))
                ((macro-function operator) (again (macroexpand-1 form)))
                (t
                 (pushnew operator *calls*)
                 (format nil "~A(~A)" (script-name operator) (arguments rest environment))))))))))))

(defvar *functions* (make-hash-table :test #'equal)
  "The local functions, by their names in JavaScript: (SYMBOL SCRIPT CALLS).")

(defun function-script (name lambda-list body)
  "The definition of the local function NAME in JavaScript, and the local
functions it calls."
  (let ((*calls* '()))
    (let ((script (format nil "const ~A=~A;" (script-name name)
                          (function-expression lambda-list body '()))))
      (values script *calls*))))

(defun register-function (name script calls)
  (let* ((key (script-name name)) (other (first (gethash key *functions*))))
    (when (and other (not (eq other name)))
      (error "The local functions ~S and ~S have one name in JavaScript." other name))
    (setf (gethash key *functions*) (list name script calls))
    name))

(defmacro define-local-function (name lambda-list &body body)
  "Define the function NAME, as DEFUN, for this image and for the browser."
  (multiple-value-bind (script calls) (function-script name lambda-list body)
    `(progn
       (defun ,name ,lambda-list ,@body)
       (register-function ',name ,script ',calls)
       ',name)))

(defmacro define-local-copies (file &rest names)
  "Give the browser the functions NAMES, which the source file FILE (a form
giving its path when this is compiled) defines with DEFUN and this image has
already."
  (with-open-file (in (eval file) :external-format :utf-8)
    (let ((*package* *package*))
      `(progn
         ,@(loop for form = (read in nil in)
                 until (eq form in)
                 when (and (consp form) (eq (first form) 'in-package))
                   do (setf *package* (find-package (second form)))
                 when (and (consp form) (eq (first form) 'defun) (member (second form) names))
                   collect (multiple-value-bind (script calls)
                               (function-script (second form) (third form) (cdddr form))
                             (setf names (remove (second form) names))
                             `(register-function ',(second form) ,script ',calls)))
         ,@(when names (error "~A does not define ~{~S~^, ~}." file names))
         nil))))

(defun local-form-script (form)
  "The expression of JavaScript for FORM, for a test."
  (expression form '()))

(defun local-functions-script (names)
  "The definitions of the local functions NAMES and of all they call."
  (let ((seen '()) (scripts '()))
    (labels ((add (name)
               (unless (member name seen)
                 (push name seen)
                 (destructuring-bind (&optional symbol script calls)
                     (gethash (script-name name) *functions*)
                   (unless (eq symbol name)
                     (error "~S is not a local function." name))
                   (push script scripts)
                   (mapc #'add calls)))))
      (mapc #'add names))
    (format nil "~{~A~%~}" scripts)))

;;;;;;;;;;;
;; Pages ;;
;;;;;;;;;;;

(defstruct local-page
  "A route's page for when there is no connection: see SERVE-LOCALLY."
  path title key start update view status (shell "") data styles follow)

(defun local-page-script (pages worker scope)
  "What follows local.js: the functions of PAGES, and the call that gives
them to it, with the path of the service WORKER and the SCOPE it serves."
  (let ((names (remove nil (loop for page in pages
                                 append (list (local-page-key page) (local-page-start page)
                                              (local-page-update page) (local-page-view page)
                                              (local-page-status page))))))
    (with-output-to-string (out)
      (write-string "(function(){'use strict';const L=clog_local.L;" out)
      (terpri out)
      (write-string (local-functions-script names) out)
      (format out "clog_local.pages(~A,~A,[" (value-text worker) (value-text scope))
      (dolist (page pages)
        (format out "~%{path:~A,title:~A,shell:~A,data:~A,styles:~A,follow:~A,~
key:~:[null~;~:*~A~],start:~A,update:~A,view:~A,status:~:[null~;~:*~A~]},"
                (value-text (local-page-path page)) (value-text (local-page-title page))
                (value-text (local-page-shell page)) (value-text (local-page-data page))
                (value-text (local-page-styles page)) (value-text (local-page-follow page))
                (and (local-page-key page) (script-name (local-page-key page)))
                (script-name (local-page-start page))
                (script-name (local-page-update page))
                (script-name (local-page-view page))
                (and (local-page-status page) (script-name (local-page-status page)))))
      (format out "]);~%})();~%"))))

(defun worker-script (source version scope pages files)
  "The service worker SOURCE (static-files/js/worker.js) told what to keep for
SCOPE: the boot pages of PAGES, the data they read, and FILES, paths.  VERSION
names all that, so that a browser that has another version's keeps this one's
instead."
  (format nil "const VERSION=~A,SCOPE=~A,PAGES=~A||[],DATA=~A||[],FILES=~A||[];~%~A"
          (value-text version)
          (value-text scope)
          (value-text (mapcar #'local-page-path pages))
          (value-text (remove-duplicates (remove nil (mapcar #'local-page-data pages))
                                         :test #'string=))
          (value-text files)
          source))
