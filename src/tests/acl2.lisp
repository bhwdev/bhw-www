;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/tests/acl2
  (:use #:common-lisp)
  (:import-from #:cl-falsify #:defsuite #:deftest #:defexperiment #:expect #:expect-equal
                #:expect-signals #:with-factors #:integers)
  (:import-from #:bhw/tests/test-utils #:generator #:below #:chance #:pick)
  (:local-nicknames (#:acl2 #:bhw/acl2)
                    (#:song #:bhw/plp/song)
                    (#:chords #:bhw/plp/chords)
                    (#:vb #:bhw/slack-bot/van-booking))
  (:documentation
   "Tests of the books of src/acl2/, which SBCL runs and formal/ proves
things of.  That their function bodies are Common Lisp, so that ACL2 and SBCL
read the same code; and differential tests: each function of the application
that runs one of them, against the Lisp it replaced (the REFERENCE- functions
below, as they stood): on every input of a small domain, as the points of an
experiment's design, so that a difference names its input; and on random
ones, drawn from each trial's seed.  The proofs say what the books do; these
say it is what the application did."))

(in-package #:bhw/tests/acl2)

(defsuite acl2)

;;; The books are Common Lisp

(defparameter *books* '("slides" "deck" "pitch" "windows" "reminder"))

(defun book-forms (book)
  "The forms of the book BOOK of src/acl2/, read as SBCL reads them."
  (let ((*package* (find-package '#:bhw/acl2)))
    (with-open-file (in (asdf:system-relative-pathname
                         "bhw" (format nil "src/acl2/~A.lisp" book)))
      (loop for form = (read in nil in)
            until (eq form in)
            collect form))))

(defun let-variables (form)
  "The variables every LET and LET* in FORM binds."
  (when (consp form)
    (append (and (member (first form) '(let let*))
                 (mapcar (lambda (binding) (if (consp binding) (first binding) binding))
                         (second form)))
            (loop for rest = form then (cdr rest)
                  while (consp rest)
                  append (let-variables (car rest))))))

(defun form-symbols (form)
  "The symbols in FORM, quoted data left out."
  (cond ((symbolp form) (list form))
        ((atom form) '())
        ((eq (first form) 'quote) '())
        (t (loop for rest = form then (cdr rest)
                 while (consp rest)
                 append (form-symbols (car rest))))))

(defun stray-symbols (definition functions)
  "The symbols the body of DEFINITION, a DEFUN, names that are none of Common
Lisp's, FUNCTIONS (the books' own) or its variables."
  (destructuring-bind (name lambda-list &rest body) (rest definition)
    (declare (ignore name))
    (let* ((body (remove-if (lambda (form)
                              (or (stringp form)
                                  (and (consp form) (eq (first form) 'declare))))
                            body))
           (variables (append lambda-list (let-variables body))))
      (remove-duplicates
       (remove-if (lambda (symbol)
                    (or (eq (symbol-package symbol) (find-package '#:common-lisp))
                        (keywordp symbol)
                        (member symbol functions)
                        (member symbol variables)))
                  (form-symbols body))))))

(deftest books-are-common-lisp (:suite acl2)
  (let* ((forms (loop for book in *books* append (book-forms book)))
         (definitions (remove 'defun forms :key #'first :test-not #'eq))
         (functions (mapcar #'second definitions)))
    ;; a book holds definitions, and what is ACL2's alone
    (expect (every (lambda (form)
                     (member (first form) '(in-package defun
                                            acl2::local acl2::set-verify-guards-eagerness)))
                   forms))
    ;; every body names Common Lisp's symbols, the books' functions and its variables only
    (dolist (definition definitions)
      (let ((stray (stray-symbols definition functions)))
        (expect (null stray)
                (format nil "~(~A~)~@[ names ~{~(~A~)~^, ~}~]" (second definition) stray))))
    ;; every function SBCL compiled is one of the books'
    (expect (every #'fboundp functions))
    ;; the check finds a body that calls ACL2's own functions
    (expect (equal (list (intern "ZP" '#:bhw/acl2))
                   (stray-symbols `(defun f (n) (if (,(intern "ZP" '#:bhw/acl2) n) 0 (f (- n 1))))
                                  '(f))))))

;;; Differential tests: each design point, or each trial, is an input on
;;; which the book's caller must answer as the Lisp it replaced did.  A
;;; domain too large for a point each is looped over inside a point, and the
;;; inputs on which they differ are what the prediction records.

;;; Slides

(defun reference-split-lines (lines max-lines)
  (let* ((count (length lines))
         (parts (max 1 (ceiling count max-lines)))
         (size (ceiling count parts)))
    (loop for rest = lines then (nthcdr size rest)
          while rest
          collect (subseq rest 0 (min size (length rest))))))

(defexperiment split-lines-as-before
    (:suite acl2
     :factors ((line-count from 0 to 60) (max-lines from 1 to 15))
     :claim "a block of up to 60 lines goes on slides of up to 1 to 15 lines as before")
  (let ((lines (loop for i below line-count collect (format nil "line ~D" i))))
    (expect-equal (reference-split-lines lines max-lines) (song:split-lines lines max-lines))))

(deftest split-lines-outside-its-guard
    (:suite acl2 :claim "SPLIT-LINES refuses what is outside its guard rather than make a slide of it")
  (expect-signals error (song:split-lines '("a" "b") 0))
  (expect-signals error (song:split-lines '("a" . "b") 6)))

;;; The deck

(defun reference-deck-next (deck index slide)
  (or (position slide deck :test #'song:same-slide-p
                           :start (min (1+ (or index -1)) (length deck)))
      (position slide deck :test #'song:same-slide-p)))

(defun random-slide ()
  (list :key "1" :section (below 4) :part (1+ (below 2)) :lines '("x")))

(defun decks-and-slides ()
  (generator "a deck of up to 12 slides, and a slide in it or one like them"
    (let ((deck (loop repeat (below 13) collect (random-slide))))
      (cons deck (if (and deck (chance 0.5)) (pick deck) (random-slide))))))

(deftest deck-next-as-before
    (:suite acl2 :trials 5000 :evidence (:max-failure-rate 1/1500)
     :claim "the next stand of a slide in a deck is found as before, from every index")
  (with-factors ((deck-and-slide (decks-and-slides)))
    (destructuring-bind (deck . slide) deck-and-slide
      (expect (null (loop for index in (cons nil (loop for i from 0 to (1+ (length deck)) collect i))
                          unless (eql (song:deck-next deck index slide)
                                      (reference-deck-next deck index slide))
                            collect index))
              "no index from which they differ"))))

(deftest deck-next-outside-its-guard
    (:suite acl2 :claim "DECK-NEXT refuses an index outside its guard")
  (let ((slide (list :key "1" :section 0 :part 1 :lines '("x"))))
    (expect-signals error (song:deck-next (list slide) -1 slide))))

;;; Notes and chords

(defparameter *sharp-notes* #("C" "C#" "D" "D#" "E" "F" "F#" "G" "G#" "A" "A#" "B"))
(defparameter *flat-notes* #("C" "Db" "D" "Eb" "E" "F" "Gb" "G" "Ab" "A" "Bb" "B"))

(defun reference-note-index (note)
  (mod (+ (position (char note 0) "C D EF G A B")
          (cond ((= (length note) 1) 0)
                ((char= (char note 1) #\#) 1)
                (t -1)))
       12))

(defun reference-transpose-chord (chord semitones &key flats)
  (if (or (zerop (mod semitones 12)) (cl-ppcre:scan "^\\(?N\\.?C" chord))
      chord
      (cl-ppcre:regex-replace-all
       "[A-G][#b]?" chord
       (lambda (note)
         (aref (if flats *flat-notes* *sharp-notes*)
               (mod (+ (reference-note-index note) semitones) 12)))
       :simple-calls t)))

(defun reference-flat-key-p (key)
  (let ((note (and key (cl-ppcre:scan-to-strings "^[A-G][#b]?" key))))
    (and note
         (member (mod (+ (reference-note-index note)
                         (if (cl-ppcre:scan "^[A-G][#b]?m(?!aj)" key) 3 0))
                      12)
                 '(5 10 3 8 1))
         t)))

(defparameter *note-names*
  (loop for letter across "CDEFGAB"
        append (loop for accidental in '("" "#" "b")
                     collect (format nil "~C~A" letter accidental)))
  "Every name of a note a chord is written with: 21.")

(defexperiment note-names-move-as-before
    (:suite acl2
     :factors ((name *note-names*) (semitones from -30 to 30) (flats '(nil t)))
     :claim "every note moved by -30 to 30 semitones is named as before, in either spelling")
  (expect-equal (aref (if flats *flat-notes* *sharp-notes*)
                      (mod (+ (reference-note-index name) semitones) 12))
                (chords:transpose-name name semitones flats)))

(deftest names-of-no-note-stay
    (:suite acl2 :claim "a name that is no note is left as it is")
  (dolist (name '("" "H" "c" "C##" "Cb#" "Bm" "x2"))
    (expect-equal name (chords:transpose-name name 3 nil))))

(defparameter *chords*
  (append '("N.C." "(N.C.)" "x2" "-" "")
          (loop for name in *note-names*
                append (list name (format nil "~Am7" name) (format nil "~Asus4" name)))
          (loop for name in *note-names*
                append (loop for bass in *note-names*
                             collect (format nil "~A/~A" name bass))))
  "Every chord of a note, a seventh and a bass note, and a few that are none: 509.")

(defexperiment chords-move-as-before
    (:suite acl2
     :factors ((semitones from -13 to 13) (flats '(nil t)))
     :claim "every chord of a note, a seventh and a bass note moves as before")
  (expect (null (remove-if (lambda (chord)
                             (equal (song:transpose-chord chord semitones :flats flats)
                                    (reference-transpose-chord chord semitones :flats flats)))
                           *chords*))
          "no chord moved otherwise"))

(defexperiment flat-keys-as-before
    (:suite acl2
     :factors ((key (append '(nil "" "x" "N.C.")
                            (loop for name in *note-names*
                                  append (loop for kind in '("" "m" "maj7" "m7" "7")
                                               collect (format nil "~A~A" name kind))))))
     :claim "a key, major, minor or seventh, or none, is written in flats as before")
  (expect (eq (reference-flat-key-p key) (song:flat-key-p key))))

;;; Trip windows

(defun reference-request-window (dep-time ret-time)
  ;; the return is read after the departure, as the caller reads it since
  ;; 2026-12-07 (SHEET-CLOCK): the book is compared on the same minutes
  (let ((start (vb::sheet-clock dep-time))
        (end (vb::sheet-clock ret-time dep-time)))
    (when (and start end (< start end))
      (values start end))))

(defun reference-windows-overlap-p (start-a end-a start-b end-b)
  (and (< start-a end-b) (< start-b end-a)))

(defun reference-trip-blocks-window-p (trip start end)
  (and (vb::booked-trip-p trip)
       (multiple-value-bind (trip-start trip-end)
           (reference-request-window (vb:trip-departure trip) (vb:trip-return-time trip))
         (or (null trip-start)
             (reference-windows-overlap-p start end trip-start trip-end)))))

(defparameter *clock-cells*
  '(nil "" "TBD" "8:00 am" "*8:30 am" "9:00 am" "9:30" "10 am" "12:30 pm" "1:00 pm"
    "midnight" "11:59 pm" "1130" "1730" "0830")
  "Cells of the sheet's time rows, as people write them, readable or not.")

(defexperiment request-windows-as-before
    (:suite acl2
     :factors ((dep *clock-cells*) (ret *clock-cells*))
     :claim "every pair of time cells is read as a window, or none, as before")
  (expect-equal (multiple-value-list (reference-request-window dep ret))
                (multiple-value-list (vb::request-window dep ret))))

(defexperiment windows-overlap-as-before
    (:suite acl2
     :factors ((start-a from 0 to 6) (end-a from 0 to 6) (start-b from 0 to 6) (end-b from 0 to 6))
     :claim "every two windows of minutes 0 to 6 overlap, or not, as before")
  (expect (eq (reference-windows-overlap-p start-a end-a start-b end-b)
              (acl2:windows-overlap-p start-a end-a start-b end-b))))

(defexperiment trips-block-windows-as-before
    (:suite acl2
     :factors ((destination '("" "Town")) (dep *clock-cells*) (ret *clock-cells*))
     :claim "a trip, blank or booked, of any time cells blocks a request over the morning as before")
  (let ((trip (vb:make-trip :destination destination :departure dep :return-time ret))
        (minutes '(420 480 510 540 570 600 750)))
    (expect (null (loop for start in minutes
                        append (loop for end in minutes
                                     when (and (< start end)
                                               (not (eq (vb::trip-blocks-window-p trip start end)
                                                        (reference-trip-blocks-window-p trip start end))))
                                       collect (cons start end))))
            "no request window on which they differ")))

;;; Reminders

(defun reference-due-p (leaves now lead-minutes)
  (and leaves (<= 0 (- leaves now) (* 60 (1+ lead-minutes)))))

(defexperiment due-p-as-before
    (:suite acl2
     :factors ((lead '(0 5 30)))
     :claim "a trip is due for its reminder as before, at every second from 2 min before now to 33 min after, or with no time")
  (let ((now 3988972800))
    (expect (null (loop for leaves in (cons nil (loop for d from -120 to 1980 collect (+ now d)))
                        unless (eq (acl2:due-p leaves now lead) (reference-due-p leaves now lead))
                          collect leaves))
            "no time at which they differ")))

(deftest due-p-as-before-at-any-time
    (:suite acl2 :trials 3000 :evidence (:max-failure-rate 1/1000)
     :claim "a trip is due for its reminder as before, at any time of 2026 to 2030, for leads of up to two hours")
  (with-factors ((now (integers 3976214400 4133980800))
                 (lead (integers 0 120))
                 (offset (integers -7200 7200)))
    (expect (eq (reference-due-p (+ now offset) now lead) (acl2:due-p (+ now offset) now lead)))))
