;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/tests/slack-bot/nlp
  (:use #:common-lisp)
  (:import-from #:cl-falsify #:defsuite #:deftest #:expect #:expect-signals
                #:with-factors #:string-of)
  (:local-nicknames (#:nlp #:bhw/slack-bot/nlp))
  (:documentation
   "Tests for bhw/slack-bot/nlp: tokenizer, spans, Matcher,
EntityRuler and PhraseMatcher."))

(in-package #:bhw/tests/slack-bot/nlp)

(defsuite nlp)

(defun token-texts (doc)
  (map 'list #'nlp:token-text (nlp:doc-tokens doc)))

(defun token-named (doc text)
  (find text (nlp:doc-tokens doc) :key #'nlp:token-text :test #'string=))

(defun spans-with (spans label)
  (mapcar #'nlp:span-text
          (remove-if-not (lambda (s) (eq (nlp:span-label s) label)) spans)))

;;; --- Tokenizer ---

(deftest tokenizer (:suite nlp)
  ;; meridiem-and-clock-forms
  (expect (equal '("for" "pool" "for" "MM" "at" "9:30" "a.m." "to" "11:30" "a.m.")
                 (token-texts (nlp:make-doc "for pool for MM at 9:30 a.m. to 11:30 a.m."))))
  (expect (equal '("from" "12:30pm" "to" "2:30pm" "for" "GG" ".")
                 (token-texts (nlp:make-doc "from 12:30pm to 2:30pm for GG."))))
  ;; the sentence-final period is not swallowed by the hour+meridiem token
  (expect (equal '("at" "7pm" ".") (token-texts (nlp:make-doc "at 7pm."))))
  (expect (equal '("9:30a.m." "and" "7p.m") (token-texts (nlp:make-doc "9:30a.m. and 7p.m"))))

  ;; ordinals-dates-and-punctuation
  (expect (equal '("April" "11th" ",") (token-texts (nlp:make-doc "April 11th,"))))
  (expect (equal '("I'd" "like") (token-texts (nlp:make-doc "I'd like"))))
  (expect (equal '("(" "BW" ")") (token-texts (nlp:make-doc "(BW)"))))
  (expect (equal '("back" "around" "11" "?") (token-texts (nlp:make-doc "back around 11?"))))
  (expect (equal '("7" "-" "9pm") (token-texts (nlp:make-doc "7-9pm"))))
  (expect (equal '("4/22" "2026-09-08" "Thursday's")
                 (token-texts (nlp:make-doc "4/22 2026-09-08 Thursday's"))))
  (expect (equal '("CG" "&" "BW") (token-texts (nlp:make-doc "CG & BW"))))

  ;; offsets-round-trip
  (let ((doc (nlp:make-doc "Can BW take the DGH to the dentist tomorrow, leaving at 8:30?")))
    (loop for tok across (nlp:doc-tokens doc)
          for i from 0
          do (expect (= i (nlp:token-index tok)))
             (expect (string= (nlp:token-text tok)
                              (subseq (nlp:doc-text doc) (nlp:token-start tok) (nlp:token-end tok))))))

  ;; typographic-normalisation
  (let ((text (format nil "I~cd like ~c ~cx~c" (code-char #x2019) (code-char #x2014)
                      (code-char #x201C) (code-char #x201D))))
    (expect (equal '("I'd" "like" "-" "\"" "x" "\"") (token-texts (nlp:make-doc text)))))
  ;; tabs/newlines become spaces; control characters vanish
  (expect (equal '("a" "b" "c")
                 (token-texts (nlp:make-doc (format nil "a~cb~cc~c" #\Tab #\Newline (code-char 7))))))

  ;; truncation
  (let ((nlp:*max-input-length* 10))
    (expect (= 2 (length (nlp:doc-tokens (nlp:make-doc "abcde fghij klmno"))))))

  ;; empty-and-blank
  (expect (= 0 (nlp:doc-length (nlp:make-doc ""))))
  (expect (= 0 (nlp:doc-length (nlp:make-doc "   "))))

  ;; shapes
  (expect (string= "XX" (nlp:word-shape "CG")))
  (expect (string= "dd:ddxx" (nlp:word-shape "12:30pm")))
  (expect (string= "Xxxxx" (nlp:word-shape "Tuesday")))
  (expect (string= "x.x." (nlp:word-shape "a.m.")))
  (expect (string= "dddd" (nlp:word-shape "20260908")))
  (expect (string= "" (nlp:word-shape "")))

  ;; flags
  (let* ((doc (nlp:make-doc "seven 7 CG Tuesday , swimming"))
         (toks (nlp:doc-tokens doc)))
    (expect (nlp:token-flag-p (aref toks 0) :like-num))
    (expect (nlp:token-flag-p (aref toks 1) :like-num))
    (expect (not (nlp:token-flag-p (aref toks 2) :like-num)))
    (expect (nlp:token-flag-p (aref toks 2) :is-upper))
    (expect (nlp:token-flag-p (aref toks 3) :is-title))
    (expect (not (nlp:token-flag-p (aref toks 3) :is-upper)))
    (expect (nlp:token-flag-p (aref toks 4) :is-punct))
    (expect (not (nlp:token-flag-p (aref toks 5) :is-upper)))
    (expect (nlp:token-flag-p (aref toks 5) :is-alpha))
    (expect (string= "seven" (nlp:token-lower (aref toks 0))))
    (expect (string= "cg" (nlp:token-lower (aref toks 2))))))

;;; --- Spans ---

(deftest spans (:suite nlp)
  ;; span-helpers
  (let* ((doc (nlp:make-doc "Please add GG to the SHMS trip on Thursday"))
         (a (nlp:make-span :doc doc :start 4 :end 7 :label :x))
         (b (nlp:make-span :doc doc :start 6 :end 8 :label :y))
         (c (nlp:make-span :doc doc :start 7 :end 9 :label :z)))
    (expect (string= "the SHMS trip" (nlp:span-text a)))
    (expect (= 3 (nlp:span-length a)))
    (expect (equal '("the" "SHMS" "trip") (mapcar #'nlp:token-text (nlp:span-tokens a))))
    (expect (nlp:spans-overlap-p a b))
    (expect (not (nlp:spans-overlap-p a c)))
    (expect (nlp:span-covers-p a 5))
    (expect (not (nlp:span-covers-p a 7)))
    (expect (string= "" (nlp:span-text (nlp:make-span :doc doc :start 2 :end 2))))))

;;; --- Matcher ---

(deftest matcher (:suite nlp)
  ;; optional-op
  (let ((m (nlp:make-matcher))
        (doc (nlp:make-doc "be back by 10 or back at 11 or back")))
    (nlp:add-pattern m :ret '((:lower "back") (:lower ("by" "at") :op "?")))
    (expect (equal '("back by" "back at" "back")
                   (mapcar #'nlp:span-text (nlp:run-matcher m doc)))))

  ;; plus-op-greedy
  (let ((m (nlp:make-matcher))
        (doc (nlp:make-doc "with MM DM CG and BW")))
    (nlp:add-pattern m :pax '((:lower "with") (:shape "XX" :op "+")))
    (expect (equal '("with MM DM CG") (mapcar #'nlp:span-text (nlp:run-matcher m doc)))))

  ;; star-op
  (let ((m (nlp:make-matcher))
        (doc (nlp:make-doc "the big red van and the van")))
    (nlp:add-pattern m :veh '((:lower "the") (:lower ("big" "red") :op "*") (:lower "van")))
    (expect (equal '("the big red van" "the van")
                   (mapcar #'nlp:span-text (nlp:run-matcher m doc)))))

  ;; zero-width-patterns-produce-nothing
  (let ((m (nlp:make-matcher))
        (doc (nlp:make-doc "a b c")))
    (nlp:add-pattern m :none '((:lower "zzz" :op "*")))
    (nlp:add-pattern m :none2 '((:lower "zzz" :op "?")))
    (expect (equal '() (nlp:run-matcher m doc))))

  ;; leftmost-longest-non-overlapping
  (let ((m (nlp:make-matcher))
        (doc (nlp:make-doc "a b a b b a")))
    (nlp:add-pattern m :ab '((:lower "a") (:lower "b" :op "*")))
    (expect (equal '("a b" "a b b" "a") (mapcar #'nlp:span-text (nlp:run-matcher m doc)))))

  ;; attribute-kinds
  (let ((m (nlp:make-matcher))
        (doc (nlp:make-doc "CG leaves at 7 pm on Tuesday")))
    (nlp:add-pattern m :time '((:regex "^\\d{1,2}$") (:lower ("am" "pm"))))
    (nlp:add-pattern m :pax '((:shape "XX" :is-upper t)))
    (nlp:add-pattern m :num '((:like-num t)))
    (nlp:add-pattern m :title '((:is-title t)))
    (nlp:add-pattern m :exact '((:text "CG")))
    (let ((spans (nlp:run-matcher m doc)))
      (expect (equal '("7 pm") (spans-with spans :time)))
      (expect (equal '("CG") (spans-with spans :pax)))
      (expect (equal '("7") (spans-with spans :num)))
      (expect (equal '("Tuesday") (spans-with spans :title)))
      (expect (equal '("CG") (spans-with spans :exact)))
      ;; results are sorted by start
      (expect (equal (mapcar #'nlp:span-start spans)
                     (sort (mapcar #'nlp:span-start spans) #'<)))))

  ;; case-insensitive-lower-and-regex
  (let ((m (nlp:make-matcher))
        (doc (nlp:make-doc "DGH Tues 7PM")))
    (nlp:add-pattern m :veh '((:lower "dgh")))
    (nlp:add-pattern m :day '((:in ("TUES" "wed"))))
    (nlp:add-pattern m :time '((:regex "^\\d{1,2}pm$")))
    (expect (= 3 (length (nlp:run-matcher m doc)))))

  ;; label-and-data
  (let ((m (nlp:make-matcher))
        (doc (nlp:make-doc "take the DGH")))
    (nlp:add-pattern m :vehicle '((:lower "dgh")) :value :dgh :priority 10)
    (let ((s (first (nlp:run-matcher m doc))))
      (expect (eq :vehicle (nlp:span-label s)))
      (expect (eq :dgh (getf (nlp:span-data s) :value)))
      (expect (= 10 (getf (nlp:span-data s) :priority)))))

  ;; unknown-attribute-errors
  (let ((tok (aref (nlp:doc-tokens (nlp:make-doc "x")) 0)))
    (expect-signals error (nlp:match-tokens '(:bogus 1) tok))
    (expect (nlp:match-tokens '() tok))
    (expect (nlp:match-tokens '(:lower "x" :op "?") tok))))

;;; --- Entity ruler ---

(defun with-priority (spans priority)
  (mapcar (lambda (s)
            (setf (nlp:span-data s) (list* :priority priority (nlp:span-data s)))
            s)
          spans))

(deftest entity-ruler (:suite nlp)
  ;; longer-wins-within-priority
  (let ((r (nlp:make-entity-ruler))
        (doc (nlp:make-doc "at 7 pm")))
    (nlp:add-entity-patterns r :time 20
                             '(((:regex "^\\d{1,2}$") (:lower ("am" "pm")))
                               (:trim-leading 1 (:lower "at") (:regex "^\\d{1,2}$"))))
    (let ((ents (nlp:apply-entity-ruler r doc)))
      (expect (= 1 (length ents)))
      (expect (string= "7 pm" (nlp:span-text (first ents))))
      (expect (eq ents (nlp:doc-ents doc)))))

  ;; lower-priority-number-wins
  (let ((r (nlp:make-entity-ruler))
        (doc (nlp:make-doc "the DGH van")))
    (nlp:add-entity-patterns r :vehicle 10 '(((:lower "dgh"))) :value :dgh)
    (nlp:add-entity-patterns r :vehicle-noun 15 '(((:lower "the") (:lower "dgh") (:lower "van"))))
    (let ((ents (nlp:apply-entity-ruler r doc)))
      (expect (= 1 (length ents)))
      (expect (eq :vehicle (nlp:span-label (first ents))))
      (expect (eq :dgh (getf (nlp:span-data (first ents)) :value)))))

  ;; non-overlapping-and-sorted
  (let ((r (nlp:make-entity-ruler))
        (doc (nlp:make-doc "CG and BW to SHMS")))
    (nlp:add-entity-patterns r :pax 40 '(((:shape "XX"))))
    (nlp:add-entity-patterns r :dest 0 '(((:lower "shms"))))
    (let ((ents (nlp:apply-entity-ruler r doc)))
      (expect (equal '("CG" "BW" "SHMS") (mapcar #'nlp:span-text ents)))
      (expect (equal '(:pax :pax :dest) (mapcar #'nlp:span-label ents)))))

  ;; trim-leading
  (let ((r (nlp:make-entity-ruler))
        (doc (nlp:make-doc "back around 11")))
    (nlp:add-entity-patterns r :time 20 '((:trim-leading 1 (:lower "around") (:regex "^\\d+$"))))
    (let ((ents (nlp:apply-entity-ruler r doc)))
      (expect (= 1 (length ents)))
      (expect (string= "11" (nlp:span-text (first ents))))
      (expect (= 2 (nlp:span-start (first ents))))))

  ;; extra-spans-from-gazetteer
  (let ((r (nlp:make-entity-ruler))
        (doc (nlp:make-doc "to Saint Marys church")))
    (nlp:add-entity-patterns r :pax 40 '(((:is-title t))))
    (let* ((pm (nlp:make-phrase-matcher '("Saint Marys Church") :label :dest))
           (extra (with-priority (nlp:run-phrase-matcher pm doc) 0))
           (ents (nlp:apply-entity-ruler r doc :extra-spans extra)))
      (expect (= 1 (length ents)))
      (expect (eq :dest (nlp:span-label (first ents))))
      (expect (string= "Saint Marys Church" (getf (nlp:span-data (first ents)) :value)))))

  ;; no-patterns-no-entities
  (let ((doc (nlp:make-doc "anything at all")))
    (expect (equal '() (nlp:apply-entity-ruler (nlp:make-entity-ruler) doc)))
    (expect (equal '() (nlp:doc-ents doc)))))

;;; --- Phrase matcher ---

(deftest phrase-matcher (:suite nlp)
  ;; longest-and-value
  (let* ((pm (nlp:make-phrase-matcher '("SHMS" "Saint Mary church" "Saint Mary")))
         (doc (nlp:make-doc "to Saint Mary church and SHMS"))
         (spans (nlp:run-phrase-matcher pm doc)))
    (expect (equal '("Saint Mary church" "SHMS") (mapcar #'nlp:span-text spans)))
    (expect (equal '("Saint Mary church" "SHMS")
                   (mapcar (lambda (s) (getf (nlp:span-data s) :value)) spans)))
    (expect (equal '(:phrase :phrase) (mapcar #'nlp:span-label spans))))

  ;; punctuation-insensitive
  (let* ((pm (nlp:make-phrase-matcher '("St. Mary's") :label :dest))
         (doc (nlp:make-doc "going to St Mary's tomorrow"))
         (spans (nlp:run-phrase-matcher pm doc)))
    (expect (= 1 (length spans)))
    (expect (string= "St Mary's" (nlp:span-text (first spans))))
    (expect (eq :dest (nlp:span-label (first spans)))))
  ;; apostrophes are ignored in both directions
  (let ((pm (nlp:make-phrase-matcher '("Saint Mary's Church"))))
    (expect (= 1 (length (nlp:run-phrase-matcher pm (nlp:make-doc "to saint marys church")))))
    (expect (= 1 (length (nlp:run-phrase-matcher pm (nlp:make-doc "to Saint Mary's Church")))))
    (expect (= 0 (length (nlp:run-phrase-matcher pm (nlp:make-doc "to Saint Mary church"))))))

  ;; case-insensitive
  (let ((pm (nlp:make-phrase-matcher '("Pool"))))
    (expect (= 1 (length (nlp:run-phrase-matcher pm (nlp:make-doc "for the pool")))))
    (expect (string= "Pool"
                     (getf (nlp:span-data (first (nlp:run-phrase-matcher pm (nlp:make-doc "POOL")))) :value))))

  ;; no-match-and-blank-entries
  (expect (equal '() (nlp:run-phrase-matcher (nlp:make-phrase-matcher '("Shrine"))
                                             (nlp:make-doc "for the pool"))))
  ;; blank / punctuation-only gazetteer entries are ignored, not matched everywhere
  (expect (equal '() (nlp:run-phrase-matcher (nlp:make-phrase-matcher '("" "..."))
                                             (nlp:make-doc "for the pool")))))

;;; --- Properties ---

(defparameter *text-alphabet*
  (format nil "abcXYZ019 .,:;'-/()?!&@<>~C~C~C~C~C~C"
          #\Tab #\Newline (code-char 7) (code-char #x2019) (code-char #x201C) (code-char #x2014))
  "Characters of the texts drawn: letters, digits, the punctuation the
tokenizer splits on, whitespace, a control character, and typographic marks
it normalises.")

(deftest tokens-stand-where-they-say
    (:suite nlp :trials 3000 :evidence (:max-failure-rate 1/1000)
     :claim "every token of any text is the normalised text between its offsets, numbered in order from 0, and no two overlap")
  (with-factors ((text (string-of :alphabet *text-alphabet* :max-length 60)))
    (let* ((doc (nlp:make-doc text))
           (tokens (coerce (nlp:doc-tokens doc) 'list)))
      (expect (null (loop for token in tokens
                          for i from 0
                          unless (and (= i (nlp:token-index token))
                                      (string= (nlp:token-text token)
                                               (subseq (nlp:doc-text doc)
                                                       (nlp:token-start token) (nlp:token-end token))))
                            collect (nlp:token-text token)))
              "no token elsewhere than its offsets say")
      (expect (loop for (a b) on tokens
                    while b
                    always (<= (nlp:token-end a) (nlp:token-start b)))
              "no two tokens overlap"))))
