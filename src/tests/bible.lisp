(uiop:define-package #:bhw/tests/bible
  (:use #:common-lisp)
  (:import-from #:cl-ppcre)
  (:import-from #:cl-falsify #:defsuite #:deffixture #:deftest #:defexperiment #:expect
                #:expect-equal #:expect-signals #:skip-trial)
  (:local-nicknames (#:bible-db #:bhw/bible/database)
                    (#:bible #:bhw/bible/text)
                    (#:reader #:bhw/bible/reader))
  (:documentation
   "Tests for the bible: lookups, links and search over the text, and the
reader's paths.  They need the bible store, which only production has (see
BHW/BIBLE/DATABASE), so elsewhere they skip."))

(in-package #:bhw/tests/bible)

(defun open-bible ()
  (bible-db:open-database)
  (bible:open-search-index))

(defun close-bible ()
  (bible:close-search-index)
  (bible-db:close-database))

;; Each test runs with the bible store and its search index open, when this
;; machine has them: opened for it, unless an experiment's hooks opened them
;; for all its trials (OPEN-BIBLE), as opening them takes a second or two.
(deffixture bible-store (run)
  (if bible-db:*database*
      (funcall run)
      (progn
        (open-bible)
        (unwind-protect (funcall run)
          (close-bible)))))

(defsuite bible :fixtures (bible-store))

(defmacro deftest-with-bible (name &body body)
  "A DEFTEST of BODY that is skipped on a machine without the bible store."
  `(deftest ,name (:suite bible)
     (if bible-db:*database*
         (progn ,@body)
         ;; No bible store on this machine.
         (skip-trial))))

;; Check that Bible data retrieval for pages finishes without error.
(deftest-with-bible generate-data-finish
  (expect (progn
            (bible:get-bible-text (bible:get-bible-uid 1 1 1))
            (bible:get-bible-text (bible:get-bible-uid 73 22 21))
            (bible:search-bible "water")
            t)))

;; Check `*reference-regex*' still works with the version of
;; CL-PPCRE in use.
(deftest-with-bible regex-validity
  (expect (string-equal "1 Esdras 5:1" (car (cl-ppcre:all-matches-as-strings bible:*reference-regex* (bible:get-footnotes-text (bible:get-bible-uid (bible:bible-book-convert-dwim "Zechariah") 1 1)))))))

;;; =====================================================================
;;; bible-book-convert-dwim
;;; =====================================================================

;; Convert book name strings to their integer identifiers.
(deftest-with-bible bible-book-convert-dwim-string-to-number
  (expect (= 1  (bible:bible-book-convert-dwim "Genesis")))
  (expect (= 47 (bible:bible-book-convert-dwim "Matthew")))
  (expect (= 73 (bible:bible-book-convert-dwim "Apocalypse")))
  ;; Case insensitivity
  (expect (= 1  (bible:bible-book-convert-dwim "genesis")))
  (expect (= 47 (bible:bible-book-convert-dwim "MATTHEW")))
  ;; Aliases map to the same number
  (expect (= 6  (bible:bible-book-convert-dwim "Joshua")))
  (expect (= 6  (bible:bible-book-convert-dwim "Josue")))
  (expect (= 9  (bible:bible-book-convert-dwim "I Samuel")))
  (expect (= 9  (bible:bible-book-convert-dwim "1 Kings"))))

;; Convert integer book IDs back to name strings.
(deftest-with-bible bible-book-convert-dwim-number-to-string
  (expect (string= "Genesis" (bible:bible-book-convert-dwim 1)))
  (expect (string= "Matthew" (bible:bible-book-convert-dwim 47)))
  (expect (stringp (bible:bible-book-convert-dwim 73))))

;; Invalid inputs return NIL rather than signaling.
(deftest-with-bible bible-book-convert-dwim-invalid-input
  (expect (eql nil (bible:bible-book-convert-dwim "NotABook")))
  (expect (eql nil (bible:bible-book-convert-dwim 999)))
  (expect (eql nil (bible:bible-book-convert-dwim 0))))

;; String to number to string roundtrip preserves canonical name.
(defexperiment every-book-both-ways
    (:suite bible
     :factors ((book from 1 to 73))
     :before-experiment #'open-bible :after-experiment #'close-bible
     :claim "every book's number gives its name, which gives the number back, and its first verse has a text")
  (if bible-db:*database*
      (let ((name (bible:bible-book-convert-dwim book)))
        (expect (stringp name))
        (expect-equal book (bible:bible-book-convert-dwim name))
        (expect (stringp (bible:get-bible-text (bible:get-bible-uid book 1 1)))))
      ;; No bible store on this machine.
      (skip-trial)))

;;; =====================================================================
;;; get-bible-uid
;;; =====================================================================

;; Known book/chapter/verse triples return expected UIDs.
(deftest-with-bible get-bible-uid-known-values
  ;; Genesis 1:1
  (expect (= 10 (bible:get-bible-uid 1 1 1)))
  ;; Last verse: Revelation 22:21
  (expect (= 37197 (bible:get-bible-uid 73 22 21))))

;; Out-of-range book/chapter/verse returns NIL.
(deftest-with-bible get-bible-uid-invalid-returns-nil
  (expect (eql nil (bible:get-bible-uid 12983 29394 2938498)))
  (expect (eql nil (bible:get-bible-uid 999 1 1)))
  (expect (eql nil (bible:get-bible-uid 1 999 999))))

;;; =====================================================================
;;; valid-bible-uid-p
;;; =====================================================================

;; Validate UID existence and type checking.
(deftest-with-bible valid-bible-uid-p-behavior
  ;; Known valid UIDs
  (expect (bible:valid-bible-uid-p (bible:get-bible-uid 1 1 1)))
  (expect (bible:valid-bible-uid-p 8))
  (expect (bible:valid-bible-uid-p 37198))
  ;; Out of range
  (expect (eql nil (bible:valid-bible-uid-p 99999)))
  (expect (eql nil (bible:valid-bible-uid-p -1)))
  ;; Type error for non-integer
  (expect-signals type-error (bible:valid-bible-uid-p "hello"))
  (expect-signals type-error (bible:valid-bible-uid-p 3.14)))

;;; =====================================================================
;;; Data retrieval consistency
;;; =====================================================================

;; get-heading-text returns correctly formatted heading strings.
(deftest-with-bible get-heading-text-format
  (expect (string= "Genesis 1:1" (bible:get-heading-text (bible:get-bible-uid 1 1 1))))
  (let ((uid (bible:get-bible-uid 73 22 21)))
    (expect (search "22:21" (bible:get-heading-text uid)))))

;; get-bible-text returns non-empty strings for valid UIDs.
(deftest-with-bible get-bible-text-returns-string
  (let ((text (bible:get-bible-text (bible:get-bible-uid 1 1 1))))
    (expect (stringp text))
    (expect (> (length text) 0))
    ;; Genesis 1:1 should contain "beginning"
    (expect (search "beginning" (string-downcase text)))))

;; Footnotes and cross-references return strings with links.
(deftest-with-bible footnotes-and-cross-references
  ;; Leviticus 2:3 has footnotes referencing Leviticus 6:20
  (let ((uid (bible:get-bible-uid (bible:bible-book-convert-dwim "Leviticus") 2 3)))
    (expect (stringp (bible:get-footnotes-text uid)))
    (expect (search "Leviticus 6:20" (bible:get-footnotes-text uid)))
    ;; with-links version contains anchor tags
    (expect (search "<a href=" (bible:get-footnotes-text-with-links uid)))
    (expect (search "/bible/3-6-20" (bible:get-footnotes-text-with-links uid)))
    ;; Cross references
    (expect (stringp (bible:get-cross-references-text uid)))
    (expect (search "<a href=" (bible:get-cross-references-text-with-links uid)))))

;; make-bible-chapter-url-list returns chapter navigation links.
(deftest-with-bible make-bible-chapter-url-list-returns-list
  (let ((result (bible:make-bible-chapter-url-list
                 (list (bible:get-bible-uid 1 1 1)
                       (bible:get-bible-uid 1 3 24)))))
    (expect (listp result))
    (expect (> (length result) 0))
    ;; Each element is (url-string . label-string)
    (expect (consp (first result)))
    (expect (search "/bible/" (car (first result))))
    (expect (stringp (cdr (first result))))))

;;; =====================================================================
;;; Search
;;; =====================================================================

;; search-bible returns scored results for common terms.
(deftest-with-bible search-bible-returns-results
  (let ((results (bible:search-bible "water")))
    (expect (listp results))
    (expect (> (length results) 0))
    ;; Each result is (uid . score)
    (expect (integerp (caar results)))
    (expect (numberp (cdar results))))
  ;; Nonsense query returns a list (possibly empty)
  (expect (listp (bible:search-bible "xyzzyplugh99999"))))

;;; =====================================================================
;;; resolve-bible-path

;; A search's address gives back the query it was made of, whatever it holds.
(deftest search-addresses-are-read-back (:suite bible)
  (flet ((query-of (address)
           (cdr (assoc "query" (clog::url-decode-params (subseq address (1+ (position #\? address))))
                       :test #'string=))))
    (dolist (query '("faith & works" "a=b&query=c" "+b:john +c:3" "100% été" "a?b"))
      (expect-equal query (query-of (reader::search-url query))))
    (expect-equal "y" (query-of "/bible-search?subquery=x&query=y"))
    (expect-equal nil (query-of "/bible-search?subquery=x"))))

;; A reference from the URL is parsed as a string, not interned: a symbol for
;; every distinct path requested would never be freed.  Needs no store.
(deftest verse-reference-not-interned (:suite bible)
  (ignore-errors (reader::parse-verse-arg "nosuchbook-1-1"))
  (expect (null (find-symbol "NOSUCHBOOK-1-1" :bhw/bible/reader))))
;;; =====================================================================

;; Symbolic single-verse path resolves to a one-element UID list.
(deftest-with-bible resolve-bible-path-symbolic-single-verse
  (let ((result (reader::resolve-bible-path "/bible/matthew-1-2")))
    (expect (listp result))
    (expect (= 1 (length result)))
    (expect (= (bible:get-bible-uid 47 1 2) (first result)))))

;; Symbolic range path resolves to a contiguous UID list.
(deftest-with-bible resolve-bible-path-symbolic-range
  (let* ((result (reader::resolve-bible-path
                  "/bible/genesis-1-1/genesis-1-3"))
         (start  (bible:get-bible-uid 1 1 1))
         (end    (bible:get-bible-uid 1 1 3)))
    (expect (listp result))
    (expect (= (1+ (- end start)) (length result)))
    (expect (= start (first result)))
    (expect (= end (car (last result))))))
