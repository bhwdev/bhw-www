;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/grocery/local
  (:use #:common-lisp)
  (:import-from #:bordeaux-threads)
  (:import-from #:cl-ppcre)
  (:import-from #:clog-connection #:serve-locally)
  (:import-from #:clog-local
                #:define-local-function #:put #:cat #:cat-all #:fields #:trim #:holds-p
                #:assoc-equal #:enumerate #:escape-text #:make-local-page #:value-text)
  (:import-from #:flexi-streams)
  (:import-from #:hunchentoot)
  (:import-from #:ironclad)
  (:import-from #:bhw/plp/session #:clock-text)
  (:import-from #:bhw/grocery/run
                #:amount-text #:amount-of #:parse-amount #:step-amount #:row-of #:tick #:move-row
                #:hand-row #:note-aisle #:last-by)
  (:local-nicknames (#:areas #:bhw/grocery/areas)
                    (#:catalogue #:bhw/grocery/catalogue)
                    (#:live #:bhw/grocery/live))
  (:export #:*list-path* #:shop-data #:shop-version #:shop-text
           #:shopping-page #:shopper-in #:shop-shell #:serve
           #:shop-key #:shop-start #:shop-update #:shop-view #:shop-status)
  (:documentation
   "The shopping page, /grocery/shop/INITIALS: what a tap on it does
\(SHOP-UPDATE) and what it shows (SHOP-VIEW).  Shops are where a phone loses its
connection, so the browser runs these itself when it does (CLOG's
SERVE-LOCALLY); and when it has one the server runs the same two
\(BHW/GROCERY/PAGES), so there is one page, not two that must agree.

Their state is the shopping (BHW/GROCERY/RUN:SHOPPING), which the shoppers
share; the page's own part is a plist: :ALL to show the other's items too,
:DONE to show those got, :OPEN the item whose sheet is open, :ASK the one whose
place is asked for, :AMOUNT and :AISLE as typed there, :UNDO the item last
ticked and :SAY.  The data are what the list says of each item, and the way
through the shops (SHOP-DATA).

The first shopper goes through a shop from its near end, the last of two or more
from the far one, so that they meet; over the list stands the closest group with
anything left for the shopper, NEXT-STOP."))

(in-package #:bhw/grocery/local)

(defparameter *list-path* "/grocery-list.json"
  "Where the page gets SHOP-DATA.")

;;; The list, for the page

(defparameter *web-search* "https://www.google.com/search?q="
  "The address that a search of the web follows.")

(defun encoded (text) (hunchentoot:url-encode text :utf-8))

(defun shop-search (name address)
  "The address of a web search for something in the shop called NAME at ADDRESS:
what is looked for comes after it."
  (cat *web-search* (encoded (cat name ", " address ", "))))

(defun shop-data ()
  "What the page shows of the list being shopped: its number, :RUN; the :SHOPS
as (id name search), SEARCH being its SHOP-SEARCH, which a line's :QUERY follows;
the :LINES, each with its :ITEM, :NAME, amount to buy in quarters (:BUY), :WHO
asked, its :UNIT and :SECTION, its :PLACES as (shop place), those noted, and
:AREAS, where it should be in each; and :FIND, (shop address) of the shop's own
search; and the :ORDERS, as BHW/GROCERY/LIVE:ORDERS."
  (let* ((run (live:current-run)) (shopping-p (eq (getf run :phase) :shopping)))
    (list :run (getf run :number)
          :shops (loop for (id name nil address) in catalogue:*shops*
                       collect (list id name (shop-search name address)))
          :lines (and shopping-p
                      (loop for line in (getf run :lines)
                            for item = (live:find-item (getf line :item))
                            when (plusp (getf line :buy))
                              collect (list :item (getf line :item)
                                            :name (getf line :name)
                                            :unit (getf line :unit)
                                            :buy (getf line :buy)
                                            :who (format nil "~{~A~^, ~}"
                                                         (loop for (who amount) in (getf line :who)
                                                               collect (cat who " " (amount-text amount))))
                                            :section (catalogue:section-name (getf line :section))
                                            :places (getf item :places)
                                            :areas (loop for (id) in catalogue:*shops*
                                                         collect (list id (areas:area-of item id)))
                                            :find (loop for (id nil search) in catalogue:*shops*
                                                        collect (list id (cat search (encoded (getf line :name)))))
                                            :query (encoded (cat (getf line :name) " aisle")))))
          :orders (and shopping-p (live:orders)))))

(defvar *text* nil "(REVISION VERSION TEXT) of the last SHOP-DATA made.")
(defvar *text-lock* (bordeaux-threads:make-lock "grocery-list"))

(defun current-text ()
  (bordeaux-threads:with-lock-held (*text-lock*)
    (let ((revision (live:revision)))
      (unless (eql revision (first *text*))
        (let* ((data (shop-data))
               (version (subseq (ironclad:byte-array-to-hex-string
                                 (ironclad:digest-sequence
                                  :sha256 (flexi-streams:string-to-octets
                                           (value-text data) :external-format :utf-8)))
                                0 16)))
          (setf *text* (list revision version (value-text (list* :version version data))))))
      *text*)))

(defun shop-version () (second (current-text)))

(defun shop-text ()
  "SHOP-DATA with its version, as the browser reads it."
  (third (current-text)))

(defun shopping-page ()
  "The page's own part of the state, to begin with."
  (list :all t :done nil :open nil :ask nil :amount "" :aisle "" :undo nil :say nil))

;;; What the browser runs too, from here on

(define-local-function shop-key (path)
  "Every shopping page of a browser has the one state."
  (if path "grocery/shop" nil))

(define-local-function shopper-in (path)
  "The initials in PATH, /grocery/shop/BW, or NIL."
  (let ((who (string-upcase (or (nth 3 (fields path "/")) ""))))
    (if (and (<= 2 (length who)) (<= (length who) 5)
             (every (lambda (part) (equal part "")) (fields who "ABCDEFGHIJKLMNOPQRSTUVWXYZ")))
        who
        nil)))

(define-local-function shop-start (environment)
  (if environment
      (list (list :run 0 :shoppers nil :rows nil)
            (list :all t :done nil :open nil :ask nil :amount "" :aisle "" :undo nil :say nil))
      nil))

(define-local-function line-in (data item)
  (find-if (lambda (line) (equal (getf line :item) item)) (getf data :lines)))

(define-local-function shop-label (data shop)
  (or (second (assoc-equal shop (getf data :shops))) "Not found"))

(define-local-function place-of-row (row line shop)
  "Where the item of ROW and LINE stands in SHOP, or NIL."
  (if (and (getf row :aisle) (equal (getf row :aisle-shop) shop))
      (getf row :aisle)
      (second (assoc-equal shop (getf line :places)))))

(define-local-function place-text (place)
  "\"Aisle 12\" for \"12\"; a place with a name of its own as it is."
  (if (holds-p (subseq place 0 1) '("0" "1" "2" "3" "4" "5" "6" "7" "8" "9"))
      (cat "Aisle " place)
      place))

(define-local-function section-of-shop (line shop)
  "What LINE stands under in the list of SHOP."
  (let ((place (or (second (assoc-equal shop (getf line :places)))
                   (second (assoc-equal shop (getf line :areas))))))
    (if place (place-text place) (getf line :section))))

;;; What a tap does

(define-local-function shop-result (state page)
  "What SHOP-UPDATE returns."
  (list state page t nil nil))

(define-local-function open-sheet (state page data item)
  (let ((row (row-of state item)) (line (line-in data item)))
    (if (and row line)
        (put (put (put (put page :open item) :ask nil)
                  :amount (amount-text (or (getf row :got) (getf line :buy))))
             :aisle (or (place-of-row row line (getf row :shop)) ""))
        page)))

(define-local-function tick-tap (state page data item who now)
  "A tap on ITEM's row: got, all of it; or not, after all."
  (let ((row (row-of state item)) (line (line-in data item)))
    (cond ((or (null row) (null line)) (shop-result state page))
          ((getf row :got)
           (shop-result (tick state item nil who now) (put page :undo nil)))
          (t (shop-result (tick state item (getf line :buy) who now)
                          (put page :undo item))))))

(define-local-function step-typed (page data delta)
  "PAGE with the amount typed in its sheet one more or less."
  (put page :amount
       (amount-text (step-amount (or (parse-amount (getf page :amount))
                                     (getf (line-in data (getf page :open)) :buy) 4)
                                 delta))))

(define-local-function got-typed (state page item who now)
  "ITEM got, as much of it as is typed in its sheet."
  (let ((amount (parse-amount (getf page :amount))))
    (if (and amount (plusp amount))
        (shop-result (tick state item amount who now)
                     (put (put page :open nil) :undo item))
        (shop-result state (put page :say "An amount is a number such as 2, 1.5 or 1/2.")))))

(define-local-function shop-click (what argument state page data who now)
  (let ((open (getf page :open)))
    (cond
      ((equal what "tick") (tick-tap state page data argument who now))
      ((equal what "undo")
       (shop-result (if (getf page :undo) (tick state (getf page :undo) nil who now) state)
                    (put page :undo nil)))
      ((equal what "all") (shop-result state (put page :all (not (getf page :all)))))
      ((equal what "done") (shop-result state (put page :done (not (getf page :done)))))
      ((equal what "open") (shop-result state (open-sheet state page data argument)))
      ((equal what "ask")
       (shop-result state (if (line-in data argument)
                              (put (put page :ask argument) :open nil)
                              page)))
      ((equal what "close") (shop-result state (put (put page :open nil) :ask nil)))
      ((null open) (shop-result state page))
      ((equal what "less")
       (shop-result state (step-typed page data -1)))
      ((equal what "more")
       (shop-result state (step-typed page data 1)))
      ((equal what "got") (got-typed state page open who now))
      ((and (equal what "move")
            (or (equal argument "none") (assoc-equal argument (getf data :shops))))
       (shop-result (move-row state open argument who now)
                    (put (put (put page :open nil) :undo nil)
                         :say (cat (getf (line-in data open) :name) ": "
                                   (if (equal argument "none")
                                       "not found"
                                       (cat "now on the list for "
                                            (shop-label data argument)))))))
      ((and (equal what "hand") (holds-p argument (getf state :shoppers)))
       (shop-result (hand-row state open argument now) (put page :open nil)))
      ((equal what "aisle")
       (let ((aisle (trim (getf page :aisle))) (row (row-of state open)))
         (if (or (equal aisle "") (> (length aisle) 24) (null row)
                 (equal (getf row :shop) "none"))
             (shop-result state page)
             (shop-result (note-aisle state open (getf row :shop) aisle now) page))))
      (t (shop-result state page)))))

(define-local-function shop-update (event state page data environment)
  "What EVENT makes of STATE and PAGE: see CLOG's SERVE-LOCALLY."
  (let ((page (put page :say nil)) (who (shopper-in (getf environment :path)))
        (what (second event)) (now (getf environment :now)))
    (cond ((null who) (list state page nil nil nil))
          ((eq (first event) :click) (shop-click what (third event) state page data who now))
          ((and (eq (first event) :input) (equal what "aisle"))
           (shop-result state (put page :aisle (third event))))
          ((and (eq (first event) :input) (equal what "amount"))
           (shop-result state (put page :amount (third event))))
          ((and (eq (first event) :key) (equal (nth 3 event) "amount") (equal what "Enter"))
           (shop-click "got" nil state page data who now))
          ((and (eq (first event) :key) (equal (nth 3 event) "aisle") (equal what "Enter"))
           (shop-click "aisle" nil state page data who now))
          ((and (eq (first event) :key) (equal what "Escape"))
           (shop-result state (put (put page :open nil) :ask nil)))
          (t (list state page nil nil nil)))))

;;; What it shows

(define-local-function mine-p (row who)
  "True when the item of ROW is WHO's to get, or nobody's."
  (or (null (getf row :for)) (equal (getf row :for) who)))

(define-local-function rows-in (state data shop)
  "The rows to be found in SHOP, in the order one comes by them; for \"none\"
those neither shop has."
  (remove-if-not (lambda (row) (and row (equal (getf row :shop) shop)))
                 (mapcar (lambda (item) (row-of state item))
                         (second (or (assoc-equal shop (getf data :orders))
                                     (car (getf data :orders)))))))

(define-local-function row-html (row line shop who)
  (let ((item (getf row :item)) (place (place-of-row row line shop)))
    (cat "<div class='gr-row" (if (getf row :got) " gr-got" "") "'>"
         "<button class='gr-tick' data-do='tick' data-arg='" item "'>"
         "<span class='gr-box'>" (if (getf row :got) "✓" "") "</span>"
         "<span class='gr-what'><b>" (escape-text (getf line :name)) "</b><small>"
         (escape-text (getf line :who))
         (if (mine-p row who) "" (cat " · for " (getf row :for)))
         (if (and (getf row :aisle)
                  (not (equal place (second (assoc-equal shop (getf line :places))))))
             (cat " · " (escape-text (place-text place)))
             "")
         "</small></span><span class='gr-much'>"
         (escape-text (amount-of (or (getf row :got) (getf line :buy)) (getf line :unit)))
         "</span></button>"
         "<button class='gr-more' data-do='ask' data-arg='" item
         "' aria-label='Help me find it'>?</button>"
         "<button class='gr-more' data-do='open' data-arg='" item
         "' aria-label='More'>⋯</button></div>")))

(define-local-function stands-in (state data shop)
  "The rows to be found in SHOP as (group row line), the group being the place
they stand under, in the order one comes by them."
  (mapcar (lambda (row)
            (let ((line (line-in data (getf row :item))))
              (list (section-of-shop line shop) row line)))
          (rows-in state data shop)))

(define-local-function groups-of (stands seen)
  "SEEN and the groups of STANDS that are not in it, in order."
  (if stands
      (groups-of (cdr stands)
                 (if (holds-p (first (car stands)) seen)
                     seen
                     (append seen (list (first (car stands))))))
      seen))

(define-local-function from-far-end-p (state who)
  "True when WHO goes through the shops from the far end: the last to join of
two or more."
  (let ((shoppers (getf state :shoppers)))
    (and (> (length shoppers) 1) (equal (car (reverse shoppers)) who))))

(define-local-function last-stand (stands who)
  "The one of STANDS that WHO got last, or NIL."
  (let ((last (last-by (mapcar #'second stands) who nil)))
    (if last
        (find-if (lambda (stand) (equal (getf (second stand) :item) (getf last :item))) stands)
        nil)))

(define-local-function way-of (state stands who)
  "The groups of STANDS as WHO goes by them, each (distance group): from the one
where WHO got something last, or else from WHO's end of the shop, on; then what
lies behind."
  (let* ((groups (groups-of stands nil)) (far-p (from-far-end-p state who))
         (last (last-stand stands who))
         (here (cond (last (position-if (lambda (group) (equal group (first last))) groups))
                     (far-p (1- (length groups)))
                     (t 0)))
         (entries (mapcar (lambda (entry)
                            (list (max (- (first entry) here) (- here (first entry)))
                                  (second entry) (first entry)))
                          (enumerate groups)))
         (lower (reverse (remove-if (lambda (entry) (>= (third entry) here)) entries)))
         (higher (remove-if (lambda (entry) (<= (third entry) here)) entries)))
    (append (remove-if-not (lambda (entry) (= (third entry) here)) entries)
            (if far-p lower higher)
            (if far-p higher lower))))

(define-local-function closest (way best)
  "The one of BEST, or NIL, and WAY at the least distance, the first of equals."
  (if way
      (closest (cdr way)
               (if (or (null best) (< (first (car way)) (first best))) (car way) best))
      best))

(define-local-function stands-of-group (stands group)
  (remove-if-not (lambda (stand) (equal (first stand) group)) stands))

(define-local-function left-for (stands who)
  "Those of STANDS that are WHO's to get still."
  (remove-if (lambda (stand) (or (getf (second stand) :got) (not (mine-p (second stand) who))))
             stands))

(define-local-function next-stop (state data who)
  "Where WHO goes next, in the first shop where anything is left, as (shop group
stands started): the closest group with something for WHO, and that.  GROUP is NIL
when nothing there is WHO's; NIL for nothing left in any shop."
  (let ((shop (find-if (lambda (shop)
                         (some (lambda (row) (null (getf row :got))) (rows-in state data shop)))
                       (mapcar #'car (getf data :shops)))))
    (if shop
        (let* ((stands (stands-in state data shop)) (left (left-for stands who))
               (group (second (closest (remove-if-not
                                        (lambda (entry) (stands-of-group left (second entry)))
                                        (way-of state stands who))
                                       nil))))
          (list shop group (stands-of-group left group) (last-stand stands who)))
        nil)))

(define-local-function stands-html (stands shop who)
  (cat-all (mapcar (lambda (stand) (row-html (second stand) (third stand) shop who)) stands)))

(define-local-function next-html (next data who)
  "NEXT, a NEXT-STOP, over the list."
  (cond ((null next) "")
        ((second next)
         (cat "<section class='gr-next'><h2>" (if (nth 3 next) "Next: " "Start at: ")
              (escape-text (second next)) " <small>" (escape-text (shop-label data (first next)))
              "</small></h2>" (stands-html (third next) (first next) who) "</section>"))
        (t (cat "<section class='gr-next'><p>Nothing is left for you at "
                (escape-text (shop-label data (first next)))
                ". Share out what is left, or help the other.</p></section>"))))

(define-local-function shop-list-html (state page data who next)
  "The list but for what NEXT has, a shop after the other, by WHO's way through
it, and what neither had."
  (cat-all
   (mapcar (lambda (shop)
             (let* ((stands (stands-in state data shop))
                    (left (remove-if (lambda (stand) (getf (second stand) :got)) stands))
                    (above (if (equal shop (first next))
                               (mapcar (lambda (stand) (getf (second stand) :item)) (third next))
                               nil))
                    (shown (remove-if-not
                            (lambda (stand)
                              (and (or (getf page :all) (mine-p (second stand) who))
                                   (not (holds-p (getf (second stand) :item) above))))
                            (if (getf page :done) stands left))))
               (if stands
                   (cat "<h2>" (escape-text (shop-label data shop)) " <small>"
                        (if left (cat (length left) " left") "all got")
                        "</small></h2>"
                        (cond (shown
                               (cat-all
                                (mapcar (lambda (entry)
                                          (let ((here (stands-of-group shown (second entry))))
                                            (if here
                                                (cat "<h3>" (escape-text (second entry)) "</h3>"
                                                     (stands-html here shop who))
                                                "")))
                                        (way-of state stands who))))
                              (above "")
                              (left "<p class='gr-quiet'>Nothing left for you here. Show everyone's, or share out what is left.</p>")
                              (t "")))
                   "")))
           (append (mapcar #'car (getf data :shops)) (list "none")))))

(define-local-function shopper-html (state data who me offset)
  "How far the shopper WHO is."
  (let* ((rows (remove-if-not (lambda (row) (and (equal (getf row :for) who)
                                                 (not (equal (getf row :shop) "none"))))
                              (getf state :rows)))
         (got (remove-if-not (lambda (row) (getf row :got)) rows))
         (all (remove-if-not (lambda (row) (and (getf row :got) (equal (getf row :by) who)))
                             (getf state :rows)))
         (last (last-by (getf state :rows) who nil))
         (line (if last (line-in data (getf last :item)) nil)))
    (cat "<div class='gr-shopper" (if (equal who me) " gr-me" "") "'><b>" who "</b> "
         (if rows
             (cat (length got) "/" (length rows)
                  "<progress max='" (length rows) "' value='" (length got) "'></progress>")
             (cat (length all) " got"))
         "<small>"
         (if line
             (cat (escape-text (section-of-shop line (getf last :shop))) ", "
                  (clock-text (getf last :at) offset))
             (cond ((from-far-end-p state who) "starts at the far end")
                   ((cdr (getf state :shoppers)) "starts at the near end")
                   (t "not started")))
         "</small></div>")))

(define-local-function sheet-buttons-html (state data row who)
  "What else can be done with the item of ROW."
  (cat (cat-all
        (mapcar (lambda (shop)
                  (if (equal (first shop) (getf row :shop))
                      ""
                      (cat "<button data-do='move' data-arg='" (first shop) "'>Not here: try "
                           (escape-text (second shop)) "</button>")))
                (getf data :shops)))
       (if (equal (getf row :shop) "none")
           ""
           "<button data-do='move' data-arg='none'>Not found anywhere</button>")
       (cat-all
        (mapcar (lambda (other)
                  (if (or (equal other (getf row :for))
                          (and (equal other who) (null (getf row :for))))
                      ""
                      (cat "<button data-do='hand' data-arg='" other "'>"
                           (if (equal other who) "I get this" (cat "Give to " other))
                           "</button>")))
                (getf state :shoppers)))))

(define-local-function sheet-parts (state page data who)
  "The sheet with what a shopper can say of one item."
  (let* ((row (if (getf page :open) (row-of state (getf page :open)) nil))
         (line (if row (line-in data (getf row :item)) nil))
         (shop (getf row :shop)) (find (second (assoc-equal shop (getf line :find)))))
    (list
     (list "gl-sheet" :class (if line "gr-sheet gr-up" "gr-sheet"))
     (list "gl-sheet-title" :html (escape-text (getf line :name)))
     (list "gl-amount" :value (getf page :amount))
     (list "gl-sheet-unit" :html
           (if (or (null line) (equal (getf line :unit) ""))
               ""
               (cat "× " (escape-text (getf line :unit)))))
     (list "gl-sheet-say" :html (if line (escape-text (getf page :say)) ""))
     (list "gl-sheet-aisle" :html
           (if (or (null line) (equal shop "none"))
               ""
               (cat "<label>Aisle at " (escape-text (shop-label data shop))
                    " <input type='text' data-name='aisle' maxlength='24' autocomplete='off' value='"
                    (escape-text (place-of-row row line shop))
                    "' placeholder='12, or Dairy wall'></label><button data-do='aisle'>Save</button>")))
     (list "gl-sheet-more" :html
           (cat (if line (sheet-buttons-html state data row who) "")
                (if find
                    (cat "<a target='_blank' rel='noopener' href='" (escape-text find)
                         "'>Find it on the shop's site</a>")
                    ""))))))

(define-local-function ask-parts (page data)
  "The sheet for an item its shopper cannot find: which shop they are in, each
answer a link to a search of the web for the item there.  Links, as a browser
opens a page of its own for nothing but a tap."
  (let ((line (if (getf page :ask) (line-in data (getf page :ask)) nil)))
    (list
     (list "gl-ask" :class (if line "gr-sheet gr-up" "gr-sheet"))
     (list "gl-ask-title" :html
           (if line (cat "Find " (escape-text (getf line :name))) ""))
     (list "gl-ask-shops" :html
           (if line
               (cat-all
                (mapcar (lambda (shop)
                          (cat "<a target='_blank' rel='noopener noreferrer' href='"
                               (escape-text (cat (third shop) (getf line :query))) "'>"
                               (escape-text (second shop)) "</a>"))
                        (getf data :shops)))
               "")))))

(define-local-function shop-notice (state data who)
  "What the page says when there is no list to show, or \"\"."
  (cond ((null data) "The list is not on this phone. Open this page once with a connection, before going, and it will be.")
        ((null (getf state :rows)) "Nothing is being shopped for now. <a href='/grocery'>The list</a>")
        ((not (eql (getf state :run) (getf data :run))) "The list has changed. It comes as soon as there is a connection.")
        ((null who)
         (cat "Who are you? "
              (cat-all (mapcar (lambda (shopper)
                                 (cat "<a class='gr-chip' href='/grocery/shop/" shopper "'>"
                                      shopper "</a> "))
                               (getf state :shoppers)))))
        (t "")))

(define-local-function shop-view (state page data environment)
  "What the page shows: see CLOG's SERVE-LOCALLY."
  (let* ((who (shopper-in (getf environment :path)))
         (notice (shop-notice state data who)) (list-p (equal notice ""))
         (next (if list-p (next-stop state data who) nil)))
    (append
     (list
      (list "gl-notice" :html notice)
      (list "gl-shoppers" :html
            (if list-p
                (cat-all (mapcar (lambda (shopper)
                                   (shopper-html state data shopper who (getf environment :offset)))
                                 (getf state :shoppers)))
                ""))
      (list "gl-next" :html (next-html next data who))
      (list "gl-filters" :class (if list-p "gr-filters" "gr-filters gr-none"))
      (list "gl-all" :class (if (getf page :all) "gr-on" ""))
      (list "gl-done" :class (if (getf page :done) "gr-on" ""))
      (list "gl-list" :html (if list-p (shop-list-html state page data who next) ""))
      (list "gl-say" :html
            (cond ((getf page :say) (escape-text (getf page :say)))
                  ((and (getf page :undo) list-p)
                   (cat "Got " (escape-text (getf (line-in data (getf page :undo)) :name))
                        " <button data-do='undo'>Undo</button>"))
                  (t ""))))
     (sheet-parts state (if list-p page (put page :open nil)) data who)
     (ask-parts (if list-p page (put page :ask nil)) data))))

(define-local-function ago-text (seconds)
  (cond ((< seconds 60) "just now")
        ((< seconds 120) "1 minute ago")
        ((< seconds 7200) (cat (floor seconds 60) " minutes ago"))
        ((< seconds 172800) (cat (floor seconds 3600) " hours ago"))
        (t (cat (floor seconds 86400) " days ago"))))

(define-local-function shop-status (online-p seconds)
  "What the page says of its connection: whether it has one, and that it had the
list as the server has it SECONDS ago, or NIL if it never did."
  (cat (if online-p "" "No signal, not syncing")
       (if (or online-p (null seconds)) "" " · ")
       (if seconds (cat (if online-p "Last" "last") " synced " (ago-text seconds)) "")))

;;; The page's HTML, and serving it

(defun shop-shell (prefix &key (top "") (buttons "") (foot ""))
  "The page's HTML, its elements' ids starting with PREFIX, with what the
server alone can do: TOP over the list, BUTTONS in the bar and FOOT under it."
  (cl-ppcre:regex-replace-all
   "@@"
   (concatenate 'string
                "<div class='gr-page gr-shop'><header class='gr-head'><a href='/grocery'>Groceries</a>
<span class='gr-sync' data-clog-status></span></header>" top
                "<div id='@@-shoppers' class='gr-shoppers'></div>
<p id='@@-notice' class='gr-notice'></p>
<div id='@@-next'></div>
<div id='@@-filters' class='gr-filters'><button id='@@-all' data-do='all'>Show everyone's</button>
<button id='@@-done' data-do='done'>Show ticked</button>" buttons "</div>
<div id='@@-list'></div>" foot "
<div id='@@-say' class='gr-say' role='status'></div>
<div id='@@-sheet' class='gr-sheet'><div class='gr-sheet-head'><h2 id='@@-sheet-title'></h2>
<button data-do='close' aria-label='Close'>✕</button></div>
<div class='gr-stepper'><button data-do='less' aria-label='Less'>−</button>
<input type='text' id='@@-amount' data-name='amount' inputmode='decimal' size='4' maxlength='8' autocomplete='off' aria-label='How much'>
<button data-do='more' aria-label='More'>+</button><small id='@@-sheet-unit'></small>
<button class='gr-main' data-do='got'>Got this much</button></div>
<p id='@@-sheet-say' class='gr-notice'></p>
<div id='@@-sheet-aisle' class='gr-line'></div>
<div id='@@-sheet-more' class='gr-buttons'></div></div>
<div id='@@-ask' class='gr-sheet'><div class='gr-sheet-head'><h2 id='@@-ask-title'></h2>
<button data-do='close' aria-label='Close'>✕</button></div>
<p>Which shop are you in?</p>
<div id='@@-ask-shops' class='gr-links'></div></div></div>")
   prefix))

(defun serve ()
  "Have /grocery/shop, whose route is there already, go on without the server."
  (serve-locally
   (list (make-local-page
          :path "/grocery/shop" :title "Shopping" :data *list-path*
          :styles '("/assets/global.css" "/assets/grocery.css")
          :shell (shop-shell "gl"
                             :top "<p class='gr-away'>No connection. Go on: what you tick is kept, and the others get it when there is one.</p>")
          :key 'shop-key :start 'shop-start :update 'shop-update :view 'shop-view
          :status 'shop-status))
   :scope "/grocery"))
