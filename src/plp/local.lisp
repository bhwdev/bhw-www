;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/plp/local
  (:use #:common-lisp)
  (:import-from #:alexandria)
  (:import-from #:bordeaux-threads)
  (:import-from #:clog #:local-state #:set-on-local)
  (:import-from #:clog-connection #:serve-locally)
  (:import-from #:clog-local
                #:define-local-function #:put #:cat #:cat-all #:fields #:trim #:whole-number
                #:place-of #:holds-p #:assoc-equal #:enumerate #:escape-text
                #:field #:make-local-page #:value-text)
  (:import-from #:flexi-streams)
  (:import-from #:ironclad)
  (:import-from #:bhw/acl2)
  (:local-nicknames (#:chart #:bhw/plp/chart)
                    (#:db #:bhw/plp/database)
                    (#:live #:bhw/plp/live)
                    (#:session #:bhw/plp/session)
                    (#:song #:bhw/plp/song))
  (:export #:*songs-path* #:songs-data #:songs-version #:songs-text
           #:tell #:take-back #:console-page #:page-musician-p #:page-query
           #:serve
           #:card-columns
           ;; What the browser runs
           #:room-key #:start #:update #:view #:front-start #:front-update #:front-view
           #:search-songs)
  (:documentation
   "The presenter without the server: many a chapel has no connection.

The console, the screen and the front page each have a local page (CLOG's
SERVE-LOCALLY), which the browser runs when it loses the server, and opens
from what it has kept when there is none.  Their state is the room's, as
BHW/PLP/SESSION has it, with the same functions; what they read is every
song, setlist and waiting image's name (SONGS-DATA), so that any song can be
searched for and shown, any saved setlist loaded, and any song transposed.
What needs the store -- saving, deleting, the form for a song -- waits for the
server.

While the server is there each page is told the room's state as it changes
(TELL); when a page comes back, the room takes in what the session became
(TAKE-BACK).  The pages of a room in one browser, such as a console and the
screen on the projector beside it, follow each other without the server;
those on other devices can not, and each goes on by itself.

The page's own part of the state is a plist: :MUSICIAN, the search's :QUERY,
:TAG and :SELECTED, the setlist chosen (:SETLIST), the :END typed, and what
the page has to :SAY."))

(in-package #:bhw/plp/local)

(defparameter *songs-path* "/plp-songs.json"
  "Where the pages get SONGS-DATA.")

;;; The songs, for the browser

(defun chord-pieces (html)
  "HTML, in which a chord stands between two characters 1, as a list of
strings, every second one a chord."
  (clog-local:fields html (string (code-char 1))))

(defun song-data (song entry)
  "What the browser needs of SONG, whose catalog entry is ENTRY.  Its slides
stand in :CHART once each (a :LABEL, the :LINES, their :SIZE on the screen
and, for a song that has them, the card with its :CHORDS as CHORD-PIECES),
and :DECK has the place there of each slide in the order sung.  :JUMPS has,
for each key that jumps, that key and where it leads from no slide and from
each of the deck.  :KEYS are the names of the key it is played in, by
semitones, and :FLATS the semitones at which its chords are spelled with
flats."
  (let* ((deck (song:song-deck song))
         (chart (song:deck-chart deck))
         (key (song:song-key song))
         (flats (loop for semitones below 12
                      when (and key (song:flat-key-p (song:transpose-chord key semitones)))
                        collect semitones)))
    (multiple-value-bind (size width) (chart:chart-font-size chart)
      (list :id (song:song-id song)
            :number (song:song-number song)
            :title (song:song-title song)
            :writers (song:song-writers song)
            :copyright (song:song-copyright song)
            :tags (getf entry :tags)
            :text (getf entry :haystack)
            :first (getf entry :first-line)
            :keys (and key
                       (loop for semitones below 12
                             collect (song:transpose-chord
                                      key semitones
                                      :flats (member semitones flats))))
            :flats flats
            :size size
            :width (format nil "~,2Fem" width)
            :chart (loop for slide in chart
                         collect (list* :label (chart:card-label slide)
                                        :lines (song:slide-lines slide)
                                        :size (chart:font-size (song:slide-lines slide))
                                        (and (song:slide-chords slide)
                                             (list :chords
                                                   (chord-pieces
                                                    (chart:chart-card-html
                                                     slide
                                                     :name (lambda (chord semitones &key flats)
                                                             (declare (ignore semitones flats))
                                                             (format nil "~C~A~C" (code-char 1)
                                                                     chord (code-char 1)))))))))
            :deck (loop for slide in deck
                        collect (position slide chart :test #'song:same-slide-p))
            :jumps (loop for group in (remove-duplicates (mapcar #'song:slide-group deck)
                                                         :test #'equal)
                         collect (cons group
                                       (loop for index in (cons nil (loop for nil in deck
                                                                          for i from 0
                                                                          collect i))
                                             collect (song:deck-jump deck index group))))))))

(defun chord-names (songs)
  "Each chord as SONGS write it, with its names by semitones above, spelled
with sharps and spelled with flats.  Two chords at one place of a line stand
apart there, so each is one."
  (let ((chords (make-hash-table :test #'equal)))
    (dolist (song songs)
      (dolist (slide (getf song :chart))
        (loop for (nil chord) on (getf slide :chords) by #'cddr
              when chord do (setf (gethash chord chords) t))))
    (loop for chord in (sort (alexandria:hash-table-keys chords) #'string<)
          collect (flet ((names (flats)
                           (loop for semitones below 12
                                 collect (format nil "~{~A~^ ~}"
                                                 (mapcar (lambda (name)
                                                           (song:transpose-chord
                                                            name semitones :flats flats))
                                                         (clog-local:fields chord " "))))))
                    (list chord (names nil) (names t))))))

(defun songs-data ()
  "What the local pages read, but for its :VERSION: the :SONGS by title
\(SONG-DATA), the :SETLISTS as (id name items transpositions), the :CHORDS
\(CHORD-NAMES), the waiting :IMAGES as (name credit), and the :TAGS songs have,
as (tag text)."
  (let ((songs (loop for entry in (db:catalog)
                     for song = (db:find-song (getf entry :id))
                     when song collect (song-data song entry))))
    (list :songs songs
          :chords (chord-names songs)
          :setlists (loop for setlist in (db:all-setlists)
                          collect (list (getf setlist :id) (getf setlist :name)
                                        (loop for (id . note) in (getf setlist :items)
                                              collect (list id (or note "")))
                                        (loop for (id . semitones)
                                                in (getf setlist :transpositions)
                                              when (and (integerp semitones)
                                                        (plusp (mod semitones 12)))
                                                collect (list id (mod semitones 12)))))
          :images (loop for (name . credit) in (live:waiting-images)
                        collect (list name credit))
          :tags (loop for tag in (db:all-tags)
                      collect (list (chart:tag-text tag)
                                    (format nil "~(~A~): ~A~@[ (~A)~]"
                                            (first tag) (second tag) (third tag)))))))

(defvar *songs* nil
  "(REVISION IMAGES VERSION TEXT CHECKED) of the last SONGS-DATA made.")

(defvar *songs-lock* (bordeaux-threads:make-lock "plp-songs"))

(defun current-songs ()
  "*SONGS*, made again when the store or the waiting images (looked at once a
minute) have changed."
  (bordeaux-threads:with-lock-held (*songs-lock*)
    (let ((revision (db:revision)) (now (get-universal-time)))
      (destructuring-bind (&optional known images version text (checked 0)) *songs*
        (unless (and (eql known revision) (< (- now checked) 60))
          (let ((found (live:waiting-images)))
            (unless (and (eql known revision) (equal images found))
              (let ((data (songs-data)))
                (setf images found
                      version (subseq (ironclad:byte-array-to-hex-string
                                       (ironclad:digest-sequence
                                        :sha256 (flexi-streams:string-to-octets
                                                 (value-text data) :external-format :utf-8)))
                                      0 16)
                      text (value-text (list* :version version data)))))
            (setf *songs* (list revision images version text now))))
        *songs*))))

(defun songs-version () (third (current-songs)))

(defun songs-text ()
  "SONGS-DATA with its version, as the browser reads it."
  (fourth (current-songs)))

;;; Between a page and its room

(defun console-page (&key musician (query "") (tag "") (selected 0) (setlist "") (end "") say)
  (list :musician (and musician t) :query query :tag tag :selected selected
        :setlist setlist :end end :say say))

(defun page-musician-p (page)
  (and (field page :musician) t))

(defun page-query (page)
  "The search in PAGE, which a browser sent, or NIL."
  (let ((query (field page :query)))
    (and (stringp query) (subseq query 0 (min 256 (length query))))))

(defun tell (body room &key page)
  "Tell BODY's page what ROOM's state is, and its own part PAGE if given."
  (local-state body (live:room-state room) :page page :version (songs-version)))

(defun take-back (body room &key page)
  "Have ROOM take in what became of its session in BODY's page when that has
been without the server.  PAGE, if given, is called with the page's own
part."
  (set-on-local body
                (lambda (base mine age own)
                  (when (and page own)
                    (funcall page own))
                  (live:adopt room base mine age)
                  (lambda () (live:room-state room)))))

;;; What the browser runs, from here on

(define-local-function card-columns ()
  "How many cards stand in a row of the console's middle pane."
  3)

(define-local-function room-key (path)
  "The room code in PATH, /plp/console/CODE or /plp/screen/CODE, or NIL."
  (let* ((parts (fields path "/"))
         (code (string-upcase (or (nth 3 parts) ""))))
    (if (and (or (= (length parts) 4)
                 (and (= (length parts) 5) (equal (nth 4 parts) "")))
             (<= 4 (length code)) (<= (length code) 12)
             ;; Nothing between the letters and digits: only them.
             (every (lambda (part) (equal part ""))
                    (fields code "ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")))
        code
        nil)))

(define-local-function result (state page &optional handled focus go)
  "What UPDATE returns."
  (list state page handled focus go))

(define-local-function start (environment)
  (list (session:new-session (cat "local " (getf environment :random)))
        (list :musician nil :query "" :tag "" :selected 0 :setlist "" :end "" :say nil)))

(define-local-function find-song (data id)
  (find-if (lambda (song) (equal (getf song :id) id)) (getf data :songs)))

(define-local-function jump-target (song state group)
  "Where GROUP leads to (BHW/PLP/SONG:DECK-JUMP), or NIL."
  (nth (if (eq (getf state :mode) :lyrics) (+ 2 (getf state :index)) 1)
       (assoc-equal group (getf song :jumps))))

(define-local-function show-known (state place data)
  "STATE with the song at PLACE of its setlist showing, if there is one and
the song is known."
  (if (and place (find-song data (first (nth place (getf state :items)))))
      (session:show-place state place)
      state))

(define-local-function act (action state data)
  "STATE after ACTION, one of BHW/PLP/SESSION:KEY-ACTION's or NIL."
  (let* ((song (find-song data (getf state :song)))
         (count (length (getf song :deck)))
         (argument (second action)))
    (case (first action)
      (:step (session:step-slide state argument count))
      (:jump (session:go-to state (jump-target song state argument) count))
      (:mode (session:set-mode state argument (mapcar #'first (getf data :images))))
      (:song (show-known state (session:step-place state argument) data))
      (t state))))

;;; The search

(define-local-function song-lines (song)
  (mapcan (lambda (slide) (append (getf slide :lines) nil)) (getf song :chart)))

(define-local-function lacking (song words)
  "Those of WORDS that SONG has in neither its number, titles nor writers."
  (remove-if (lambda (word) (search word (getf song :text))) words))

(define-local-function rank (song words number)
  "How well SONG answers WORDS, 0 the best, or NIL when it does not: see
BHW/PLP/DATABASE:SEARCH-SONGS."
  (let ((missing (lacking song words)))
    (cond ((and number (eql number (getf song :number))) (if missing nil 0))
          ((every (lambda (word)
                    (search word (string-downcase (or (getf song :first) ""))))
                  missing)
           1)
          ((let ((text (string-downcase
                        (cat-all (mapcan (lambda (line) (list line (cat " / ")))
                                         (song-lines song))))))
             (every (lambda (word) (search word text)) missing))
           2)
          (t nil))))

(define-local-function search-songs (data query tag)
  "The songs, forty at most, that BHW/PLP/DATABASE:SEARCH-SONGS finds for
QUERY and TAG, \"\" for any."
  (let* ((words (remove-if (lambda (word) (equal word ""))
                           (fields (string-downcase query)
                                   (cat " " #.(string #\Tab) #.(string #\Newline)))))
         (number (if (= (length words) 1) (whole-number (first words)) nil))
         (ranked (mapcar (lambda (song) (list (rank song words number) song))
                         (remove-if-not (lambda (song)
                                          (or (equal tag "") (holds-p tag (getf song :tags))))
                                        (getf data :songs))))
         (found (mapcan (lambda (rank)
                          (mapcar #'second
                                  (remove-if-not (lambda (entry) (eql (first entry) rank))
                                                 ranked)))
                        '(0 1 2))))
    (subseq found 0 (min 40 (length found)))))

(define-local-function found (page data)
  "What the search in PAGE finds: nothing for no words and no tag."
  (if (and (equal (trim (getf page :query)) "") (equal (getf page :tag) ""))
      nil
      (search-songs data (getf page :query) (getf page :tag))))

(define-local-function result-line (song query)
  "The line of SONG by which QUERY found it, or its first."
  (let ((missing (lacking song (remove-if (lambda (word) (equal word ""))
                                          (fields (string-downcase query) " ")))))
    (or (find-if (lambda (line)
                   (some (lambda (word) (search word (string-downcase line))) missing))
                 (song-lines song))
        (getf song :first))))

;;; Events

(define-local-function insert-and-show (state id data)
  "STATE with the song ID after the one showing, and showing."
  (show-known (session:add-item state id t) (session:add-place state t) data))

(define-local-function load-setlist (state page data)
  (let ((setlist (assoc-equal (getf page :setlist) (getf data :setlists))))
    (if setlist
        (session:set-items state (third setlist) (nth 3 setlist))
        state)))

(define-local-function set-end (state page environment)
  "The result of setting the end of the session to the time typed."
  (let* ((text (trim (getf page :end)))
         (time (session:parse-clock text (getf environment :now) (getf environment :offset))))
    (if (or time (equal text ""))
        (result (put state :end-time time) page t)
        (result state (put page :say "The end is a time of day, as 20:00.") t))))

(define-local-function click (what argument state page data environment)
  (let* ((n (whole-number (or argument "")))
         (deck (getf (find-song data (getf state :song)) :deck))
         (after (cond ((equal what "back") (act '(:step -1) state data))
                      ((equal what "on") (act '(:step 1) state data))
                      ((equal what "song") (act '(:song 1) state data))
                      ((equal what "black") (act '(:mode :black) state data))
                      ((equal what "waiting") (act '(:mode :waiting) state data))
                      ((equal what "footer") (put state :footer-p (not (getf state :footer-p))))
                      ((equal what "lower") (session:transpose state -1))
                      ((equal what "higher") (session:transpose state 1))
                      ((equal what "written") (session:transpose state nil))
                      ((equal what "load") (load-setlist state page data))
                      ((equal what "show") (insert-and-show state argument data))
                      ((equal what "add") (session:add-item state argument nil))
                      ((null n) state)
                      ((equal what "item") (show-known state n data))
                      ((equal what "up") (session:move-item state n -1))
                      ((equal what "down") (session:move-item state n 1))
                      ((equal what "off") (session:remove-item state n))
                      ((equal what "card") (session:go-to state n (length deck)))
                      ((equal what "chart")
                       (session:go-to state (bhw/acl2:deck-next deck (getf state :index) n)
                                      (length deck)))
                      (t state))))
    (cond ((equal what "musician")
           (result state (put page :musician (not (getf page :musician))) t))
          ((equal what "end") (set-end state page environment))
          (t (result after page t)))))

(define-local-function search-key (key shift state page data)
  "A key typed in the search field."
  (let* ((songs (found page data))
         (selected (getf page :selected))
         (id (getf (nth selected songs) :id)))
    (cond ((equal key "Escape") (result state page t "pl-pane"))
          ((equal key "ArrowDown")
           (result state (put page :selected (max 0 (min (1+ selected) (1- (length songs))))) t))
          ((equal key "ArrowUp")
           (result state (put page :selected (max 0 (1- selected))) t))
          ((and (equal key "Enter") id)
           (if shift
               (result (insert-and-show state id data) page t "pl-pane")
               (result (session:add-item state id nil) page t)))
          (t (result state page)))))

(define-local-function console-key (key shift state page data)
  "A key typed outside the fields: /, the arrows between the rows of cards,
and the map's."
  (let ((action (session:key-action key shift))
        (row (cond ((equal key "ArrowUp") -1) ((equal key "ArrowDown") 1) (t nil)))
        (count (length (getf (find-song data (getf state :song)) :deck))))
    (cond ((equal key "/") (result state page t "pl-search"))
          ((and row (eq (getf state :mode) :lyrics) (not (getf page :musician)))
           (result (session:go-to state
                                  (session:row-step (getf state :index) count
                                                    (card-columns) row)
                                  count)
                   page t))
          (t (result (act action state data) page (if action t nil))))))

(define-local-function screen-p (environment)
  (equal (nth 2 (fields (getf environment :path) "/")) "screen"))

(define-local-function update (event state page data environment)
  "What EVENT makes of STATE and PAGE: see CLOG's SERVE-LOCALLY."
  (let ((page (put page :say nil)) (what (second event)) (more (third event)))
    (case (first event)
      (:click (click what more state page data environment))
      (:input (cond ((equal what "search")
                     (result state (put (put page :query more) :selected 0) t))
                    ((equal what "tag") (result state (put (put page :tag more) :selected 0) t))
                    ((equal what "setlist") (result state (put page :setlist more) t))
                    ((equal what "end") (result state (put page :end more) t))
                    ((equal what "waiting") (result (put state :waiting-text more) page t))
                    (t (result state page))))
      (:key (let ((field (nth 3 event)))
              (cond ((screen-p environment)
                     (let ((action (session:key-action what more)))
                       (result (act action state data) page (if action t nil))))
                    ((equal field "search") (search-key what more state page data))
                    (field (result state page))
                    (t (console-key what more state page data)))))
      (t (result state page)))))

;;; Drawing

(define-local-function lines-html (lines)
  (cat-all (mapcar (lambda (line) (cat "<div class='plp-line'>" (escape-text line) "</div>"))
                   lines)))

(define-local-function button-class (base on)
  (cat base (if on " plp-on" "")))

(define-local-function chart-html (slide semitones flats data)
  "The card of SLIDE with its chords, SEMITONES higher."
  (if (getf slide :chords)
      (cat-all (mapcar (lambda (entry)
                         (if (= 1 (mod (first entry) 2))
                             (let ((names (assoc-equal (second entry) (getf data :chords))))
                               (escape-text (nth semitones (if flats (third names) (second names)))))
                             (second entry)))
                       (enumerate (getf slide :chords))))
      (cat (getf slide :label) (lines-html (getf slide :lines)))))

(define-local-function card-html (class what n inside)
  (cat "<div class='plp-card" class "' data-do='" what "' data-arg='" n "'>" inside "</div>"))

(define-local-function cards-html (song state data musician)
  (let* ((index (getf state :index)) (deck (getf song :deck)) (chart (getf song :chart))
         (here (nth index deck)) (after (nth (1+ index) deck))
         (semitones (session:semitones-of state (getf song :id)))
         (flats (holds-p semitones (getf song :flats))))
    (cat-all
     (if musician
         (mapcar (lambda (entry)
                   (card-html (cond ((eql (first entry) here) " plp-live")
                                    ((eql (first entry) after) " plp-next-up")
                                    (t ""))
                              "chart" (first entry)
                              (chart-html (second entry) semitones flats data)))
                 (enumerate chart))
         (mapcar (lambda (entry)
                   (let ((slide (nth (second entry) chart)))
                     (card-html (if (eql (first entry) index) " plp-live" "")
                                "card" (first entry)
                                (cat (getf slide :label) (lines-html (getf slide :lines))))))
                 (enumerate deck))))))

(define-local-function row-button (what n text)
  (cat "<button data-do='" what "' data-arg='" n "'>" text "</button>"))

(define-local-function items-html (state data)
  (cat-all
   (mapcar (lambda (entry)
             (let* ((n (first entry)) (id (first (second entry))) (note (second (second entry)))
                    (song (find-song data id)))
               (cat "<div class='plp-row" (if (eql n (getf state :position)) " plp-current" "")
                    "'><span class='plp-name' data-do='item' data-arg='" n "'>" (1+ n) ". "
                    (escape-text (or (getf song :title) id))
                    (if (equal note "") "" (cat " <small>" (escape-text note) "</small>"))
                    "</span>"
                    (row-button "up" n "↑") (row-button "down" n "↓") (row-button "off" n "✕")
                    "</div>")))
           (enumerate (getf state :items)))))

(define-local-function results-html (page data)
  (cat-all
   (mapcar (lambda (entry)
             (let* ((song (second entry)) (id (escape-text (getf song :id)))
                    (line (result-line song (getf page :query))))
               (cat "<div class='plp-row"
                    (if (eql (first entry) (getf page :selected)) " plp-current" "")
                    "'><span class='plp-name' data-do='show' data-arg='" id "'>"
                    (if (getf song :number) (cat (getf song :number) ". ") "")
                    (escape-text (getf song :title))
                    (if line (cat " <small>" (escape-text line) "</small>") "")
                    "</span>"
                    (row-button "show" id "Show") (row-button "add" id "+")
                    "</div>")))
           (enumerate (found page data)))))

(define-local-function options-html (first options chosen)
  "The options of a select: FIRST, for \"\", and OPTIONS, (value text), of
which CHOSEN is selected."
  (cat "<option value=''>" first "</option>"
       (cat-all (mapcar (lambda (option)
                          (cat "<option value='" (escape-text (first option)) "'"
                               (if (equal (first option) chosen) " selected" "") ">"
                               (escape-text (second option)) "</option>"))
                        options))))

(define-local-function key-text (song state)
  "What the button between the flat and the sharp says: the key played in,
and how far that is from the one it is written in."
  (let ((semitones (session:semitones-of state (getf song :id))))
    (cat (or (nth semitones (getf song :keys)) "Key")
         (cond ((zerop semitones) "")
               ((> semitones 6) (cat " " (- semitones 12)))
               (t (cat " +" semitones))))))

(define-local-function slide-at (song index)
  "The slide at INDEX of SONG's deck, or NIL."
  (let ((n (nth index (getf song :deck))))
    (if n (nth n (getf song :chart)) nil)))

(define-local-function notice (key data)
  "What the page has to say before anything else, or \"\"."
  (cond ((null key) "No such room: start from <a href='/plp'>/plp</a>.")
        ((null data) "The songs are not on this device. Open this page once with a connection, and they will be kept for the next time.")
        (t "")))

(define-local-function console-view (state page data environment)
  (let* ((key (room-key (getf environment :path)))
         (song (find-song data (getf state :song)))
         (index (getf state :index)) (mode (getf state :mode))
         (musician (getf page :musician))
         (slide (slide-at song index)) (next (slide-at song (1+ index))))
    (list
     (list "pl-root" :class (cat "plp-console plp-local" (if musician " plp-musician" "")))
     (list "pl-code" :html key)
     (list "pl-screen" :href (cat "/plp/screen/" key))
     (list "pl-say" :html (cat (notice key data) (escape-text (getf page :say))))
     (list "pl-black" :class (button-class "plp-keep" (eq mode :black)))
     (list "pl-waiting" :class (button-class "" (eq mode :waiting)))
     (list "pl-footer" :class (button-class "" (getf state :footer-p)))
     (list "pl-end" :class (button-class "" (getf state :end-time)))
     (list "pl-end" :html (if (getf state :end-time)
                              (cat "Ends " (session:clock-text (getf state :end-time)
                                                               (getf environment :offset)))
                              "Set end"))
     (list "pl-musician" :class (button-class "plp-keep" musician))
     (list "pl-setlists" :html
           (options-html "Saved setlists…"
                         (mapcar (lambda (setlist)
                                   (list (first setlist)
                                         (cat (second setlist) " (" (length (third setlist)) ")")))
                                 (getf data :setlists))
                         (getf page :setlist)))
     (list "pl-tags" :html (options-html "Any tag" (getf data :tags) (getf page :tag)))
     (list "pl-items" :html (items-html state data))
     (list "pl-results" :html (results-html page data))
     (list "pl-title" :html (escape-text (cond (song (getf song :title))
                                               ((getf state :song) (getf state :song))
                                               (t "No song yet"))))
     (list "pl-writers" :html (if song
                                  (escape-text (getf song :writers))
                                  "Search for one on the left."))
     (list "pl-key" :html (escape-text (key-text song state)))
     (list "pl-cards" :style
           (if musician
               (cat "font-size:" (getf song :size) ";column-width:" (getf song :width))
               (cat "grid-template-columns:repeat(" (card-columns) ",minmax(0,1fr))")))
     (list "pl-cards" :html (cards-html song state data musician))
     (list "pl-now" :html (cond ((eq mode :black) "(black)")
                                ((eq mode :waiting) "(the waiting slide)")
                                (t (lines-html (getf slide :lines)))))
     (list "pl-next" :html (lines-html (getf next :lines))))))

(define-local-function screen-view (state data environment)
  (let* ((song (find-song data (getf state :song)))
         (mode (getf state :mode))
         (slide (slide-at song (getf state :index)))
         (image (getf state :waiting-image)))
    (list
     (list "pl-stage" :class (cat "plp-stage" (if (eq mode :black) " plp-black" "")
                                  (if (eq mode :waiting) " plp-is-waiting" "")
                                  (if (getf state :footer-p) "" " plp-no-footer")))
     (list "pl-notice" :html (notice (room-key (getf environment :path)) data))
     (list "pl-lines" :style (if slide (cat "font-size:" (getf slide :size)) ""))
     (list "pl-lines" :html (lines-html (getf slide :lines)))
     (list "pl-copyright" :html (if (zerop (getf state :index))
                                    (escape-text (getf song :copyright))
                                    ""))
     (list "pl-left" :html (session:footer-clock (getf environment :now) (getf state :end-time)
                                                 (getf environment :offset)))
     (list "pl-right" :html (if song
                                (escape-text (session:credit-text (getf song :title)
                                                                  (getf song :writers)))
                                ""))
     (list "pl-picture" :style (if (and image (eq mode :waiting))
                                   (cat "background-image:url('/plp-images/" image "')")
                                   ""))
     (list "pl-waiting-text" :html (escape-text (getf state :waiting-text)))
     (list "pl-credit" :html (escape-text (second (assoc-equal image (getf data :images))))))))

(define-local-function view (state page data environment)
  "What the console or the screen shows: see CLOG's SERVE-LOCALLY."
  (if (screen-p environment)
      (screen-view state data environment)
      (console-view state page data environment)))

;;; The front page

(define-local-function code-text (n digits)
  "DIGITS characters for the integer N, without the ones read for each other."
  (if (zerop digits)
      ""
      (cat (nth (mod n 31) '("A" "B" "C" "D" "E" "F" "G" "H" "J" "K" "L" "M" "N" "P" "Q"
                             "R" "S" "T" "U" "V" "W" "X" "Y" "Z" "2" "3" "4" "5" "6" "7" "8"))
           (code-text (floor n 31) (1- digits)))))

(define-local-function front-start (environment)
  (list nil (list :recent (getf environment :recent))))

(define-local-function front-update (event state page data environment)
  (declare (ignore data))
  (cond ((not (eq (first event) :click)) (result state page))
        ((equal (second event) "open")
         (result state page t nil
                 (cat "/plp/console/" (code-text (getf environment :random) 6))))
        ((equal (second event) "again")
         (result state page t nil (cat "/plp/console/" (getf environment :recent))))
        (t (result state page))))

(define-local-function front-view (state page data environment)
  (declare (ignore state page data))
  (let ((code (getf environment :recent)))
    (list (list "pl-again" :html
                (if code
                    (cat "<button data-do='again'>Go on with " (escape-text code) "</button>")
                    "")))))

;;; The pages' HTML, and serving them

(defparameter *console-shell*
  "<div id='pl-root' class='plp-console plp-local'>
<div class='plp-bar'><span>Praise lyrics</span><span id='pl-code' class='plp-code'></span>
<a id='pl-screen' target='_blank'>Open the screen</a>
<span class='plp-offline plp-keep'>No connection</span>
<button id='pl-black' data-do='black'>Black</button><button id='pl-waiting' data-do='waiting'>Waiting</button>
<button id='pl-footer' data-do='footer'>Footer</button>
<input type='text' size='5' placeholder='20:00' data-name='end'><button id='pl-end' data-do='end'></button>
<input type='text' size='24' placeholder='Line on the waiting slide' data-name='waiting'>
<button id='pl-musician' data-do='musician'>Musician</button><span id='pl-say' class='plp-say'></span></div>
<div class='plp-column plp-side'><h2>Setlist</h2>
<div class='plp-fields'><select id='pl-setlists' data-name='setlist'></select><button data-do='load'>Load</button></div>
<div id='pl-items'></div><h2>Songs</h2>
<div class='plp-fields'><input id='pl-search' type='text' placeholder='Title, number, writer, words' data-name='search'></div>
<div class='plp-fields'><select id='pl-tags' data-name='tag'></select></div>
<div id='pl-results'></div></div>
<div id='pl-pane' class='plp-column plp-pane' tabindex='-1'><div class='plp-song-head'>
<div id='pl-title' class='plp-song-title'></div><div class='plp-transpose'>
<button data-do='lower'>♭</button><button id='pl-key' data-do='written'></button><button data-do='higher'>♯</button></div></div>
<div id='pl-writers' class='plp-song-writers'></div><div id='pl-cards' class='plp-cards'></div></div>
<div class='plp-column plp-side'><h2>On the screen</h2><div id='pl-now' class='plp-preview'></div>
<h2>Next</h2><div id='pl-next' class='plp-preview plp-next'></div>
<p class='plp-away'>There is no connection. The songs, the setlists and the screen of this browser go on from what this device has kept. Pages on other devices do not follow until the connection is back. Then the session goes on from here, and setlists and songs can be saved again.</p></div>
<div class='plp-nav'><button data-do='back'>◂</button><button data-do='on'>▸</button><button data-do='song'>▸▸</button></div>
<div class='plp-keys'>~A</div></div>"
  "The console's HTML without the server; ~A is for the key map.")

(defparameter *screen-shell*
  "<div id='pl-stage' class='plp-stage'><div id='pl-picture' class='plp-waiting'>
<div id='pl-waiting-text' class='plp-waiting-text'></div><div id='pl-credit' class='plp-image-credit'></div></div>
<div id='pl-notice' class='plp-notice'></div>
<div id='pl-lines' class='plp-lines'></div><div id='pl-copyright' class='plp-copyright'></div>
<div id='pl-left' class='plp-footer-left'></div><div id='pl-right' class='plp-footer-right'></div>
<div class='plp-tap plp-tap-back' data-do='back'></div><div class='plp-tap plp-tap-forward' data-do='on'></div></div>")

(defun serve (&key terms key-help)
  "Have the presenter's routes, which are there already, go on without the
server.  TERMS and KEY-HELP are the console's, as HTML."
  (flet ((page (path title data shell &rest functions)
           (apply #'make-local-page :path path :title title :shell shell
                                    :data data :styles '("/assets/plp.css")
                                    functions)))
    (serve-locally
     ;; No songs are sent to whoever has not gone past the terms.
     (list (page "/plp" "Praise lyrics" nil
                 (format nil "<div class='plp-front'><h1>Praise lyrics</h1><div>~A</div>
<button data-do='open'>I agree: open the console</button> <span id='pl-again'></span></div>"
                         terms)
                 :start 'front-start :update 'front-update :view 'front-view)
           (page "/plp/console" "Lyrics console" *songs-path* (format nil *console-shell* key-help)
                 :key 'room-key :start 'start :update 'update :view 'view
                 :follow ".plp-live")
           (page "/plp/screen" "Lyrics" *songs-path* *screen-shell*
                 :key 'room-key :start 'start :update 'update :view 'view))
     :scope "/plp"
     :files (loop for (name) in (live:waiting-images)
                  collect (chart:image-url name)))))
