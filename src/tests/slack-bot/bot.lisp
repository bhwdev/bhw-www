;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/tests/slack-bot/bot
  (:use #:common-lisp)
  (:import-from #:cl-falsify #:defsuite #:deftest #:expect #:expect-equal #:expect-signals)
  (:local-nicknames (#:sb #:bhw/slack-bot/bot)
                    (#:db #:bhw/slack-bot/database)
                    (#:vb #:bhw/slack-bot/van-booking)
                    (#:bn #:bhw/slack-bot/booking-nlp))
  (:import-from #:bhw/tests/test-utils
                #:with-mocked-functions #:with-temp-data-root)
  (:import-from #:alexandria #:plist-hash-table)
  (:import-from #:bordeaux-threads)
  (:import-from #:com.inuoe.jzon)
  (:import-from #:bhw/http #:http-request)
  (:import-from #:flexi-streams)
  (:import-from #:graph-db)
  (:import-from #:ironclad)
  (:import-from #:local-time)
  (:documentation
   "Tests for bhw/slack-bot/bot.

Covers pure helpers (form decoding, initial parsing, dispatch table,
docstring-driven help output, reminder-key determinism, date-rollover
reset), request signature verification, the endpoint routing and both
endpoints, the slash-command handlers, message events, the reminder
scheduler tick, and graph-db-backed subscription CRUD.  Everything that
would hit the Slack API or Google Sheets is mocked with
WITH-MOCKED-FUNCTIONS."))

(in-package #:bhw/tests/slack-bot/bot)

(defsuite bot)

;;; --- Pure helpers ---

(deftest decode-form-body (:suite bot)
  (let ((ht (sb::decode-form-body
             "command=%2Fsubscribe&text=BW&user_id=U999&channel_id=C1")))
    (expect (string= "/subscribe" (gethash "command" ht)))
    (expect (string= "BW"         (gethash "text" ht)))
    (expect (string= "U999"       (gethash "user_id" ht)))
    (expect (string= "C1"         (gethash "channel_id" ht))))
  ;; URL-encoded spaces and plus signs
  (let ((ht (sb::decode-form-body "text=book+a+van+for+swim")))
    (expect (string= "book a van for swim" (gethash "text" ht))))
  ;; UTF-8, an encoded plus sign, a field without =
  (let ((ht (sb::decode-form-body "text=Mar%C3%ADn+1%2B1&flag")))
    (expect (string= "Marín 1+1" (gethash "text" ht)))
    (expect (equal '(nil t) (multiple-value-list (gethash "flag" ht)))))
  ;; Empty body yields empty table
  (expect (= 0 (hash-table-count (sb::decode-form-body "")))))

(deftest parse-initial (:suite bot)
  (expect (string= "BW" (sb::parse-initial "BW")))
  (expect (string= "BW" (sb::parse-initial "   bw no wait BW please")))
  (expect (string= "CGH" (sb::parse-initial "CGH")))
  (expect (not (sb::parse-initial "")))
  (expect (not (sb::parse-initial "lowercase only")))
  (expect (not (sb::parse-initial nil))))

(deftest slash-commands-table (:suite bot)
  (let ((names (mapcar #'car sb::*slash-commands*)))
    (expect (equal '("/book" "/view" "/iam" "/subscribe" "/unsubscribe" "/help") names)))
  ;; Every handler has a docstring (developer reference; users get +help-text+).
  (dolist (entry sb::*slash-commands*)
    (expect (documentation (cdr entry) 'function) (format nil "~a has a docstring" (car entry)))))

(deftest cmd-help-includes-all-commands (:suite bot)
  ;; /help posts the one user-facing help page, and that page names every
  ;; registered command, so adding a command without documenting it fails here.
  (let ((out (sb::cmd-help (make-hash-table :test #'equal))))
    (expect (string= sb::+help-text+ out))
    (dolist (entry sb::*slash-commands*)
      (expect (search (car entry) out) (format nil "help output mentions ~a" (car entry))))
    ;; no developer notation leaks into what users read
    (dolist (jargon '("<" ">" "[" "]" "docstring" "argument"))
      (expect (not (search jargon out)) (format nil "help output contains ~s" jargon)))))

(deftest reply-channel-for (:suite bot)
  (flet ((params (cmd)
           (let ((h (make-hash-table :test #'equal)))
             (setf (gethash "command" h) cmd)
             (setf (gethash "user_id" h) "U1")
             (setf (gethash "channel_id" h) "C1")
             h)))
    (expect (string= "U1" (sb::reply-channel-for (params "/subscribe"))))
    (expect (string= "U1" (sb::reply-channel-for (params "/unsubscribe"))))
    (expect (string= "C1" (sb::reply-channel-for (params "/book"))))
    (expect (string= "C1" (sb::reply-channel-for (params "/view"))))
    (expect (string= "C1" (sb::reply-channel-for (params "/help"))))))

;;; --- Scheduler bookkeeping ---

(deftest today-date-key-matches-decoded-date (:suite bot)
  (multiple-value-bind (s m h day month year)
      (decode-universal-time (get-universal-time))
    (declare (ignore s m h))
    (expect (= (+ (* year 10000) (* month 100) day)
               (sb::today-date-key)))))

(deftest sent-reminders-resets-across-days (:suite bot)
  (let ((sb::*sent-reminders* (make-hash-table :test #'equal))
        (sb::*sent-reminders-date* (- (sb::today-date-key) 1)))
    (setf (gethash '(stale) sb::*sent-reminders*) t)
    (sb::maybe-reset-sent-reminders)
    (expect (= 0 (hash-table-count sb::*sent-reminders*)))
    (expect (= (sb::today-date-key) sb::*sent-reminders-date*)))
  ;; Second call on same day is a no-op.
  (let ((sb::*sent-reminders* (make-hash-table :test #'equal))
        (sb::*sent-reminders-date* (sb::today-date-key)))
    (setf (gethash '(keep) sb::*sent-reminders*) t)
    (sb::maybe-reset-sent-reminders)
    (expect (= 1 (hash-table-count sb::*sent-reminders*)))))

;;; --- Subscription CRUD (graph-db round-trip) ---
;;;
;;; Each CRUD test runs against a fresh store under a temporary data root, so
;;; nothing leaks into ~/.local/share/bhw-www/ (or wherever
;;; BHW_WWW_DATA points).

(defparameter +test-user-id+ "__TEST_USER_slack_bot_tests__"
  "Sentinel Slack user_id used inside the temp DB.")

(defmacro with-temp-database (&body body)
  "Run BODY with the bot's store open, fresh, under a temporary data root."
  `(with-temp-data-root ()
     (db:open-database)
     (unwind-protect (progn ,@body)
       (db:close-database))))

(deftest subscription-add-upsert-remove (:suite bot)
  (with-temp-database
    (db:add-slack-subscription +test-user-id+ "BW")
    ;; Direct lookup outside a transaction, i.e. with GRAPH-DB:*GRAPH*
    ;; unbound: used to fail with VERTEX-TABLE (NIL) once a row existed.
    (let ((found (db:find-slack-subscription +test-user-id+)))
      (expect found)
      (expect (string= "BW" (db:initial-of found))))
    (expect (equal '(("BW"))
                   (mapcar (lambda (s) (list (cdr s)))
                           (remove-if-not
                            (lambda (s) (string= (car s) +test-user-id+))
                            (db:all-slack-subscriptions)))))
    (db:add-slack-subscription +test-user-id+ "CG")
    (expect (equal '(("CG"))
                   (mapcar (lambda (s) (list (cdr s)))
                           (remove-if-not
                            (lambda (s) (string= (car s) +test-user-id+))
                            (db:all-slack-subscriptions)))))
    (expect (db:remove-slack-subscription +test-user-id+))
    (expect (not (find +test-user-id+ (db:all-slack-subscriptions)
                       :key #'car :test #'string=)))
    (expect (not (db:remove-slack-subscription +test-user-id+)))))

;; A Slack user id is one user whatever its case: it finds and updates the
;; one vertex, and the store refuses a second.
(deftest user-ids-are-unique-whatever-their-case (:suite bot)
  (with-temp-database
    (db:add-slack-subscription "UABC123" "BW")
    (expect (string= "BW" (db:initial-of (db:find-slack-subscription "uabc123"))))
    (db:add-slack-subscription "uabc123" "CG")
    (expect (equal '(("UABC123" . "CG")) (db:all-slack-subscriptions)))
    (expect-signals graph-db:unique-constraint-violation
                    (let ((graph-db:*graph* db:*database*))
                      (graph-db:with-transaction ()
                        (db:make-slack-subscription :user-id "Uabc123" :initial "DM"))))
    (expect (equal '(("UABC123" . "CG")) (db:all-slack-subscriptions)))))

;;; --- Where the store lives ---

(deftest store-path-honors-env-var (:suite bot)
  (let ((saved (uiop:getenvp "BHW_WWW_DATA")))
    (unwind-protect
         (progn
           (setf (uiop:getenv "BHW_WWW_DATA") "/tmp/pi-env-var-test/")
           (expect (equal #p"/tmp/pi-env-var-test/slack-bot/" (db:store-path)))
           ;; Empty / unset: the XDG default
           (setf (uiop:getenv "BHW_WWW_DATA") "")
           (expect (equal (uiop:xdg-data-home "bhw-www/slack-bot/")
                          (db:store-path))))
      (setf (uiop:getenv "BHW_WWW_DATA") (or saved "")))))

(deftest open-database-creates-missing-directory (:suite bot)
  (with-temp-data-root (root)
    (let ((store (uiop:subpathname root "slack-bot/")))
      (expect (not (uiop:directory-exists-p store)))
      (db:open-database)
      (unwind-protect
           ;; MAKE-GRAPH creates schema.dat and heap.dat eagerly; no
           ;; transaction is needed.
           (let ((files (mapcar #'file-namestring (uiop:directory-files store))))
             (expect (member "heap.dat" files :test #'string=))
             (expect (member "schema.dat" files :test #'string=)))
        (db:close-database)))))

;;; --- Subscribe / unsubscribe handlers (stubs for DB side-effects) ---

(defun make-params (&rest kv)
  (let ((h (make-hash-table :test #'equal)))
    (loop for (k v) on kv by #'cddr
          do (setf (gethash k h) v))
    h))

(deftest cmd-subscribe-requires-user-id (:suite bot)
  (let ((reply (sb::cmd-subscribe (make-params "text" "BW"))))
    (expect (search "Slack user" reply))))

(deftest cmd-subscribe-requires-initial (:suite bot)
  (let ((reply (sb::cmd-subscribe (make-params "user_id" "Uabc" "text" ""))))
    (expect (search "Usage" reply))))

(deftest cmd-subscribe-happy-path (:suite bot)
  (with-temp-database
      (let ((reply (sb::cmd-subscribe
                    (make-params "user_id" +test-user-id+
                                 "text" "please use BW thanks"))))
        (expect (search "BW" reply))
        (expect (search +test-user-id+
                        (format nil "~{~A~%~}"
                                (mapcar #'car (db:all-slack-subscriptions))))))))

(deftest cmd-unsubscribe-when-not-subscribed (:suite bot)
  (with-temp-database
      (let ((reply (sb::cmd-unsubscribe (make-params "user_id" +test-user-id+))))
        (expect (search "not subscribed" reply)))))

(deftest cmd-unsubscribe-after-subscribe (:suite bot)
  (with-temp-database
      (sb::cmd-subscribe (make-params "user_id" +test-user-id+ "text" "BW"))
    (let ((reply (sb::cmd-unsubscribe (make-params "user_id" +test-user-id+))))
      (expect (search "Unsubscribed" reply)))))

(defun unix-now ()
  "Current time as Unix epoch seconds, as Slack sends it."
  (- (get-universal-time) 2208988800))

(defun sign (secret timestamp body)
  "Compute Slack's v0 request signature for BODY at TIMESTAMP with SECRET."
  (let ((hmac (ironclad:make-hmac (flexi-streams:string-to-octets secret :external-format :utf-8)
                                  :sha256)))
    (ironclad:update-hmac hmac (flexi-streams:string-to-octets
                                (format nil "v0:~a:~a" timestamp body)
                                :external-format :utf-8))
    (format nil "v0=~(~{~2,'0X~}~)" (coerce (ironclad:hmac-digest hmac) 'list))))

(defun body-env (string &rest plist)
  "A minimal request plist whose raw body is STRING (UTF-8)."
  (list* :raw-body
         (flexi-streams:make-in-memory-input-stream
          (flexi-streams:string-to-octets string :external-format :utf-8))
         plist))

(defun signed-env (path body &key (secret "testsecret") signature extra-headers)
  "A request plist for a Slack POST to PATH with BODY, signed with SECRET (or a
literal SIGNATURE).  EXTRA-HEADERS is a plist of additional header values."
  (let ((ts (princ-to-string (unix-now)))
        (headers (make-hash-table :test #'equal)))
    (setf (gethash "x-slack-request-timestamp" headers) ts
          (gethash "x-slack-signature" headers) (or signature (sign secret ts body)))
    (loop for (k v) on extra-headers by #'cddr
          do (setf (gethash k headers) v))
    (body-env body :request-method :post :path-info path :headers headers)))

(defun message-event (&rest plist)
  "Build a Slack event hash-table from PLIST (\"text\" \"...\" \"channel\" \"C1\" ...)."
  (let ((h (make-hash-table :test #'equal)))
    (loop for (k v) on plist by #'cddr
          do (setf (gethash k h) v))
    h))

(deftest signature-verification (:suite bot)
  (let ((sb::*slack-signing-secret* "testsecret")
        (ts (princ-to-string (unix-now)))
        (body "command=%2Fbook&text=hi"))
    (expect (sb::verify-slack-signature ts body (sign "testsecret" ts body)))
    ;; tampered body or wrong secret
    (expect (not (sb::verify-slack-signature ts (concatenate 'string body "x") (sign "testsecret" ts body))))
    (expect (not (sb::verify-slack-signature ts body (sign "othersecret" ts body))))
    ;; stale timestamp (replay protection)
    (let ((old (princ-to-string (- (unix-now) 1000))))
      (expect (not (sb::verify-slack-signature old body (sign "testsecret" old body)))))
    ;; missing or malformed pieces
    (expect (not (sb::verify-slack-signature nil body "v0=00")))
    (expect (not (sb::verify-slack-signature ts body nil)))
    (expect (not (sb::verify-slack-signature "not-a-number" body "v0=00")))
    ;; Slack signs the UTF-8 octets, so a body beyond ASCII verifies too, and
    ;; a signature header beyond Latin-1 is refused rather than signalling
    (let ((utf8 "{\"text\":\"Marín → 日本\"}"))
      (expect (sb::verify-slack-signature ts utf8 (sign "testsecret" ts utf8))))
    (expect (not (sb::verify-slack-signature ts body "v0=日本"))))
  ;; no secret configured -> nothing verifies
  (let ((sb::*slack-signing-secret* nil)
        (ts (princ-to-string (unix-now))))
    (expect (not (sb::verify-slack-signature ts "b" (sign "testsecret" ts "b")))))
  ;; nor with an empty one, the key anyone could sign with
  (let ((sb::*slack-signing-secret* "")
        (ts (princ-to-string (unix-now))))
    (expect (not (sb::verify-slack-signature ts "b" (sign "" ts "b"))))))

(deftest slack-control-sequences-escaped (:suite bot)
  ;; what a reply quotes back cannot ping a channel or disguise a link
  (expect (string= "&lt;!channel&gt; &lt;https://x.example|y&gt; a &amp; b -&gt; c"
                   (sb::escape-slack-text "<!channel> <https://x.example|y> a & b -> c")))
  (expect (string= "plain *bold* `code`" (sb::escape-slack-text "plain *bold* `code`")))
  ;; and is read back as it was, an entity somebody typed out too
  (dolist (text '("a & b" "<!channel>" "&amp;" "&amp;lt;" "&lt;b&gt;" "AT&T;" ""))
    (expect-equal text (sb::unescape-slack-text (sb::escape-slack-text text))))
  (expect-equal "&lt;" (sb::unescape-slack-text "&amp;lt;"))
  (expect-equal "&quot; &" (sb::unescape-slack-text "&quot; &"))
  ;; and POST-SLACK-MESSAGE sends the escaped text
  (let ((sent nil))
    (with-mocked-functions ((http-request (lambda (url &key content &allow-other-keys)
                                            (declare (ignore url))
                                            (setf sent (com.inuoe.jzon:parse content))
                                            "{\"ok\":true}")))
      (sb::post-slack-message "C1" "I can't read \"<!here>\" as a day"))
    (expect (string= "I can't read \"&lt;!here&gt;\" as a day" (gethash "text" sent)))))

(deftest slack-text-is-read-plain (:suite bot)
  ;; The handlers are given what was typed, however Slack wrote it.
  (let ((sb::*slack-signing-secret* "testsecret")
        (seen '()))
    (with-mocked-functions ((sb::cmd-view (lambda (params) (push (gethash "text" params) seen) nil)))
      ;; a message
      (bt:join-thread (sb::handle-message-event
                       (message-event "text" "<@U123> /view this week &amp; next week"
                                      "channel" "D1" "user" "U7")))
      ;; a slash command, in a thread of its own
      (sb::handle-slash-command
       (signed-env "/slack/commands"
                   "command=%2Fview&text=this+week+%26amp%3B+next+week&user_id=U1&channel_id=C1"))
      (loop repeat 200 until (rest seen) do (sleep 0.01)))
    (expect-equal '("this week & next week" "this week & next week") seen))
  ;; a mention somebody typed out is text, not a mention
  (let ((posted '()))
    (with-mocked-functions ((sb::post-slack-message
                             (lambda (channel text) (push (cons channel text) posted))))
      (sb::handle-message-event (message-event "text" "&lt;@U1&gt; /view" "channel" "D1" "user" "U7")))
    (expect-equal (list (cons "D1" sb::+commands-only-reply+)) posted)))

(deftest request-helpers (:suite bot)
  ;; strip-mention
  (expect (string= "book a van" (sb::strip-mention "<@U123ABC> book a van")))
  (expect (string= "book a van" (sb::strip-mention "book a van")))
  (expect (string= "hi <@U123ABC>" (sb::strip-mention "hi <@U123ABC>")))
  (expect (string= "" (sb::strip-mention "<@U123ABC>")))
  ;; json-response
  (let ((resp (sb::json-response 200 (plist-hash-table '("challenge" "abc") :test #'equal))))
    (expect (= 200 (first resp)))
    (expect (equal '(:content-type "application/json") (second resp)))
    (expect (string= "abc" (gethash "challenge" (com.inuoe.jzon:parse (first (third resp)))))))
  ;; read-body-octets reads the body as it came and tolerates a missing one
  (flet ((body (env)
           (let ((octets (sb::read-body-octets env)))
             (and octets (flexi-streams:octets-to-string octets :external-format :utf-8)))))
    (expect (string= "héllo=wörld" (body (body-env "héllo=wörld"))))
    (expect (string= "" (body (body-env ""))))
    (expect (not (body '(:path-info "/x"))))
    ;; ...and reads no more than *MAX-BODY-OCTETS*, whatever the length declared
    (let ((sb::*max-body-octets* 4))
      (expect (string= "abcd" (body (body-env "abcd"))))
      (expect (not (body (body-env "abcde"))))
      (expect (not (body (body-env "abcde" :content-length 1000))))
      (expect (string= "ab" (body (body-env "ab" :content-length 2))))
      ;; a body longer than it declares is refused too
      (expect (not (body (body-env "abc" :content-length 2))))))
  ;; help text describes the free-form contract
  (dolist (needle '("destination" "day" "passengers" "times" "vehicle" "re-send"
                    "/view" "/subscribe" "/unsubscribe" "/help"))
    (expect (search needle sb::+help-text+) (format nil "help mentions ~a" needle))))

(deftest endpoint-routing (:suite bot)
  ;; GET is not the bot's, even on the slack paths; nor is a POST elsewhere
  (expect (not (sb:slack-request-p '(:request-method :get :path-info "/slack/events"))))
  (expect (not (sb:slack-request-p (body-env "x" :request-method :post :path-info "/other"))))
  (expect (sb:slack-request-p '(:request-method :post :path-info "/slack/events")))
  (expect (sb:slack-request-p '(:request-method :post :path-info "/slack/commands")))
  ;; each path reaches its handler: with no body, 400
  (expect (= 400 (first (sb:slack-response
                         '(:request-method :post :path-info "/slack/events")))))
  (expect (= 400 (first (sb:slack-response
                         '(:request-method :post :path-info "/slack/commands")))))
  (let ((sb::*slack-signing-secret* "testsecret"))
    (expect (search "Unknown command: /bogus"
                    (first (third (sb:slack-response
                                   (signed-env "/slack/commands"
                                               "command=%2Fbogus&user_id=U1&channel_id=C1"))))))
    (expect (string= "abc"
                     (gethash "challenge"
                              (com.inuoe.jzon:parse
                               (first (third (sb:slack-response
                                              (signed-env "/slack/events"
                                                          "{\"type\":\"url_verification\",\"challenge\":\"abc\"}"))))))))))

;; The signature is checked on the body's octets before they are decoded: a
;; body that is not UTF-8 (here its last character cut short) is refused
;; with 403 unsigned, where its decoding signalled, and with 400 signed.
(deftest bodies-that-are-not-utf-8 (:suite bot)
  (let* ((sb::*slack-signing-secret* "testsecret")
         (octets (concatenate '(vector (unsigned-byte 8))
                              (flexi-streams:string-to-octets "token=x&text=" :external-format :utf-8)
                              #(#xE2 #x82)))
         (ts (princ-to-string (unix-now))))
    (flet ((env (signature)
             (let ((headers (make-hash-table :test #'equal)))
               (setf (gethash "x-slack-request-timestamp" headers) ts
                     (gethash "x-slack-signature" headers) signature)
               (list :request-method :post :path-info "/slack/commands"
                     :content-length (length octets)
                     :raw-body (flexi-streams:make-in-memory-input-stream octets)
                     :headers headers))))
      (let ((signature (let ((hmac (ironclad:make-hmac
                                    (flexi-streams:string-to-octets "testsecret" :external-format :utf-8)
                                    :sha256)))
                         (ironclad:update-hmac hmac (flexi-streams:string-to-octets
                                                     (format nil "v0:~A:" ts) :external-format :utf-8))
                         (ironclad:update-hmac hmac octets)
                         (format nil "v0=~(~{~2,'0X~}~)" (coerce (ironclad:hmac-digest hmac) 'list)))))
        (expect (sb::verify-slack-signature ts octets signature))
        (expect (= 403 (first (sb:slack-response (env "v0=00")))))
        (expect (= 400 (first (sb:slack-response (env signature)))))))))

(deftest events-endpoint (:suite bot)
  (let ((sb::*slack-signing-secret* "testsecret"))
    ;; the url_verification handshake echoes the challenge as JSON
    (let ((resp (sb::handle-slack-request
                 (signed-env "/slack/events"
                             "{\"type\":\"url_verification\",\"challenge\":\"xyz\"}"))))
      (expect (= 200 (first resp)))
      (expect (equal '(:content-type "application/json") (second resp)))
      (expect (string= "xyz" (gethash "challenge" (com.inuoe.jzon:parse (first (third resp)))))))
    ;; bad or missing signature -> 403; no body -> 400
    (expect (= 403 (first (sb::handle-slack-request
                           (signed-env "/slack/events" "{\"type\":\"url_verification\"}"
                                       :signature "v0=bad")))))
    (expect (= 403 (first (sb::handle-slack-request
                           (body-env "{}" :request-method :post :path-info "/slack/events")))))
    (expect (= 400 (first (sb::handle-slack-request '(:request-method :post :path-info "/slack/events")))))
    ;; retries are acknowledged but not processed; first deliveries dispatch
    (let ((events '()))
      (with-mocked-functions ((sb::handle-message-event (lambda (event) (push event events) nil)))
        (let ((body "{\"type\":\"event_callback\",\"event\":{\"type\":\"message\",\"text\":\"hi\"}}"))
          (expect (= 200 (first (sb::handle-slack-request
                                 (signed-env "/slack/events" body
                                             :extra-headers '("x-slack-retry-num" "1"))))))
          (expect (= 0 (length events)))
          (expect (= 200 (first (sb::handle-slack-request (signed-env "/slack/events" body)))))
          (expect (= 1 (length events)))
          (expect (string= "hi" (gethash "text" (first events)))))
        ;; an event_callback without an event is harmless
        (expect (= 200 (first (sb::handle-slack-request
                               (signed-env "/slack/events" "{\"type\":\"event_callback\"}")))))
        (expect (= 1 (length events)))))
    ;; unknown payload types are acknowledged
    (expect (= 200 (first (sb::handle-slack-request
                           (signed-env "/slack/events" "{\"type\":\"something_else\"}")))))))

(deftest commands-endpoint (:suite bot)
  (let ((sb::*slack-signing-secret* "testsecret"))
    (expect (= 403 (first (sb::handle-slash-command
                           (signed-env "/slack/commands" "command=%2Fhelp" :signature "v0=bad")))))
    (expect (= 400 (first (sb::handle-slash-command '(:request-method :post :path-info "/slack/commands")))))
    (let ((resp (sb::handle-slash-command
                 (signed-env "/slack/commands" "command=%2Fbogus&user_id=U1&channel_id=C1"))))
      (expect (= 200 (first resp)))
      (expect (search "Unknown command: /bogus" (first (third resp)))))
    ;; a known command runs in a worker thread and posts its reply to the channel
    (let ((posted '()))
      (with-mocked-functions ((sb::post-slack-message
                               (lambda (channel text) (push (cons channel text) posted))))
        (let ((resp (sb::handle-slash-command
                     (signed-env "/slack/commands" "command=%2Fhelp&user_id=U1&channel_id=C1"))))
          (expect (= 200 (first resp)))
          (loop repeat 100 until posted do (sleep 0.05))
          (expect (= 1 (length posted)))
          (expect (string= "C1" (car (first posted))))
          (expect (search "/book" (cdr (first posted)))))))
    ;; subscribe replies go to the user as a DM
    (let ((posted '()))
      (with-mocked-functions ((sb::post-slack-message
                               (lambda (channel text) (push (cons channel text) posted)))
                              (db:add-slack-subscription (lambda (user-id initial)
                                                           (declare (ignore user-id initial)) t))
                              (db:add-slack-identity (lambda (user-id initial)
                                                       (declare (ignore user-id initial)) t)))
        (sb::handle-slash-command
         (signed-env "/slack/commands" "command=%2Fsubscribe&text=BW&user_id=U7&channel_id=C1"))
        (loop repeat 100 until posted do (sleep 0.05))
        (expect (= 1 (length posted)))
        (expect (string= "U7" (car (first posted))))
        (expect (search "Subscribed" (cdr (first posted))))))))

(deftest cmd-book-replies (:suite bot)
  (expect (search "Usage" (sb::cmd-book (make-params "text" ""))))
  (expect (search "Usage" (sb::cmd-book (make-params "text" "   "))))
  (expect (search "Usage" (sb::cmd-book (make-params))))
  ;; an incomplete booking returns the re-send prompt, not an error banner
  (with-mocked-functions ((vb:propose-natural
                           (lambda (text &key week registered-initials)
                             (declare (ignore week registered-initials))
                             (error 'bn:booking-incomplete :missing '(:day)
                                                           :understood '(:destination "pool")
                                                           :text text))))
    (let ((reply (sb::cmd-book (make-params "text" "for the pool for MM"))))
      (expect (search "Please re-send" reply))
      (expect (search "destination: pool" reply))
      (expect (search (bn:missing-piece-hint :day) reply))
      (expect (not (search "Booking failed" reply)))))
  ;; when there is nothing to propose, what was printed about why is the reply
  (with-mocked-functions ((vb:propose-natural
                           (lambda (text &key week registered-initials)
                             (declare (ignore text week registered-initials))
                             (format t "No vehicle is free~%")
                             nil)))
    (expect (search "No vehicle is free" (sb::cmd-book (make-params "text" "x")))))
  ;; silent success
  (with-mocked-functions ((vb:propose-natural
                           (lambda (text &key week registered-initials)
                             (declare (ignore text week registered-initials))
                             nil)))
    (expect (search "no output" (sb::cmd-book (make-params "text" "x")))))
  ;; other errors are reported with their condition type
  (with-mocked-functions ((vb:propose-natural
                           (lambda (text &key week registered-initials)
                             (declare (ignore text week registered-initials))
                             (error "boom"))))
    (let ((reply (sb::cmd-book (make-params "text" "x"))))
      (expect (search "Booking failed [SIMPLE-ERROR]" reply))
      (expect (search "boom" reply))
      (expect (search "/help" reply))))
  ;; the initials registered with /iam or /subscribe reach BOOK-NATURAL, once
  ;; each, so a request may write them in lowercase
  (let ((seen :none))
    (with-mocked-functions ((db:all-slack-identities
                             (lambda () '(("U1" . "DMM") ("U2" . "BW"))))
                            (db:all-slack-subscriptions
                             (lambda () '(("U2" . "BW") ("U3" . "CG"))))
                            (vb:propose-natural
                             (lambda (text &key week registered-initials)
                               (declare (ignore text week))
                               (setf seen registered-initials)
                               (format t "booked")
                               nil)))
      (sb::cmd-book (make-params "text" "dmm and cg to the pool"))
      (expect (= 3 (length seen)))
      (expect (not (set-exclusive-or '("DMM" "BW" "CG") seen :test #'string=))))))

(deftest cmd-view-replies (:suite bot)
  (with-mocked-functions ((vb:view-schedule
                           (lambda (&optional range) (format t "TABLE for ~a" range) "ignored")))
    (expect (equal '("TABLE for today") (sb::cmd-view (make-params "text" ""))))
    (expect (equal '("TABLE for today") (sb::cmd-view (make-params))))
    (expect (equal '("TABLE for Apr 20 to Apr 26")
                   (sb::cmd-view (make-params "text" " Apr 20 to Apr 26 ")))))
  ;; the schedule is posted as it is listed, mrkdwn and all, with no code
  ;; fences: the rows of a fixed-width table wrap on a phone
  (with-mocked-functions ((vb:view-schedule
                           (lambda (&optional range) (declare (ignore range))
                             (format t "*Mon Apr 20*~%• *8 am* · SHMS · DGH~%      MM~%")
                             "ignored")))
    (expect (equal (list (format nil "*Mon Apr 20*~%• *8 am* · SHMS · DGH~%      MM"))
                   (sb::cmd-view (make-params "text" "today")))))
  (with-mocked-functions ((vb:view-schedule
                           (lambda (&optional range) (declare (ignore range)) (error "no sheet"))))
    (let ((reply (sb::cmd-view (make-params "text" "tomorrow"))))
      (expect (search "View failed" reply))
      (expect (search "no sheet" reply))))
  ;; a range it cannot read -- a question, say -- gets examples, and the
  ;; schedule is not read
  (with-mocked-functions ((vb:view-schedule
                           (lambda (&optional range)
                             (expect nil (format nil "VIEW-SCHEDULE ran for ~s" range)))))
    (dolist (text '("xyzzy" "when is my ride home tuesday"
                    "what's on the van this week?"))
      (let ((reply (sb::cmd-view (make-params "text" text))))
        (expect (search (format nil "I can't read \"~a\"" text) reply))
        (expect (search "/view tomorrow" reply))))))

(deftest message-chunks (:suite bot)
  ;; short text: one message, without the newline that ends it
  (expect (equal '("No trips.") (sb::message-chunks (format nil "No trips.~%"))))
  (expect (null (sb::message-chunks "")))
  ;; long text is split between days (at a blank line before a heading, not
  ;; at the ones between trips), every part under the limit, and no day lost,
  ;; duplicated or cut in two
  (let* ((days (loop for d from 1 to 8
                     collect (format nil "*Day ~d*~%~{~a~^~2%~}" d
                                     (loop for r from 1 to 5
                                           collect (format nil "• ROW ~d-~d ~a~%      *AB*, CD" d r
                                                           (make-string 30 :initial-element #\z))))))
         (parts (sb::message-chunks (format nil "~{~a~^~2%~}~%" days) :limit 700)))
    (expect (> (length parts) 1))
    (dolist (p parts)
      (expect (<= (length p) 700))
      (expect (uiop:string-prefix-p "*Day " p)))
    (expect (equal days
                   (loop for p in parts append (cl-ppcre:split "\\n\\n(?=\\*)" p)))))
  ;; a day longer than the limit is split between its trips, in a message of
  ;; its own
  (let* ((trips (loop for i from 1 to 12
                      collect (format nil "• TRIP ~2d ~a~%      *AB*, CD" i
                                      (make-string 30 :initial-element #\y))))
         (parts (sb::message-chunks (format nil "*Short day*~2%*Long day*~%~{~a~^~2%~}~%" trips)
                                    :limit 200)))
    (expect (string= "*Short day*" (first parts)))
    (expect (> (length parts) 2))
    (dolist (p (rest parts))
      (expect (<= (length p) 200))
      (expect (or (uiop:string-prefix-p "*Long day*" p) (uiop:string-prefix-p "• TRIP" p))))
    (expect (string= (format nil "*Long day*~%~{~a~^~2%~}" trips)
                     (format nil "~{~a~^~2%~}" (rest parts)))))
  ;; a trip longer than the limit is split between its lines
  (let* ((lines (loop for i from 1 to 30
                      collect (format nil "line ~2d ~a" i (make-string 40 :initial-element #\x))))
         (parts (sb::message-chunks (format nil "short day~2%~{~a~%~}" lines) :limit 300)))
    (expect (string= "short day" (first parts)))
    (dolist (p parts)
      (expect (<= (length p) 300)))
    (expect (equal lines
                   (loop for p in (rest parts) append (cl-ppcre:split "\\n" p))))))

(deftest message-events (:suite bot)
  (let ((posted '())
        (booked '()))
    (with-mocked-functions ((sb::post-slack-message
                             (lambda (channel text) (push (cons channel text) posted)))
                            (vb:propose-natural
                             (lambda (text &key week registered-initials)
                               (declare (ignore week registered-initials))
                               (push text booked)
                               (format t "booked ~a" text))))
      ;; ignored events post nothing and return NIL
      (expect (not (sb::handle-message-event (message-event "text" "x" "channel" "C1" "bot_id" "B1"))))
      (expect (not (sb::handle-message-event (message-event "text" "x" "channel" "C1" "subtype" "edited"))))
      (expect (not (sb::handle-message-event (message-event "text" "   " "channel" "C1"))))
      (expect (not (sb::handle-message-event (message-event "channel" "C1"))))
      (expect (not (sb::handle-message-event (message-event "text" "x"))))
      (expect (= 0 (length posted)))
      ;; Anything that does not start with a command -- a booking in plain
      ;; words, a question, small talk, "help" -- gets the pointer to the
      ;; commands, synchronously, and nothing is read or booked.
      (dolist (text '("<@U1> book BW to the pool tomorrow 7-9pm"
                      "bw and mm to the pool thurs 7-9pm"
                      "when is my ride home this coming tuesday"
                      "what's on the van this week?"
                      "thanks!" "help" "?"))
        (setf posted '())
        (expect (not (sb::handle-message-event (message-event "text" text "channel" "C2"))))
        (expect (= 1 (length posted)) text)
        (expect (string= "C2" (car (first posted))))
        (expect (string= sb::+commands-only-reply+ (cdr (first posted)))))
      (expect (equal '() booked))
      ;; the pointer names every command
      (dolist (entry sb::*slash-commands*)
        (expect (search (car entry) sb::+commands-only-reply+)
                (format nil "the pointer mentions ~a" (car entry))))
      ;; /help as message text posts the help page
      (setf posted '())
      (bt:join-thread (sb::handle-message-event (message-event "text" "/help" "channel" "C1")))
      (expect (string= sb::+help-text+ (cdr (first posted)))))))

(deftest parse-slash-text (:suite bot)
  (multiple-value-bind (cmd args) (sb::parse-slash-text "/view")
    (expect (string= "/view" cmd))
    (expect (string= "" args)))
  (multiple-value-bind (cmd args) (sb::parse-slash-text "/view  this week and next week ")
    (expect (string= "/view" cmd))
    (expect (string= "this week and next week" args)))
  ;; an argument line may itself span lines
  (multiple-value-bind (cmd args) (sb::parse-slash-text (format nil "/book a van~%for MM"))
    (expect (string= "/book" cmd))
    (expect (string= (format nil "a van~%for MM") args)))
  ;; plain requests, and a slash that is not a command word, are not commands
  (expect (not (sb::parse-slash-text "book a van for MM")))
  (expect (not (sb::parse-slash-text "9/4 trip to town")))
  (expect (not (sb::parse-slash-text "/ view"))))

(deftest message-event-slash-commands (:suite bot)
  ;; A client that does not expand slash commands sends "/view" as message
  ;; text; it must show the schedule, not book a trip to "view".
  (let ((posted '())
        (booked '()))
    (with-mocked-functions ((sb::post-slack-message
                             (lambda (channel text) (push (cons channel text) posted)))
                            (vb:propose-natural
                             (lambda (text &key week registered-initials)
                               (declare (ignore week registered-initials))
                               (push text booked)
                               (format t "booked ~a" text)))
                            (vb:view-schedule
                             (lambda (&optional range)
                               (format t "TABLE for ~a" range) "ignored")))
      (bt:join-thread (sb::handle-message-event
                       (message-event "text" "/view" "channel" "C1" "user" "U1")))
      (expect (= 0 (length booked)))
      (expect (string= "C1" (car (first posted))))
      (expect (search "TABLE for today" (cdr (first posted))))
      ;; the rest of the line is the date range, mention prefix and all
      (bt:join-thread (sb::handle-message-event
                       (message-event "text" "<@U9> /view tomorrow" "channel" "C1" "user" "U1")))
      (expect (search "TABLE for tomorrow" (cdr (first posted))))
      (expect (= 0 (length booked)))
      ;; /book still books, with the command word stripped
      (bt:join-thread (sb::handle-message-event
                       (message-event "text" "/book for the pool" "channel" "C1" "user" "U1")))
      (expect (equal '("for the pool") booked))
      ;; a mistyped command is named rather than booked
      (expect (not (sb::handle-message-event
                    (message-event "text" "/vew tomorrow" "channel" "C1" "user" "U1"))))
      (expect (equal '("for the pool") booked))
      (expect (search "Unknown command: /vew" (cdr (first posted)))))))

(deftest message-event-subscribe-uses-event-user (:suite bot)
  ;; /subscribe as message text identifies the user from the event, since
  ;; there is no slash-command payload to carry user_id.
  (let ((posted '())
        (subscribed '()))
    (with-mocked-functions ((sb::post-slack-message
                             (lambda (channel text) (push (cons channel text) posted)))
                            (db:add-slack-subscription
                             (lambda (user-id initial)
                               (push (cons user-id initial) subscribed) t))
                            ;; /subscribe registers the identity too; unmocked,
                            ;; that wrote U7 -> BW into the real database on
                            ;; every build that ran this suite.
                            (db:add-slack-identity
                             (lambda (user-id initial)
                               (declare (ignore user-id initial)) t)))
      (bt:join-thread (sb::handle-message-event
                       (message-event "text" "/subscribe BW" "channel" "D1" "user" "U7")))
      (expect (equal '(("U7" . "BW")) subscribed))
      ;; the reply goes back to the conversation the message came from
      (expect (string= "D1" (car (first posted))))
      (expect (search "Subscribed" (cdr (first posted))))
      ;; ... and says how far ahead the reminders come
      (expect (search "30 minutes before each departure and each return BW is on"
                      (cdr (first posted))))
      ;; ... and when the second, on a change of passengers, comes
      (expect (search "again 5 minutes before it if the passengers have changed since. I'll also read \"me\" as BW"
                      (cdr (first posted)))))))

(deftest scheduler-tick-window (:suite bot)
  ;; A leg is due from *REMINDER-LEAD-MINUTES* plus the minute between sweeps
  ;; until it leaves: with the lead at 30 minutes, 0 to 1860 seconds ahead.
  (let* ((trip (vb:make-trip :day "Monday" :vehicle :dgh :destination "SHMS"
                             :departure "8:00 am" :block-start-row 3
                             :dep-passengers '("BW")))
         (dep-offset 100)
         (posted '())
         (sb::*reminder-lead-minutes* 30)
         (sb::*sent-reminders* (make-hash-table :test #'equal))
         (sb::*sent-reminders-date* (sb::today-date-key)))
    (with-mocked-functions ((db:all-slack-subscriptions
                             (lambda () '(("U1" . "BW"))))
                            (vb:todays-trips (lambda () (list trip)))
                            (vb:trip-departure-universal-time
                             (lambda (tr) (declare (ignore tr)) (+ (get-universal-time) dep-offset)))
                            (vb:remind-departure
                             (lambda (tr)
                               (format nil "reminder for ~a" (first (vb:trip-dep-passengers tr)))))
                            (sb::post-slack-message
                             (lambda (channel text) (push (cons channel text) posted))))
      ;; inside the window -> one DM to the subscriber
      (sb::scheduler-tick)
      (expect (= 1 (length posted)))
      (expect (string= "U1" (car (first posted))))
      (expect (string= "reminder for BW" (cdr (first posted))))
      ;; the same trip on the next tick is deduplicated
      (sb::scheduler-tick)
      (expect (= 1 (length posted)))
      ;; outside the window (too far ahead, or already departed) -> nothing
      (clrhash sb::*sent-reminders*)
      (setf dep-offset 1900)
      (sb::scheduler-tick)
      (expect (= 1 (length posted)))
      (setf dep-offset -10)
      (sb::scheduler-tick)
      (expect (= 1 (length posted)))
      ;; the window's far edge is inclusive
      (setf dep-offset 1855)
      (sb::scheduler-tick)
      (expect (= 2 (length posted)))
      ;; the lead is half an hour, not the five minutes it used to be: a
      ;; departure 20 minutes off is already due
      (clrhash sb::*sent-reminders*)
      (setf dep-offset 1200)
      (sb::scheduler-tick)
      (expect (= 3 (length posted)))
      ;; ... and it is whatever *REMINDER-LEAD-MINUTES* says
      (clrhash sb::*sent-reminders*)
      (let ((sb::*reminder-lead-minutes* 10))
        (sb::scheduler-tick)
        (expect (= 3 (length posted)))
        (setf dep-offset 650)
        (sb::scheduler-tick)
        (expect (= 4 (length posted))))
      ;; a trip without a parseable departure is skipped
      (clrhash sb::*sent-reminders*)
      (with-mocked-functions ((vb:trip-departure-universal-time (lambda (tr) (declare (ignore tr)) nil)))
        (let ((*error-output* (make-broadcast-stream)))
          (sb::scheduler-tick))
        (expect (= 4 (length posted)))))
    ;; a failed read of the sheet is logged, not raised, and nobody is
    ;; reminded until a later sweep reads it
    (with-mocked-functions ((db:all-slack-subscriptions (lambda () '(("U1" . "BW"))))
                            (vb:todays-trips (lambda () (error "sheet unavailable"))))
      (let ((*error-output* (make-string-output-stream)))
        (expect (progn (sb::scheduler-tick) t))
        (expect (search "cannot read today's trips: sheet unavailable"
                        (get-output-stream-string *error-output*)))))
    ;; an error for one subscription is logged, and the others are reminded
    (let ((posted '())
          (sb::*sent-reminders* (make-hash-table :test #'equal)))
      (with-mocked-functions ((db:all-slack-subscriptions
                               (lambda () '(("U1" . "BW") ("U2" . "BW"))))
                              (vb:todays-trips (lambda () (list trip)))
                              (vb:trip-departure-universal-time
                               (lambda (tr) (declare (ignore tr)) (+ (get-universal-time) 100)))
                              (sb::post-slack-message
                               (lambda (channel text)
                                 (when (string= channel "U1") (error "Slack is down for U1"))
                                 (push (cons channel text) posted))))
        (let ((*error-output* (make-string-output-stream)))
          (expect (progn (sb::scheduler-tick) t))
          (expect (search "error for U1/BW: Slack is down for U1"
                          (get-output-stream-string *error-output*)))
          (expect (equal '("U2") (mapcar #'car posted))))))))

(deftest scheduler-tick-return-leg (:suite bot)
  ;; The return is reminded before the return time, apart from the
  ;; departure: the two legs of one trip are deduplicated separately.
  (let* ((trip (vb:make-trip :day "Thursday" :vehicle :dgh :destination "SHMS"
                             :departure "8:35 am" :return-time "12 pm"
                             :block-start-row 138
                             :dep-passengers '("BW" "DM")
                             :ret-passengers '("BW" "DM" "CG")))
         (dep-offset 100)
         (ret-offset 200)
         (posted '())
         (sb::*sent-reminders* (make-hash-table :test #'equal))
         (sb::*sent-reminders-date* (sb::today-date-key)))
    (with-mocked-functions ((db:all-slack-subscriptions
                             (lambda () '(("U1" . "BW"))))
                            (vb:todays-trips (lambda () (list trip)))
                            (vb:trip-departure-universal-time
                             (lambda (tr) (declare (ignore tr)) (+ (get-universal-time) dep-offset)))
                            (vb:trip-return-universal-time
                             (lambda (tr) (declare (ignore tr)) (+ (get-universal-time) ret-offset)))
                            (vb:remind-departure
                             (lambda (tr)
                               (format nil "departure for ~a" (first (vb:trip-dep-passengers tr)))))
                            (sb::post-slack-message
                             (lambda (channel text) (push (cons channel text) posted))))
      (let ((*error-output* (make-broadcast-stream)))
        ;; both legs in the window -> two DMs, the return one worded by
        ;; REMIND-RETURN and naming the vehicle to drive
        (sb::scheduler-tick)
        (expect (= 2 (length posted)))
        (expect (find "departure for BW" posted :key #'cdr :test #'string=))
        (expect (find "BW is the driver of the DGH for the return from SHMS at 12 pm and DM, CG are passengers."
                      posted :key #'cdr :test #'string=))
        ;; neither leg repeats on the next tick
        (sb::scheduler-tick)
        (expect (= 2 (length posted)))
        ;; a return still far off waits, while a new day's departure goes out
        (clrhash sb::*sent-reminders*)
        (setf ret-offset 3600)
        (sb::scheduler-tick)
        (expect (= 3 (length posted)))
        (expect (string= "departure for BW" (cdr (first posted))))))))

(deftest scheduler-tick-passengers (:suite bot)
  ;; Everyone subscribed who is on a leg, driving or riding, is sent the same
  ;; DM as its driver, the departure and the return alike.  Only the sheet
  ;; read is mocked, so the real lookups and wording run.
  (let* ((trip (vb:make-trip :day "Thursday" :vehicle :dgh :destination "SHMS"
                             :departure "8:35 am" :return-time "12 pm"
                             :block-start-row 138
                             :dep-passengers '("BW" "DM" "CG")
                             :ret-passengers '("BW" "DM" "CG")))
         (departure "BW is the driver of the DGH for a trip to SHMS departing at 8:35 am and DM, CG are passengers.")
         (ret-offset 3600)
         (posted '())
         (sb::*reminder-lead-minutes* 30)
         (sb::*sent-reminders* (make-hash-table :test #'equal))
         (sb::*sent-reminders-date* (sb::today-date-key)))
    (with-mocked-functions ((db:all-slack-subscriptions
                             ;; DM's initials in lowercase; ZZ is not on the trip
                             (lambda () '(("U1" . "BW") ("U2" . "dm") ("U3" . "ZZ"))))
                            (vb::todays-trips (lambda () (list trip)))
                            (vb:trip-departure-universal-time
                             (lambda (tr) (declare (ignore tr)) (+ (get-universal-time) 100)))
                            (vb:trip-return-universal-time
                             (lambda (tr) (declare (ignore tr)) (+ (get-universal-time) ret-offset)))
                            (sb::post-slack-message
                             (lambda (channel text) (push (cons channel text) posted))))
      (let ((*error-output* (make-broadcast-stream)))
        ;; the driver and the passenger who subscribed get the same DM
        (sb::scheduler-tick)
        (expect (equal (list (cons "U1" departure) (cons "U2" departure))
                       (reverse posted)))
        ;; ... once
        (sb::scheduler-tick)
        (expect (= 2 (length posted)))
        ;; the return is reminded to BW, who drives it back, and to DM, who
        ;; rides, with the same DM; ZZ, not on it, gets nothing
        (setf ret-offset 100)
        (sb::scheduler-tick)
        (let ((text "BW is the driver of the DGH for the return from SHMS at 12 pm and DM, CG are passengers."))
          (expect (equal (list (cons "U1" text) (cons "U2" text))
                         (reverse (subseq posted 0 2)))))
        (expect (= 4 (length posted)))))))

(deftest scheduler-tick-passenger-under-a-gap (:suite bot)
  ;; Someone taken off today's DGH by clearing their cell left a blank row
  ;; between BW and JC; the sheet was read down to that row only, so JC had
  ;; no reminder.  Here the sheet itself is read, through the real parse.
  (let* ((blank (make-list 13 :initial-element ""))
         (rows (list (list* "" "" "TEST SHEET" (make-list 10 :initial-element ""))
                     blank
                     (list (bn:format-booking-day (bn:today))
                           "" "Chevy" "" "" "DGH" "" "" "LGH" "" "" "Personal" "")
                     (list "" "" "" "" "" "SHMS" "" "" "" "" "" "" "")
                     (list "" "" "Dep." "Ret." "" "Dep." "Ret." "" "Dep." "Ret." "" "Dep." "Ret.")
                     (list "" "" "" "" "" "8:35 am" "12 pm" "" "" "" "" "" "")
                     (list "" "" "" "" "" "BW" "BW" "" "" "" "" "" "")
                     blank
                     (list "" "" "" "" "" "JC" "JC" "" "" "" "" "" "")))
         (posted '())
         (sb::*reminder-lead-minutes* 30)
         (sb::*sent-reminders* (make-hash-table :test #'equal))
         (sb::*sent-reminders-date* (sb::today-date-key)))
    (with-mocked-functions ((db:all-slack-subscriptions (lambda () '(("U5" . "JC"))))
                            (vb::find-week-sheet (lambda (date) (declare (ignore date)) "test"))
                            (vb:read-sheet (lambda (name) (declare (ignore name)) rows))
                            (vb:trip-departure-universal-time
                             (lambda (tr) (declare (ignore tr)) (+ (get-universal-time) 100)))
                            (vb:trip-return-universal-time
                             (lambda (tr) (declare (ignore tr)) (+ (get-universal-time) 7200)))
                            (sb::post-slack-message
                             (lambda (channel text) (push (cons channel text) posted))))
      (let ((*error-output* (make-broadcast-stream)))
        (sb::scheduler-tick)
        (expect (equal '(("U5" . "BW is the driver of the DGH for a trip to SHMS departing at 8:35 am and JC is a passenger."))
                       posted))))))

(deftest scheduler-tick-without-a-block-for-today (:suite bot)
  ;; Over New Year no tab was found for the day, and nothing said so.
  (let ((sb::*sent-reminders* (make-hash-table :test #'equal))
        (sb::*sent-reminders-date* (sb::today-date-key))
        (tab nil))
    (with-mocked-functions ((db:all-slack-subscriptions (lambda () '(("U1" . "BW") ("U2" . "CG"))))
                            (vb:todays-trips (lambda () (values '() tab))))
      (flet ((logged ()
               (with-output-to-string (*error-output*)
                 (sb::scheduler-tick)
                 (sb::scheduler-tick))))
        (expect-equal (format nil "slack scheduler: no sheet covers today; no subscriber is reminded~%")
                      (logged) :description "once a day")
        (expect-equal "" (logged))
        (clrhash sb::*sent-reminders*)
        (setf tab "Dec 28-Jan 3")
        (expect (search "the sheet \"Dec 28-Jan 3\" has no block for today" (logged)))))))

(deftest scheduler-tick-return-on-another-van (:suite bot)
  ;; The sheet of Wednesday 2026-11-18: BW went out at 8:35 am on CG's LGH
  ;; trip, whose return CG drove at "*12:30 pm" without BW, and came back at
  ;; 4:55 pm on DM's LGH trip.  BW, riding, was not reminded of the 4:55
  ;; return (returns went to their driver alone), and CG was not reminded of
  ;; the 12:30 one (the asterisk hid its time).  Only the sheet read and the
  ;; clock are mocked, so the real lookups, time reading and wording run.
  (let* ((morning (vb:make-trip :day "Wednesday November 18" :date 20261118 :vehicle :lgh
                                :destination "SHMS" :block-start-row 93
                                :departure "8:35 am" :return-time "*12:30 pm"
                                :dep-passengers '("CG" "JC" "BW")
                                :ret-passengers '("CG" "JC")))
         (afternoon (vb:make-trip :day "Wednesday November 18" :date 20261118 :vehicle :lgh
                                  :destination "SHMS" :block-start-row 108
                                  :departure "2:35 pm" :return-time "4:55 pm"
                                  :dep-passengers '("DM")
                                  :ret-passengers '("DM" "BW")))
         (clock 0)
         (reads 0)
         (posted '())
         (sb::*reminder-lead-minutes* 30)
         (sb::*sent-reminders* (make-hash-table :test #'equal))
         (sb::*sent-reminders-date* (sb::today-date-key)))
    (flet ((sweep-at (hour minute)
             (setf clock (+ (* 60 hour) minute))
             (sb::scheduler-tick))
           (sent-since (n)
             (reverse (subseq posted 0 (- (length posted) n)))))
      (with-mocked-functions ((db:all-slack-subscriptions
                               (lambda () '(("UBW" . "BW") ("UCG" . "CG") ("UDM" . "DM"))))
                              (vb:todays-trips (lambda () (incf reads) (list morning afternoon)))
                              ;; a cell's time, read as the sweep reads it, taken
                              ;; as that far from now as it is from CLOCK
                              (vb::today-universal-time
                               (lambda (time-str &optional departure)
                                 (let ((minutes (vb::sheet-clock time-str departure)))
                                   (and minutes
                                        (+ (get-universal-time) (* 60 (- minutes clock)))))))
                              (sb::post-slack-message
                               (lambda (channel text) (push (cons channel text) posted))))
        (let ((*error-output* (make-broadcast-stream)))
          ;; 8:05: BW and CG are reminded of the morning departure, with
          ;; one read of the sheet for the three subscribers
          (sweep-at 8 5)
          (expect (= 1 reads))
          (expect (equal '("UBW" "UCG") (mapcar #'car (sent-since 0))))
          ;; 12:00: CG, driving the marked 12:30 return, is reminded of it
          (sweep-at 12 0)
          (expect (equal (list (cons "UCG" "CG is the driver of the LGH for the return from SHMS at *12:30 pm and JC is a passenger."))
                         (sent-since 2)))
          ;; 2:05: DM's departure
          (sweep-at 14 5)
          (expect (equal '("UDM") (mapcar #'car (sent-since 3))))
          ;; 4:25: the 4:55 return, to DM driving and to BW riding
          (sweep-at 16 25)
          (let ((text "DM is the driver of the LGH for the return from SHMS at 4:55 pm and BW is a passenger."))
            (expect (equal (list (cons "UBW" text) (cons "UDM" text))
                           (sent-since 4))))
          (expect (= 6 (length posted))))))))

(deftest scheduler-tick-passenger-change (:suite bot)
  ;; Five minutes before a leg leaves, everyone who was reminded of it is
  ;; alerted if its passengers have changed since, and nobody otherwise.
  ;; Only the sheet read, the clock and Slack are mocked.
  (let* ((dgh (vb:make-trip :day "Thursday" :vehicle :dgh :destination "SHMS"
                            :block-start-row 138
                            :departure "8:35 am" :return-time "12 pm"
                            :dep-passengers '("BW" "DM" "CG")
                            :ret-passengers '("BW" "DM" "CG")))
         (chevy (vb:make-trip :day "Thursday" :vehicle :chevy :destination "SHMS"
                              :block-start-row 138 :departure "10 am"
                              :dep-passengers '("JC")))
         (clock 0)
         (failing nil)
         (posted '())
         (sb::*reminder-lead-minutes* 30)
         (sb::*change-alert-lead-minutes* 5)
         (sb::*sent-reminders* (make-hash-table :test #'equal))
         (sb::*sent-reminders-date* (sb::today-date-key)))
    (flet ((sweep-at (hour minute)
             (setf clock (+ (* 60 hour) minute))
             (let ((before (length posted)))
               (sb::scheduler-tick)
               (reverse (subseq posted 0 (- (length posted) before))))))
      (with-mocked-functions ((db:all-slack-subscriptions
                               (lambda () '(("UBW" . "BW") ("UDM" . "DM") ("UCG" . "CG")
                                            ("UGG" . "GG") ("UJC" . "JC"))))
                              (vb:todays-trips (lambda () (list dgh chevy)))
                              (vb::today-universal-time
                               (lambda (time-str &optional departure)
                                 (let ((minutes (vb::sheet-clock time-str departure)))
                                   (and minutes
                                        (+ (get-universal-time) (* 60 (- minutes clock)))))))
                              (sb::post-slack-message
                               (lambda (channel text)
                                 (when (equal channel failing)
                                   (setf failing nil)
                                   (error "Slack is down for ~A" channel))
                                 (push (cons channel text) posted))))
        (let ((*error-output* (make-broadcast-stream)))
          ;; 8:05: the departure's reminder to the three on it
          (expect (equal '("UBW" "UDM" "UCG") (mapcar #'car (sweep-at 8 5))))
          ;; DM is taken off and GG put on; GG, on it now, is reminded
          (setf dgh (vb:make-trip :day "Thursday" :vehicle :dgh :destination "SHMS"
                                  :block-start-row 138
                                  :departure "8:35 am" :return-time "12 pm"
                                  :dep-passengers '("BW" "CG" "GG")
                                  :ret-passengers '("BW" "DM" "CG")))
          (expect (equal '("UGG") (mapcar #'car (sweep-at 8 20))))
          ;; seven minutes ahead is not yet the alert's time
          (expect (null (sweep-at 8 28)))
          ;; five minutes ahead: the three reminded with DM on it are alerted,
          ;; DM too; GG, whose reminder already had them as they are, is not.
          ;; A post that fails is tried again on the next sweep.
          (setf failing "UBW")
          (let ((text "Passengers changed since your reminder: GG added; DM removed. BW is the driver of the DGH for a trip to SHMS departing at 8:35 am and CG, GG are passengers."))
            (expect (equal (list (cons "UDM" text) (cons "UCG" text)) (sweep-at 8 30)))
            (expect (equal (list (cons "UBW" text)) (sweep-at 8 31))))
          (expect (null (sweep-at 8 32)))
          ;; 9:30: JC's departure; then the whole trip is cleared from the
          ;; sheet, and JC is told at its old time that nobody is on it
          (expect (equal '("UJC") (mapcar #'car (sweep-at 9 30))))
          (setf chevy (vb:make-trip :day "Thursday" :vehicle :chevy :block-start-row 138))
          (expect (null (sweep-at 9 50)))
          (expect (equal (list (cons "UJC" "Passengers changed since your reminder: JC removed. Nobody is on the trip in the Chevy to SHMS departing at 10 am now."))
                         (sweep-at 9 55)))
          ;; 11:30: the return's reminder; unchanged at 11:55, so no alert,
          ;; and a change after that sweep is not alerted either
          (expect (equal '("UBW" "UDM" "UCG") (mapcar #'car (sweep-at 11 30))))
          (expect (null (sweep-at 11 55)))
          (setf dgh (vb:make-trip :day "Thursday" :vehicle :dgh :destination "SHMS"
                                  :block-start-row 138
                                  :departure "8:35 am" :return-time "12 pm"
                                  :dep-passengers '("BW" "CG" "GG")
                                  :ret-passengers '("DM" "BW" "CG")))
          (expect (null (sweep-at 11 57))))))))

(deftest scheduler-tick-unreadable-time (:suite bot)
  ;; A leg whose time cannot be read can be reminded to nobody; that is
  ;; logged, once a day however many subscribers are on it, and the leg
  ;; whose time can be read is still reminded.
  (let* ((trip (vb:make-trip :day "Thursday" :vehicle :dgh :destination "SHMS"
                             :departure "8:35 am" :return-time "after class"
                             :block-start-row 138 :sheet-name "Nov 16-22"
                             :dep-passengers '("BW" "DM")
                             :ret-passengers '("BW" "DM")))
         (posted '())
         (sb::*sent-reminders* (make-hash-table :test #'equal))
         (sb::*sent-reminders-date* (sb::today-date-key)))
    (with-mocked-functions ((db:all-slack-subscriptions
                             (lambda () '(("U1" . "BW") ("U2" . "DM"))))
                            (vb:todays-trips (lambda () (list trip)))
                            (vb:trip-departure-universal-time
                             (lambda (tr) (declare (ignore tr)) (+ (get-universal-time) 100)))
                            (sb::post-slack-message
                             (lambda (channel text) (push (cons channel text) posted))))
      (let ((log (make-string-output-stream)))
        (let ((*error-output* log))
          (sb::scheduler-tick)
          (sb::scheduler-tick))
        (let ((lines (remove-if-not (lambda (line) (search "cannot read" line))
                                    (uiop:split-string (get-output-stream-string log)
                                                       :separator '(#\Newline)))))
          (expect (equal '("slack scheduler: cannot read the return time \"after class\" of the DGH trip at row 138 of Nov 16-22; no subscriber on it is reminded")
                         lines))))
      (expect (equal '("U1" "U2") (reverse (mapcar #'car posted)))))))

(deftest reminder-key-shape (:suite bot)
  (let ((a (vb:make-trip :vehicle :dgh :block-start-row 3))
        (b (vb:make-trip :vehicle :lgh :block-start-row 3))
        (c (vb:make-trip :vehicle :dgh :block-start-row 18)))
    (expect (equal (sb::reminder-key "U1" a) (sb::reminder-key "U1" a)))
    (expect (not (equal (sb::reminder-key "U1" a) (sb::reminder-key "U2" a))))
    (expect (not (equal (sb::reminder-key "U1" a) (sb::reminder-key "U1" b))))
    (expect (not (equal (sb::reminder-key "U1" a) (sb::reminder-key "U1" c))))
    (expect (= (sb::today-date-key) (fourth (sb::reminder-key "U1" a))))))

;;; --- Sender identity: who "me" is ---------------------------------------
;;;
;;; A booking names its passengers by initials, and the bot has more than one
;;; user, so "book me a van" has to be resolved to the sender before either
;;; parser sees it.  Initials come from a /iam registration when there is one
;;; and from the Slack profile otherwise; a guess is announced in the reply
;;; and never persisted.

(deftest derive-initials-from-a-name (:suite bot)
  ;; The cases this was built for: three-letter initials that include a title.
  (expect (string= "DMM" (sb::derive-initials "Deacon Matt Marin")))
  (expect (string= "FBM" (sb::derive-initials "Fr Bob Marin")))
  (expect (string= "CG"  (sb::derive-initials "Cassian Gray")))
  ;; Punctuation between the parts is ignored, so "Ben H. W." still yields
  ;; three letters -- wrong for someone who signs BW, which is exactly why a
  ;; derived guess is announced rather than stored.
  (expect (string= "BHW" (sb::derive-initials "Ben H. W.")))
  ;; A display name that is already initials is taken as it stands.
  (expect (string= "DMM" (sb::derive-initials "dmm")))
  (expect (string= "DMM" (sb::derive-initials "DMM")))
  (expect (string= "CG"  (sb::derive-initials "  CG  ")))
  ;; Pronouns and status markers are not part of a name.
  (expect (string= "MM"  (sb::derive-initials "Matt Marin (he/him)")))
  ;; Anything that would not produce 2-3 letters is refused rather than
  ;; guessed at; the caller then asks for /iam.
  (expect (not (sb::derive-initials "Madonna")))
  (expect (not (sb::derive-initials "Juan Carlos de la Cruz Smith")))
  (expect (not (sb::derive-initials "")))
  (expect (not (sb::derive-initials nil)))
  ;; Accented letters are letters.  Splitting on [A-Za-z] instead cut
  ;; "Garcia"-with-an-accent in two and turned a two-word name into a
  ;; well-formed but wrong three-letter guess, which is the one failure
  ;; nothing downstream could have caught.  This workspace really does hold a
  ;; "Marin" spelled with an accent.
  (expect (string= "JG"  (sb::derive-initials "Jose Garcia")))
  (expect (string= "JG"  (sb::derive-initials (format nil "Jos~c Garc~ca" #\LATIN_SMALL_LETTER_E_WITH_ACUTE
                                                      #\LATIN_SMALL_LETTER_I_WITH_ACUTE))))
  (expect (string= "MMC" (sb::derive-initials (format nil "Matt Mar~cn, CC"
                                                      #\LATIN_SMALL_LETTER_I_WITH_ACUTE))))
  ;; ...but an initial the sheet could not hold is no guess at all: both
  ;; readers of an initial require plain A-Z, so a name yielding one outside
  ;; that shape asks for /iam rather than producing a passenger nothing will
  ;; recognise.
  (expect (not (sb::derive-initials (format nil "Fr. ~ctienne Dubois"
                                            #\LATIN_CAPITAL_LETTER_E_WITH_ACUTE)))))

(deftest parse-initial-argument-is-strict (:suite bot)
  ;; A lone word is accepted in any case, so a phone that eats capitals still
  ;; registers someone.
  (expect (string= "DMM" (sb::parse-initial-argument "dmm")))
  (expect (string= "DMM" (sb::parse-initial-argument "  DMM ")))
  (expect (string= "CG"  (sb::parse-initial-argument "cg")))
  ;; A lone word of the wrong length is refused outright rather than trimmed
  ;; to its first three letters, which would have registered DMM for DMMM.
  (expect (not (sb::parse-initial-argument "DMMM")))
  (expect (not (sb::parse-initial-argument "toolongname")))
  (expect (not (sb::parse-initial-argument "x")))
  (expect (not (sb::parse-initial-argument "")))
  (expect (not (sb::parse-initial-argument nil)))
  ;; A sentence still falls back to scanning for an uppercase run.
  (expect (string= "BW" (sb::parse-initial-argument "my initials are BW")))
  (expect (string= "BW" (sb::parse-initial-argument "BW, that is: BW.")))
  ;; ... of whole words, and of one that nothing else could be.
  (dolist (text '("I am DMMX" "OK it is BW" "BW or MM" "DMM2 here"))
    (expect-equal nil (sb::parse-initial-argument text) :description text)))

(deftest sender-initials-prefers-registration (:suite bot)
  (with-temp-database
      (with-mocked-functions ((sb::slack-user-names
                               (lambda (uid)
                                 (declare (ignore uid))
                                 (values nil "Deacon Matt Marin"))))
        ;; With nothing registered, the Slack profile is the source, and the
        ;; name it came from is returned so the reply can show its working.
        (multiple-value-bind (initial source name) (sb::sender-initials +test-user-id+)
          (expect (string= "DMM" initial))
          (expect (eq :derived source))
          (expect (string= "Deacon Matt Marin" name)))
        ;; A registration wins over the guess, and reports no name.
        (db:add-slack-identity +test-user-id+ "FBM")
        (multiple-value-bind (initial source name) (sb::sender-initials +test-user-id+)
          (expect (string= "FBM" initial))
          (expect (eq :registered source))
          (expect (not name)))))
  ;; No user at all (a payload without user_id) resolves to nobody.
  (expect (not (sb::sender-initials nil))))

(deftest sender-initials-when-nothing-works (:suite bot)
  (with-temp-database
      (with-mocked-functions ((sb::slack-user-names
                               (lambda (uid) (declare (ignore uid)) (values nil "Madonna"))))
        (expect (not (sb::sender-initials +test-user-id+))))
    ;; A users.info that fails outright (no scope, network down) is not an
    ;; error, just an unknown sender.
    (with-mocked-functions ((sb::slack-user-names
                             (lambda (uid) (declare (ignore uid)) (values nil nil))))
      (expect (not (sb::sender-initials +test-user-id+))))))

(deftest resolve-sender-rewrites-and-announces (:suite bot)
  (with-temp-database
      (with-mocked-functions ((sb::slack-user-names
                               (lambda (uid)
                                 (declare (ignore uid))
                                 (values nil "Deacon Matt Marin"))))
        ;; Registered: rewritten silently, no notice.
        (db:add-slack-identity +test-user-id+ "DMM")
        (multiple-value-bind (text notice)
            (sb::resolve-sender "book me a van to the pool" +test-user-id+)
          (expect (string= "book DMM a van to the pool" text))
          (expect (not notice)))
        ;; Derived: rewritten, but the reply must say where the name came from.
        (db:remove-slack-identity +test-user-id+)
        (multiple-value-bind (text notice)
            (sb::resolve-sender "book me a van to the pool" +test-user-id+)
          (expect (string= "book DMM a van to the pool" text))
          (expect notice)
          (expect (search "DMM" notice))
          (expect (search "Deacon Matt Marin" notice))
          (expect (search "/iam" notice)))
        ;; A message that names nobody is returned untouched, and must not
        ;; cost a lookup: SLACK-USER-NAMES is mocked to fail the test if hit.
        (with-mocked-functions ((sb::slack-user-names
                                 (lambda (uid)
                                   (declare (ignore uid))
                                   (expect nil "users.info called for a message with no \"me\"")
                                   (values nil nil))))
          (multiple-value-bind (text notice)
              (sb::resolve-sender "book a van for CG and DMM" +test-user-id+)
            (expect (string= "book a van for CG and DMM" text))
            (expect (not notice)))))))

(deftest resolve-sender-gives-up-on-an-unknown-sender (:suite bot)
  (with-temp-database
      (with-mocked-functions ((sb::slack-user-names
                               (lambda (uid) (declare (ignore uid)) (values nil "Madonna"))))
        ;; NIL, not the original text: the caller must refuse rather than let
        ;; a message with an unresolved "me" reach the sheet.
        (expect (not (sb::resolve-sender "book me a van to the pool" +test-user-id+))))))

(deftest cmd-iam-registers-and-reports (:suite bot)
  (with-temp-database
      (with-mocked-functions ((sb::slack-user-names
                               (lambda (uid)
                                 (declare (ignore uid))
                                 (values nil "Deacon Matt Marin"))))
        ;; Bare /iam before registering offers the guess to confirm.
        (let ((reply (sb::cmd-iam (make-params "user_id" +test-user-id+ "text" ""))))
          (expect (search "not registered" reply))
          (expect (search "DMM" reply)))
        ;; Registering, in lower case.
        (let ((reply (sb::cmd-iam (make-params "user_id" +test-user-id+ "text" "fbm"))))
          (expect (search "FBM" reply)))
        (expect (string= "FBM" (db:initial-of (db:find-slack-identity +test-user-id+))))
        ;; Bare /iam afterwards reports the registration.
        (let ((reply (sb::cmd-iam (make-params "user_id" +test-user-id+ "text" ""))))
          (expect (search "registered as" reply))
          (expect (search "FBM" reply)))
        ;; Re-registering replaces.
        (sb::cmd-iam (make-params "user_id" +test-user-id+ "text" "DMM"))
        (expect (string= "DMM" (db:initial-of (db:find-slack-identity +test-user-id+))))
        ;; Junk is refused with usage rather than truncated.
        (let ((reply (sb::cmd-iam (make-params "user_id" +test-user-id+ "text" "DMMM"))))
          (expect (search "Usage" reply)))
        (expect (string= "DMM" (db:initial-of (db:find-slack-identity +test-user-id+))))))
  (expect (search "Slack user" (sb::cmd-iam (make-params "text" "DMM")))))

(deftest subscribing-registers-an-identity-that-outlives-it (:suite bot)
  (with-temp-database
      ;; /subscribe says who you are as well as asking for reminders, so
      ;; nobody has to register twice.
      (sb::cmd-subscribe (make-params "user_id" +test-user-id+ "text" "CG"))
    (expect (string= "CG" (db:initial-of (db:find-slack-identity +test-user-id+))))
    ;; ...and /unsubscribe gives up the reminders only.  Losing the identity
    ;; here would silently break "book me a van" for anyone who stops their
    ;; DMs, which is why the two are separate vertices.
    (sb::cmd-unsubscribe (make-params "user_id" +test-user-id+))
    (expect (not (db:find-slack-subscription +test-user-id+)))
    (expect (string= "CG" (db:initial-of (db:find-slack-identity +test-user-id+))))))

(deftest run-request-resolves-me-end-to-end (:suite bot)
  (with-temp-database
      (with-mocked-functions ((sb::slack-user-names
                               (lambda (uid)
                                 (declare (ignore uid))
                                 (values nil "Deacon Matt Marin")))
                              (sb::propose-reply
                               (lambda (text user-id) (declare (ignore user-id)) text)))
        ;; Registered: the booking runs on the rewritten sentence, and the
        ;; reply is the handler's alone.
        (db:add-slack-identity +test-user-id+ "DMM")
        (expect (string= "book DMM a van to the pool"
                         (sb::run-request "book me a van to the pool" :user-id +test-user-id+)))
        ;; Derived: same booking, with the notice posted above it.
        (db:remove-slack-identity +test-user-id+)
        (let ((reply (sb::run-request "book me a van to the pool"
                                      :user-id +test-user-id+)))
          (expect (listp reply))
          (expect (search "DMM" (first reply)))
          (expect (string= "book DMM a van to the pool" (second reply))))))
  ;; Unknown sender: the reply asks for /iam and the booking never runs.
  (with-temp-database
      (with-mocked-functions ((sb::slack-user-names
                               (lambda (uid) (declare (ignore uid)) (values nil "Madonna")))
                              (sb::propose-reply
                               (lambda (text user-id)
                                 (declare (ignore text user-id))
                                 (expect nil "a booking ran for an unidentified sender"))))
        (let ((reply (sb::run-request "book me a van to the pool"
                                      :user-id +test-user-id+)))
          (expect (search "/iam" reply))
          (expect (search "initials" reply))))))

;;; --- Booking confirmation ---

(defun sample-proposal (&key (destination "Dentist") (vehicle :lgh)
                             (dep "11:00 am") (ret "12:00 pm"))
  "A proposal to take VEHICLE to DESTINATION on Thursday April 9, a day the
DGH is already out to SHMS."
  (let ((shms (vb:make-trip :day "Thursday April 9" :date 20260409 :vehicle :dgh :destination "SHMS"
                            :departure "8:35 am" :return-time "10:30 am"
                            :dep-passengers '("MM") :ret-passengers '("MM")))
        (slot (vb:make-trip :day "Thursday April 9" :date 20260409 :vehicle vehicle
                            :destination "" :departure "" :return-time "")))
    (vb:make-proposal :action :create :date 20260409 :slot slot
                      :trip (vb:make-trip :day "Thursday April 9" :date 20260409 :vehicle vehicle
                                          :destination destination
                                          :departure dep :return-time ret
                                          :dep-passengers '("BW") :ret-passengers '("BW"))
                      :passengers '("BW") :destination destination
                      :dep-time dep :ret-time ret :trips (list shms slot))))

(defmacro with-booking-mocks ((&key (proposal '(sample-proposal)) commits) &body body)
  "Run BODY with PROPOSE-NATURAL answering PROPOSAL, COMMIT-BOOKING pushing
what it is given onto the place COMMITS and printing what it wrote, and
nothing held for anyone beforehand.  Now is noon the day before Thursday April
9 2026, so the day's trips are listed as to come, not struck through as over."
  `(let ((bn:*now* (local-time:encode-timestamp 0 0 0 12 8 4 2026)))
    (with-mocked-functions ((sb::registered-initials (lambda () '()))
                            (vb:propose-natural
                             (lambda (text &key week registered-initials)
                               (declare (ignore text week registered-initials))
                               ,proposal))
                            (vb:commit-booking
                             (lambda (proposal)
                               (push proposal ,commits)
                               (format t "Created LGH booking on Thursday April 9~%")
                               (vb:proposal-trip proposal))))
      (clrhash sb::*pending-bookings*)
      (unwind-protect (progn ,@body)
        (clrhash sb::*pending-bookings*)))))

(defun book-as (user-id text)
  (sb::cmd-book (make-params "text" text "user_id" user-id)))

(deftest answer-words (:suite bot)
  (dolist (yes '("y" "Y" "yes" "Yes!" "YES."))
    (expect (eq :yes (sb::answer-word yes)) yes))
  (dolist (no '("n" "no" "No." "cancel"))
    (expect (eq :no (sb::answer-word no)) no))
  (multiple-value-bind (answer change) (sb::answer-word "Edit: take the LGH")
    (expect (eq :edit answer))
    (expect (string= "take the LGH" change)))
  (expect (equal '(:edit "") (multiple-value-list (sb::answer-word "edit"))))
  ;; a yes or a no has to stand alone, and "edit" has to be a word
  (dolist (other '("no van needed after all" "yesterday" "editor" "y not" "" "BW to the pool"))
    (expect (not (sb::answer-word other)) other)))

(deftest booking-is-confirmed-before-it-is-written (:suite bot)
  (let ((commits '()))
    (with-booking-mocks (:commits commits)
      ;; the reply is the day as booked, then the trip, then how to answer
      (let ((reply (book-as "U1" "BW to the dentist on April 9 11 to noon")))
        (expect (listp reply))
        (expect (search "Booked on *Thursday April 9* so far" (first reply)))
        (expect (search "SHMS" (first reply)))
        ;; as /view lists a day, which reads on a phone: no code fences
        (expect (search "• *" (first reply)))
        (expect (not (search "```" (first reply))))
        (let ((last (car (last reply))))
          (expect (search "I'd book this trip" last))
          (expect (search "Dentist" last))
          (expect (search "11 am – 12 pm" last))
          (expect (search "`y`" last))
          (expect (search "`edit`" last))
          (expect (search "15 minutes" last))
          ;; the way to answer is the last thing read
          (expect (uiop:string-suffix-p last sb::+answer-reminder+))
          (expect (not (search "replaces" last)))
          (expect (not (search "can't read" last)))))
      (expect (equal '() commits))
      (expect (sb::held-booking "U1"))
      ;; another user's yes is not this booking's
      (expect (search "no booking waiting" (book-as "U2" "y")))
      (expect (equal '() commits))
      ;; yes writes it, once
      (expect (search "Created LGH booking" (book-as "U1" "y")))
      (expect (= 1 (length commits)))
      (expect (not (sb::held-booking "U1")))
      (expect (search "no booking waiting" (book-as "U1" "yes")))
      (expect (= 1 (length commits))))))

(deftest booking-answers-no-replace-and-expiry (:suite bot)
  (let ((commits '()))
    (with-booking-mocks (:commits commits)
      (book-as "U1" "BW to the dentist on April 9 11 to noon")
      (expect (search "Cancelled" (book-as "U1" "n")))
      (expect (not (sb::held-booking "U1")))
      ;; a new /book takes the place of one still waiting, and says so
      (book-as "U1" "BW to the dentist on April 9 11 to noon")
      (expect (search "replaces the booking you had waiting"
                      (car (last (book-as "U1" "BW to the pool on April 9 11 to noon")))))
      ;; a booking past its time is dropped, whatever the answer
      (setf (sb::pending-booking-expires (sb::held-booking "U1"))
            (- (get-universal-time) 1))
      (expect (search "waited more than 15 minutes" (book-as "U1" "y")))
      (expect (not (sb::held-booking "U1")))
      (book-as "U1" "BW to the dentist on April 9 11 to noon")
      (setf (sb::pending-booking-expires (sb::held-booking "U1"))
            (- (get-universal-time) 1))
      (expect (search "waited more than 15 minutes" (book-as "U1" "edit Friday")))
      (expect (equal '() commits))))
  ;; times that are not a window are flagged before the yes
  (let ((commits '()))
    (with-booking-mocks (:proposal (sample-proposal :dep "7:00 pm" :ret "10:00 am")
                         :commits commits)
      (expect (search "can't read this trip's times"
                      (car (last (book-as "U1" "BW to the dentist on April 9 7pm back at 10am"))))))))

(deftest booking-proposes-nothing-it-cannot-make (:suite bot)
  (let ((commits '()))
    (with-booking-mocks (:proposal (progn (format t "No vehicle is free on Thursday April 9~%") nil)
                         :commits commits)
      (expect (search "No vehicle is free" (book-as "U1" "BW to the dentist on April 9 11 to noon")))
      (expect (not (sb::held-booking "U1")))))
  ;; a yes the sheet no longer allows writes nothing, and says to try again
  (let ((commits '()))
    (with-booking-mocks (:commits commits)
      (with-mocked-functions ((vb:commit-booking
                               (lambda (proposal)
                                 (declare (ignore proposal))
                                 (format t "The LGH was booked for Thursday April 9 while this request was being handled, so nothing was written:~%")
                                 nil)))
        (book-as "U1" "BW to the dentist on April 9 11 to noon")
        (let ((reply (book-as "U1" "y")))
          (expect (search "while this request was being handled" reply))
          (expect (search "Send the `/book` request again" reply)))
        (expect (not (sb::held-booking "U1")))))))

(deftest booking-edits (:suite bot)
  (let ((commits '())
        (revised (sample-proposal :vehicle :chevy)))
    (with-booking-mocks (:commits commits)
      (book-as "U1" "BW to the dentist on April 9 11 to noon")
      (let ((original (sb::pending-booking-proposal (sb::held-booking "U1")))
            (asked '()))
        ;; a change is proposed afresh and held in the original's place
        (with-mocked-functions ((vb:revise-proposal
                                 (lambda (proposal text &key registered-initials)
                                   (declare (ignore registered-initials))
                                   (setf asked (list proposal text))
                                   (values revised '(:vehicle)))))
          (let ((reply (book-as "U1" "edit take the Chevy")))
            (expect (eq original (first asked)))
            (expect (string= "take the Chevy" (second asked)))
            (expect (search "Booked on *Thursday April 9* so far" (first reply)))
            (expect (search "CHEVY" (car (last reply))))
            (expect (not (search "replaces" (car (last reply))))))
          (expect (eq revised (sb::pending-booking-proposal (sb::held-booking "U1")))))
        ;; words that change nothing leave the booking waiting
        (with-mocked-functions ((vb:revise-proposal
                                 (lambda (proposal text &key registered-initials)
                                   (declare (ignore proposal text registered-initials))
                                   (values nil nil))))
          (let ((reply (book-as "U1" "edit please")))
            (expect (search "couldn't find anything to change in \"please\"" reply))
            (expect (search "still waiting" reply))
            (expect (uiop:string-suffix-p reply sb::+answer-reminder+))))
        ;; a change that cannot be booked says why and leaves it waiting
        (with-mocked-functions ((vb:revise-proposal
                                 (lambda (proposal text &key registered-initials)
                                   (declare (ignore proposal text registered-initials))
                                   (format t "No vehicle is free on Thursday April 9~%")
                                   (values nil '(:vehicle)))))
          (let ((reply (book-as "U1" "edit take the DGH")))
            (expect (search "No vehicle is free" reply))
            (expect (search "still waiting" reply))))
        ;; a change that turns a join into a new booking asks for the times
        (with-mocked-functions ((vb:revise-proposal
                                 (lambda (proposal text &key registered-initials)
                                   (declare (ignore proposal text registered-initials))
                                   (error 'bn:booking-incomplete
                                          :missing '(:dep-time :ret-time)
                                          :preamble "No existing trip to SHMS on Friday to join."))))
          (let ((reply (book-as "U1" "edit Friday")))
            (expect (search "No existing trip to SHMS" reply))
            (expect (search "the departure time and the return time" reply))
            (expect (search "still waiting" reply))))
        (expect (search "What should I change?" (book-as "U1" "edit")))
        (expect (eq revised (sb::pending-booking-proposal (sb::held-booking "U1"))))
        ;; and the yes writes the edited booking
        (book-as "U1" "y")
        (expect (equal (list revised) commits))))))

(deftest booking-answers-as-messages (:suite bot)
  ;; A plain `y` reaches the booking held for its sender; with nothing held
  ;; it is told so, rather than pointed at the commands.
  (let ((commits '())
        (posted '()))
    (with-booking-mocks (:commits commits)
      (with-mocked-functions ((sb::post-slack-message
                               (lambda (channel text) (push (cons channel text) posted))))
        (bt:join-thread (sb::handle-message-event
                         (message-event "text" "yes" "channel" "D1" "user" "U1")))
        (expect (search "no booking waiting" (cdr (first posted))))
        (book-as "U1" "BW to the dentist on April 9 11 to noon")
        (setf posted '())
        (bt:join-thread (sb::handle-message-event
                         (message-event "text" "<@U9> Y" "channel" "D1" "user" "U1")))
        (expect (= 1 (length commits)))
        (expect (string= "D1" (car (first posted))))
        (expect (search "Created LGH booking" (cdr (first posted))))))))
