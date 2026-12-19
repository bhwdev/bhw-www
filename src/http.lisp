;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/http
  (:use #:common-lisp)
  (:import-from #:drakma)
  (:import-from #:flexi-streams)
  (:import-from #:hunchentoot)
  (:import-from #:pure-tls)
  (:export #:*deadline*
           #:http-request
           #:fetch)
  (:documentation
   "The HTTP client that the bot's calls to Slack's API and to the van
schedule's Apps Script, and the feeds, go through: Drakma, with the server's
certificate verified and a deadline on the whole exchange."))

(in-package #:bhw/http)

(defvar *deadline* 20
  "The seconds a request may take, from connecting to the end of the reply.
Drakma has no read timeout on SBCL, and a reply that never came would hold
the thread that asked (the reminder scheduler's, say) for ever.")

(defmacro with-deadline ((method url) &body body)
  "BODY, an exchange of METHOD with URL, as an error if it takes more than
*DEADLINE* seconds."
  ;; pure-tls reads the socket's FD-STREAM, which waits for it through
  ;; WAIT-UNTIL-FD-USABLE, which honours the deadline; DEADLINE-TIMEOUT is no
  ;; ERROR.
  `(handler-case (sb-sys:with-deadline (:seconds *deadline*)
                   ,@body)
     (sb-sys:deadline-timeout ()
       (error "~A ~A had no reply within ~D seconds" ,method ,url *deadline*))))

(defun check-status (method url status)
  "Signal an error when STATUS, the answer to METHOD of URL, is 400 or more."
  (when (>= status 400)
    (error "~A ~A answered ~D" method url status)))

(defun http-request (url &key (method :get) parameters content content-type
                              headers (redirect t))
  "Send METHOD to URL; return the reply's body, decoded as UTF-8, its status
code and its headers (an a-list keyed by keywords, as Drakma's).

PARAMETERS, an a-list of names and values, are URL-encoded as UTF-8 into the
query of a GET, or into the body of a POST without CONTENT.  CONTENT, a
string, is the body, sent as UTF-8 with the Content-Type CONTENT-TYPE.
HEADERS is an a-list of further headers.  Redirects are followed, a POST's
with a GET, unless REDIRECT is NIL.

Signals an error when the server's certificate does not verify, when the
status is 400 or more, and when the reply has not ended within *DEADLINE*
seconds."
  (multiple-value-bind (body status reply-headers)
      (with-deadline (method url)
        (drakma:http-request url
                             :method method
                             :parameters parameters
                             ;; as before: a space as %20, not +
                             :url-encoder #'hunchentoot:url-encode
                             :content content
                             :content-type content-type
                             :additional-headers headers
                             :external-format-out :utf-8
                             :force-binary t
                             :redirect (and redirect 5)
                             :verify :required
                             :connection-timeout *deadline*))
    (check-status method url status)
    (values (if body
                (flexi-streams:octets-to-string body :external-format :utf-8)
                "")
            status
            reply-headers)))

(defun read-octets (stream length max-octets)
  "The octets of STREAM, as many as LENGTH or, when that is NIL, all of them;
an error when there are more than MAX-OCTETS."
  (let ((buffer (make-array 65536 :element-type '(unsigned-byte 8)))
        (chunks '())
        (total 0))
    (loop for end = (read-sequence buffer stream
                                   :end (if length
                                            (min (length buffer) (- length total))
                                            (length buffer)))
          until (zerop end)
          do (push (subseq buffer 0 end) chunks)
             (incf total end)
             (when (> total max-octets)
               (error "The reply is longer than ~D octets" max-octets)))
    (when (and length (< total length))
      (error "The reply ended after ~D of its ~D octets" total length))
    (let ((octets (make-array total :element-type '(unsigned-byte 8)))
          (end total))
      (dolist (chunk chunks octets)
        (decf end (length chunk))
        (replace octets chunk :start1 end)))))

(defun fetch (url &key headers (user-agent :drakma) (max-octets (* 32 1024 1024)))
  "GET URL, following redirects, with HEADERS, an a-list, and USER-AGENT, and
return the reply's body as octets (NIL for a 304), its status code and its
headers (as HTTP-REQUEST's).  Signals an error as HTTP-REQUEST does, and when
the body is longer than MAX-OCTETS, of which no more is read.

For what is public: the key exchange is X25519.  pure-tls would offer the
post-quantum X25519MLKEM768 alone, and some servers without it (sachachua.com)
ask for another and then refuse the one it sends."
  (with-deadline (:get url)
    (multiple-value-bind (body status reply-headers uri stream)
        (let ((pure-tls::*preferred-group* pure-tls::+group-x25519+))
          (drakma:http-request url
                               :additional-headers headers
                               :user-agent user-agent
                               :force-binary t
                               :want-stream t
                               :redirect 5
                               :verify :required
                               :connection-timeout *deadline*))
      (declare (ignore uri))
      (unwind-protect
           (progn
             (check-status :get url status)
             (values (unless (= status 304)
                       (read-octets body
                                    ;; A chunked body says where it ends.
                                    (and (not (drakma:header-value :transfer-encoding
                                                                   reply-headers))
                                         (let ((length (drakma:header-value
                                                        :content-length reply-headers)))
                                           (and length (parse-integer length))))
                                    max-octets))
                     status
                     reply-headers))
        (close stream)))))
