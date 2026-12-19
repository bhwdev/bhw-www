;;;; SPDX-FileCopyrightText: 2026  Ben H. W.<foss@bhw.name>
;;;; SPDX-License-Identifier: AGPL-3.0-or-later

(uiop:define-package #:bhw/tests/http
  (:use #:common-lisp)
  (:import-from #:bordeaux-threads)
  (:import-from #:cl-ppcre)
  (:import-from #:flexi-streams)
  (:import-from #:cl-falsify #:defsuite #:deftest #:expect #:expect-signals)
  (:import-from #:usocket)
  (:import-from #:bhw/http #:*deadline* #:http-request #:fetch)
  (:documentation
   "Tests for bhw/http: what a request sends and how its reply is read, against
a server on localhost, and the deadline."))

(in-package #:bhw/tests/http)

(defsuite http)

(defun response (status body &rest header-lines)
  "The octets of an HTTP/1.1 response with STATUS (\"200 OK\"), HEADER-LINES
and BODY, a string sent as UTF-8."
  (let ((body (flexi-streams:string-to-octets body :external-format :utf-8))
        (crlf (coerce '(#\Return #\Linefeed) 'string)))
    (concatenate '(vector (unsigned-byte 8))
                 (flexi-streams:string-to-octets
                  (format nil "HTTP/1.1 ~A~A~{~A~A~}Content-Length: ~D~A~A"
                          status crlf
                          (loop for line in header-lines collect line collect crlf)
                          (length body) crlf crlf)
                  :external-format :latin-1)
                 body)))

(defun read-request (stream)
  "The HTTP request on STREAM: its head, as a string, and the body its
Content-Length declares, decoded as UTF-8."
  (let ((head (make-array 0 :element-type '(unsigned-byte 8)
                            :adjustable t :fill-pointer 0)))
    (loop until (and (>= (length head) 4)
                     (equalp #(13 10 13 10) (subseq head (- (length head) 4))))
          do (vector-push-extend (read-byte stream) head))
    (let* ((head (flexi-streams:octets-to-string head :external-format :latin-1))
           (length (cl-ppcre:register-groups-bind ((#'parse-integer length))
                       ("(?i)\\r\\nContent-Length: *(\\d+)" head)
                     length))
           (body (make-array (or length 0) :element-type '(unsigned-byte 8))))
      (read-sequence body stream)
      (values head (flexi-streams:octets-to-string body :external-format :utf-8)))))

(defun call-with-server (reply function)
  "Call FUNCTION with the URL of a server on localhost that answers one
request with REPLY, the octets of a response.  Return FUNCTION's values as a
list, and the head and body of the request the server received."
  (let* ((listener (usocket:socket-listen "127.0.0.1" 0
                                          :reuse-address t
                                          :element-type '(unsigned-byte 8)))
         (head nil)
         (body nil)
         (server (bordeaux-threads:make-thread
                  (lambda ()
                    ;; an error here would stop in a debugger nobody reads
                    (ignore-errors
                     (let ((socket (usocket:socket-accept listener)))
                       (unwind-protect
                            (let ((stream (usocket:socket-stream socket)))
                              (setf (values head body) (read-request stream))
                              (write-sequence reply stream)
                              (finish-output stream))
                         (usocket:socket-close socket)))))
                  :name "bhw/tests/http server")))
    (unwind-protect
         (let ((values (multiple-value-list
                        (funcall function
                                 (format nil "http://127.0.0.1:~D/exec"
                                         (usocket:get-local-port listener))))))
           (bordeaux-threads:join-thread server)
           (values values head body))
      (usocket:socket-close listener))))

(deftest a-get (:suite http)
  (multiple-value-bind (values head)
      (call-with-server (response "200 OK" "{\"a\":\"Marín\"}"
                                  "Content-Type: application/json")
                        (lambda (url)
                          (http-request url :parameters '(("sheet" . "Apr 20-26")
                                                          ("who" . "Marín")))))
    (destructuring-bind (body status headers) values
      ;; sends its parameters in the query, as UTF-8, a space as %20
      (expect (eql 0 (search "GET /exec?sheet=Apr%2020-26&who=Mar%C3%ADn HTTP/1.1" head)))
      ;; decodes the reply as UTF-8, whatever its type
      (expect (string= "{\"a\":\"Marín\"}" body))
      (expect (eql 200 status))
      (expect (string= "application/json" (cdr (assoc :content-type headers)))))))

(deftest a-post (:suite http)
  (multiple-value-bind (values head body)
      (call-with-server (response "200 OK" "{\"ok\":true}")
                        (lambda (url)
                          (http-request url :method :post
                                            :content "{\"text\":\"Marín\"}"
                                            :content-type "application/json"
                                            :headers '(("Authorization" . "Bearer x")))))
    (expect (string= "{\"ok\":true}" (first values)))
    (expect (eql 0 (search "POST /exec HTTP/1.1" head)))
    ;; sends its content as UTF-8, with its type and further headers
    (expect (string= "{\"text\":\"Marín\"}" body))
    (expect (search (format nil "~C~CContent-Length: 17~C~C" #\Return #\Linefeed #\Return #\Linefeed)
                    head))
    (expect (search "Content-Type: application/json" head))
    (expect (search "Authorization: Bearer x" head))))

(deftest a-reply-not-followed (:suite http)
  ;; a redirect is the reply when REDIRECT is NIL
  (destructuring-bind (body status headers)
      (call-with-server (response "302 Found" "" "Location: https://example.invalid/r")
                        (lambda (url)
                          (http-request url :method :post :content "{}"
                                            :content-type "application/json"
                                            :redirect nil)))
    (expect (string= "" body))
    (expect (eql 302 status))
    (expect (string= "https://example.invalid/r" (cdr (assoc :location headers)))))
  ;; a status of 400 or more is an error
  (call-with-server (response "404 Not Found" "no")
                    (lambda (url)
                      (expect-signals error (http-request url)))))

(deftest a-fetch (:suite http)
  (multiple-value-bind (values head)
      (call-with-server (response "200 OK" "Marín" "ETag: \"v1\"")
                        (lambda (url)
                          (fetch url :user-agent "agent/1" :headers '(("If-None-Match" . "\"v0\"")))))
    (destructuring-bind (body status headers) values
      ;; the octets, not the text
      (expect (equalp (flexi-streams:string-to-octets "Marín" :external-format :utf-8) body))
      (expect (eql 200 status))
      (expect (string= "\"v1\"" (cdr (assoc :etag headers)))))
    (expect (search "User-Agent: agent/1" head))
    (expect (search "If-None-Match: \"v0\"" head)))
  ;; a 304 has no body
  (expect (equal '(nil 304) (subseq (call-with-server (response "304 Not Modified" "") #'fetch) 0 2)))
  ;; a chunked body
  (expect (equalp #(97 98 99)
                  (first (call-with-server
                          (flexi-streams:string-to-octets
                           (format nil "~{~A~C~C~}"
                                   (loop for line in '("HTTP/1.1 200 OK" "Transfer-Encoding: chunked" ""
                                                       "2" "ab" "1" "c" "0" "")
                                         append (list line #\Return #\Linefeed)))
                           :external-format :latin-1)
                          #'fetch))))
  ;; too long a body, a body cut short and an error are errors
  (loop for (reply . options) in (list (list (response "200 OK" "12345") :max-octets 4)
                                       (list (flexi-streams:string-to-octets
                                              (format nil "HTTP/1.1 200 OK~AContent-Length: 9~:*~A~:*~Aabc"
                                                      (coerce '(#\Return #\Linefeed) 'string))
                                              :external-format :latin-1))
                                       (list (response "503 Service Unavailable" "")))
        do (call-with-server reply
                             (lambda (url)
                               (expect-signals error (apply #'fetch url options))))))

(deftest the-deadline (:suite http)
  ;; A peer that accepts the connection and never answers: the TLS handshake
  ;; waits for a reply that does not come.
  (let ((listener (usocket:socket-listen "127.0.0.1" 0 :reuse-address t))
        (start (get-internal-real-time)))
    (unwind-protect
         (let ((*deadline* 1))
           (expect-signals error
                           (http-request (format nil "https://127.0.0.1:~D/"
                                                 (usocket:get-local-port listener))))
           (expect (< (/ (- (get-internal-real-time) start) internal-time-units-per-second)
                      5)
                   "it ends the request at its deadline"))
      (usocket:socket-close listener))))
