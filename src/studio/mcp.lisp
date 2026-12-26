(defpackage #:lisp-graphics/studio/mcp
  (:use #:cl #:lisp-graphics/scene)
  (:local-nicknames (#:json #:com.inuoe.jzon) (#:c #:lisp-graphics/studio/core)
                    (#:tools #:lisp-graphics/studio/tools))
  (:documentation "Local newline-delimited JSON-RPC server for trusted Studio clients.")
  (:export #:serve))
(in-package #:lisp-graphics/studio/mcp)

(defparameter *versions* '("2025-11-25" "2025-06-18"))

(defun reply (id result)
  (object "jsonrpc" "2.0" "id" id "result" result))

(defun failure (id code message)
  (object "jsonrpc" "2.0" "id" id "error" (object "code" code "message" message)))

(defun content (data &optional error-p)
  (let ((text (json:stringify data)))
    (when (> (length text) 65536)
      (return-from content (content (object "code" "result-limit" "message" "Narrow the query.") t)))
    (object "isError" error-p "structuredContent" data
            "content" (vector (object "type" "text" "text" text)))))

(defun call-tool (session params)
  (handler-case
      (multiple-value-bind (data png)
          (tools:invoke session (field params "name") (field params "arguments" (object)))
        (let ((result (content data)))
          (when png
            (check-type png (vector (unsigned-byte 8)))
            (assert (<= (length png) 4194304))
            (setf (gethash "content" result)
                  (vector (aref (field result "content") 0)
                          (object "type" "image" "mimeType" "image/png"
                                  "data" (lisp-graphics/wire/blob:base64 png)))))
          result))
    (c:operation-error (e) (content (c:error-data e) t))
    (error () (content (object "code" "invalid-request" "message" "Check the tool inputs and draft state.") t))))

(defun dispatch (session request phase)
  (unless (and (hash-table-p request) (equal (field request "jsonrpc") "2.0")
               (stringp (field request "method")))
    (return-from dispatch (failure 'null -32600 "Invalid Request")))
  (let* ((id (field request "id")) (method (field request "method"))
         (params (field request "params" (object))))
    (cond
      ((not (nth-value 1 (field request "id")))
       (when (and (eq (car phase) :negotiated) (equal method "notifications/initialized"))
         (setf (car phase) :ready))
       nil)
      ((not (or (integerp id) (stringp id))) (failure 'null -32600 "Invalid request ID"))
      ((not (hash-table-p params)) (failure id -32602 "Expected parameters object"))
      ((equal method "ping") (reply id (object)))
      ((and (equal method "initialize") (eq (car phase) :new))
       (let ((version (field params "protocolVersion")))
         (unless (stringp version) (return-from dispatch (failure id -32602 "Missing protocolVersion")))
         (setf (car phase) :negotiated)
         (reply id (object "protocolVersion" (if (member version *versions* :test #'equal) version (first *versions*))
                           "capabilities" (object "tools" (object))
                           "serverInfo" (object "name" "lge-studio" "version" "1.0")
                           "instructions" "Start with describe_session, or with list_documents when that is offered. Your work stays separate until a person has reviewed it."))))
      ((not (eq (car phase) :ready)) (failure id -32002 "Initialize the client first"))
      ((equal method "tools/list") (reply id (tools:catalogue-for session)))
      ((equal method "tools/call")
       (if (stringp (field params "name")) (reply id (call-tool session params))
           (failure id -32602 "Expected a tool name")))
      (t (failure id -32601 "Method not found")))))

(defun read-packet (in)
  (let ((buf (make-string-output-stream)) (bytes 0))
    (loop for ch = (read-char in nil) do
      (when (or (null ch) (char= ch #\Newline))
        (return (cond ((and (null ch) (zerop bytes)) nil)
                      ((> bytes 65536) :large)
                      (t (get-output-stream-string buf)))))
      (incf bytes (cond ((char< ch (code-char 128)) 1) ((< (char-code ch) 2048) 2)
                        ((< (char-code ch) 65536) 3) (t 4)))
      (when (<= bytes 65536) (write-char ch buf)))))

(defun process-packet (session packet phase)
  (if (eq packet :large)
      (failure 'null -32600 "Request exceeds 65536 bytes")
      (let ((request (handler-case (json:parse packet)
                       (error () (return-from process-packet (failure 'null -32700 "Parse error"))))))
        (handler-case (dispatch session request phase)
          (error () (failure (if (hash-table-p request) (field request "id" 'null) 'null)
                             -32001 "Session unavailable"))))))

(defun serve (session &key (input *standard-input*) (output *standard-output*))
  "Serve MCP on INPUT and OUTPUT until EOF. All logging uses stderr.
A disconnect leaves the store, completed evidence and drafts intact."
  (let ((*standard-output* *error-output*) (*trace-output* *error-output*) (phase (list :new)))
    (loop for packet = (read-packet input) while packet
          for response = (process-packet session packet phase)
          when response do
            (write-line (json:stringify response) output)
            (finish-output output))))
