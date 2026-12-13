;;; emagent-acp-rpc.el --- JSON-RPC 2.0 over newline-delimited stdio -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The transport layer of the ACP client: JSON-RPC 2.0, one message per
;; line, in both directions.
;;
;; Hot path, by design:
;;
;;   process filter -> split lines -> `json-parse-string' -> queue
;;   timer          -> drain the queue for at most
;;                     `emagent-acp-drain-budget' seconds -> route
;;
;; The filter does nothing else.  Routing (callbacks, handlers) runs
;; on a timer, so a slow handler never runs inside the filter, and
;; Emacs redisplays and reads input between drains.
;;
;; Incoming requests get a reply function, so a handler can answer
;; later (for example after the user answers a permission prompt).
;; Each request is answered exactly once.
;;
;; A connection has no global state.  Many connections can run at the
;; same time.  The transport is a function, so tests can replace the
;; process.

;;; Code:

(require 'cl-lib)
(require 'emagent-acp-json)

(defgroup emagent-acp nil
  "Agent Client Protocol (ACP) client."
  :group 'tools
  :prefix "emagent-acp-")

(defcustom emagent-acp-drain-budget 0.01
  "Maximum seconds that one drain of the incoming queue may take.
After this time the drain stops and runs again from a timer, so
that Emacs can redisplay and read input.  At least one message is
routed in each drain."
  :type 'number
  :group 'emagent-acp)

(defcustom emagent-acp-shutdown-grace 3
  "Seconds to wait after SIGTERM before the agent process is killed."
  :type 'number
  :group 'emagent-acp)

(defconst emagent-acp-rpc-error-parse -32700 "JSON-RPC parse error.")
(defconst emagent-acp-rpc-error-invalid-request -32600 "JSON-RPC invalid request.")
(defconst emagent-acp-rpc-error-method-not-found -32601 "JSON-RPC method not found.")
(defconst emagent-acp-rpc-error-invalid-params -32602 "JSON-RPC invalid params.")
(defconst emagent-acp-rpc-error-internal -32603 "JSON-RPC internal error.")
(defconst emagent-acp-rpc-error-cancelled -32800 "ACP request cancelled.")
(defconst emagent-acp-rpc-error-auth-required -32000 "ACP authentication required.")
(defconst emagent-acp-rpc-error-not-found -32002 "ACP resource not found.")

(defun emagent-acp-rpc-error (code message &optional data)
  "Return a JSON-RPC error plist with CODE, MESSAGE and optional DATA."
  (append (list :code code :message message) (when data (list :data data))))

(defun emagent-acp-rpc-method-not-found (method)
  "Return the error plist for the unknown METHOD."
  (emagent-acp-rpc-error emagent-acp-rpc-error-method-not-found
                         (format "Method not found: %s" method)))

(define-error 'emagent-acp-rpc-error "ACP JSON-RPC error")

;;;; Connection state

(cl-defstruct (emagent-acp-rpc
               (:constructor emagent-acp-rpc--make)
               (:copier nil))
  "One JSON-RPC peer: an agent process or a test transport."
  (name nil :documentation "Display name, used in logs.")
  (send-function nil :documentation "Function of one string: write a line.")
  (process nil :documentation "The agent process, or nil for a test transport.")
  (owned t :documentation "Non-nil when this peer started PROCESS and may stop it.")
  (next-id 0 :documentation "Next outgoing request id.")
  (pending (make-hash-table :test #'eql)
           :documentation "Outgoing request id -> (METHOD SUCCESS ERROR).")
  (incoming (make-hash-table :test #'equal)
            :documentation "Incoming request id -> t, while not answered.")
  (partial "" :documentation "Received text that has no newline yet.")
  (queue-head nil :documentation "First cons of the incoming queue.")
  (queue-tail nil :documentation "Last cons of the incoming queue.")
  (timer nil :documentation "The drain timer, while one is armed.")
  (request-handler nil
                   :documentation "Function (RPC ID METHOD PARAMS REPLY).")
  (notification-handler nil
                        :documentation "Function (RPC METHOD PARAMS).")
  (error-handler nil
                 :documentation "Function (RPC KIND DATA) for protocol faults.")
  (exit-handler nil :documentation "Function (RPC EVENT) when the peer exits.")
  (log-function nil :documentation "Function (RPC DIRECTION TEXT), or nil.")
  (closed nil :documentation "Non-nil after shutdown or exit.")
  (violations 0 :documentation "Count of protocol faults from the peer."))

;;;; Incoming path

(defun emagent-acp-rpc--enqueue (rpc message)
  "Append MESSAGE to the incoming queue of RPC."
  (let ((cell (list message)))
    (if (emagent-acp-rpc-queue-tail rpc)
        (setcdr (emagent-acp-rpc-queue-tail rpc) cell)
      (setf (emagent-acp-rpc-queue-head rpc) cell))
    (setf (emagent-acp-rpc-queue-tail rpc) cell)))

(defun emagent-acp-rpc--arm (rpc &optional delay)
  "Arm the drain timer of RPC after DELAY seconds, unless it is armed."
  (unless (emagent-acp-rpc-timer rpc)
    (setf (emagent-acp-rpc-timer rpc)
          (run-at-time (or delay 0) nil #'emagent-acp-rpc--drain rpc))))

(defun emagent-acp-rpc-receive (rpc text)
  "Accept TEXT that arrived from the peer of RPC.
TEXT is any part of the stream.  Complete lines are parsed and
queued; the rest waits for more text.  This is the process
filter, so it does the minimum of work."
  (let ((start 0)
        (data (if (string-empty-p (emagent-acp-rpc-partial rpc))
                  text
                (concat (emagent-acp-rpc-partial rpc) text)))
        pos queued)
    (while (setq pos (string-search "\n" data start))
      (when (> pos start)
        (condition-case nil
            (progn
              (emagent-acp-rpc--enqueue
               rpc (emagent-acp-json-parse (substring data start pos)))
              (setq queued t))
          ((json-parse-error json-end-of-file)
           (emagent-acp-rpc--enqueue
            rpc (list :emagent-acp--parse-error (substring data start pos)))
           (setq queued t))))
      (setq start (1+ pos)))
    (setf (emagent-acp-rpc-partial rpc)
          (if (= start 0) data (substring data start)))
    (when queued
      (emagent-acp-rpc--arm rpc))))

(defun emagent-acp-rpc--drain (rpc)
  "Route queued messages of RPC until the time budget is spent."
  (setf (emagent-acp-rpc-timer rpc) nil)
  (if (or inhibit-redisplay inhibit-modification-hooks)
      ;; Inside redisplay or a change hook, handlers must not insert
      ;; text.  Try again shortly.  A zero delay would spin.
      (emagent-acp-rpc--arm rpc 0.05)
    (let ((deadline (+ (float-time) emagent-acp-drain-budget))
          (count 0)
          (more t))
      (unwind-protect
          (while (and more (emagent-acp-rpc-queue-head rpc))
            (let ((message (car (emagent-acp-rpc-queue-head rpc))))
              (setf (emagent-acp-rpc-queue-head rpc)
                    (cdr (emagent-acp-rpc-queue-head rpc)))
              (unless (emagent-acp-rpc-queue-head rpc)
                (setf (emagent-acp-rpc-queue-tail rpc) nil))
              (emagent-acp-rpc--route rpc message)
              (when (zerop (logand (setq count (1+ count)) 15))
                (setq more (< (float-time) deadline)))))
        ;; Also after a non-local exit, so that no message is stuck.
        (when (emagent-acp-rpc-queue-head rpc)
          (emagent-acp-rpc--arm rpc))))))

(defun emagent-acp-rpc-drain-now (rpc)
  "Route all queued messages of RPC now, without a time budget.
For tests and batch use."
  (when (emagent-acp-rpc-timer rpc)
    (cancel-timer (emagent-acp-rpc-timer rpc))
    (setf (emagent-acp-rpc-timer rpc) nil))
  (let ((emagent-acp-drain-budget most-positive-fixnum))
    (while (emagent-acp-rpc-queue-head rpc)
      (emagent-acp-rpc--drain rpc)
      (when (emagent-acp-rpc-timer rpc)
        (cancel-timer (emagent-acp-rpc-timer rpc))
        (setf (emagent-acp-rpc-timer rpc) nil)))))

(defun emagent-acp-rpc--fault (rpc kind data)
  "Record a protocol fault KIND with DATA from the peer of RPC."
  (cl-incf (emagent-acp-rpc-violations rpc))
  (emagent-acp-rpc--log rpc 'fault (format "%s: %S" kind data))
  (when-let* ((handler (emagent-acp-rpc-error-handler rpc)))
    (emagent-acp-rpc--call rpc handler rpc kind data)))

(defun emagent-acp-rpc--call (rpc function &rest args)
  "Call FUNCTION with ARGS; record an error in it as a fault of RPC.
A handler error must not stop the drain."
  (condition-case-unless-debug err
      (apply function args)
    (error
     (emagent-acp-rpc--log rpc 'fault (format "handler error: %S" err))
     nil)))

(defun emagent-acp-rpc--route (rpc message)
  "Route one parsed MESSAGE of RPC."
  (if (or (not (listp message)) (null message))
      (emagent-acp-rpc--fault rpc 'not-an-object message)
    (emagent-acp-rpc--route-object rpc message)))

(defun emagent-acp-rpc--route-object (rpc message)
  "Route one parsed MESSAGE of RPC, which is a JSON object."
  (let ((method (plist-get message :method))
        (id (plist-get message :id)))
    (cond
     ((plist-member message :emagent-acp--parse-error)
      (emagent-acp-rpc--fault rpc 'parse-error
                              (plist-get message :emagent-acp--parse-error)))
     ;; A request from the peer.
     ((and (stringp method) (plist-member message :id))
      (if (or (stringp id) (integerp id))
          (emagent-acp-rpc--incoming-request
           rpc id method (plist-get message :params))
        (emagent-acp-rpc--fault rpc 'bad-request-id message)))
     ;; A notification from the peer.
     ((stringp method)
      (if-let* ((handler (emagent-acp-rpc-notification-handler rpc)))
          (emagent-acp-rpc--call rpc handler rpc method
                                 (plist-get message :params))))
     ;; A response to one of our requests.
     ((or (plist-member message :result) (plist-member message :error))
      (emagent-acp-rpc--response rpc id message))
     (t
      (emagent-acp-rpc--fault rpc 'unknown-message message)))))

(defun emagent-acp-rpc--response (rpc id message)
  "Deliver the response MESSAGE with ID to its waiting request of RPC."
  (let ((entry (and (integerp id) (gethash id (emagent-acp-rpc-pending rpc)))))
    (if (not entry)
        (emagent-acp-rpc--fault rpc 'unknown-response-id id)
      (remhash id (emagent-acp-rpc-pending rpc))
      (if (plist-member message :error)
          (when-let* ((on-error (nth 2 entry)))
            (emagent-acp-rpc--call rpc on-error (plist-get message :error)))
        (when-let* ((on-success (nth 1 entry)))
          (emagent-acp-rpc--call rpc on-success
                                 (plist-get message :result)))))))

(defun emagent-acp-rpc--incoming-request (rpc id method params)
  "Dispatch the incoming request ID for METHOD with PARAMS on RPC."
  (puthash id t (emagent-acp-rpc-incoming rpc))
  (let ((handler (emagent-acp-rpc-request-handler rpc))
        (reply (emagent-acp-rpc--make-reply rpc id)))
    (if (not handler)
        (funcall reply :error (emagent-acp-rpc-method-not-found method))
      (condition-case-unless-debug err
          (funcall handler rpc id method params reply)
        (error
         (when (gethash id (emagent-acp-rpc-incoming rpc))
           (funcall reply :error
                    (emagent-acp-rpc-error
                     emagent-acp-rpc-error-internal
                     (format "Internal error: %s" (error-message-string err))))))))))

(defun emagent-acp-rpc--make-reply (rpc id)
  "Return the function that answers the incoming request ID of RPC.
Call it as (REPLY :result RESULT) or (REPLY :error ERROR).  ERROR
is a plist with `:code' and `:message'.  A second call does
nothing and returns nil; the first call returns t."
  (lambda (kind value)
    (when (gethash id (emagent-acp-rpc-incoming rpc))
      (remhash id (emagent-acp-rpc-incoming rpc))
      (emagent-acp-rpc--write
       rpc (if (eq kind :error)
               (list :jsonrpc "2.0" :id id :error value)
             (list :jsonrpc "2.0" :id id :result value)))
      t)))

;;;; Outgoing path

(defun emagent-acp-rpc--write (rpc message)
  "Serialize MESSAGE and send it to the peer of RPC.
Return nil when the connection is closed."
  (unless (emagent-acp-rpc-closed rpc)
    (let ((line (emagent-acp-json-serialize message)))
      (emagent-acp-rpc--log rpc 'out line)
      (funcall (emagent-acp-rpc-send-function rpc) (concat line "\n"))
      t)))

(cl-defun emagent-acp-rpc-request (rpc method params
                                       &key on-success on-error)
  "Send the request METHOD with PARAMS to the peer of RPC.
ON-SUCCESS is called with the result.  ON-ERROR is called with
the error plist (`:code', `:message', `:data').  Both are called
from the drain timer.  Return the request id."
  (let ((id (emagent-acp-rpc-next-id rpc)))
    (setf (emagent-acp-rpc-next-id rpc) (1+ id))
    (if (emagent-acp-rpc-closed rpc)
        (when on-error
          (run-at-time 0 nil on-error
                       (emagent-acp-rpc-error emagent-acp-rpc-error-internal
                                              "Connection closed")))
      (puthash id (list method on-success on-error)
               (emagent-acp-rpc-pending rpc))
      (emagent-acp-rpc--write
       rpc (if params
               (list :jsonrpc "2.0" :id id :method method :params params)
             (list :jsonrpc "2.0" :id id :method method))))
    id))

(defun emagent-acp-rpc-notify (rpc method params)
  "Send the notification METHOD with PARAMS to the peer of RPC."
  (emagent-acp-rpc--write
   rpc (if params
           (list :jsonrpc "2.0" :method method :params params)
         (list :jsonrpc "2.0" :method method))))

(defun emagent-acp-rpc-cancel-request (rpc id)
  "Ask the peer of RPC to cancel our request ID with `$/cancel_request'.
The request stays pending until the peer answers it."
  (when (gethash id (emagent-acp-rpc-pending rpc))
    (emagent-acp-rpc-notify rpc "$/cancel_request" (list :requestId id))))

(defun emagent-acp-rpc-request-sync (rpc method params &optional timeout)
  "Send METHOD with PARAMS on RPC and wait for the result.
Wait at most TIMEOUT seconds (default 30).  Return the result, or
signal `emagent-acp-rpc-error' with the error plist.  For tests and
batch use only: it blocks Emacs."
  (let* ((done nil) result failure
         (deadline (+ (float-time) (or timeout 30))))
    (emagent-acp-rpc-request
     rpc method params
     :on-success (lambda (r) (setq done t result r))
     :on-error (lambda (e) (setq done t failure e)))
    (while (and (not done) (< (float-time) deadline))
      (if-let* ((process (emagent-acp-rpc-process rpc)))
          (if (process-live-p process)
              (accept-process-output process 0.05)
            (setq deadline 0))
        (emagent-acp-rpc-drain-now rpc))
      (emagent-acp-rpc-drain-now rpc))
    (cond (failure (signal 'emagent-acp-rpc-error (list failure)))
          (done result)
          (t (signal 'emagent-acp-rpc-error
                     (list (emagent-acp-rpc-error emagent-acp-rpc-error-internal
                                                  "Timeout or exit")))))))

;;;; Lifecycle

(defun emagent-acp-rpc--fail-pending (rpc message)
  "Fail every pending request of RPC with MESSAGE."
  (let ((entries nil))
    (maphash (lambda (_id entry) (push entry entries))
             (emagent-acp-rpc-pending rpc))
    (clrhash (emagent-acp-rpc-pending rpc))
    (dolist (entry entries)
      (when-let* ((on-error (nth 2 entry)))
        (emagent-acp-rpc--call rpc on-error
                               (emagent-acp-rpc-error
                                emagent-acp-rpc-error-internal message))))))

(defun emagent-acp-rpc--closed (rpc event)
  "Mark RPC closed because of EVENT, and release its waiters."
  (unless (emagent-acp-rpc-closed rpc)
    ;; Route what arrived before the exit, so no response is lost.
    (emagent-acp-rpc-drain-now rpc)
    (setf (emagent-acp-rpc-closed rpc) t)
    (clrhash (emagent-acp-rpc-incoming rpc))
    (emagent-acp-rpc--fail-pending rpc (format "Agent exited: %s" event))
    (when-let* ((handler (emagent-acp-rpc-exit-handler rpc)))
      (emagent-acp-rpc--call rpc handler rpc event))))

(cl-defun emagent-acp-rpc-make (&key name send-function request-handler
                                     notification-handler error-handler
                                     exit-handler log-function)
  "Return a JSON-RPC peer that writes lines with SEND-FUNCTION.
This is the transport for tests: feed incoming text with
`emagent-acp-rpc-receive'.  NAME, REQUEST-HANDLER,
NOTIFICATION-HANDLER, ERROR-HANDLER, EXIT-HANDLER and LOG-FUNCTION
are as in the slots of `emagent-acp-rpc'."
  (emagent-acp-rpc--make
   :name (or name "test") :send-function send-function
   :request-handler request-handler
   :notification-handler notification-handler
   :error-handler error-handler :exit-handler exit-handler
   :log-function log-function))

(defun emagent-acp-rpc--stderr-pipe (rpc program handler)
  "Return the stderr pipe for PROGRAM on RPC, with line callback HANDLER."
  (let ((partial ""))
    (make-pipe-process
     :name (format "emagent-acp-stderr<%s>" program)
     :noquery t :coding 'utf-8-unix
     :filter
     (if handler
         (lambda (_process text)
           (let ((data (concat partial text)) (start 0) pos)
             (while (setq pos (string-search "\n" data start))
               (emagent-acp-rpc--call rpc handler (substring data start pos))
               (setq start (1+ pos)))
             (setq partial (substring data start))))
       #'ignore)
     :sentinel
     (lambda (process _event)
       (unless (or (process-live-p process) (string-empty-p partial))
         (let ((line partial))
           (setq partial "")
           (emagent-acp-rpc--call rpc handler line)))))))

(cl-defun emagent-acp-rpc-start (&key name command directory environment
                                      request-handler notification-handler
                                      error-handler exit-handler
                                      stderr-function log-function)
  "Start the agent COMMAND (a list of strings) and connect to it.
NAME is the display name (default: the program name).
DIRECTORY is the working directory (default `default-directory').
ENVIRONMENT is a list of \"VAR=VALUE\" strings added to the
environment, or a function of no arguments that returns that list;
it is called once, when the agent starts, so a caller can look the
values up then instead of storing secrets in the agent registry.
STDERR-FUNCTION is called with each line of standard error,
including an unterminated line when the stderr pipe closes.
The other keys are as in `emagent-acp-rpc-make'.
Return the `emagent-acp-rpc' object."
  (let* ((rpc (emagent-acp-rpc-make
               :name (or name (car command))
               :request-handler request-handler
               :notification-handler notification-handler
               :error-handler error-handler :exit-handler exit-handler
               :log-function log-function))
         (default-directory (file-name-as-directory
                             (expand-file-name
                              (or directory default-directory))))
         (environment (if (functionp environment) (funcall environment) environment))
         (process-environment (append environment process-environment))
         (stderr (emagent-acp-rpc--stderr-pipe rpc (car command) stderr-function))
         process)
    (unwind-protect
        (setq process
              (make-process
               :name (format "emagent-acp<%s>" (car command))
               :command command
               :connection-type 'pipe
               :coding 'utf-8-unix
               :noquery t
               :stderr stderr
               :filter (emagent-acp-rpc--filter rpc)
               :sentinel (emagent-acp-rpc--sentinel rpc stderr)))
      (unless process
        (delete-process stderr)))
    (emagent-acp-rpc--bind rpc process)
    rpc))

(defun emagent-acp-rpc--filter (rpc)
  "Return the process filter that feeds RPC and logs what arrives."
  (lambda (_process text)
    (emagent-acp-rpc--log rpc 'in text)
    (emagent-acp-rpc-receive rpc text)))

(defun emagent-acp-rpc-feed (rpc text)
  "Feed TEXT from the peer's output into RPC, as a process filter does.
An attached peer (`emagent-acp-rpc-attach') has a filter that
belongs to whoever started its process; the caller passes each
chunk it reads here instead."
  (emagent-acp-rpc--log rpc 'in text)
  (emagent-acp-rpc-receive rpc text))

(defun emagent-acp-rpc--sentinel (rpc stderr)
  "Return the process sentinel that closes RPC, letting STDERR drain first."
  (lambda (process event)
    (unless (process-live-p process)
      ;; Let the stderr pipe deliver its remaining output.  A descendant
      ;; may hold it open after the agent exits.
      (when (process-live-p stderr)
        (run-at-time emagent-acp-shutdown-grace nil
                     (lambda ()
                       (when (process-live-p stderr)
                         (delete-process stderr)))))
      (emagent-acp-rpc--closed rpc (string-trim event)))))

(defun emagent-acp-rpc--bind (rpc process)
  "Make RPC write to and read from PROCESS."
  (setf (emagent-acp-rpc-process rpc) process
        (emagent-acp-rpc-send-function rpc)
        (lambda (line) (process-send-string process line)))
  rpc)

(cl-defun emagent-acp-rpc-attach (&key name process request-handler
                                       notification-handler error-handler
                                       exit-handler log-function)
  "Speak ACP over PROCESS, an agent that another program started.
Use this when the agent's PTY and lifetime belong to someone else,
such as a terminal that a terminal multiplexer runs: the caller
keeps the process, and RPC only reads from and writes to it.
NAME is the display name (default: the process name).
The other keys are as in `emagent-acp-rpc-make'.
Return the `emagent-acp-rpc' object."
  (let ((rpc (emagent-acp-rpc-make
              :name (or name (process-name process))
              :request-handler request-handler
              :notification-handler notification-handler
              :error-handler error-handler :exit-handler exit-handler
              :log-function log-function)))
    ;; Neither the filter nor the sentinel is replaced, and the process is
    ;; not killed: the caller owns them.  Only the channel to it is ours.
    (emagent-acp-rpc--bind rpc process)
    (setf (emagent-acp-rpc-owned rpc) nil)
    rpc))

(defun emagent-acp-rpc-live-p (rpc)
  "Return non-nil when RPC is open."
  (and (not (emagent-acp-rpc-closed rpc))
       (or (null (emagent-acp-rpc-process rpc))
           (process-live-p (emagent-acp-rpc-process rpc)))))

(defun emagent-acp-rpc-shutdown (rpc)
  "Close RPC: close the agent's stdin, then stop its process group.
The agent gets SIGTERM, then SIGKILL after
`emagent-acp-shutdown-grace' seconds.  Safe to call twice.
A process that `emagent-acp-rpc-attach' took over is left
running: its owner decides when it ends."
  (let ((process (emagent-acp-rpc-process rpc))
        (owned (emagent-acp-rpc-owned rpc)))
    (emagent-acp-rpc--closed rpc "shutdown")
    (when (and owned process (process-live-p process))
      (ignore-errors (process-send-eof process))
      (let ((pid (process-id process)))
        ;; A negative pid signals the whole process group, so the
        ;; commands that the agent started stop too.
        (ignore-errors (signal-process (- pid) 'SIGTERM))
        (run-at-time emagent-acp-shutdown-grace nil
                     (lambda ()
                       (when (process-live-p process)
                         (ignore-errors (signal-process (- pid) 'SIGKILL))
                         (delete-process process))))))))

;;;; Log

(defun emagent-acp-rpc--log (rpc direction text)
  "Pass TEXT with DIRECTION to the log function of RPC, if any."
  (when-let* ((log (emagent-acp-rpc-log-function rpc)))
    (funcall log rpc direction text)))

(provide 'emagent-acp-rpc)

;;; emagent-acp-rpc.el ends here
