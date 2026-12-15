;;; emagent-acp-client.el --- Agent Client Protocol (ACP) client -*- lexical-binding: t; -*-

;; Author: hsaliak
;; Version: 0.1.0
;; URL: https://github.com/hsaliak/emagent
;; Keywords: tools, processes
;; Package-Requires: ((emacs "29.1"))
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A client for the Agent Client Protocol, version 1.  It has no UI.
;;
;; A connection is one agent process.  A connection holds many
;; sessions.  Many connections can run at the same time.  There is no
;; global current connection or session: every function takes the
;; object it works on, and every callback receives it.
;;
;;   (emagent-acp-connect :command '("agent" "acp") ...)  -> connection
;;   (emagent-acp-session-new conn DIR :on-success FN)     -> session
;;   (emagent-acp-prompt session blocks :on-done FN)
;;   (emagent-acp-cancel session)
;;
;; Views subscribe to a session with `emagent-acp-session-subscribe'.
;; The client calls each subscriber with (SESSION CHANGE) after it
;; applies an update to the session model.
;;
;; Requests from the agent go to the connection handlers:
;;
;;   :permission  (SESSION PARAMS RESPOND)  RESPOND takes an optionId
;;                                          or nil for "cancelled"
;;   :request     (CONNECTION METHOD PARAMS REPLY), for fs/* and
;;                terminal/* providers
;;
;; The client follows docs/CONFORMANCE.org: it reads only the fields of
;; the ACP v1 schema, it advertises only what it implements, and it
;; calls only what the agent advertised.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'emagent-acp-json)
(require 'emagent-acp-path)
(require 'emagent-acp-rpc)
(require 'emagent-acp-session)

(defconst emagent-acp-protocol-version 1
  "The ACP protocol version that this client implements.")

(defconst emagent-acp-client-version "0.1.0"
  "The version of emagent-acp-client.")

(define-error 'emagent-acp-unsupported "The agent does not support this")
(define-error 'emagent-acp-invalid-path "Path is not on the agent host")

;;;; Connection

(cl-defstruct (emagent-acp-connection
               (:constructor emagent-acp-connection--make)
               (:copier nil))
  "One ACP agent connection."
  (name nil :documentation "Display name.")
  (remote nil :documentation "TRAMP prefix of the host, or nil when local.")
  (rpc nil :documentation "The `emagent-acp-rpc' transport.")
  (state 'starting
         :documentation "One of `starting', `ready', `failed', `closed'.")
  (agent-capabilities nil :documentation "agentCapabilities from initialize.")
  (agent-info nil :documentation "agentInfo from initialize.")
  (auth-methods nil :documentation "authMethods from initialize (vector).")
  (sessions (make-hash-table :test #'equal)
            :documentation "sessionId -> `emagent-acp-session'.")
  (handlers nil :documentation "Plist of handler functions.")
  (error nil :documentation "Why the connection failed, or nil.")
  (plist nil :documentation "Free slot for the UI and orchestration."))

(defun emagent-acp-connection-violations (connection)
  "Return the count of protocol faults seen on CONNECTION."
  (emagent-acp-rpc-violations (emagent-acp-connection-rpc connection)))

(defun emagent-acp-connection-live-p (connection)
  "Return non-nil when CONNECTION is ready or starting."
  (and (memq (emagent-acp-connection-state connection) '(starting ready))
       (emagent-acp-rpc-live-p (emagent-acp-connection-rpc connection))))

(defun emagent-acp-connection-session-list (connection)
  "Return the live sessions of CONNECTION."
  (let ((sessions nil))
    (maphash (lambda (_id session) (push session sessions))
             (emagent-acp-connection-sessions connection))
    sessions))

(defun emagent-acp--handler (connection key)
  "Return the handler KEY of CONNECTION, or nil."
  (plist-get (emagent-acp-connection-handlers connection) key))

;;;; Capabilities

(defun emagent-acp-agent-capability (connection &rest path)
  "Return the agent capability at PATH on CONNECTION, or nil.
PATH is a list of keywords into agentCapabilities, for example
`:sessionCapabilities' `:list'.  An empty object {} is a present
capability, so this returns t for it."
  (let ((object (emagent-acp-connection-agent-capabilities connection)))
    (while (and path (consp object))
      (let ((key (pop path)))
        (setq object (if (plist-member object key)
                         (or (emagent-acp-json-value (plist-get object key))
                             (and (null (plist-get object key)) 'empty))
                       nil))))
    (cond (path nil)
          ((eq object 'empty) t)
          ((eq object :false) nil)
          (t object))))

(defun emagent-acp--require (connection what &rest path)
  "Signal `emagent-acp-unsupported' for WHAT unless PATH is advertised.
PATH is as in `emagent-acp-agent-capability' on CONNECTION."
  (unless (apply #'emagent-acp-agent-capability connection path)
    (signal 'emagent-acp-unsupported (list what))))

(defun emagent-acp-client-capabilities (handlers)
  "Return the clientCapabilities that HANDLERS can serve.
Only implemented features are advertised (docs/CONFORMANCE.org)."
  (let ((caps nil))
    (when (plist-get handlers :fs-read) (setq caps (plist-put caps :readTextFile t)))
    (when (plist-get handlers :fs-write) (setq caps (plist-put caps :writeTextFile t)))
    (append (when caps (list :fs caps))
            (when (plist-get handlers :terminal) (list :terminal t))
            ;; The reducer and views handle boolean config options.
            (list :session (list :configOptions (list :boolean nil))))))

;;;; Connect

(cl-defun emagent-acp-connect (&key name command directory environment
                                    rpc on-ready on-error on-exit
                                    permission-handler request-handlers
                                    stderr-function log-function)
  "Start the agent COMMAND and initialize an ACP connection.
NAME is the display name.  COMMAND is a list of strings.
DIRECTORY and ENVIRONMENT are as in
`emagent-acp-rpc-start'.  Instead of COMMAND, RPC may be an
`emagent-acp-rpc' object (for tests).

ON-READY is called with the connection when `initialize' succeeds.
ON-ERROR is called with the connection and an error plist when it
fails.  ON-EXIT is called with the connection and the event when the
agent exits.

PERMISSION-HANDLER is a function (SESSION PARAMS RESPOND) that asks
the user.  RESPOND takes an optionId string, or nil for the
\"cancelled\" outcome.  Without it, every request is cancelled.

REQUEST-HANDLERS is a plist of providers: `:fs-read', `:fs-write'
and `:terminal' are functions (CONNECTION METHOD PARAMS REPLY), as
in `emagent-acp-rpc'.  Their presence decides what we advertise.

STDERR-FUNCTION and LOG-FUNCTION are passed to the transport.
Return the connection at once; it is `starting' until ON-READY."
  (let* ((directory (file-name-as-directory
                     (expand-file-name (or directory default-directory))))
         (remote (emagent-acp-path-remote directory))
         (connection (emagent-acp-connection--make
                      :name (or name (car command))
                      :remote remote
                      :handlers (append (list :permission permission-handler
                                              :on-exit on-exit)
                                        request-handlers)))
         (callbacks
          (list :request-handler
                (lambda (_rpc _id method params reply)
                  (emagent-acp--incoming-request connection method params reply))
                :notification-handler
                (lambda (_rpc method params)
                  (emagent-acp--notification connection method params))
                :exit-handler
                (lambda (_rpc event) (emagent-acp--exited connection event))
                :log-function log-function)))
    (setf (emagent-acp-connection-rpc connection)
          (if rpc
              (progn
                (setf (emagent-acp-rpc-request-handler rpc) (plist-get callbacks :request-handler)
                      (emagent-acp-rpc-notification-handler rpc) (plist-get callbacks :notification-handler)
                      (emagent-acp-rpc-exit-handler rpc) (plist-get callbacks :exit-handler))
                (when log-function (setf (emagent-acp-rpc-log-function rpc) log-function))
                rpc)
            (apply #'emagent-acp-rpc-start
                   :name name :command command :directory directory
                   :environment environment :stderr-function stderr-function
                   callbacks)))
    (emagent-acp--initialize connection on-ready on-error)
    connection))

(defun emagent-acp--initialize (connection on-ready on-error)
  "Send `initialize' on CONNECTION, then call ON-READY or ON-ERROR."
  (let ((caps (emagent-acp-client-capabilities
               (emagent-acp-connection-handlers connection))))
    (emagent-acp-rpc-request
     (emagent-acp-connection-rpc connection) "initialize"
     (list :protocolVersion emagent-acp-protocol-version
           :clientCapabilities caps
           :clientInfo (list :name "emagent-acp-client" :title "Emacs"
                             :version emagent-acp-client-version))
     :on-success
     (lambda (result)
       (let ((version (plist-get result :protocolVersion)))
         (if (not (eql version emagent-acp-protocol-version))
             (emagent-acp--fail
              connection on-error
              (emagent-acp-rpc-error
               emagent-acp-rpc-error-invalid-request
               (format "Unsupported ACP protocol version: %S" version)))
           (setf (emagent-acp-connection-agent-capabilities connection)
                 (emagent-acp-json-value (plist-get result :agentCapabilities))
                 (emagent-acp-connection-agent-info connection)
                 (emagent-acp-json-value (plist-get result :agentInfo))
                 (emagent-acp-connection-auth-methods connection)
                 (emagent-acp-json-value (plist-get result :authMethods))
                 (emagent-acp-connection-state connection) 'ready)
           (when on-ready (funcall on-ready connection)))))
     :on-error (lambda (err) (emagent-acp--fail connection on-error err)))))

(defun emagent-acp--fail (connection on-error err)
  "Mark CONNECTION failed with ERR and call ON-ERROR, then close it.
ON-ERROR goes first: closing runs the exit handler, and the caller
must hear what the agent said, not the \"shutdown\" that follows."
  (setf (emagent-acp-connection-state connection) 'failed
        (emagent-acp-connection-error connection) err)
  (when on-error (funcall on-error connection err))
  (emagent-acp-rpc-shutdown (emagent-acp-connection-rpc connection)))

(defun emagent-acp--mark-closed (connection)
  "Mark CONNECTION closed, unless it already failed."
  (unless (eq (emagent-acp-connection-state connection) 'failed)
    (setf (emagent-acp-connection-state connection) 'closed)))

(defun emagent-acp-disconnect (connection)
  "Close CONNECTION and stop its agent process."
  (emagent-acp--mark-closed connection)
  (emagent-acp-rpc-shutdown (emagent-acp-connection-rpc connection)))

(defun emagent-acp--exited (connection event)
  "Handle the exit EVENT of the agent of CONNECTION."
  (emagent-acp--mark-closed connection)
  (dolist (session (emagent-acp-connection-session-list connection))
    (emagent-acp--cancel-permissions session)
    (setf (emagent-acp-session-state session) 'closed)
    (emagent-acp--notify session (list :type 'state)))
  (when-let* ((on-exit (emagent-acp--handler connection :on-exit)))
    (funcall on-exit connection event)))

(cl-defun emagent-acp-authenticate (connection method-id &key on-success on-error)
  "Authenticate CONNECTION with the advertised auth METHOD-ID.
Call ON-SUCCESS with no argument, or ON-ERROR with the error."
  (unless (seq-find (lambda (m) (equal (plist-get m :id) method-id))
                    (emagent-acp-connection-auth-methods connection))
    (signal 'emagent-acp-unsupported (list "authMethod" method-id)))
  (emagent-acp-rpc-request
   (emagent-acp-connection-rpc connection) "authenticate"
   (list :methodId method-id)
   :on-success (lambda (_) (when on-success (funcall on-success)))
   :on-error on-error))

;;;; Notifications and requests from the agent

(defun emagent-acp--notification (connection method params)
  "Handle the notification METHOD with PARAMS on CONNECTION.
Only `session/update' is defined for a client; others are ignored."
  (when (equal method "session/update")
    (let ((session (gethash (plist-get params :sessionId)
                            (emagent-acp-connection-sessions connection)))
          (update (plist-get params :update)))
      (if (and session (consp update))
          (when-let* ((change (emagent-acp-session-apply session update)))
            (emagent-acp--notify session change))
        (emagent-acp-rpc--fault (emagent-acp-connection-rpc connection)
                                'unknown-session params)))))

(defun emagent-acp--incoming-request (connection method params reply)
  "Dispatch the agent request METHOD with PARAMS on CONNECTION.
REPLY is the reply function of `emagent-acp-rpc'."
  (let ((handler
         (pcase method
           ("session/request_permission" #'emagent-acp--permission-request)
           ("fs/read_text_file" (emagent-acp--handler connection :fs-read))
           ("fs/write_text_file" (emagent-acp--handler connection :fs-write))
           ((pred (string-prefix-p "terminal/"))
            (emagent-acp--handler connection :terminal)))))
    (if handler
        (funcall handler connection method params reply)
      (funcall reply :error (emagent-acp-rpc-method-not-found method)))))

(defun emagent-acp--permission-request (connection _method params reply)
  "Handle `session/request_permission' PARAMS on CONNECTION with REPLY."
  (let ((session (gethash (plist-get params :sessionId)
                          (emagent-acp-connection-sessions connection)))
        (handler (emagent-acp--handler connection :permission)))
    (if (not session)
        (funcall reply :error
                 (emagent-acp-rpc-error
                  emagent-acp-rpc-error-not-found "Unknown session"
                  (list :sessionId (plist-get params :sessionId))))
      (let* ((options (plist-get params :options))
             (entry (list :params params))
             (respond
              (lambda (option-id)
                (when (memq entry (emagent-acp-session-pending-permissions session))
                  (setf (emagent-acp-session-pending-permissions session)
                        (delq entry (emagent-acp-session-pending-permissions session)))
                  (emagent-acp--notify session (list :type 'permission-done
                                                     :params params))
                  (funcall reply :result
                           (list :outcome
                                 (if (and option-id
                                          (seq-find (lambda (o)
                                                      (equal (plist-get o :optionId)
                                                             option-id))
                                                    options))
                                     (list :outcome "selected" :optionId option-id)
                                   (list :outcome "cancelled"))))))))
        (setq entry (plist-put entry :respond respond))
        (push entry (emagent-acp-session-pending-permissions session))
        ;; The tool call in the request is a ToolCallUpdate: apply it.
        (when-let* ((tool (plist-get params :toolCall))
                    (change (and (consp tool)
                                 (emagent-acp-session-apply
                                  session (plist-put (copy-sequence tool)
                                                     :sessionUpdate "tool_call_update")))))
          (emagent-acp--notify session change))
        (emagent-acp--notify session (list :type 'permission :params params))
        (if (and handler (memq (emagent-acp-session-state session)
                               '(idle prompting)))
            (funcall handler session params respond)
          (funcall respond nil))))))

(defun emagent-acp--cancel-permissions (session)
  "Answer every open permission request of SESSION with cancelled."
  (dolist (entry (emagent-acp-session-pending-permissions session))
    (funcall (plist-get entry :respond) nil)))

;;;; Subscribers

(defun emagent-acp-session-subscribe (session function)
  "Call FUNCTION with (SESSION CHANGE) after each change of SESSION."
  (cl-pushnew function (emagent-acp-session-subscribers session)))

(defun emagent-acp-session-unsubscribe (session function)
  "Remove FUNCTION from the subscribers of SESSION."
  (setf (emagent-acp-session-subscribers session)
        (delq function (emagent-acp-session-subscribers session))))

(defun emagent-acp--notify (session change)
  "Call the subscribers of SESSION with CHANGE.
An error in one subscriber does not stop the others."
  (dolist (function (emagent-acp-session-subscribers session))
    (condition-case-unless-debug err
        (funcall function session change)
      (error (message "emagent-acp: subscriber error: %S" err)))))

;;;; Sessions

(defun emagent-acp--absolute-directory (directory)
  "Return DIRECTORY as an absolute path without a trailing slash."
  (directory-file-name (expand-file-name directory)))

(defun emagent-acp--require-host (connection path)
  "Signal `emagent-acp-invalid-path' unless PATH is on the host of CONNECTION."
  (unless (equal (emagent-acp-connection-remote connection)
                 (emagent-acp-path-remote path))
    (signal 'emagent-acp-invalid-path
            (list (format "%s is not on the host of %s"
                          path (emagent-acp-connection-name connection))))))

(defun emagent-acp--agent-path (connection path)
  "Return the absolute Emacs path PATH as the agent of CONNECTION sees it."
  (let ((absolute (emagent-acp--absolute-directory path)))
    (emagent-acp--require-host connection absolute)
    (emagent-acp-path-agent (emagent-acp-connection-remote connection)
                            absolute)))

(defun emagent-acp--session-params (connection cwd additional mcp-servers system-prompt)
  "Return the common lifecycle params for CONNECTION.
CWD, ADDITIONAL, MCP-SERVERS and SYSTEM-PROMPT are the values to
send; ADDITIONAL and SYSTEM-PROMPT are checked against the agent
capabilities.  Paths are sent as they are on the agent host."
  (when (and additional
             (not (emagent-acp-agent-capability
                   connection :sessionCapabilities :additionalDirectories)))
    (signal 'emagent-acp-unsupported (list "additionalDirectories")))
  (when system-prompt
    (emagent-acp--require connection "systemPrompt"
                          :sessionCapabilities :systemPrompt)
    (when (and (equal (plist-get system-prompt :mode) "override")
               (not (emagent-acp-agent-capability
                     connection :sessionCapabilities :systemPrompt :mode :override)))
      (signal 'emagent-acp-unsupported (list "systemPrompt override"))))
  (append (list :cwd (emagent-acp--agent-path connection cwd)
                :mcpServers (or mcp-servers emagent-acp-json-empty-array))
          (when additional
            (list :additionalDirectories
                  (vconcat (mapcar (lambda (directory)
                                     (emagent-acp--agent-path connection directory))
                                   additional))))
          (when system-prompt (list :systemPrompt system-prompt))))

(defun emagent-acp--register-session (connection id cwd additional result)
  "Create and register the session ID on CONNECTION from RESULT.
CWD and ADDITIONAL are its roots."
  (let ((session (or (gethash id (emagent-acp-connection-sessions connection))
                     (emagent-acp-session--make :id id :connection connection))))
    (setf (emagent-acp-session-remote session)
          (emagent-acp-connection-remote connection)
          (emagent-acp-session-cwd session) cwd
          (emagent-acp-session-roots session)
          (cons cwd (mapcar #'emagent-acp--absolute-directory additional))
          (emagent-acp-session-roots-cache session) nil
          (emagent-acp-session-state session) 'idle)
    (emagent-acp--absorb-session-result session result)
    (puthash id session (emagent-acp-connection-sessions connection))
    session))

(defun emagent-acp--absorb-session-result (session result)
  "Store configOptions and modes from the lifecycle RESULT in SESSION."
  (when (plist-member result :configOptions)
    (setf (emagent-acp-session-config-options session)
          (emagent-acp-json-value (plist-get result :configOptions))))
  (when (plist-member result :modes)
    (setf (emagent-acp-session-modes session)
          (emagent-acp-json-value (plist-get result :modes)))))

(cl-defun emagent-acp-session-new (connection directory
                                              &key additional-directories
                                              mcp-servers system-prompt
                                              on-success on-error)
  "Create a session on CONNECTION in DIRECTORY.
ADDITIONAL-DIRECTORIES is a list of more root directories.
MCP-SERVERS is a vector of McpServer plists.  SYSTEM-PROMPT is a
SystemPrompt plist.  Call ON-SUCCESS with the session, or ON-ERROR
with the error plist."
  (let ((cwd (emagent-acp--absolute-directory directory)))
    (emagent-acp-rpc-request
     (emagent-acp-connection-rpc connection) "session/new"
     (emagent-acp--session-params connection cwd additional-directories
                                  mcp-servers system-prompt)
     :on-success
     (lambda (result)
       (let ((session (emagent-acp--register-session
                       connection (plist-get result :sessionId) cwd
                       additional-directories result)))
         (when on-success (funcall on-success session))))
     :on-error on-error)))

(cl-defun emagent-acp-session-load (connection session-id directory
                                               &key additional-directories
                                               mcp-servers system-prompt
                                               on-subscribe on-success on-error)
  "Load the session SESSION-ID on CONNECTION, with history replay.
Requires the `loadSession' capability.  The session object exists
before the agent replays history, and ON-SUBSCRIBE (if given) is
called with it at once, so a view sees the replayed updates.
DIRECTORY, ADDITIONAL-DIRECTORIES, MCP-SERVERS, SYSTEM-PROMPT,
ON-SUCCESS and ON-ERROR are as in `emagent-acp-session-new'."
  (emagent-acp--require connection "session/load" :loadSession)
  (emagent-acp--resume-or-load connection "session/load" session-id directory
                               additional-directories mcp-servers system-prompt
                               on-subscribe on-success on-error))

(cl-defun emagent-acp-session-resume (connection session-id directory
                                                 &key additional-directories
                                                 mcp-servers system-prompt
                                                 on-success on-error)
  "Resume the session SESSION-ID on CONNECTION, without replay.
Requires `sessionCapabilities.resume'.  The keys are as in
`emagent-acp-session-load'."
  (emagent-acp--require connection "session/resume" :sessionCapabilities :resume)
  (emagent-acp--resume-or-load connection "session/resume" session-id directory
                               additional-directories mcp-servers system-prompt
                               nil on-success on-error))

(defun emagent-acp--resume-or-load (connection method session-id directory
                                               additional mcp-servers system-prompt
                                               on-subscribe on-success on-error)
  "Send METHOD for SESSION-ID on CONNECTION.
DIRECTORY, ADDITIONAL, MCP-SERVERS and SYSTEM-PROMPT are the
params.  ON-SUBSCRIBE, ON-SUCCESS and ON-ERROR are callbacks."
  (let* ((cwd (emagent-acp--absolute-directory directory))
         (params (append (list :sessionId session-id)
                         (emagent-acp--session-params connection cwd additional
                                                      mcp-servers system-prompt)))
         (session (emagent-acp--register-session connection session-id cwd
                                                 additional nil)))
    (setf (emagent-acp-session-state session) 'loading)
    (when on-subscribe (funcall on-subscribe session))
    (emagent-acp-rpc-request
     (emagent-acp-connection-rpc connection) method params
     :on-success
     (lambda (result)
       (emagent-acp--absorb-session-result session result)
       (emagent-acp-session-end-turn session)
       (setf (emagent-acp-session-state session) 'idle)
       (emagent-acp--notify session (list :type 'state))
       (when on-success (funcall on-success session)))
     :on-error
     (lambda (err)
       (remhash session-id (emagent-acp-connection-sessions connection))
       (setf (emagent-acp-session-state session) 'closed)
       (emagent-acp--notify session (list :type 'state))
       (when on-error (funcall on-error err))))))

(defcustom emagent-acp-session-list-page-limit 20
  "Maximum number of `session/list' pages to follow in one listing.
The safety stop keeps a broken cursor from spinning forever."
  :type 'natnum
  :group 'emagent-acp)

(cl-defun emagent-acp-session-list (connection &key cwd cursor on-success on-error)
  "List sessions on CONNECTION.  Requires `sessionCapabilities.list'.
CWD filters by directory.  Call ON-SUCCESS with (SESSIONS
NEXT-CURSOR), where SESSIONS is the list of SessionInfo plists from
all pages, or ON-ERROR with the error.

The agent paginates and MAY reply with an empty page that carries a
NEXT-CURSOR, so follow `nextCursor' until the agent omits it, as
ACP v1 requires.  CURSOR asks for one page and the callbacks get
that page unchanged, for callers that paginate themselves."
  (emagent-acp--require connection "session/list" :sessionCapabilities :list)
  (if cursor
      (emagent-acp-session-list--page connection cwd cursor on-success on-error)
    (emagent-acp-session-list--all connection cwd nil on-success on-error 0 nil)))

(defun emagent-acp--translate-session-info (connection info)
  "Return SessionInfo INFO with paths as Emacs file names on CONNECTION."
  (let ((remote (emagent-acp-connection-remote connection)))
    (if (or (null remote) (not (consp info)))
        info
      (let ((copy (copy-sequence info)))
        (when (stringp (plist-get copy :cwd))
          (setq copy (plist-put copy :cwd
                                (emagent-acp-path-emacs remote (plist-get copy :cwd)))))
        (let ((additional (emagent-acp-json-value
                           (plist-get copy :additionalDirectories))))
          (when additional
            (setq copy
                  (plist-put copy :additionalDirectories
                             (vconcat
                              (mapcar (lambda (directory)
                                        (if (stringp directory)
                                            (emagent-acp-path-emacs remote directory)
                                          directory))
                                      (append additional nil)))))))
        copy))))

(defun emagent-acp-session-list--translate (connection infos)
  "Return the SessionInfo list INFOS translated for CONNECTION."
  (mapcar (lambda (info) (emagent-acp--translate-session-info connection info))
          infos))

(defun emagent-acp-session-list--all (connection cwd cursor on-success on-error pages sessions)
  "Collect the remaining `session/list' pages of CONNECTION and call ON-SUCCESS.
CWD filters by directory.  CURSOR continues a previous page, or nil
to start at the first page.  PAGES counts the fetched pages and
SESSIONS accumulates the SessionInfo plists.  A page may list
nothing and still carry a NEXT-CURSOR: discovery continues after
it.  Stop after `emagent-acp-session-list-page-limit' pages, so a
broken cursor cannot spin forever."
  (emagent-acp-session-list--request
   connection cwd cursor
   (lambda (result)
     (let* ((batch (emagent-acp-session-list--translate
                    connection
                    (append (emagent-acp-json-value
                             (plist-get result :sessions)) nil)))
            (next-cursor (emagent-acp-json-value (plist-get result :nextCursor)))
            (sessions (append sessions batch))
            (pages (1+ pages)))
       (cond
        ((and next-cursor (< pages emagent-acp-session-list-page-limit))
         (emagent-acp-session-list--all
          connection cwd next-cursor on-success on-error pages sessions))
        (t
         (when on-success (funcall on-success sessions next-cursor))))))
   on-error))

(defun emagent-acp-session-list--page (connection cwd cursor on-success on-error)
  "Fetch one `session/list' page for CURSOR on CONNECTION, CWD filtered.
The transport calls ON-SUCCESS with the result, so unpack it into
the (SESSIONS NEXT-CURSOR) arguments that the caller expects."
  (emagent-acp-session-list--request
   connection cwd cursor
   (lambda (result)
     (when on-success
       (funcall on-success
                (emagent-acp-session-list--translate
                 connection
                 (append (emagent-acp-json-value
                          (plist-get result :sessions)) nil))
                (emagent-acp-json-value (plist-get result :nextCursor)))))
   on-error))

(defun emagent-acp-session-list--request (connection cwd cursor on-success on-error)
  "Send one `session/list' request on CONNECTION with CWD and CURSOR.
The transport calls ON-SUCCESS with the result and ON-ERROR with
the error plist."
  (emagent-acp-rpc-request
   (emagent-acp-connection-rpc connection) "session/list"
   (append (when cwd (list :cwd (emagent-acp--agent-path connection cwd)))
           (when cursor (list :cursor cursor)))
   :on-success on-success
   :on-error on-error))

(cl-defun emagent-acp-session-close (session &key delete on-done)
  "Close SESSION on its agent and forget it.
With DELETE, use `session/delete' when the agent supports it, so the
session also leaves `session/list'.  Otherwise use `session/close'
when the agent supports it.  Any reply, an error included, counts as
done: the session is forgotten either way.  ON-DONE is called with no
argument.  Closing a closed session only calls ON-DONE."
  (if (eq (emagent-acp-session-state session) 'closed)
      (when on-done (funcall on-done))
    (let* ((connection (emagent-acp-session-connection session))
           (id (emagent-acp-session-id session))
           (done (lambda (&rest _) (when on-done (funcall on-done))))
           (method (cond
                    ((not (emagent-acp-connection-live-p connection)) nil)
                    ((and delete (emagent-acp-agent-capability
                                  connection :sessionCapabilities :delete))
                     "session/delete")
                    ((emagent-acp-agent-capability connection :sessionCapabilities :close)
                     "session/close"))))
      (emagent-acp--cancel-permissions session)
      (remhash id (emagent-acp-connection-sessions connection))
      (setf (emagent-acp-session-state session) 'closed)
      (emagent-acp--notify session (list :type 'state))
      (if method
          (emagent-acp-rpc-request (emagent-acp-connection-rpc connection) method
                                   (list :sessionId id)
                                   :on-success done :on-error done)
        (funcall done)))))

(cl-defun emagent-acp-session-delete (connection session-id &key on-success on-error)
  "Delete SESSION-ID on CONNECTION.  Requires `sessionCapabilities.delete'.
Call ON-SUCCESS with no argument, or ON-ERROR with the error."
  (emagent-acp--require connection "session/delete" :sessionCapabilities :delete)
  (emagent-acp-rpc-request
   (emagent-acp-connection-rpc connection) "session/delete"
   (list :sessionId session-id)
   :on-success (lambda (_) (when on-success (funcall on-success)))
   :on-error on-error))

;;;; Config options and modes

(cl-defun emagent-acp-set-config-option (session config-id value
                                                 &key on-success on-error)
  "Set the config option CONFIG-ID of SESSION to VALUE.
VALUE is a value id string for a select option, or t or `:false'
for a boolean option.  It is checked against the advertised option.
Call ON-SUCCESS with the session, or ON-ERROR with the error."
  (let* ((option (or (emagent-acp-session-config-option session config-id)
                     (signal 'emagent-acp-unsupported (list "configOption" config-id))))
         (type (plist-get option :type))
         (params (list :sessionId (emagent-acp-session-id session)
                       :configId config-id)))
    (pcase type
      ("boolean"
       (unless (memq value '(t :false))
         (signal 'wrong-type-argument (list 'boolean value)))
       (setq params (append params (list :type "boolean" :value value))))
      ("select"
       (unless (seq-find (lambda (v) (equal (plist-get v :value) value))
                         (emagent-acp-config-option-values option))
         (signal 'args-out-of-range (list config-id value)))
       (setq params (append params (list :value value))))
      (_ (signal 'emagent-acp-unsupported (list "configOption type" type))))
    (emagent-acp-rpc-request
     (emagent-acp-connection-rpc (emagent-acp-session-connection session))
     "session/set_config_option" params
     :on-success
     (lambda (result)
       (when (plist-member result :configOptions)
         (setf (emagent-acp-session-config-options session)
               (emagent-acp-json-value (plist-get result :configOptions))))
       (emagent-acp--notify session (list :type 'config))
       (when on-success (funcall on-success session)))
     :on-error on-error)))

(cl-defun emagent-acp-set-mode (session mode-id &key on-success on-error)
  "Set the legacy session mode of SESSION to MODE-ID.
Use this only when the session has `modes' and no config options.
Call ON-SUCCESS with the session, or ON-ERROR with the error."
  (let ((modes (emagent-acp-session-modes session)))
    (unless (and modes (seq-find (lambda (m) (equal (plist-get m :id) mode-id))
                                 (plist-get modes :availableModes)))
      (signal 'emagent-acp-unsupported (list "mode" mode-id)))
    (emagent-acp-rpc-request
     (emagent-acp-connection-rpc (emagent-acp-session-connection session))
     "session/set_mode"
     (list :sessionId (emagent-acp-session-id session) :modeId mode-id)
     :on-success
     (lambda (_)
       (setf (emagent-acp-session-modes session)
             (plist-put (copy-sequence modes) :currentModeId mode-id))
       (emagent-acp--notify session (list :type 'mode))
       (when on-success (funcall on-success session)))
     :on-error on-error)))

;;;; Prompt turn

(defun emagent-acp-text-block (text)
  "Return a text ContentBlock with TEXT."
  (list :type "text" :text text))

(defun emagent-acp-resource-link-block (uri name &optional mime-type)
  "Return a resource_link ContentBlock for URI with NAME and MIME-TYPE."
  (append (list :type "resource_link" :uri uri :name name)
          (when mime-type (list :mimeType mime-type))))

(defun emagent-acp-resource-block (uri text &optional mime-type)
  "Return an embedded resource ContentBlock for URI with TEXT and MIME-TYPE."
  (list :type "resource"
        :resource (append (list :uri uri :text text)
                          (when mime-type (list :mimeType mime-type)))))

(defun emagent-acp-block-supported-p (connection block)
  "Return non-nil when CONNECTION may receive the prompt BLOCK."
  (pcase (plist-get block :type)
    ((or "text" "resource_link") t)
    ("resource" (emagent-acp-agent-capability
                 connection :promptCapabilities :embeddedContext))
    ("image" (emagent-acp-agent-capability connection :promptCapabilities :image))
    ("audio" (emagent-acp-agent-capability connection :promptCapabilities :audio))
    (_ nil)))

(defconst emagent-acp-image-types
  '(("png" . "image/png") ("jpg" . "image/jpeg") ("jpeg" . "image/jpeg")
    ("gif" . "image/gif") ("webp" . "image/webp"))
  "Alist (EXTENSION . MIME-TYPE) of the image files sent as image blocks.")

(defun emagent-acp-image-mime-type (file)
  "Return the MIME type of the image FILE by its extension, or nil."
  (cdr (assoc (downcase (or (file-name-extension file) "")) emagent-acp-image-types)))

(defun emagent-acp-image-block (data mime-type &optional uri)
  "Return an image ContentBlock for the base64 DATA of MIME-TYPE.
URI, when non-nil, names where the image came from."
  (append (list :type "image" :mimeType mime-type :data data)
          (when uri (list :uri uri))))

(defun emagent-acp-file-block (connection file text)
  "Return the best ContentBlock that CONNECTION accepts for FILE.
An image file becomes an image block when the agent accepts images.
When TEXT is non-nil and the agent supports embedded context, embed
it as the file contents.  Otherwise return a resource link."
  (let* ((remote (emagent-acp-connection-remote connection))
         (uri (emagent-acp-path-file-uri remote (expand-file-name file)))
         (mime-type (emagent-acp-image-mime-type file)))
    (cond
     ((and mime-type (emagent-acp-agent-capability connection :promptCapabilities :image))
      (emagent-acp-image-block
       (with-temp-buffer
         (set-buffer-multibyte nil)
         (insert-file-contents-literally file)
         (base64-encode-region (point-min) (point-max) t)
         (buffer-string))
       mime-type uri))
     ((and text (emagent-acp-agent-capability connection :promptCapabilities :embeddedContext))
      (emagent-acp-resource-block uri text))
     (t (emagent-acp-resource-link-block uri (file-name-nondirectory file))))))

(cl-defun emagent-acp-prompt (session blocks &key on-done on-error)
  "Send the prompt BLOCKS (a list of ContentBlock plists) to SESSION.
Every block must be supported by the agent.  ON-DONE is called with
the session and the stop reason string; the turn usage is in
`emagent-acp-session-turn-usage'.  ON-ERROR is called with the
session and the error plist."
  (let ((connection (emagent-acp-session-connection session)))
    (unless (eq (emagent-acp-session-state session) 'idle)
      (user-error "Session is busy: %s" (emagent-acp-session-state session)))
    (dolist (block blocks)
      (unless (emagent-acp-block-supported-p connection block)
        (signal 'emagent-acp-unsupported (list "content block" (plist-get block :type)))))
    (setf (emagent-acp-session-state session) 'prompting
          (emagent-acp-session-stop-reason session) nil)
    ;; Our own prompt is part of the transcript.
    (emagent-acp-session--close-open-message session)
    (let ((message (emagent-acp-message--make :role 'user)))
      (dolist (block blocks)
        (if (equal (plist-get block :type) "text")
            (push (plist-get block :text) (emagent-acp-message-chunks message))
          (push block (emagent-acp-message-blocks message))))
      (setf (emagent-acp-message-done message) t)
      (push message (emagent-acp-session-entries session))
      (emagent-acp--notify session (list :type 'message-new :entry message
                                         :text (emagent-acp-message-text message)))
      (emagent-acp--notify session (list :type 'state)))
    (emagent-acp-rpc-request
     (emagent-acp-connection-rpc connection) "session/prompt"
     (list :sessionId (emagent-acp-session-id session) :prompt (vconcat blocks))
     :on-success
     (lambda (result)
       (emagent-acp--turn-ended session (plist-get result :stopReason)
                                (emagent-acp-json-value (plist-get result :usage)))
       (when on-done
         (funcall on-done session (emagent-acp-session-stop-reason session))))
     :on-error
     (lambda (err)
       (emagent-acp--turn-ended session nil nil)
       (when on-error (funcall on-error session err))))))

(defun emagent-acp--turn-ended (session stop-reason usage)
  "Finish the turn of SESSION with STOP-REASON and USAGE."
  (emagent-acp--cancel-permissions session)
  (emagent-acp-session-end-turn session)
  (when (equal stop-reason "cancelled")
    (dolist (tool (emagent-acp-session-cancel-open-tools session))
      (emagent-acp--notify session (list :type 'tool-update :entry tool))))
  (setf (emagent-acp-session-stop-reason session) stop-reason
        (emagent-acp-session-turn-usage session) usage)
  (unless (eq (emagent-acp-session-state session) 'closed)
    (setf (emagent-acp-session-state session) 'idle))
  (emagent-acp--notify session (list :type 'turn-end :stop-reason stop-reason)))

(defun emagent-acp-cancel (session)
  "Cancel the running prompt turn of SESSION.
Send `session/cancel', answer open permission requests with
cancelled, and mark unfinished tool calls cancelled.  The turn ends
when the agent answers the prompt (normally with `cancelled')."
  (when (eq (emagent-acp-session-state session) 'prompting)
    (setf (emagent-acp-session-state session) 'cancelling)
    (emagent-acp-rpc-notify
     (emagent-acp-connection-rpc (emagent-acp-session-connection session))
     "session/cancel" (list :sessionId (emagent-acp-session-id session)))
    (emagent-acp--cancel-permissions session)
    (dolist (tool (emagent-acp-session-cancel-open-tools session))
      (emagent-acp--notify session (list :type 'tool-update :entry tool)))
    (emagent-acp--notify session (list :type 'state))
    t))

(provide 'emagent-acp-client)

;;; emagent-acp-client.el ends here
