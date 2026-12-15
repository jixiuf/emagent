;;; emagent-herdr.el --- Show emagent sessions in herdr-core terminals -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Optional herdr-core integration.  Loading this file makes a chat's
;; session visible in herdr-core terminals, so another client such as
;; a phone lists it and shows the conversation.
;;
;; It needs herdr-core's `hc' on `exec-path' and an agent that names a
;; `:terminal' in `emagent-agents'.  The terminal is started
;; with `hc run' and named after the session, so a session that a
;; terminal already shows, such as one started on a phone, is left
;; alone.
;;
;; The terminal belongs to herdr-core.  Closing the last chat that
;; shows a session closes the terminal emagent started for it
;; (`emagent-herdr-close-on-detach'), and the session itself is kept:
;; opening the chat again starts the terminal again.  A session with
;; work in progress keeps its terminal, so the work finishes there in
;; the background; the terminal closes when the session does.
;; `emagent-herdr-labels' labels the terminals it starts, for Herdrel
;; and herdr-app spaces.
;;
;;     (require 'emagent-herdr)

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'emagent)
(require 'emagent-acp-client)
(require 'emagent-agents)

(defgroup emagent-herdr nil
  "Show emagent sessions in herdr-core terminals."
  :group 'emagent
  :prefix "emagent-herdr-")

(defcustom emagent-herdr-close-on-detach t
  "Whether leaving a session closes the terminal emagent started for it.
When non-nil, the last chat that shows a session closes the
herdr-core terminal emagent started for that session, if it is still
alive.  A terminal emagent did not start is never closed.  Set this to
nil to keep every terminal until its own client closes it."
  :type 'boolean
  :group 'emagent-herdr)

(defun emagent-herdr-directory-name (session)
  "Return the last component of SESSION's working directory.
A value function for `emagent-herdr-labels'."
  (when-let* ((directory (emagent-acp-session-cwd session)))
    (let ((name (file-name-nondirectory (directory-file-name directory))))
      (unless (string-empty-p name) name))))

(defcustom emagent-herdr-labels
  '(("herdrel.group" . emagent-herdr-directory-name)
    ("herdrel.client" . "emagent")
    ("herdr.space" . emagent-herdr-directory-name)
    ("herdr.tab" . "emagent"))
  "Labels put on terminals `emagent-herdr' starts.
Each element is (KEY . VALUE); KEY is a label name and VALUE is a
string or a function called with the session that returns a string
or nil.  An empty value leaves that label out.

The default files each chat under its directory name: \"herdrel.group\"
for Herdrel and herdr-android, and \"herdr.space\" and \"herdr.tab\"
for herdr-app.  Set this to nil to start terminals without labels."
  :type '(repeat (cons (string :tag "Label key")
                       (choice (string :tag "Value")
                               (function :tag "Function of session"))))
  :group 'emagent-herdr)

(defvar emagent-herdr--owned (make-hash-table :test 'equal)
  "Map a session id to the name of the terminal emagent shows it in.")

(defvar emagent-herdr--watchers (make-hash-table :test 'equal)
  "Map a session id to the subscriber that closes its terminal.
The subscriber runs when the session closes, so a terminal kept for
work in progress is closed when the work ends or the connection goes.")

(defun emagent-herdr--attached (view session)
  "Start a terminal for SESSION when VIEW attaches to it.
Runs from `emagent-session-created-functions'."
  (ignore view)
  (emagent-herdr--ensure session))

(defun emagent-herdr--detached (view session last)
  "Close the terminal of SESSION when no chat shows it and it is idle.
LAST is non-nil when VIEW was the last chat of SESSION.  A session
with work in progress (`emagent--working-p') keeps its terminal, so
the work finishes there in the background; the terminal closes when
the session does.  Runs from `emagent-session-closed-functions'."
  (ignore view)
  (when (and last
             emagent-herdr-close-on-detach
             (not (emagent--working-p session)))
    (emagent-herdr--close session)))

(defun emagent-herdr--watch (session)
  "Close SESSION's terminal when SESSION closes.
Subscribe once per session id.  The terminal is emagent's, so it
closes only while `emagent-herdr-close-on-detach' is non-nil."
  (let ((id (emagent-acp-session-id session)))
    (unless (gethash id emagent-herdr--watchers)
      (let ((watch nil))
        (setq watch
              (lambda (session change)
                (when (and (eq (plist-get change :type) 'state)
                           (eq (emagent-acp-session-state session) 'closed))
                  (emagent-acp-session-unsubscribe session watch)
                  (remhash id emagent-herdr--watchers)
                  (when emagent-herdr-close-on-detach
                    (emagent-herdr--close session)))))
        (puthash id watch emagent-herdr--watchers)
        (emagent-acp-session-subscribe session watch)))))

(defun emagent-herdr--ensure (session)
  "Start a herdr-core terminal for SESSION unless one already shows it.
Return non-nil when it asked herdr-core to start a terminal."
  (when-let* ((hc (executable-find "hc"))
              (session session)
              (parts (emagent-herdr--agent-parts session))
              (agent (car parts))
              (terminal (plist-get (cdr parts) :terminal))
              (command (plist-get terminal :command))
              (id (emagent-acp-session-id session))
              (directory (emagent-acp-session-cwd session))
              (name (emagent-herdr--terminal-name agent id)))
    (cond
     ((emagent-herdr--session-in-terminal-p session terminal) nil)
     ((emagent-herdr--live-terminal-p hc name)
      (when (emagent-herdr--ours-p hc name (append command (list id)))
        (puthash id name emagent-herdr--owned)
        (emagent-herdr--watch session))
      nil)
     (t
      (when-let* ((address (emagent-herdr--run hc name directory command id
                                               (emagent-herdr--labels session))))
        (puthash id address emagent-herdr--owned)
        (emagent-herdr--watch session)
        t)))))

(defun emagent-herdr--close (session)
  "Close the herdr-core terminal emagent started for SESSION, if any.
The terminal is named by the address `hc' reported, or by its name
when `hc' reported none."
  (when-let* ((id (and session (emagent-acp-session-id session)))
              (target (gethash id emagent-herdr--owned))
              (hc (executable-find "hc")))
    (remhash id emagent-herdr--owned)
    (ignore-errors
      (call-process hc nil nil nil "kill" target))))

(defun emagent-herdr--agent-parts (session)
  "Return (AGENT . ENTRY) for SESSION, or nil when it has no registry entry."
  (when-let* ((connection (emagent-acp-session-connection session))
              (agent (emagent-acp-connection-name connection))
              (entry (emagent-agent agent)))
    (cons agent entry)))

(defun emagent-herdr--labels (session)
  "Return the labels for SESSION from `emagent-herdr-labels'.
Each is a \"KEY=VALUE\" string; empty values and keys are left out."
  (let (labels)
    (dolist (entry emagent-herdr-labels)
      (let* ((key (car entry))
             (value (cdr entry))
             (value (if (functionp value) (funcall value session) value)))
        (when (and (stringp key)
                   (not (string-empty-p key))
                   (stringp value)
                   (not (string-empty-p value)))
          (push (concat key "=" value) labels))))
    (nreverse labels)))

(defun emagent-herdr--run (hc name directory command id &optional labels)
  "Run HC to start terminal NAME in DIRECTORY with COMMAND and ID.
LABELS are \"KEY=VALUE\" strings passed with `--label'.  Return the
address `hc' reports for the terminal, NAME when its answer names
none, or nil when `hc' failed."
  (with-temp-buffer
    (when (eql 0 (ignore-errors
                   (apply #'call-process hc nil t nil
                          (append (list "run" "--bg" "--json"
                                        "--name" name
                                        "--cwd" directory
                                        "--no-parent" "--no-notify")
                                  (mapcan (lambda (label) (list "--label" label))
                                          labels)
                                  (list "--")
                                  command (list id)))))
      (let* ((object (ignore-errors (emagent-herdr--parse (buffer-string))))
             (address (and (hash-table-p object)
                           (gethash "address" object))))
        (if (and (stringp address) (not (string-empty-p address)))
            address
          name)))))

(defun emagent-herdr--live-terminal-p (hc name)
  "Return non-nil when herdr-core's HC has a live terminal named NAME."
  (with-temp-buffer
    (and (eq 0 (call-process hc nil t nil "ls" "--json"))
         (ignore-errors
           (cl-some (lambda (terminal)
                      (equal (gethash "name" terminal) name))
                    (gethash "terminals"
                             (emagent-herdr--parse (buffer-string))))))))

(defun emagent-herdr--ours-p (hc name argv)
  "Return non-nil when herdr-core's terminal NAME runs ARGV.
The terminal is live when HC knows it."
  (with-temp-buffer
    (and (eq 0 (call-process hc nil t nil "get" name))
         (ignore-errors
           (equal (gethash "argv" (emagent-herdr--parse (buffer-string)))
                  argv)))))

(defun emagent-herdr--session-in-terminal-p (session terminal)
  "Return non-nil when a live terminal process already shows SESSION.
TERMINAL may name `:sessions-file', a JSON file of objects with
`session_id' and `pid' fields."
  (when-let* ((file (plist-get terminal :sessions-file))
              (path (expand-file-name file))
              (id (emagent-acp-session-id session)))
    (when (file-readable-p path)
      (ignore-errors
        (cl-some (lambda (open)
                   (and (equal (gethash "session_id" open) id)
                        (let ((pid (gethash "pid" open)))
                          (and (integerp pid)
                               (process-attributes pid)))))
                 (with-temp-buffer
                   (insert-file-contents path)
                   (emagent-herdr--parse (buffer-string))))))))

(defun emagent-herdr--parse (text)
  "Parse herdr-core JSON TEXT with objects as hash tables and arrays as lists."
  (json-parse-string text
                     :array-type 'list
                     :object-type 'hash-table
                     :null-object nil
                     :false-object nil))

(defun emagent-herdr--terminal-name (agent id)
  "Return a herdr-core terminal name for AGENT's session ID.
The name holds only the characters herdr-core accepts, at most 32 of
them.  It takes the end of ID, so ids that share a prefix, such as
Goose's date-prefixed ones, still get different names."
  (let ((clean (lambda (text)
                 (replace-regexp-in-string
                  "[^a-z0-9._-]" ""
                  (downcase text)))))
    (let* ((a (or (funcall clean agent) "emagent"))
           (i (funcall clean id))
           (room (max 0 (- 32 1 (length a))))
           (tail (substring i (max 0 (- (length i) (min 8 (length i) room))))))
      (if (string-empty-p tail)
          (substring a 0 (min 32 (length a)))
        (concat a "-" tail)))))

(add-hook 'emagent-session-created-functions #'emagent-herdr--attached)
(add-hook 'emagent-session-closed-functions #'emagent-herdr--detached)

(provide 'emagent-herdr)

;;; emagent-herdr.el ends here
