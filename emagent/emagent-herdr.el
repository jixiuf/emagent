;;; emagent-herdr.el --- Show emagent sessions in herdr-core terminals -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Optional herdr-core integration.  Loading this file makes a chat's
;; session visible in herdr-core terminals, so another client such as
;; a phone sees the conversation in its terminal list.
;;
;; It needs herdr-core's `hc' on `exec-path' and an agent that names a
;; `:resume-command' in `emagent-agents' (Grok does).  The terminal is
;; started with `hc run' and named after the session, so it is never
;; duplicated.  A session that a terminal already shows, such as one
;; started on a phone, is left alone.
;;
;; The terminal belongs to herdr-core.  Closing a chat closes the
;; terminal that emagent started for it when no other chat shows the
;; session (`emagent-herdr-close-on-detach'), and the session itself is
;; kept: opening the chat again starts the terminal again.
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

(defcustom emagent-herdr-mirror-sessions t
  "Whether a chat shows its session in a herdr-core terminal.
When non-nil, `hc' is installed, and the session's agent names a
`:resume-command', attaching a chat to the session starts a herdr-core
terminal for it unless one already shows it.  Set this to nil to never
start a terminal."
  :type 'boolean
  :group 'emagent-herdr)

(defcustom emagent-herdr-close-on-detach t
  "Whether leaving a session closes the terminal emagent started for it.
When non-nil, closing the last chat that shows a session closes the
herdr-core terminal that emagent started for that session, if it is
still alive.  A terminal emagent did not start is never closed.  Set
this to nil to keep every terminal until its own client closes it."
  :type 'boolean
  :group 'emagent-herdr)

(defvar emagent-herdr--owned (make-hash-table :test 'equal)
  "Map a session id to the name of the terminal emagent started for it.")

(defun emagent-herdr--attached (view)
  "Start a terminal for the session that VIEW shows, when needed.
Runs from `emagent-session-created-functions'."
  (emagent-herdr--ensure (emagent-view-session view)))

(defun emagent-herdr--detached (view)
  "Close the terminal of VIEW's session when no chat shows it any more.
Runs from `emagent-session-closed-functions'."
  (when (and emagent-herdr-close-on-detach
             (<= (emagent-session-chat-count (emagent-view-session view)) 1))
    (emagent-herdr--close (emagent-view-session view))))

(defun emagent-herdr--ensure (session)
  "Start a herdr-core terminal for SESSION unless one already shows it.
Return non-nil when it asked herdr-core to start a terminal."
  (when-let* ((emagent-herdr-mirror-sessions)
              (hc (executable-find "hc"))
              (session session)
              (parts (emagent-herdr--agent-parts session))
              (agent (car parts))
              (entry (cdr parts))
              (resume (plist-get entry :resume-command))
              (id (emagent-acp-session-id session))
              (directory (emagent-acp-session-cwd session))
              (name (emagent-herdr--terminal-name agent id)))
    (cond
     ((emagent-herdr--session-holder-p session entry) nil)
     ((emagent-herdr--terminal-exists-p hc name)
      (puthash id name emagent-herdr--owned)
      nil)
     (t
      (ignore-errors
        (apply #'call-process hc nil nil nil
               (append (list "run" "--bg" "--json"
                             "--name" name
                             "--cwd" directory
                             "--no-parent" "--no-notify" "--")
                       resume (list id)))
        (puthash id name emagent-herdr--owned)
        t)))))

(defun emagent-herdr--close (session)
  "Close the herdr-core terminal emagent started for SESSION, if any."
  (when-let* ((session session)
              (id (emagent-acp-session-id session))
              (name (gethash id emagent-herdr--owned))
              (hc (executable-find "hc")))
    (remhash id emagent-herdr--owned)
    (ignore-errors
      (call-process hc nil nil nil "kill" name))))

(defun emagent-herdr--agent-parts (session)
  "Return (AGENT . ENTRY) for SESSION, or nil when it has no registry entry."
  (when-let* ((connection (emagent-acp-session-connection session))
              (agent (emagent-acp-connection-name connection))
              (entry (emagent-agent agent)))
    (cons agent entry)))

(defun emagent-herdr--terminal-exists-p (hc name)
  "Return non-nil when herdr-core's HC has a live terminal named NAME."
  (with-temp-buffer
    (and (eq 0 (call-process hc nil t nil "ls" "--json"))
         (ignore-errors
           (cl-some (lambda (terminal)
                      (equal (gethash "name" terminal) name))
                    (gethash "terminals"
                             (json-parse-string (buffer-string)
                                                :array-type 'list
                                                :object-type 'hash-table
                                                :null-object nil
                                                :false-object nil)))))))

(defun emagent-herdr--session-holder-p (session entry)
  "Return non-nil when a live terminal process already shows SESSION.
ENTRY may name `:session-holders-file', a JSON file of objects with
`session_id' and `pid' fields."
  (when-let* ((file (plist-get entry :session-holders-file))
              (path (expand-file-name file))
              (id (emagent-acp-session-id session)))
    (when (file-readable-p path)
      (ignore-errors
        (with-temp-buffer
          (insert-file-contents path)
          (cl-some (lambda (holder)
                     (and (equal (gethash "session_id" holder) id)
                          (let ((pid (gethash "pid" holder)))
                            (and (integerp pid)
                                 (process-attributes pid)))))
                   (json-parse-string (buffer-string)
                                      :array-type 'list
                                      :object-type 'hash-table
                                      :null-object nil
                                      :false-object nil)))))))

(defun emagent-herdr--terminal-name (agent id)
  "Return a herdr-core terminal name for AGENT's session ID.
The name holds only the characters herdr-core accepts, at most 32 of
them."
  (let ((clean (lambda (text)
                 (replace-regexp-in-string
                  "[^a-z0-9._-]" ""
                  (downcase text)))))
    (let* ((a (or (funcall clean agent) "emagent"))
           (i (funcall clean id))
           (room (max 0 (- 32 1 (length a))))
           (tail (substring i 0 (min 8 (length i) room))))
      (if (string-empty-p tail)
          (substring a 0 (min 32 (length a)))
        (concat a "-" tail)))))

(defun emagent-herdr-setup ()
  "Show emagent chats' sessions in herdr-core terminals.
Loading this file calls this.  Call it again after disabling."
  (add-hook 'emagent-session-created-functions #'emagent-herdr--attached)
  (add-hook 'emagent-session-closed-functions #'emagent-herdr--detached))

(emagent-herdr-setup)

(provide 'emagent-herdr)

;;; emagent-herdr.el ends here
