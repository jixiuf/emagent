;;; emagent-acp-session.el --- ACP session model and update reducer -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The canonical session model.  `emagent-acp-session-apply' reduces
;; one `session/update' into the session state, and returns a small
;; change record that tells views what changed.  This is the only
;; place that reads update payloads, so it is the normalization
;; boundary of docs/CONFORMANCE.org (rule 4).
;;
;; Only fields that the ACP v1 schema defines are read.  Unknown
;; update variants are ignored.  The model has no agent-specific
;; field.
;;
;; The transcript is a list of entries in arrival order.  An entry is
;; a message (user, agent, or thought) or a tool call.  Text of a
;; message is kept as a list of chunks, newest first, so that appends
;; are O(1); `emagent-acp-message-text' joins them on demand.

;;; Code:

(require 'cl-lib)
(require 'emagent-acp-json)
(require 'emagent-acp-path)

;;;; Structures

(cl-defstruct (emagent-acp-message
               (:constructor emagent-acp-message--make)
               (:copier nil))
  "One message of the transcript."
  (role nil :documentation "One of `user', `agent', `thought'.")
  (id nil :documentation "The ACP messageId, or nil.")
  (chunks nil :documentation "Text chunks, newest first.")
  (blocks nil :documentation "Non-text content blocks, newest first.")
  (done nil :documentation "Non-nil when the message cannot grow."))

(cl-defstruct (emagent-acp-tool-call
               (:constructor emagent-acp-tool-call--make)
               (:copier nil))
  "One tool call, patched in place by `tool_call_update'."
  (id nil :documentation "The ACP toolCallId.")
  (title nil) (name nil)
  (kind nil :documentation "A ToolKind string, or nil.")
  (status "pending" :documentation "A ToolCallStatus string, or \"cancelled\".")
  (content nil :documentation "Vector of ToolCallContent, or nil.")
  (locations nil :documentation "Vector of ToolCallLocation, or nil.")
  (raw-input nil) (raw-output nil))

(cl-defstruct (emagent-acp-session
               (:constructor emagent-acp-session--make)
               (:copier nil))
  "The state of one ACP session.  The source of truth for views."
  (id nil :documentation "The ACP sessionId.")
  (connection nil :documentation "The owning `emagent-acp-connection'.")
  (remote nil :documentation "TRAMP prefix of the host, or nil when local.")
  (cwd nil :documentation "The absolute working directory.")
  (roots nil :documentation "Absolute root directories, cwd first.")
  (roots-cache nil :documentation "Cons (ROOTS . TRUENAMES) for the fs provider.")
  (state 'idle :documentation "One of `idle', `prompting', `cancelling', `closed'.")
  (entries nil :documentation "Transcript entries, newest first.")
  (tool-calls (make-hash-table :test #'equal)
              :documentation "toolCallId -> `emagent-acp-tool-call'.")
  (plan nil :documentation "Vector of PlanEntry, or nil.")
  (commands nil :documentation "Vector of AvailableCommand, or nil.")
  (config-options nil :documentation "Vector of SessionConfigOption, or nil.")
  (modes nil :documentation "SessionModeState plist (legacy), or nil.")
  (title nil) (updated-at nil)
  (usage nil :documentation "Last usage_update plist (used, size, cost).")
  (turn-usage nil :documentation "Usage of the last PromptResponse.")
  (stop-reason nil :documentation "StopReason of the last turn.")
  (pending-permissions nil
                       :documentation "Open permission requests (list of plists).")
  (subscribers nil :documentation "Functions (SESSION CHANGE) for views.")
  (plist nil :documentation "Free slot for views and orchestration."))

;;;; Transcript helpers

(defun emagent-acp-message-text (message)
  "Return the text of MESSAGE."
  (apply #'concat (reverse (emagent-acp-message-chunks message))))

(defun emagent-acp-session-transcript (session)
  "Return the transcript entries of SESSION, oldest first."
  (reverse (emagent-acp-session-entries session)))

(defun emagent-acp-session-tool-call (session id)
  "Return the tool call ID of SESSION, or nil."
  (gethash id (emagent-acp-session-tool-calls session)))

(defun emagent-acp-session--close-open-message (session)
  "Mark the newest message of SESSION done."
  (let ((head (car (emagent-acp-session-entries session))))
    (when (emagent-acp-message-p head)
      (setf (emagent-acp-message-done head) t))))

(defun emagent-acp-session-end-turn (session)
  "Mark the transcript of SESSION complete for the current turn."
  (emagent-acp-session--close-open-message session))

(defun emagent-acp-session--message-for (session role id)
  "Return the message of SESSION for a chunk with ROLE and ID.
A chunk goes to the newest entry when that entry is an open message
of the same role and the same messageId (both may be nil).
Otherwise a new message starts.  Return (MESSAGE . NEW-P)."
  (let ((head (car (emagent-acp-session-entries session))))
    (if (and (emagent-acp-message-p head)
             (not (emagent-acp-message-done head))
             (eq (emagent-acp-message-role head) role)
             (equal (emagent-acp-message-id head) id))
        (cons head nil)
      (emagent-acp-session--close-open-message session)
      (let ((message (emagent-acp-message--make :role role :id id)))
        (push message (emagent-acp-session-entries session))
        (cons message t)))))

;;;; The reducer

(defun emagent-acp-session--chunk (session role update)
  "Apply a message chunk UPDATE with ROLE to SESSION."
  (let* ((content (plist-get update :content))
         (found (emagent-acp-session--message-for
                 session role
                 (emagent-acp-json-value (plist-get update :messageId))))
         (message (car found))
         (text (and (equal (plist-get content :type) "text")
                    (plist-get content :text))))
    (if (stringp text)
        (push text (emagent-acp-message-chunks message))
      (when content
        (push content (emagent-acp-message-blocks message))))
    (list :type (if (cdr found) 'message-new 'message-append)
          :entry message :text text)))

(defun emagent-acp-session--translate-paths (remote items)
  "Return ITEMS as a vector with each `:path' translated from REMOTE.
When REMOTE is nil, return ITEMS unchanged."
  (if (or (null remote) (null items))
      items
    (vconcat
     (mapcar (lambda (item)
               (if (and (consp item) (stringp (plist-get item :path)))
                   (plist-put (copy-sequence item) :path
                              (emagent-acp-path-emacs remote (plist-get item :path)))
                 item))
             (append items nil)))))

(defun emagent-acp-session--patch-tool (tool update creating remote)
  "Patch TOOL with the fields of UPDATE, translating paths from REMOTE.
When CREATING, a field that is absent resets the slot to its
default.  Otherwise an absent or null field keeps the old value,
and `content' and `locations' replace the whole array."
  (cl-macrolet ((field (key slot)
                  `(let ((value (emagent-acp-json-value (plist-get update ,key))))
                     (when (or value creating)
                       (setf (,slot tool) value)))))
    (field :title emagent-acp-tool-call-title)
    (field :name emagent-acp-tool-call-name)
    (field :kind emagent-acp-tool-call-kind)
    (field :rawInput emagent-acp-tool-call-raw-input)
    (field :rawOutput emagent-acp-tool-call-raw-output))
  (let ((content (emagent-acp-json-value (plist-get update :content))))
    (when (or content creating)
      (setf (emagent-acp-tool-call-content tool)
            (emagent-acp-session--translate-paths remote content))))
  (let ((locations (emagent-acp-json-value (plist-get update :locations))))
    (when (or locations creating)
      (setf (emagent-acp-tool-call-locations tool)
            (emagent-acp-session--translate-paths remote locations))))
  (let ((status (emagent-acp-json-value (plist-get update :status))))
    (cond (status (setf (emagent-acp-tool-call-status tool) status))
          (creating (setf (emagent-acp-tool-call-status tool) "pending")))))

(defun emagent-acp-session--tool-call (session update creating)
  "Apply a tool call UPDATE to SESSION.
CREATING is non-nil for `tool_call', nil for `tool_call_update'.
An update for an unknown id creates the tool call, and a second
`tool_call' for a known id patches it."
  (let* ((id (plist-get update :toolCallId))
         (table (emagent-acp-session-tool-calls session))
         (tool (gethash id table))
         (new (null tool)))
    (when (stringp id)
      (when new
        (setq tool (emagent-acp-tool-call--make :id id))
        (puthash id tool table)
        (emagent-acp-session--close-open-message session)
        (push tool (emagent-acp-session-entries session)))
      (emagent-acp-session--patch-tool tool update (and creating new)
                                       (emagent-acp-session-remote session))
      (list :type (if new 'tool-new 'tool-update) :entry tool))))

(defun emagent-acp-session-apply (session update)
  "Reduce the `session/update' payload UPDATE into SESSION.
Return a change plist with `:type' and other keys, or nil when
the update is ignored (an unknown or malformed variant)."
  (pcase (plist-get update :sessionUpdate)
    ("agent_message_chunk" (emagent-acp-session--chunk session 'agent update))
    ("user_message_chunk" (emagent-acp-session--chunk session 'user update))
    ("agent_thought_chunk" (emagent-acp-session--chunk session 'thought update))
    ("tool_call" (emagent-acp-session--tool-call session update t))
    ("tool_call_update" (emagent-acp-session--tool-call session update nil))
    ("plan"
     (setf (emagent-acp-session-plan session) (plist-get update :entries))
     (list :type 'plan))
    ("available_commands_update"
     (setf (emagent-acp-session-commands session)
           (plist-get update :availableCommands))
     (list :type 'commands))
    ("current_mode_update"
     (when-let* ((modes (emagent-acp-session-modes session)))
       (setf (emagent-acp-session-modes session)
             (plist-put (copy-sequence modes) :currentModeId
                        (plist-get update :currentModeId))))
     (list :type 'mode))
    ("config_option_update"
     (setf (emagent-acp-session-config-options session)
           (plist-get update :configOptions))
     (list :type 'config))
    ("session_info_update"
     ;; Absent keeps the value; null clears it.
     (when (plist-member update :title)
       (setf (emagent-acp-session-title session)
             (emagent-acp-json-value (plist-get update :title))))
     (when (plist-member update :updatedAt)
       (setf (emagent-acp-session-updated-at session)
             (emagent-acp-json-value (plist-get update :updatedAt))))
     (list :type 'info))
    ("usage_update"
     (setf (emagent-acp-session-usage session)
           (list :used (plist-get update :used)
                 :size (plist-get update :size)
                 :cost (emagent-acp-json-value (plist-get update :cost))))
     (list :type 'usage))
    (_ nil)))

(defun emagent-acp-session-cancel-open-tools (session)
  "Mark every unfinished tool call of SESSION as cancelled.
Return the list of changed tool calls."
  (let ((changed nil))
    (maphash (lambda (_id tool)
               (when (member (emagent-acp-tool-call-status tool)
                             '("pending" "in_progress"))
                 (setf (emagent-acp-tool-call-status tool) "cancelled")
                 (push tool changed)))
             (emagent-acp-session-tool-calls session))
    changed))

;;;; Config options

(defun emagent-acp-session-config-option (session id)
  "Return the config option ID of SESSION, or nil."
  (seq-find (lambda (option) (equal (plist-get option :id) id))
            (emagent-acp-session-config-options session)))

(defun emagent-acp-config-option-values (option)
  "Return the selectable values of the select OPTION, flattened.
Each value is a plist with `:value', `:name', `:description'.
Groups are flattened in order."
  (let ((values nil))
    (seq-doseq (item (plist-get option :options))
      (if (plist-member item :group)
          (seq-doseq (value (plist-get item :options)) (push value values))
        (push item values)))
    (nreverse values)))

(provide 'emagent-acp-session)

;;; emagent-acp-session.el ends here
