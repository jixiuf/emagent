;;; emagent.el --- Chat with ACP agents in Org buffers -*- lexical-binding: t; -*-

;; Author: hsaliak
;; Version: 0.1.0
;; URL: https://github.com/hsaliak/emagent
;; Keywords: tools, processes, outlines
;; Package-Requires: ((emacs "29.1") (emagent-acp-client "0.1.0"))
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `emagent' opens an Org chat buffer on an ACP agent session.
;;
;; The buffer is a view of an `emagent-acp-session'; the session is the
;; source of truth.  A view subscribes to its session and queues render
;; operations.  A timer renders the queue at most every
;; `emagent-render-interval'.  Agent text is line-buffered and converted
;; from Markdown to Org one complete line at a time (`emagent-org').
;; Tool calls, plans and permission requests are sections that are
;; patched in place through markers, so the buffer is never searched.
;;
;; A session may have many views, a connection many sessions, and there
;; is no current session: every command acts on the view of the buffer
;; where it runs, and every callback gets its view or session.
;;
;; This file uses only the public API of `emagent-acp-client'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'button)
(require 'imenu)
(require 'json)
(require 'org)
(require 'project)
(require 'url-util)
(require 'emagent-acp-client)
(require 'emagent-acp-fs)
(require 'emagent-acp-path)
(require 'emagent-acp-terminal)
(require 'emagent-agents)
(require 'emagent-org)

;;;; Options

(defcustom emagent-render-interval 0.05
  "Seconds between two renders of one chat buffer."
  :type 'number
  :group 'emagent)

(defcustom emagent-flush-delay 0.3
  "Seconds of silence after which an incomplete line is shown."
  :type 'number
  :group 'emagent)

(defcustom emagent-fold-tool-calls t
  "Non-nil means tool call sections start folded."
  :type 'boolean
  :group 'emagent)

(defcustom emagent-fold-thoughts t
  "Non-nil means thought sections are folded when they end."
  :type 'boolean
  :group 'emagent)

(defcustom emagent-tool-output-lines 20
  "Lines of each tool output block to show before a \"show all\" button.
nil means show everything."
  :type '(choice (const :tag "All" nil) integer)
  :group 'emagent)

(defcustom emagent-permission-policy 'ask
  "The permission policy of new sessions.
`ask' shows each request in the chat buffer.  `allow' selects the
first allow option of each request, `reject' the first reject
option.  Change it for one session with \\[emagent-set-permission-policy]."
  :type '(choice (const ask) (const allow) (const reject))
  :group 'emagent)

(defcustom emagent-paste-file-threshold nil
  "Pastes above this size are attached as a file instead of inserted.
nil means never.  Otherwise a cons (CHARACTERS . LINES): a paste with
more characters or more lines than that goes to a file."
  :type '(choice (const :tag "Never" nil)
                 (cons :tag "Above"
                       (integer :tag "Characters")
                       (integer :tag "Lines")))
  :group 'emagent)

(defcustom emagent-paste-directory (locate-user-emacs-file "emagent/pastes/")
  "Directory where long pastes are saved as text files."
  :type 'directory
  :group 'emagent)

(defcustom emagent-history-file (locate-user-emacs-file "emagent-history.el")
  "File that keeps the prompt history between Emacs sessions."
  :type 'file
  :group 'emagent)

(defcustom emagent-history-length 200
  "Number of prompts to keep in `emagent-history-file'."
  :type 'integer
  :group 'emagent)

(defcustom emagent-turn-end-functions '(emagent-review-after-turn)
  "Functions called with the view and the stop reason after each turn.
They run from a timer after the turn is rendered, never from the
process filter.  The default updates the review buffers in the
background (`emagent-review-after-turn')."
  :type 'hook
  :group 'emagent)

(defcustom emagent-turn-start-functions nil
  "Functions called with the view and the prompt text when a turn starts.
They run right after the prompt is sent, with the chat buffer
current, and before `emagent-turn-end-functions' of that turn.  An
error in one is reported and skipped."
  :type 'hook
  :group 'emagent)

(defcustom emagent-permission-request-functions nil
  "Functions called with the view and the params of a permission request.
They only observe: the policy and the user still decide.  They
run from a timer, once for each chat that shows the session, with
the chat buffer current, and only when the request is still open.
Requests that the policy answers do not call them."
  :type 'hook
  :group 'emagent)

(defcustom emagent-session-created-functions nil
  "Functions called with the view when a session is attached to it.
This covers new, loaded and resumed sessions.  They run from a
timer with the chat buffer current, and not when the chat was
detached first, so each call pairs with a later
`emagent-session-closed-functions' call.  Use `emagent-view-session'
to get the session of the view."
  :type 'hook
  :group 'emagent)

(defcustom emagent-session-closed-functions nil
  "Functions called with the view when its chat buffer stops showing a session.
They run while the chat buffer is being killed, with it current,
before emagent removes the view and before the session is closed.
To find whether this is the last chat of the session, compare
`(equal (emagent-session-views (emagent-view-session view)) (list view))'.
To find when a session ends, subscribe with `emagent-acp-session-subscribe'."
  :type 'hook
  :group 'emagent)

(defcustom emagent-permission-prompt t
  "Non-nil means also ask a permission request in the minibuffer.
emagent asks only when the chat is in the selected window and no
minibuffer is active; else the request waits in the chat, and
\\[emagent-answer-permission] answers it there."
  :type 'boolean
  :group 'emagent)

(defcustom emagent-stderr-max-size 200000
  "Characters of agent standard error to keep in its log buffer."
  :type 'integer
  :group 'emagent)

(defcustom emagent-spinner-frames
  '("⠋" "⠙" "⠹" "⠸" "⠼" "⠴" "⠦" "⠧" "⠇" "⠏")
  "The frames of the spinner in the header line, or nil for no spinner.
It turns only while its session works, from a timer that stops
when the session is idle."
  :type '(repeat string)
  :group 'emagent)

(defcustom emagent-spinner-interval 0.12
  "Seconds between two frames of the spinner."
  :type 'number
  :group 'emagent)

(defface emagent-tool-pending '((t :inherit shadow))
  "Face of the icon of a tool call that has not started."
  :group 'emagent)

(defface emagent-tool-running '((t :inherit warning))
  "Face of the icon of a tool call in progress."
  :group 'emagent)

(defface emagent-tool-done '((t :inherit success))
  "Face of the icon of a completed tool call."
  :group 'emagent)

(defface emagent-tool-failed '((t :inherit error))
  "Face of the icon of a failed tool call."
  :group 'emagent)

(defface emagent-tool-cancelled '((t :inherit shadow))
  "Face of the icon of a cancelled tool call."
  :group 'emagent)

(defface emagent-header-ask '((t :inherit warning :weight bold))
  "Face of the count of open permission requests in the header line."
  :group 'emagent)

(defface emagent-header-busy '((t :inherit success))
  "Face of the spinner and the state while the session works."
  :group 'emagent)

(defface emagent-prompt '((t :inherit (bold font-lock-keyword-face)))
  "Face of the prompt glyph before the input."
  :group 'emagent)

(defface emagent-prompt-busy '((t :inherit (bold shadow)))
  "Face of the prompt glyph while the agent works."
  :group 'emagent)

(defcustom emagent-prompt-string "❯ "
  "The prompt before the input: a string, or a function of the view.
The function returns the string to show while the agent is idle, for
example `emagent-prompt-with-agent'.  The text in the buffer is the
string, or \"❯ \" for a function; the function changes only what is
displayed, so the prompt can show live state.  It must not start
with `*'."
  :type '(choice string function)
  :group 'emagent)

(defun emagent-prompt-with-agent (view)
  "Return a prompt for VIEW that names the agent and a non-default policy."
  (let ((policy (when-let* ((session (emagent--view-session view)))
                  (emagent-session-policy session))))
    (format "%s%s ❯ " (emagent-acp-connection-name (emagent--view-connection view))
            (if (memq policy '(nil ask)) "" (format "[%s]" policy)))))

(defcustom emagent-placeholder 'default
  "Hint shown after the prompt while the input is empty.
The value `default' builds it from `emagent-send-on-return'; nil shows none."
  :type '(choice (const :tag "Default" default) (const :tag "None" nil) string)
  :group 'emagent)

(defun emagent--placeholder-text ()
  "Return the hint for an empty input, or nil."
  (pcase emagent-placeholder
    ('default (if emagent-send-on-return
                  "Message the agent: RET sends, C-j adds a line, / commands, @ files"
                "Message the agent: C-c C-c sends, RET adds a line, / commands, @ files"))
    ((pred stringp) emagent-placeholder)))

(defcustom emagent-transcript-max-size 500000
  "Characters of transcript that a chat buffer keeps, or nil for no limit.
Past it, the oldest text goes, a slice at a time, cut at a
heading or a paragraph that is not in a tool call or a block.  A note
at the top says so; \\[emagent-export-org] still shows the whole
conversation.  Whole-buffer work (fontification, search, folding)
grows with the size of the buffer, not with the speed of the stream."
  :type '(choice (const :tag "No limit" nil) integer)
  :group 'emagent)

(defcustom emagent-keep-input-visible t
  "Non-nil means output scrolls the window to keep the input in view.
Only a window whose point is in the input follows; a window that you
moved into the transcript to read stays where it is."
  :type 'boolean
  :group 'emagent)

(defcustom emagent-large-input-lines 12
  "Ask before RET or \\[emagent-send] sends an input of more lines than this.
nil never asks.  It guards against sending a large paste by accident."
  :type '(choice (const :tag "Never ask" nil) integer)
  :group 'emagent)

(defcustom emagent-send-on-return t
  "Non-nil means RET in the input sends the prompt, as in a shell.
The newline keys of `emagent-mode-map' then add a line.  When nil, RET
adds a line and only \\[emagent-send] sends."
  :type 'boolean
  :group 'emagent)

(defface emagent-header-dim '((t :inherit shadow))
  "Face of the secondary text in the header line."
  :group 'emagent)

;;;; State

(defvar emagent--sessions-changed-hook nil
  "Hook run, with no arguments, when a view attaches or detaches a session.
The session overview (`emagent-list-sessions') uses it to refresh.
It only schedules work: no function of it may render.")

(defvar emagent--connections nil
  "The connections that `emagent' started, newest first.
A registry, not a current connection: commands find their
connection through the view of their buffer.")

(defvar emagent-history nil
  "The prompt history, newest first.")

(defvar emagent--history-loaded nil
  "Non-nil when `emagent-history-file' was read.")

(cl-defstruct (emagent--view
               (:constructor emagent--view-make)
               (:copier nil))
  "One chat buffer that shows one session."
  (buffer nil) (connection nil) (session nil) (directory nil)
  (true-directory-cache nil :documentation "Cache of (DIRECTORY . TRUENAME).")
  (subscriber nil :documentation "The function given to the session.")
  (output nil :documentation "Marker at the end of the transcript.
The input area of the prompt follows it, up to the end of the buffer.")
  (ops nil :documentation "Render operations, newest first.  A string is text.")
  (partial "" :documentation "Text of the current line not yet shown.")
  (last-text 0.0 :documentation "Time when text last arrived.")
  (role nil :documentation "Role of the message being shown, or nil.")
  (converter nil :documentation "The `emagent-org-converter' of the message.")
  (line-start t :documentation "Non-nil when the output is at a line start.")
  (section 'none :documentation "One of `none', `you', `assistant', `sub'.")
  (thought nil :documentation "Marker at the open thought heading.")
  (regions (make-hash-table :test #'equal)
           :documentation "Section key -> (START . END) markers.")
  (dirty nil :documentation "Section keys to patch.")
  (plan nil :documentation "Section key of the plan of this turn.")
  (expanded (make-hash-table :test #'equal)
            :documentation "Tool ids whose output is shown in full.")
  (terminals (make-hash-table :test #'equal)
             :documentation "terminalId -> listener function.")
  (input nil :documentation "Marker at the start of the text that the user types.
The read-only prompt lies between `output' and `input'.")
  (placeholder nil :documentation "Overlay that shows a hint while the input is empty.")
  (trimmed 0 :documentation "Characters of old transcript removed from the buffer.")
  (trim-next nil :documentation "Output position before which no trim is tried again.")
  (unseen nil :documentation "Non-nil when a turn ended or a request came while no window showed the chat.")
  (attachments nil :documentation "Attachment plists for the next prompt, newest first.
A plist has `:file' PATH, or `:text', `:uri' and `:label' for a region.")
  (echo-remaining nil :documentation "Our prompt text still expected back as an
echoed user chunk, or nil.")
  (echo-held nil :documentation "Changes held while matching an echoed prompt, newest first.")
  (timer nil)
  (spinner nil :documentation "Timer of the spinner while the session works.")
  (frame 0 :documentation "Index of the current spinner frame."))

(defvar-local emagent--buffer-view nil
  "The view of this chat buffer.")

(defvar-local emagent--on-session nil
  "Function called with the view when its session is ready, or nil.")

(defvar-local emagent--pending-prompt nil
  "Prompt waiting for the first session of this chat, or nil.
It is a list (TEXT NO-HISTORY); see `emagent-send-text'.")

(defvar-local emagent--session-options nil
  "More keys for `emagent-acp-session-new', or a function that returns them.
The function is called with the ready connection.")

;;;; Small helpers

(defun emagent--one-line (text)
  "Return TEXT on one line, for headings.
Newlines and every other control character, including the escape
that starts a terminal sequence, become a space: agent text must not
add a line, a heading or a control sequence."
  (string-trim (replace-regexp-in-string "[\0-\037\177\u0080-\u009f]+" " " (or text ""))))

(defcustom emagent-title-width 48
  "Maximum characters of a session title shown in the header line.
A longer title is cut with an ellipsis.  nil shows it in full."
  :type '(choice (const :tag "No limit" nil) natnum)
  :group 'emagent)

(defun emagent--truncate-title (title)
  "Return TITLE cut to `emagent-title-width', for the header line."
  (if (and emagent-title-width (> (length title) emagent-title-width))
      (concat (substring title 0 emagent-title-width) "…")
    title))

(defun emagent--plist (object key)
  "Return the value of KEY in the UI plist of OBJECT.
OBJECT is a session or connection."
  (plist-get (if (emagent-acp-session-p object)
                 (emagent-acp-session-plist object)
               (emagent-acp-connection-plist object))
             key))

(defun emagent--plist-put (object key value)
  "Set KEY to VALUE in the UI plist of OBJECT (a session or connection)."
  (if (emagent-acp-session-p object)
      (setf (emagent-acp-session-plist object)
            (plist-put (emagent-acp-session-plist object) key value))
    (setf (emagent-acp-connection-plist object)
          (plist-put (emagent-acp-connection-plist object) key value))))

(defun emagent--session-views (session)
  "Return the live views of SESSION."
  (seq-filter (lambda (view) (buffer-live-p (emagent--view-buffer view)))
              (emagent--plist session :emagent-views)))

(defun emagent-session-views (session)
  "Return the live chat views of SESSION."
  (emagent--session-views session))

(defun emagent-view-session (view)
  "Return the session VIEW shows, or nil."
  (and (emagent--view-p view) (emagent--view-session view)))

(defun emagent-session-busy-p (session)
  "Return non-nil when SESSION has work in progress.
The session states are `prompting', `cancelling' and `loading'."
  (memq (emagent-acp-session-state session) '(prompting cancelling loading)))

(defun emagent--view ()
  "Return the view of the current buffer, or signal an error."
  (or emagent--buffer-view (user-error "Not in an emagent chat buffer")))

(defun emagent--session (&optional view)
  "Return the session of VIEW (default: this buffer), or signal an error."
  (or (emagent--view-session (or view (emagent--view)))
      (user-error "The session is not ready yet")))

;;;; The change subscriber

(defun emagent--push (view op)
  "Queue the render OP in VIEW and schedule a render."
  (push op (emagent--view-ops view))
  (emagent--schedule view))

(defun emagent--mark-dirty (view key)
  "Queue a patch of the section KEY of VIEW when it is shown."
  (when (gethash key (emagent--view-regions view))
    (cl-pushnew key (emagent--view-dirty view) :test #'equal)
    (emagent--schedule view)))

(defun emagent--render-change (view change)
  "Queue the rendering of the session CHANGE in VIEW."
  (let ((entry (plist-get change :entry)))
    (pcase (plist-get change :type)
      ('message-new
       (push (list 'message (emagent-acp-message-role entry)) (emagent--view-ops view))
       (when-let* ((text (plist-get change :text)))
         (push text (emagent--view-ops view)))
       (when (emagent-acp-message-done entry)
         (push '(finish) (emagent--view-ops view)))
       (setf (emagent--view-last-text view) (float-time))
       (emagent--schedule view))
      ('message-append
       (when-let* ((text (plist-get change :text)))
         (push text (emagent--view-ops view))
         (setf (emagent--view-last-text view) (float-time))
         (emagent--schedule view)))
      ('tool-new
       (emagent--push view (list 'tool (emagent-acp-tool-call-id entry))))
      ('tool-update
       (emagent--mark-dirty view (list 'tool (emagent-acp-tool-call-id entry))))
      ('plan
       (if (emagent--view-plan view)
           (emagent--mark-dirty view (emagent--view-plan view))
         (let ((key (list 'plan (float-time))))
           (setf (emagent--view-plan view) key)
           (emagent--push view key))))
      ('permission
       (emagent--push view (list 'permission (plist-get change :params))))
      ('permission-done
       (emagent--mark-dirty view (list 'permission (plist-get change :params))))
      ('turn-end
       (emagent--push view (list 'end (plist-get change :stop-reason))))
      (_ (emagent--update-mode-line view)))))

(defun emagent--echoes-prompt-p (connection)
  "Return non-nil when the agent of CONNECTION echoes our prompt back."
  (when-let* ((name (emagent-acp-connection-name connection)))
    (plist-get (emagent-agent name) :echoes-prompt)))

(defun emagent--echo-reset (view)
  "Forget any echoed prompt held in VIEW."
  (setf (emagent--view-echo-remaining view) nil
        (emagent--view-echo-held view) nil))

(defun emagent--echo-start (view text)
  "Prepare to hold an echo of TEXT in VIEW, when the agent echoes prompts."
  (if (and (stringp text)
           (not (string-empty-p text))
           (emagent--echoes-prompt-p (emagent--view-connection view)))
      (setf (emagent--view-echo-remaining view) text
            (emagent--view-echo-held view) nil)
    (emagent--echo-reset view)))

(defun emagent--echo-release (view)
  "Show the echoed-prompt chunks held in VIEW, then stop holding."
  (let ((held (nreverse (emagent--view-echo-held view))))
    (emagent--echo-reset view)
    (dolist (change held)
      (emagent--render-change view change))))

(defun emagent--echo-change-p (session change)
  "Return non-nil when CHANGE is a candidate echoed chunk of SESSION."
  (and (memq (emagent-acp-session-state session) '(prompting cancelling))
       (memq (plist-get change :type) '(message-new message-append))
       (let ((entry (plist-get change :entry)))
         (and entry
              (eq (emagent-acp-message-role entry) 'user)
              (null (emagent-acp-message-id entry))
              (stringp (plist-get change :text))))))

(defun emagent--echoed-message-p (session message)
  "Return non-nil when MESSAGE is an echoed prompt of SESSION."
  (and message (memq message (emagent--plist session :emagent-echoes))))

(defun emagent--mark-echoed (session changes)
  "Mark the message entries of CHANGES as echoed prompts of SESSION."
  (dolist (change changes)
    (let ((entry (plist-get change :entry)))
      (when (and entry
                 (not (memq entry (emagent--plist session :emagent-echoes))))
        (emagent--plist-put session :emagent-echoes
                            (cons entry (emagent--plist session :emagent-echoes)))))))

(defun emagent--echo-hold (view change)
  "Hold CHANGE while it matches the echoed prompt of VIEW.
Return non-nil when CHANGE was held or dropped.  Otherwise show the
chunks held so far and return nil."
  (let* ((text (plist-get change :text))
         (remaining (emagent--view-echo-remaining view)))
    (cond
     ((not (string-prefix-p text remaining))
      (emagent--echo-release view)
      nil)
     ((equal text remaining)
      (when-let* ((session (emagent--view-session view)))
        (emagent--mark-echoed session
                              (cons change (emagent--view-echo-held view))))
      (emagent--echo-reset view)
      t)
     (t
      (setf (emagent--view-echo-remaining view) (substring remaining (length text))
            (emagent--view-echo-held view) (cons change (emagent--view-echo-held view)))
      t))))

(defun emagent--echo-visible-change-p (change)
  "Return non-nil when CHANGE renders into the transcript."
  (memq (plist-get change :type)
        '(message-new message-append tool-new tool-update
                      plan permission permission-done turn-end)))

(defun emagent--on-change (view session change)
  "Queue the rendering of CHANGE of SESSION in VIEW."
  (cond
   ((and (emagent--view-echo-remaining view)
         (emagent--echo-change-p session change))
    (unless (emagent--echo-hold view change)
      (emagent--render-change view change)))
   (t
    (when (and (emagent--view-echo-remaining view)
               (emagent--echo-visible-change-p change))
      (emagent--echo-release view))
    (emagent--render-change view change))))

(defun emagent--mark-unseen (view)
  "Mark VIEW as new unless a window displays it."
  (unless (or (emagent--view-unseen view) (emagent--view-visible-p view))
    (setf (emagent--view-unseen view) t)
    (emagent--update-global-mode-line)))

(defun emagent--note (view text)
  "Show TEXT as a note line in VIEW."
  (emagent--mark-unseen view)
  (emagent--push view (list 'note text)))

;;;; Rendering

(defun emagent--schedule (view &optional delay)
  "Render VIEW after DELAY seconds (default `emagent-render-interval').
Renders are coalesced: an armed timer is kept."
  (unless (emagent--view-timer view)
    (setf (emagent--view-timer view)
          (run-at-time (or delay emagent-render-interval) nil
                       #'emagent--render view))))

(defun emagent--render (view &optional force)
  "Render the queued operations of VIEW into its buffer.
FORCE shows an incomplete line at once."
  (when-let* ((timer (emagent--view-timer view)))
    (cancel-timer timer)
    (setf (emagent--view-timer view) nil))
  (let ((buffer (emagent--view-buffer view)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (let* ((output (emagent--view-output view))
               (before (marker-position output))
               (size (buffer-size))
               ;; Point at the end of the transcript follows new text; point
               ;; in the input moves with it, as the text goes in before it.
               (follow-point (= (point) output))
               (follow (seq-filter (lambda (w) (= (window-point w) output))
                                   (get-buffer-window-list buffer nil t)))
               (ops (nreverse (emagent--view-ops view)))
               (texts nil))
          (setf (emagent--view-ops view) nil)
          ;; The transcript is not part of the undo history of the input,
          ;; and the output marker advances only over transcript text.
          (set-marker-insertion-type output t)
          (let ((inhibit-read-only t)
                (buffer-undo-list t)
                (emagent--touched before))
            (save-excursion
              (dolist (op ops)
                (if (stringp op)
                    (push op texts)
                  (when texts
                    (emagent--render-chunks view texts)
                    (setq texts nil))
                  (emagent--render-op view op)))
              (when texts
                (emagent--render-chunks view texts))
              (emagent--patch-dirty view)
              (emagent--flush-partial view force))
            (emagent--protect-transcript view)
            (emagent--trim view))
          (set-marker-insertion-type output nil)
          (emagent--shift-undo (- (buffer-size) size) before)
          (when follow-point (goto-char output))
          (dolist (window follow) (set-window-point window output))
          (unless (= (buffer-size) size) (emagent--keep-input-visible view))
          (emagent--update-mode-line view))))))

;;;; Bounded transcript

(defun emagent--in-block-p (position)
  "Return non-nil when POSITION is inside an Org block."
  (save-excursion
    (goto-char position)
    (and (re-search-backward "^#\\+\\(begin\\|end\\)_" nil t)
         (eq (downcase (char-after (+ (match-beginning 0) 2))) ?b))))

(defun emagent--live-section-p (view key)
  "Return non-nil when the section KEY of VIEW can still change.
That is a tool call that has not finished, or an open permission request."
  (when-let* ((session (emagent--view-session view)))
    (pcase key
      (`(tool ,id)
       (when-let* ((tool (emagent-acp-session-tool-call session id)))
         (member (emagent-acp-tool-call-status tool) '("pending" "in_progress"))))
      (`(permission ,params) (emagent--pending-entry session params)))))

(defun emagent--trim-limit (view output)
  "Return the position that a trim of VIEW must not cut past.
It is the start of the first section that can still change, the open
thought, or OUTPUT: what a section shows is patched in place."
  (let ((limit output))
    (maphash (lambda (key region)
               (when (emagent--live-section-p view key)
                 (setq limit (min limit (marker-position (car region))))))
             (emagent--view-regions view))
    (if-let* ((thought (emagent--view-thought view)))
        (min limit (marker-position thought))
      limit)))

(defun emagent--trim-point (view from output)
  "Return where the old transcript of VIEW may be cut, at or after FROM, or nil.
The cut is before OUTPUT, at a heading or after a blank line, not
past a section that can still change, and not inside a section or a
block.  The scan runs forward once and tracks the blocks it passes."
  (let ((limit (emagent--trim-limit view output))
        (regions nil) (found nil) (tries 0))
    (maphash (lambda (_key region) (push region regions)) (emagent--view-regions view))
    (save-excursion
      (let ((in-block (emagent--in-block-p from)))
        (goto-char from)
        (while (and (not found) (< tries 60) (< (point) limit)
                    (re-search-forward "^\\*+ \\|^$\\|^#\\+\\(begin\\|end\\)_" limit t))
          (let ((beginning (match-beginning 0)))
            (cond
             ((match-beginning 1)
              (setq in-block (eq (downcase (char-after (+ beginning 2))) ?b)))
             (t
              (cl-incf tries)
              ;; An empty match (a blank line) does not move point: step over it.
              (when (= beginning (match-end 0)) (forward-line 1))
              (let ((candidate (if (eq (char-after beginning) ?*)
                                   beginning
                                 (min (1+ beginning) limit))))
                (when (and (<= candidate limit)
                           (not in-block)
                           (not (seq-some (lambda (region)
                                            (and (< (car region) candidate)
                                                 (< candidate (cdr region))))
                                          regions)))
                  (setq found candidate)))))))))
    found))

(defun emagent--trim-cut (view start cut)
  "Delete the transcript of VIEW from START to CUT and note it at the top.
Forget the regions that were deleted."
  (cl-incf (emagent--view-trimmed view) (- cut start))
  (save-excursion
    (delete-region start cut)
    (maphash (lambda (key region)
               (when (<= (cdr region) start)
                 (set-marker (car region) nil)
                 (set-marker (cdr region) nil)
                 (when (eq (car key) 'tool)
                   (remhash (cadr key) (emagent--view-expanded view)))
                 (remhash key (emagent--view-regions view))))
             (emagent--view-regions view))
    (goto-char (point-min))
    (when (get-text-property (point-min) 'emagent-trim)
      (delete-region (point-min) (progn (forward-line 1) (point))))
    (goto-char (point-min))
    (insert (propertize
             (format "# Earlier output removed from this buffer: %d KB.  M-x emagent-export-org shows all.\n"
                     (/ (emagent--view-trimmed view) 1024))
             'face 'shadow 'emagent-trim t
             'read-only t 'front-sticky '(read-only) 'rear-nonsticky '(read-only)))))

(defun emagent--trim (view)
  "Drop the oldest transcript of VIEW when it is over the size limit.
The limit is `emagent-transcript-max-size'.  A trim cuts a small slice.
Call this with `inhibit-read-only' bound."
  (let ((max emagent-transcript-max-size)
        (output (marker-position (emagent--view-output view))))
    (when (and max (> output max)
               (>= output (or (emagent--view-trim-next view) 0)))
      (let* ((start (if (get-text-property (point-min) 'emagent-trim)
                        (save-excursion (goto-char (point-min)) (forward-line 1) (point))
                      (point-min)))
             ;; Cut a small slice: the pause grows with the text deleted.
             (target (- output (- max (min (/ max 10) 30000))))
             (cut (and (> target start) (emagent--trim-point view target output))))
        (if (null cut)
            ;; Do not search again until the buffer grew.
            (setf (emagent--view-trim-next view) (+ output (/ max 5)))
          (setf (emagent--view-trim-next view) nil)
          (emagent--trim-cut view start cut))))))

(defun emagent--keep-input-visible (view)
  "Scroll the windows of VIEW whose point is in the input to show the input.
A window with point in the transcript is not touched."
  (when emagent-keep-input-visible
    (let ((input (emagent--view-input view)))
      (dolist (window (get-buffer-window-list (current-buffer) nil t))
        (when (and (>= (window-point window) input)
                   (not (pos-visible-in-window-p (point-max) window)))
          (with-selected-window window (recenter -1)))))))

(defun emagent--shift-range (range shift position)
  "Move the positions (BEG . END) of RANGE by SHIFT.
Only a RANGE that starts at or after POSITION moves."
  (when (>= (car range) position)
    (setcar range (+ (car range) shift))
    (setcdr range (+ (cdr range) shift))))

(defun emagent--shift-undo-entry (cell shift position)
  "Move the positions of the undo entry in the car of CELL by SHIFT.
Only positions at or after POSITION move.  The entry kinds are
described in `buffer-undo-list'."
  (let ((elt (car cell)))
    (cond ((integerp elt)
           (when (>= elt position) (setcar cell (+ elt shift))))
          ((atom elt) nil)
          ((integerp (car elt))
           (when (integerp (cdr elt)) (emagent--shift-range elt shift position)))
          ((stringp (car elt))
           (let ((at (cdr elt)))
             (when (and (integerp at) (>= (abs at) position))
               (setcdr elt (if (natnump at) (+ at shift) (- at shift))))))
          ((null (car elt))
           (emagent--shift-range (nthcdr 3 elt) shift position)))))

(defun emagent--shift-undo (shift position)
  "Move the undo entries after POSITION by SHIFT characters.
The renderer inserts the transcript above the input area without
undo records, so the records of the input must move with it."
  (unless (or (zerop shift) (atom buffer-undo-list))
    (let ((list buffer-undo-list))
      (while list
        (emagent--shift-undo-entry list shift position)
        (setq list (cdr list))))))

(defun emagent--insert (text &optional role)
  "Insert TEXT at point with the transcript ROLE property."
  (insert (if role (propertize text 'emagent-role role) text)))

(defun emagent--clean (text)
  "Return TEXT with terminal control sequences neutralized."
  (if (string-match-p "[\0-\b\v\f\r\016-\037\177]" text)
      (emagent-acp-terminal-display-text text)
    text))

(defun emagent--convert (view line)
  "Convert the Markdown LINE of the current message of VIEW.
LINE continues an incomplete line when the output is not at a line start."
  (let ((converter (emagent--view-converter view)))
    (if (emagent--view-line-start view)
        (emagent-org-convert-line converter line)
      ;; The start of the line was shown already, so only inline
      ;; markup applies, and not inside a fence.
      (if (emagent-org-converter-fence converter)
          line
        (emagent-org--inline line)))))

(defun emagent--render-chunks (view chunks)
  "Render a nonempty list of CHUNKS, newest first, into VIEW."
  (emagent--render-text view (if (cdr chunks)
                                (mapconcat #'identity (nreverse chunks) "")
                              (car chunks))))

(defun emagent--render-text (view text)
  "Show the complete lines of TEXT, a message continuation, in VIEW.
The incomplete last line waits in the partial slot."
  (if (null (emagent--view-role view))
      ;; Text without a message: the model never produces it, but a
      ;; view opened mid-stream may.  Start an agent message.
      (progn (emagent--start-message view 'agent)
             (emagent--render-text view text))
    (let* ((partial (emagent--view-partial view))
           (data (if (string-empty-p partial) text (concat partial text)))
           (end (and (string-search "\n" data)
                     (cl-position ?\n data :from-end t))))
      (if (null end)
          (setf (emagent--view-partial view) data)
        (let* ((next (1+ end))
               ;; Include the last newline: `string-lines' drops its final
               ;; terminator but preserves each blank physical line.  Its
               ;; literal search avoids regexp match data for every line.
               (lines (string-lines (emagent--clean (substring data 0 next))))
               (tail lines))
          (setf (emagent--view-partial view)
                (if (= next (length data)) "" (substring data next)))
          (goto-char (emagent--view-output view))
          (while tail
            (setcar tail (emagent--convert view (car tail)))
            (setf (emagent--view-line-start view) t)
            (setq tail (cdr tail)))
          ;; The final empty entry restores the last newline when joining.
          (let ((output (mapconcat #'identity (nconc lines (list "")) "\n")))
            ;; OUTPUT was just allocated.  Tag it without making another
            ;; copy of the whole batch.
            (put-text-property 0 (length output) 'emagent-role
                               (emagent--view-role view) output)
            (insert output)))))))

(defun emagent--flush-partial (view force)
  "Show the incomplete line of VIEW after `emagent-flush-delay' of silence.
FORCE shows it at once.  A line start that may be Org structure (a
fence, heading or drawer) waits for its line end."
  (let ((partial (emagent--view-partial view)))
    (unless (or (string-empty-p partial)
                (null (emagent--view-role view))
                ;; Structure waits for its newline or the message end.
                (and (emagent--view-line-start view)
                     (string-match-p "\\`[ \t]*[`~#*:,|]" partial)))
      (if (or force
              (>= (- (float-time) (emagent--view-last-text view))
                  emagent-flush-delay))
          (progn
            (goto-char (emagent--view-output view))
            (emagent--insert (emagent--convert view (emagent--clean partial))
                             (emagent--view-role view))
            (setf (emagent--view-partial view) ""
                  (emagent--view-line-start view) nil))
        (emagent--schedule view emagent-flush-delay)))))

(defun emagent--ensure-assistant (view)
  "Insert an Assistant heading in VIEW unless the output is under one."
  (unless (memq (emagent--view-section view) '(assistant sub))
    (goto-char (emagent--view-output view))
    (insert "* Assistant\n")
    (setf (emagent--view-section view) 'assistant)))

(defun emagent--start-message (view role)
  "Start showing a message with ROLE in VIEW."
  (goto-char (emagent--view-output view))
  (pcase role
    ('user
     ;; `emagent-turn' marks the start of a turn for navigation and imenu.
     (insert (propertize "* You\n" 'emagent-turn t))
     (setf (emagent--view-section view) 'you))
    ('thought
     (emagent--ensure-assistant view)
     (setf (emagent--view-thought view) (point-marker))
     (insert "** Thinking\n")
     (setf (emagent--view-section view) 'sub))
    (_
     (unless (eq (emagent--view-section view) 'assistant)
       (insert "* Assistant\n"))
     (setf (emagent--view-section view) 'assistant)))
  (setf (emagent--view-role view) role
        (emagent--view-converter view)
        (emagent-org-converter-make :level (if (eq role 'thought) 3 2))
        (emagent--view-partial view) ""
        (emagent--view-line-start view) t))

(defun emagent--finish-message (view)
  "Finish the current message of VIEW: flush, close blocks, fold."
  (when-let* ((role (emagent--view-role view)))
    (goto-char (emagent--view-output view))
    (let ((partial (emagent--view-partial view)))
      (unless (string-empty-p partial)
        (emagent--insert (emagent--convert view (emagent--clean partial)) role)
        (setf (emagent--view-line-start view) nil)))
    (unless (emagent--view-line-start view) (insert "\n"))
    (when-let* ((close (emagent-org-converter-close (emagent--view-converter view))))
      (insert close "\n"))
    (when-let* ((start (emagent--view-thought view)))
      (when emagent-fold-thoughts
        (emagent--fold start (emagent--view-output view) t))
      (set-marker start nil)
      (setf (emagent--view-thought view) nil))
    (setf (emagent--view-role view) nil
          (emagent--view-partial view) ""
          (emagent--view-line-start view) t)))

(defun emagent--render-op (view op)
  "Render the operation OP in VIEW."
  (pcase op
    (`(message ,role)
     (emagent--finish-message view)
     (emagent--start-message view role))
    ('(finish) (emagent--finish-message view))
    (`(end ,reason)
     (emagent--finish-message view)
     (setf (emagent--view-plan view) nil)
     (unless (equal reason "end_turn")
       (emagent--insert-note view (format "Stopped: %s" (or reason "error"))))
     (run-at-time 0 nil #'emagent--run-turn-end view reason))
    (`(note ,text)
     (emagent--finish-message view)
     (emagent--insert-note view text))
    (_
     (emagent--finish-message view)
     (emagent--ensure-assistant view)
     (emagent--insert-section view op))))

(defun emagent--run-view-hook (hook view &rest args)
  "Call each function of HOOK with VIEW and ARGS in the buffer of VIEW.
HOOK is a hook variable.  Report an error in one function and go on.
Do nothing when the buffer is dead."
  (when (buffer-live-p (emagent--view-buffer view))
    (with-current-buffer (emagent--view-buffer view)
      ;; `run-hook-wrapped' handles local values, `t' and a lone function.
      (run-hook-wrapped
       hook
       (lambda (function)
         (condition-case-unless-debug err
             (apply function view args)
           (error (message "emagent: %s: %s" function (error-message-string err))))
         nil)))))

(defcustom emagent-notify-when-hidden t
  "Non-nil means say in the echo area when a turn ends in a hidden chat.
The mode line marks the chat as unseen either way."
  :type 'boolean
  :group 'emagent)

(defun emagent--run-turn-end (view reason)
  "Run `emagent-turn-end-functions' for VIEW with the stop REASON.
When no window shows the chat, say in the echo area that it ended."
  (when (buffer-live-p (emagent--view-buffer view))
    (unless (emagent--view-visible-p view)
      (emagent--mark-unseen view)
      (when emagent-notify-when-hidden
        (message "emagent: %s finished (%s)" (buffer-name (emagent--view-buffer view))
                 (or reason "error"))))
    (emagent--update-global-mode-line)
    (emagent--run-view-hook 'emagent-turn-end-functions view reason)))

(defun emagent--insert-note (view text)
  "Insert the note TEXT at the output of VIEW."
  (goto-char (emagent--view-output view))
  (insert (propertize (concat ": " (emagent--one-line text) "\n") 'face 'shadow)))

;;;; Sections

(defun emagent--fold (start end fold)
  "FOLD (or unfold) the body of the section between START and END."
  (save-excursion
    (goto-char start)
    (let ((eol (line-end-position)))
      (when (< eol (1- end))
        (org-fold-region eol (1- end) fold 'outline)))))

(defun emagent--folded-p (start)
  "Return non-nil when the section at START is folded."
  (save-excursion
    (goto-char start)
    (let ((eol (line-end-position)))
      (and (< eol (point-max)) (org-fold-folded-p (1+ eol) 'outline)))))

(defun emagent--section-text (view key)
  "Return the Org text of the section KEY of VIEW, or nil."
  (let ((session (emagent--view-session view)))
    (when session
      (pcase key
        (`(tool ,id)
         (when-let* ((tool (emagent-acp-session-tool-call session id)))
           (emagent--tool-text view tool)))
        (`(plan . ,_) (emagent--plan-text (emagent-acp-session-plan session)))
        (`(permission ,params) (emagent--permission-text session params))))))

(defun emagent--insert-section (view key)
  "Insert the section KEY at the output of VIEW and remember its markers."
  (when-let* ((text (emagent--section-text view key)))
    (goto-char (emagent--view-output view))
    (let ((start (point-marker)))
      (insert text)
      ;; `emagent-section' lets commands and key bindings find the
      ;; section at point without searching.
      (put-text-property start (point) 'emagent-section key)
      (let ((end (point-marker)))
        (puthash key (cons start end) (emagent--view-regions view))
        (when (and (eq (car key) 'tool) emagent-fold-tool-calls)
          (emagent--fold start end t))
        (setf (emagent--view-section view) 'sub)))))

(defun emagent--patch-dirty (view)
  "Patch the dirty sections of VIEW in place."
  (let ((keys (emagent--view-dirty view)))
    (setf (emagent--view-dirty view) nil)
    (dolist (key keys)
      (let ((region (gethash key (emagent--view-regions view)))
            (text (emagent--section-text view key)))
        (when (and region text)
          (let* ((start (car region)) (end (cdr region))
                 (folded (emagent--folded-p start)))
            ;; Insert, then delete: markers of the neighbours stay right.
            (emagent--touch start)
            (goto-char start)
            (insert text)
            (put-text-property start (point) 'emagent-section key)
            (delete-region (point) end)
            (set-marker end (point))
            (when folded (emagent--fold start end t))))))))

(defun emagent--expand (view id)
  "Show all output of the tool ID in VIEW."
  (puthash id t (emagent--view-expanded view))
  (emagent--mark-dirty view (list 'tool id)))

(defun emagent--block (header text view id &optional tail)
  "Return an Org block HEADER (\"example\", \"src json\"...) with TEXT.
Long text is cut to `emagent-tool-output-lines' lines unless the
tool ID of VIEW is expanded; TAIL keeps the last lines instead of
the first.  A button shows all."
  (if (or (null text) (string-empty-p text))
      ""
    (let* ((max (and (not (gethash id (emagent--view-expanded view)))
                     emagent-tool-output-lines))
           ;; Do not split a huge string to show a few lines of it.
           (limit (and max (* 400 max)))
           (long (and limit (> (length text) limit)))
           (text (if long
                     (if tail (substring text (- limit)) (substring text 0 limit))
                   text))
           (lines (split-string (string-trim-right (emagent--clean text) "\n+") "\n"))
           (count (length lines))
           (cut (and max (> count max)))
           (shown (cond ((not cut) lines)
                        (tail (last lines max))
                        (t (seq-take lines max)))))
      (concat "#+begin_" header "\n"
              (mapconcat #'emagent-org-escape-block-line shown "\n")
              "\n#+end_" (car (split-string header)) "\n"
              (if (or cut long)
                  (concat (buttonize "[show all]" (lambda (_) (emagent--expand view id)))
                          "\n")
                "")))))

(defun emagent--json-text (object)
  "Return OBJECT as indented JSON text, or OBJECT when it is a string."
  (if (stringp object)
      object
    (let ((json (emagent-acp-json-serialize object)))
      (if (> (length json) 20000)
          json
        (or (ignore-errors
              (with-temp-buffer
                (insert json)
                (json-pretty-print-buffer)
                (buffer-string)))
            json)))))

(defun emagent--view-directory-truename (view)
  "Return the true name of the directory of VIEW.
The result is cached in VIEW, because a rendered location calls this
and a remote `file-truename' would ask the host every time."
  (let ((directory (emagent--view-directory view)))
    (when directory
      (let ((cache (emagent--view-true-directory-cache view)))
        (if (and cache (equal (car cache) directory))
            (cdr cache)
          (let ((true (or (ignore-errors (file-truename directory))
                          directory)))
            (setf (emagent--view-true-directory-cache view)
                  (cons directory true))
            true))))))

(defun emagent--relative (view path)
  "Return PATH relative to the directory of VIEW when it is inside.
The directory is also compared by its true name, because agents may
report resolved paths."
  (let ((directory (emagent--view-directory view)))
    (or (and directory (stringp path)
             (seq-some (lambda (root)
                         (and (string-prefix-p (file-name-as-directory root) path)
                              (file-relative-name path root)))
                       (list directory (emagent--view-directory-truename view))))
        path)))

(defun emagent--location-text (view location)
  "Return a link line for the ToolCallLocation LOCATION of VIEW."
  (let* ((path (plist-get location :path))
         (line (emagent-acp-json-value (plist-get location :line)))
         (shown (emagent--relative view path)))
    (if (stringp path)
        (concat "- " (org-link-make-string
                      (if line (format "file:%s::%d" path line) (concat "file:" path))
                      (if line (format "%s:%d" shown line) shown))
                "\n")
      "")))

(defun emagent--diff-lines (text)
  "Return the lines of TEXT; a final newline does not add an empty line."
  (if (or (null text) (string-empty-p text))
      nil
    (split-string (string-remove-suffix "\n" text) "\n")))

(defun emagent--diff-text (path old new)
  "Return a unified diff of OLD to NEW text for PATH.
Common leading and trailing lines are left out; the rest is one hunk."
  (let ((a (and (stringp old) (emagent--diff-lines old)))
        (b (emagent--diff-lines new))
        (skip 0))
    (while (and a b (equal (car a) (car b)))
      (setq a (cdr a) b (cdr b) skip (1+ skip)))
    (let ((ra (reverse a)) (rb (reverse b)))
      (while (and ra rb (equal (car ra) (car rb)))
        (setq ra (cdr ra) rb (cdr rb)))
      (concat (format "--- %s\n+++ %s\n@@ -%d,%d +%d,%d @@\n"
                      (if (stringp old) path "/dev/null") path
                      (1+ skip) (length ra) (1+ skip) (length rb))
              (mapconcat (lambda (line) (concat "-" line "\n")) (nreverse ra) "")
              (mapconcat (lambda (line) (concat "+" line "\n")) (nreverse rb) "")))))

(defun emagent--watch-terminal (view id terminal)
  "Patch the tool ID of VIEW when the client TERMINAL has output."
  (let ((terminal-id (emagent-acp-terminal-id terminal)))
    (unless (gethash terminal-id (emagent--view-terminals view))
      (let ((listener (lambda (_terminal _text)
                        (emagent--mark-dirty view (list 'tool id)))))
        (puthash terminal-id listener (emagent--view-terminals view))
        (emagent-acp-terminal-subscribe terminal listener)))))

(defun emagent--content-text (view tool item)
  "Return the Org text of the ToolCallContent ITEM of TOOL in VIEW."
  (let ((id (emagent-acp-tool-call-id tool)))
    (pcase (plist-get item :type)
      ("content"
       (let ((block (plist-get item :content)))
         (pcase (plist-get block :type)
           ("text" (emagent--block "example" (plist-get block :text) view id))
           ("resource_link"
            (concat "- " (org-link-make-string (or (plist-get block :uri) "")
                                               (emagent--one-line (plist-get block :name)))
                    "\n"))
           ("resource"
            (let ((resource (plist-get block :resource)))
              (if (stringp (plist-get resource :text))
                  (emagent--block "example" (plist-get resource :text) view id)
                (format ": [resource %s]\n" (plist-get resource :uri)))))
           ((and (pred stringp) type) (format ": [%s]\n" type))
           (_ ""))))
      ("diff"
       (let ((path (plist-get item :path)))
         (emagent--block "src diff"
                         (emagent--diff-text (emagent--relative view path)
                                             (emagent-acp-json-value (plist-get item :oldText))
                                             (plist-get item :newText))
                         view id)))
      ("terminal"
       ;; Only a terminal that this client created has output to show.
       (if-let* ((terminal (emagent-acp-terminal-get (plist-get item :terminalId))))
           (progn
             (emagent--watch-terminal view id terminal)
             (concat (emagent--block "example" (emagent-acp-terminal-output terminal)
                                     view id t)
                     (if-let* ((exit (emagent-acp-terminal-exit terminal)))
                         (format ": exit %s\n"
                                 (or (emagent-acp-json-value (plist-get exit :exitCode))
                                     (plist-get exit :signal)))
                       "")))
         ""))
      (_ ""))))

(defun emagent--tool-icon (status)
  "Return the heading marker for the tool STATUS."
  (pcase status
    ("completed" "✓")
    ("failed" "✗")
    ("cancelled" "⊘")
    (_ "▸")))

(defun emagent--icon (text status)
  "Return the icon TEXT marked with STATUS, for `emagent--match-icon'."
  (propertize text 'emagent-icon (or status "pending")))

(defun emagent--icon-face (status)
  "Return the face of an icon with STATUS."
  (pcase status
    ((or "completed" "allowed") 'emagent-tool-done)
    ((or "failed" "rejected") 'emagent-tool-failed)
    ("cancelled" 'emagent-tool-cancelled)
    ((or "in_progress" "ask") 'emagent-tool-running)
    (_ 'emagent-tool-pending)))

(defun emagent--match-icon (limit)
  "Font-lock matcher: find the next status icon before LIMIT.
Org fontification replaces a `face' text property, so the icons
carry the property `emagent-icon' and this matcher colors them."
  (let ((position (point)) found)
    (while (and (not found) position (< position limit))
      (if (get-text-property position 'emagent-icon)
          (setq found position)
        (setq position (next-single-property-change position 'emagent-icon nil limit))))
    (when found
      (set-match-data (list found (1+ found)))
      (goto-char (1+ found))
      t)))

(defun emagent--tool-text (view tool)
  "Return the Org section of TOOL in VIEW.
The output is the content, else the raw output, else nothing."
  (let ((content (emagent-acp-tool-call-content tool))
        (raw-input (emagent-acp-tool-call-raw-input tool))
        (raw-output (emagent-acp-tool-call-raw-output tool))
        (id (emagent-acp-tool-call-id tool)))
    (concat
     (propertize
      (concat "** "
              (emagent--icon (emagent--tool-icon (emagent-acp-tool-call-status tool))
                             (emagent-acp-tool-call-status tool))
              " "
              (emagent--one-line (or (emagent-acp-tool-call-title tool)
                                     (emagent-acp-tool-call-name tool)
                                     (emagent-acp-tool-call-kind tool)
                                     "tool"))
              "\n")
      'emagent-role 'tool)
     (mapconcat (lambda (location) (emagent--location-text view location))
                (emagent-acp-tool-call-locations tool) "")
     (if raw-input (emagent--block "src json" (emagent--json-text raw-input) view id) "")
     (cond ((and content (> (length content) 0))
            (mapconcat (lambda (item) (emagent--content-text view tool item)) content ""))
           (raw-output (emagent--block (if (stringp raw-output) "example" "src json")
                                       (emagent--json-text raw-output) view id))
           (t "")))))

(defun emagent--plan-text (entries)
  "Return the Org section of the plan ENTRIES."
  (concat "** Plan\n"
          (mapconcat (lambda (entry)
                       (format "- [%s] %s\n"
                               (pcase (plist-get entry :status)
                                 ("completed" "X") ("in_progress" "-") (_ " "))
                               (emagent--one-line (plist-get entry :content))))
                     entries "")))

;;;; Permissions

(defun emagent-session-policy (session)
  "Return the permission policy of SESSION."
  (or (emagent--plist session :emagent-policy) emagent-permission-policy))

(defun emagent--pending-entry (session params)
  "Return the open permission entry of SESSION for PARAMS, or nil."
  (seq-find (lambda (entry) (eq (plist-get entry :params) params))
            (emagent-acp-session-pending-permissions session)))

(defun emagent--answer (session params option-id)
  "Answer the permission request PARAMS of SESSION with OPTION-ID.
A nil OPTION-ID cancels the request."
  (when-let* ((entry (emagent--pending-entry session params)))
    (let ((option (seq-find (lambda (o) (equal (plist-get o :optionId) option-id))
                            (plist-get params :options))))
      (emagent--plist-put session :emagent-answers
                          (cons (cons params option)
                                (emagent--plist session :emagent-answers)))
      (funcall (plist-get entry :respond) option-id))))

(defun emagent--option-of-kind (params kinds)
  "Return the optionId of the first option of PARAMS with a kind in KINDS."
  (seq-some (lambda (kind)
              (seq-some (lambda (option)
                          (and (equal (plist-get option :kind) kind)
                               (plist-get option :optionId)))
                        (plist-get params :options)))
            kinds))

(defun emagent--permission-handler (session params _respond)
  "Apply the permission policy of SESSION to the request PARAMS.
With the policy `ask', the views show the request and the user
answers there."
  (let ((option (pcase (emagent-session-policy session)
                  ('allow (emagent--option-of-kind params '("allow_once" "allow_always")))
                  ('reject (emagent--option-of-kind params '("reject_once" "reject_always"))))))
    (if option
        (emagent--answer session params option)
      (let ((views (emagent--session-views session)))
        (dolist (view views)
          (emagent--mark-unseen view)
          (run-at-time 0 nil #'emagent--notify-permission view session params))
        (emagent--update-global-mode-line)
        (message "emagent: permission request in %s"
                 (if views (buffer-name (emagent--view-buffer (car views)))
                   "a session without a buffer (M-x emagent-list-sessions)"))
        ;; Ask from a timer: never inside the drain of the transport.
        (when emagent-permission-prompt
          (run-at-time 0 nil #'emagent--prompt-permission session params))))))

(defun emagent--notify-permission (view session params)
  "Run `emagent-permission-request-functions' for VIEW if PARAMS is still open.
PARAMS is the request of SESSION."
  (when (emagent--pending-entry session params)
    (emagent--run-view-hook 'emagent-permission-request-functions view params)))

(defun emagent--prompt-permission (session params)
  "Ask the permission request PARAMS of SESSION in the minibuffer.
Ask only while the request is open, a chat of SESSION is in the
selected window, and no minibuffer is active."
  (when (and (emagent--pending-entry session params)
             (not (active-minibuffer-window))
             (memq (window-buffer (selected-window))
                   (mapcar #'emagent--view-buffer (emagent--session-views session))))
    (let* ((options (append (plist-get params :options) nil))
           (keys (number-sequence ?1 (+ ?0 (min 9 (length options)))))
           (choice (read-multiple-choice
                    (format "Permission for %s" (emagent--permission-title session params))
                    (append (cl-mapcar (lambda (key option)
                                         (list key (emagent--one-line (plist-get option :name))
                                               (plist-get option :optionId)))
                                       keys options)
                            '((?q "later" nil))))))
      (when (and (nth 2 choice) (emagent--pending-entry session params))
        (emagent--answer session params (nth 2 choice))))))

(defun emagent--permission-title (session params)
  "Return the tool title of the permission request PARAMS of SESSION."
  (let* ((tool (plist-get params :toolCall))
         (known (and (stringp (plist-get tool :toolCallId))
                     (emagent-acp-session-tool-call session (plist-get tool :toolCallId)))))
    (emagent--one-line (or (emagent-acp-json-value (plist-get tool :title))
                           (and known (emagent-acp-tool-call-title known))
                           "tool call"))))

(defun emagent--permission-text (session params)
  "Return the Org section of the permission request PARAMS of SESSION."
  (let ((title (emagent--permission-title session params)))
    (if (emagent--pending-entry session params)
        (concat "** " (emagent--icon "?" "ask") " Permission: " title "\n"
                (mapconcat (lambda (option)
                             (buttonize (format "[%s]" (emagent--one-line (plist-get option :name)))
                                        (lambda (_)
                                          (emagent--answer session params
                                                           (plist-get option :optionId)))))
                           (plist-get params :options) " ")
                "\n")
      (let ((option (cdr (assq params (emagent--plist session :emagent-answers)))))
        (format "** %s Permission: %s → %s\n"
                (if (string-prefix-p "allow" (or (plist-get option :kind) ""))
                    (emagent--icon "✓" "allowed")
                  (emagent--icon "✗" "rejected"))
                title
                (if option (emagent--one-line (plist-get option :name)) "cancelled"))))))

(defun emagent-answer-permission ()
  "Answer an open permission request of this session in the minibuffer."
  (interactive)
  (let* ((session (emagent--session))
         (entries (or (emagent-acp-session-pending-permissions session)
                      (user-error "No open permission request")))
         (params (plist-get (car (last entries)) :params))
         (choices (mapcar (lambda (option)
                            (cons (emagent--one-line (plist-get option :name))
                                  (plist-get option :optionId)))
                          (plist-get params :options)))
         (choice (completing-read
                  (format "Permission for %s: " (emagent--permission-title session params))
                  (emagent--completion-table (mapcar #'car choices)
                                             :category 'emagent-permission)
                  nil t)))
    (emagent--answer session params (cdr (assoc choice choices)))))

(defun emagent-set-permission-policy (policy)
  "Set the permission POLICY of this session: ask, allow or reject."
  (interactive
   (list (intern (completing-read "Permission policy: " '("ask" "allow" "reject") nil t))))
  (let ((session (emagent--session)))
    (emagent--plist-put session :emagent-policy policy)
    (emagent--update-mode-line (emagent--view))
    (message "Permission policy: %s" policy)))

;;;; Section commands

;; Keys that depend on what is at point.  A binding is a `menu-item'
;; with a filter, so a key such as `a' is bound only inside an open
;; permission request, and types text in the input area.  The filter
;; runs when the key is looked up, never while text streams in.

(defun emagent--section-key ()
  "Return the key of the section at point in a chat buffer, or nil."
  (and emagent--buffer-view (get-text-property (point) 'emagent-section)))

(defun emagent--in-transcript-p ()
  "Return non-nil when point is in the transcript, above the input area."
  (and emagent--buffer-view
       (< (point) (emagent--view-input emagent--buffer-view))))

(defun emagent--in-input-p ()
  "Return non-nil when point is in the input, after the prompt."
  (and emagent--buffer-view
       (>= (point) (emagent--view-input emagent--buffer-view))))

(defun emagent--in-tool-p ()
  "Return non-nil when point is in a tool call section."
  (eq (car-safe (emagent--section-key)) 'tool))

(defun emagent--in-open-permission-p ()
  "Return non-nil when point is in a permission request that waits."
  (let ((key (emagent--section-key))
        (session (and emagent--buffer-view (emagent--view-session emagent--buffer-view))))
    (and session (eq (car-safe key) 'permission)
         (emagent--pending-entry session (cadr key)))))

(defun emagent--bind-when (predicate command)
  "Return a key binding for COMMAND that is active when PREDICATE is true."
  `(menu-item "" ,command :filter ,(lambda (binding) (and (funcall predicate) binding))))

(defun emagent--permission-at-point ()
  "Return (SESSION . PARAMS) of the open permission request at point."
  (let ((key (emagent--section-key))
        (session (emagent--session)))
    (if (and (eq (car-safe key) 'permission) (emagent--pending-entry session (cadr key)))
        (cons session (cadr key))
      (user-error "No open permission request here"))))

(defun emagent--answer-at-point (kinds)
  "Answer the permission request at point with the first option of a kind in KINDS."
  (pcase-let ((`(,session . ,params) (emagent--permission-at-point)))
    (if-let* ((id (emagent--option-of-kind params kinds)))
        (emagent--answer session params id)
      (user-error "This request has no %s option" (car kinds)))))

(defun emagent-permission-allow ()
  "Allow the permission request at point, once when available."
  (interactive)
  (emagent--answer-at-point '("allow_once" "allow_always")))

(defun emagent-permission-allow-always ()
  "Allow the permission request at point, and similar ones later."
  (interactive)
  (emagent--answer-at-point '("allow_always")))

(defun emagent-permission-reject ()
  "Reject the permission request at point, once when available."
  (interactive)
  (emagent--answer-at-point '("reject_once" "reject_always")))

(defun emagent-permission-reject-always ()
  "Reject the permission request at point, and similar ones later."
  (interactive)
  (emagent--answer-at-point '("reject_always")))

(defun emagent--tool-at-point ()
  "Return the tool call of the section at point, or signal an error."
  (let ((key (emagent--section-key)))
    (or (and (eq (car-safe key) 'tool)
             (emagent-acp-session-tool-call (emagent--session) (cadr key)))
        (user-error "No tool call here"))))

(defun emagent--tool-diffs (tool)
  "Return the diff items of the content of TOOL."
  (seq-filter (lambda (item) (equal (plist-get item :type) "diff"))
              (emagent-acp-tool-call-content tool)))

(defun emagent--visit-file (session path &optional line)
  "Visit PATH, at LINE if given, in another window.
PATH comes from the agent, so a path outside the roots of SESSION
needs a confirmation, and it must be absolute and exist."
  (unless (and (stringp path) (file-name-absolute-p path))
    (user-error "This has no file location"))
  (when (and (not (emagent-acp-fs-inside-roots-p path (emagent-acp-session-roots session)))
             (not (yes-or-no-p (format "%s is outside the session roots.  Visit it? "
                                       (abbreviate-file-name path)))))
    (user-error "Not visited"))
  (unless (file-exists-p path)
    (user-error "No such file: %s" (abbreviate-file-name path)))
  (find-file-other-window path)
  (when (natnump line)
    (goto-char (point-min))
    (forward-line (1- line))))

(defun emagent-visit-location ()
  "Visit the first file location of the tool call at point.
A location outside the session roots needs a confirmation."
  (interactive)
  (let* ((session (emagent--session))
         (tool (emagent--tool-at-point))
         (location (seq-find (lambda (l) (stringp (plist-get l :path)))
                             (emagent-acp-tool-call-locations tool))))
    (emagent--visit-file
     session
     (or (plist-get location :path) (plist-get (car (emagent--tool-diffs tool)) :path))
     (emagent-acp-json-value (plist-get location :line)))))

(defun emagent-tool-diff ()
  "Show the diffs of the tool call at point in a diff buffer."
  (interactive)
  (let* ((view (emagent--view))
         (diffs (or (emagent--tool-diffs (emagent--tool-at-point))
                    (user-error "This tool call has no diff")))
         (buffer (get-buffer-create "*emagent tool diff*")))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (dolist (item diffs)
          (insert (emagent--diff-text (emagent--relative view (plist-get item :path))
                                      (emagent-acp-json-value (plist-get item :oldText))
                                      (plist-get item :newText)))))
      (diff-mode)
      (setq buffer-read-only t)
      (goto-char (point-min)))
    (pop-to-buffer buffer)))

(defun emagent-tool-toggle-output ()
  "Show all output of the tool call at point, or cut it again."
  (interactive)
  (let* ((view (emagent--view))
         (id (emagent-acp-tool-call-id (emagent--tool-at-point))))
    (if (gethash id (emagent--view-expanded view))
        (progn (remhash id (emagent--view-expanded view))
               (emagent--mark-dirty view (list 'tool id)))
      (emagent--expand view id))))

(defun emagent--turn-start (direction)
  "Return the start of the next (DIRECTION 1) or previous (-1) turn, or nil."
  (if (> direction 0)
      (text-property-any
       (if (get-text-property (point) 'emagent-turn) (line-beginning-position 2) (point))
       (point-max) 'emagent-turn t)
    (let ((position (if (get-text-property (point) 'emagent-turn)
                        (line-beginning-position)
                      (point)))
          (found nil))
      (while (and (not found) (> position (point-min)))
        (setq position (previous-single-property-change position 'emagent-turn nil (point-min)))
        (when (get-text-property position 'emagent-turn)
          (setq found position)))
      found)))

(defun emagent-next-turn (&optional n)
  "Move to the next turn, N times.  After the last turn, go to the input."
  (interactive "p")
  (dotimes (_ (or n 1))
    (let ((next (emagent--turn-start 1)))
      (goto-char (if (and next (< next (emagent--view-output (emagent--view))))
                     next
                   (emagent--view-input (emagent--view)))))))

(defun emagent-previous-turn (&optional n)
  "Move to the previous turn, N times."
  (interactive "p")
  (dotimes (_ (or n 1))
    (goto-char (or (emagent--turn-start -1) (user-error "No previous turn")))))

(defun emagent--imenu-index ()
  "Return the imenu index of this chat, with its sections."
  (let ((turns nil) (tools nil) (count 0))
    (save-excursion
      (save-restriction
        (widen)
        (let ((position (point-min)))
          (while (setq position (text-property-any position (point-max) 'emagent-turn t))
            (goto-char position)
            (forward-line 1)
            (push (cons (format "%d  %s" (cl-incf count)
                                (truncate-string-to-width
                                 (buffer-substring-no-properties (point) (line-end-position))
                                 60 nil nil "…"))
                        position)
                  turns)
            (setq position (or (next-single-property-change position 'emagent-turn)
                               (point-max)))))
        (when emagent--buffer-view
          (maphash (lambda (key region)
                     (when (and (eq (car key) 'tool) (marker-position (car region)))
                       (push (cons (emagent--one-line
                                    (or (when-let* ((session (emagent--view-session
                                                              emagent--buffer-view))
                                                    (tool (gethash (cadr key)
                                                                   (emagent-acp-session-tool-calls
                                                                    session))))
                                          (emagent-acp-tool-call-title tool))
                                        "tool call"))
                                   (marker-position (car region)))
                             tools)))
                   (emagent--view-regions emagent--buffer-view)))))
    (delq nil (list (and turns (cons "Turns" (nreverse turns)))
                    (and tools (cons "Tool calls"
                                     (sort tools (lambda (a b) (< (cdr a) (cdr b))))))))))

;;;; Completion

(cl-defun emagent--completion-table (candidates &key category annotate group)
  "Return a completion table for the strings CANDIDATES with metadata.
CATEGORY is the completion category, so that Embark and others can
act on the candidates.  ANNOTATE and GROUP are functions of a
candidate.  The order of CANDIDATES is kept."
  (lambda (string predicate action)
    (if (eq action 'metadata)
        `(metadata ,@(and category `((category . ,category)))
                   ,@(and annotate `((annotation-function . ,annotate)))
                   ,@(and group `((group-function
                                   . ,(lambda (candidate transform)
                                        (if transform candidate (funcall group candidate))))))
                   (display-sort-function . identity)
                   (cycle-sort-function . identity))
      (complete-with-action action candidates string predicate))))

(defun emagent--command-annotation (commands)
  "Return a function that annotates a command name with its entry of COMMANDS."
  (lambda (name)
    (if-let* ((command (seq-find (lambda (c) (equal (plist-get c :name) name)) commands)))
        (let ((hint (emagent-acp-json-get command :input :hint)))
          (concat "  " (emagent--one-line (plist-get command :description))
                  (if (stringp hint) (format "  <%s>" hint) "")))
      "")))

(defun emagent-complete-command ()
  "Complete the /command at the head of the input area of the chat.
For `completion-at-point-functions'.  The names are the commands that
the agent advertises."
  (when-let* ((view emagent--buffer-view)
              (session (emagent--view-session view))
              (start (marker-position (emagent--view-input view)))
              ((> (point) start))
              ((eq (char-after start) ?/))
              (commands (append (emagent-acp-session-commands session) nil)))
    (let ((end (save-excursion (goto-char (1+ start))
                               (skip-chars-forward "^ \t\n")
                               (point))))
      (when (<= (point) end)
        (list (1+ start) end
              (emagent--completion-table
               (mapcar (lambda (c) (plist-get c :name)) commands)
               :category 'emagent-command
               :annotate (emagent--command-annotation commands))
              :exclusive 'no)))))

;;;; Header line and mode line

(defun emagent--category-option (session category)
  "Return the config option of SESSION with CATEGORY, or nil."
  (seq-find (lambda (o) (equal (plist-get o :category) category))
            (emagent-acp-session-config-options session)))

(defun emagent--mode-name (session)
  "Return the name of the current mode of SESSION, or nil.
The mode is the config option of category `mode', else the legacy
session modes."
  (if-let* ((option (emagent--category-option session "mode")))
      (emagent--config-current option)
    (when-let* ((modes (emagent-acp-session-modes session))
                (id (plist-get modes :currentModeId)))
      (or (plist-get (seq-find (lambda (m) (equal (plist-get m :id) id))
                               (plist-get modes :availableModes))
                     :name)
          id))))

(defun emagent--busy-p (view)
  "Return non-nil when the session of VIEW works, not waiting for the user."
  (when-let* ((session (emagent--view-session view)))
    (and (memq (emagent-acp-session-state session) '(prompting cancelling loading))
         (null (emagent-acp-session-pending-permissions session)))))

(defun emagent--spinner-text (view)
  "Return the current spinner frame of VIEW, or an empty string."
  (let ((frames emagent-spinner-frames))
    (if (and frames (emagent--busy-p view))
        (nth (mod (emagent--view-frame view) (length frames)) frames)
      "")))

(defun emagent--header-state (view asking)
  "Return the state of VIEW for the header line, with ASKING permissions."
  (let ((spinner (emagent--spinner-text view)))
    (propertize (concat (if (string-empty-p spinner) "" (concat spinner " "))
                        (emagent--state-text view))
                'face (cond ((> asking 0) 'emagent-header-ask)
                            ((emagent--busy-p view) 'emagent-header-busy)
                            (t 'emagent-header-dim)))))

(defun emagent--header-session-items (session asking)
  "Return the header line items of SESSION, with ASKING permissions."
  (let ((usage (emagent--usage-text session))
        (policy (emagent-session-policy session)))
    (list (emagent--category-value session "model")
          (emagent--mode-name session)
          (emagent--category-value session "thought_level")
          (and (not (string-empty-p usage)) usage)
          (and (> asking 0)
               (propertize (format "%d ask" asking) 'face 'emagent-header-ask))
          (and (not (eq policy 'ask)) (format "perm: %s" policy)))))

(defun emagent--header-line ()
  "Return the header line of this chat buffer.
Left: the agent, the directory and the title.  Right: the state,
the model, the mode, the usage, and what waits for the user."
  (when-let* ((view emagent--buffer-view))
    (let* ((session (emagent--view-session view))
           (dim (lambda (text) (propertize text 'face 'emagent-header-dim)))
           (asking (if session (length (emagent-acp-session-pending-permissions session)) 0))
           (attachments (emagent--view-attachments view))
           (title (and session (emagent-acp-session-title session)))
           (items (delq nil
                        (append
                         (list (emagent--header-state view asking))
                         (and session (emagent--header-session-items session asking))
                         (and attachments
                              (list (format "+%d attached" (length attachments))))))))
      (concat " " (propertize (emagent-acp-connection-name (emagent--view-connection view))
                              'face 'bold)
              (funcall dim " · ") (abbreviate-file-name (emagent--view-directory view))
              (if title
                  (concat (funcall dim " · ")
                          (emagent--truncate-title (emagent--one-line title)))
                "")
              "   " (mapconcat #'identity items (funcall dim " · "))
              (funcall dim (substitute-command-keys
                            "   \\<emagent-mode-map>\\[emagent-menu] menu"))))))

(defun emagent--category-value (session category)
  "Return the current value name of the option of SESSION with CATEGORY, or nil."
  (when-let* ((option (emagent--category-option session category)))
    (emagent--config-current option)))

(defun emagent--model-name (session)
  "Return the current value name of the model config option of SESSION."
  (let ((option (seq-find (lambda (o) (equal (plist-get o :category) "model"))
                          (emagent-acp-session-config-options session))))
    (or (and option (emagent--config-current option))
        (when-let* ((modes (emagent-acp-session-modes session)))
          (plist-get modes :currentModeId)))))

(defun emagent--usage-text (session)
  "Return a short usage text of SESSION, or nil."
  (let* ((usage (emagent-acp-session-usage session))
         (used (plist-get usage :used))
         (size (plist-get usage :size))
         (cost (plist-get usage :cost)))
    (string-join
     (delq nil (list (and (numberp used) (numberp size) (> size 0)
                          (format "%dk/%dk" (/ used 1000) (/ size 1000)))
                     (and (numberp (plist-get cost :amount))
                          (format "%.2f %s" (plist-get cost :amount)
                                  (or (plist-get cost :currency) "")))))
     " ")))

(defun emagent--state-text (view)
  "Return the short state of VIEW for the mode line."
  (let ((session (emagent--view-session view))
        (connection (emagent--view-connection view)))
    (cond ((null session)
           (if (memq (emagent-acp-connection-state connection) '(failed closed))
               "failed" "starting"))
          ((emagent-acp-session-pending-permissions session) "ASK")
          (t (pcase (emagent-acp-session-state session)
               ('prompting "run") ('cancelling "cancel") ('loading "load")
               (state (symbol-name state)))))))

(defun emagent--mode-line ()
  "Return the mode line status of this chat buffer."
  (when-let* ((view emagent--buffer-view))
    (let ((session (emagent--view-session view)))
      (format " [%s%s%s%s%s]"
              (emagent--state-text view)
              (or (and session (when-let* ((m (emagent--model-name session))) (concat " " m))) "")
              (or (and session (let ((u (emagent--usage-text session)))
                                 (and (not (string-empty-p u)) (concat " " u))))
                  "")
              (if (and session (not (eq (emagent-session-policy session) 'ask)))
                  (format " %s" (emagent-session-policy session)) "")
              (if (emagent--view-attachments view)
                  (format " +%d" (length (emagent--view-attachments view))) "")))))

(defun emagent--view-visible-p (view)
  "Return non-nil when a window displays the chat buffer of VIEW."
  (and (buffer-live-p (emagent--view-buffer view))
       (get-buffer-window (emagent--view-buffer view) 'visible)))

(defun emagent--window-change ()
  "Sync the spinner of this chat with the windows that show it.
Showing the chat also marks its new output as seen."
  (when-let* ((view emagent--buffer-view))
    (emagent--sync-spinner view)
    (when (emagent--view-visible-p view)
      (emagent--refresh-prompt view)
      (when (emagent--view-unseen view)
        (setf (emagent--view-unseen view) nil)
        (emagent--update-global-mode-line)))))

(defun emagent--sync-spinner (view)
  "Run the spinner timer of VIEW while its session works, else stop it.
There is no timer while the session is idle, and none while no
window shows the chat: a hidden chat costs no wakeup."
  (let ((busy (and emagent-spinner-frames (emagent--busy-p view)
                   (emagent--view-visible-p view))))
    (cond ((and busy (null (emagent--view-spinner view)))
           (setf (emagent--view-spinner view)
                 (run-at-time emagent-spinner-interval emagent-spinner-interval
                              #'emagent--spin view)))
          ((and (not busy) (emagent--view-spinner view))
           (cancel-timer (emagent--view-spinner view))
           (setf (emagent--view-spinner view) nil
                 (emagent--view-frame view) 0)))))

(defun emagent--spin (view)
  "Advance the spinner of VIEW by one frame, or stop it."
  (if (not (buffer-live-p (emagent--view-buffer view)))
      (when-let* ((timer (emagent--view-spinner view)))
        (cancel-timer timer)
        (setf (emagent--view-spinner view) nil))
    (cl-incf (emagent--view-frame view))
    (when (emagent--view-visible-p view)
      (emagent--refresh-prompt view)
      (with-current-buffer (emagent--view-buffer view)
        (force-mode-line-update)))
    ;; Stops the timer when the chat was hidden since the last frame.
    (emagent--sync-spinner view)))

(defun emagent--update-mode-line (view)
  "Update the mode line and header line of VIEW, and the global indicator."
  (when (buffer-live-p (emagent--view-buffer view))
    (with-current-buffer (emagent--view-buffer view)
      (force-mode-line-update)))
  (when (emagent--view-visible-p view)
    (emagent--refresh-prompt view))
  (emagent--sync-spinner view)
  (emagent--update-global-mode-line))

(defvar emagent--global-text ""
  "The text of `emagent-mode-line-mode'.")

(defun emagent--global-counts ()
  "Return (RUNNING . ASKING): sessions in a turn, and sessions that ask."
  (let ((running 0) (asking 0))
    (dolist (session (emagent--all-sessions))
      (cond ((emagent-acp-session-pending-permissions session) (cl-incf asking))
            ((memq (emagent-acp-session-state session) '(prompting cancelling))
             (cl-incf running))))
    (cons running asking)))

(defun emagent--asking-p (view)
  "Return non-nil when the session of VIEW waits for a permission answer."
  (when-let* ((session (emagent--view-session view)))
    (emagent-acp-session-pending-permissions session)))

(defun emagent--unseen-count ()
  "Return the number of chats that have new output out of sight.
A chat that asks is counted as asking, not as new."
  (seq-count (lambda (view)
               (and (emagent--view-unseen view) (not (emagent--asking-p view))))
             (emagent--all-views)))

(defun emagent--update-global-mode-line ()
  "Recompute the text of `emagent-mode-line-mode'."
  (when (bound-and-true-p emagent-mode-line-mode)
    (let* ((counts (emagent--global-counts))
           (unseen (emagent--unseen-count))
           (parts (delq nil (list (and (> (cdr counts) 0) (format "%d ask" (cdr counts)))
                                  (and (> (car counts) 0) (format "%d run" (car counts)))
                                  (and (> unseen 0) (format "%d new" unseen)))))
           (text (if (null parts)
                     ""
                   (let ((text (format " ACP[%s]" (string-join parts ", "))))
                     (if (> (cdr counts) 0) (propertize text 'face 'warning) text)))))
      (unless (equal text emagent--global-text)
        (setq emagent--global-text text)
        (force-mode-line-update t)))))

;;;###autoload
(define-minor-mode emagent-mode-line-mode
  "Show in every mode line how many emagent sessions run, ask or are new.
The text is \" ACP[2 run]\", or \" ACP[1 ask, 2 run, 1 new]\" when a
session waits for a permission answer and a chat ended a turn while
no window showed it.  It is empty when nothing needs a look.
\\[emagent-next-active] jumps to such a chat.  `emagent-list-sessions'
shows the sessions."
  :global t
  :group 'emagent
  (setq global-mode-string (delete '(:eval emagent--global-text)
                                   (or global-mode-string '(""))))
  (when emagent-mode-line-mode
    (setq global-mode-string (append global-mode-string '((:eval emagent--global-text))))
    (emagent--update-global-mode-line)))

;;;; The chat mode

(autoload 'emagent-diff-review "emagent-review" nil t)
(autoload 'emagent-transcript-review "emagent-review" nil t)
(autoload 'emagent-show-side-panes "emagent-review" nil t)
(autoload 'emagent-export-org "emagent-review" nil t)
(autoload 'emagent-handoff "emagent-review" nil t)
(autoload 'emagent-review-after-turn "emagent-review")
(autoload 'emagent-status "emagent-status" nil t)
(autoload 'emagent-start-acp-capture "emagent-status" nil t)
(autoload 'emagent-stop-acp-capture "emagent-status" nil t)
(autoload 'emagent-menu "emagent-menu" "Show the menu of this chat." t)
(autoload 'emagent-paste-image "emagent-clipboard" nil t)
(autoload 'emagent-clipboard-yank-media "emagent-clipboard")
(autoload 'emagent-yank "emagent-paste" nil t)
(autoload 'emagent-xterm-paste "emagent-paste" nil t)

;;;###autoload
(defun emagent-next-active ()
  "Switch to a chat that needs you: one that asks, else one with new output.
Repeat the command to move on to the next one."
  (interactive)
  (let* ((all (emagent--all-views))
         (views (append (seq-filter #'emagent--asking-p all)
                        (seq-filter (lambda (view)
                                      (and (emagent--view-unseen view)
                                           (not (emagent--asking-p view))))
                                    all)))
         (others (seq-remove (lambda (view) (eq (emagent--view-buffer view) (current-buffer)))
                             views))
         (view (or (car others) (car views) (user-error "No chat needs a look"))))
    (pop-to-buffer (emagent--view-buffer view))))

;;;###autoload
(defun emagent-return ()
  "Do what RET means at point.
In the input it sends the prompt (see `emagent-send-on-return'), or
does nothing when the input is blank.  On a tool call it visits the
location; elsewhere it does what Org does."
  (interactive)
  (cond ((and emagent-send-on-return (emagent--in-input-p))
         ;; An empty input sends nothing: no minibuffer, no region.
         (unless (string-blank-p (emagent--input (emagent--view)))
           (emagent-send)))
        ((emagent--in-tool-p) (emagent-visit-location))
        (t (call-interactively (lookup-key org-mode-map (kbd "RET"))))))

(defvar-keymap emagent-mode-map
  :doc "Keymap of `emagent-mode'."
  "C-c C-c" #'emagent-send
  "C-c C-k" #'emagent-cancel
  "C-c C-s" #'emagent-switch-session
  "C-c C-t" #'emagent-set-permission-policy
  "C-c C-r" #'emagent-answer-permission
  "C-c C-i" #'emagent-status
  "C-c C-y" #'emagent-yank-last-response
  "C-c C-n" #'emagent-resend-last
  "C-c C-a" #'emagent-attach-file
  "C-c C-p" #'emagent-paste-image
  "<remap> <yank>" #'emagent-yank
  "<xterm-paste>" #'emagent-xterm-paste
  "C-c C-m" #'emagent-config
  "C-c C-d" #'emagent-diff-review
  "C-c C-v" #'emagent-transcript-review
  "C-c C-w" #'emagent-show-side-panes
  "C-c C-e" #'emagent-export-org
  "C-c C-z" #'emagent-fold-tool-calls
  "C-c C-o" #'emagent-unfold-tool-calls
  "C-c C-g" #'emagent-menu
  "S-<return>" (emagent--bind-when #'emagent--in-input-p #'newline)
  "C-j" (emagent--bind-when #'emagent--in-input-p #'newline)
  "C-c C-u" #'emagent-next-active
  "C-c C-h" #'emagent-search-history
  "M-r" (emagent--bind-when #'emagent--in-input-p #'emagent-search-history)
  "M-p" #'emagent-previous-prompt
  "M-n" #'emagent-next-prompt
  ;; Active only where they apply: see `emagent--bind-when'.
  "?" (emagent--bind-when #'emagent--in-transcript-p #'emagent-menu)
  "n" (emagent--bind-when #'emagent--in-transcript-p #'emagent-next-turn)
  "p" (emagent--bind-when #'emagent--in-transcript-p #'emagent-previous-turn)
  "a" (emagent--bind-when #'emagent--in-open-permission-p #'emagent-permission-allow)
  "A" (emagent--bind-when #'emagent--in-open-permission-p #'emagent-permission-allow-always)
  "r" (emagent--bind-when #'emagent--in-open-permission-p #'emagent-permission-reject)
  "R" (emagent--bind-when #'emagent--in-open-permission-p #'emagent-permission-reject-always)
  "RET" #'emagent-return
  "d" (emagent--bind-when #'emagent--in-tool-p #'emagent-tool-diff)
  "s" (emagent--bind-when #'emagent--in-tool-p #'emagent-tool-toggle-output))

(define-derived-mode emagent-mode org-mode "emagent"
  "Major mode of emagent chat buffers.
The buffer is an Org view of one ACP session.  The transcript is
read-only; type the next prompt below it and send it with
\\[emagent-send].

\\{emagent-mode-map}"
  (setq-local mode-line-process '(:eval (emagent--mode-line)))
  (setq-local header-line-format '(:eval (emagent--header-line)))
  (setq-local org-startup-folded 'showall)
  (add-hook 'completion-at-point-functions #'emagent-complete-command nil t)
  (yank-media-handler "image/.*" #'emagent-clipboard-yank-media)
  (add-hook 'completion-at-point-functions #'emagent-complete-file nil t)
  (add-hook 'window-configuration-change-hook #'emagent--window-change nil t)
  (font-lock-add-keywords
   nil '((emagent--match-icon
          (0 (emagent--icon-face (get-text-property (match-beginning 0) 'emagent-icon))
             prepend)))
   'append)
  (add-hook 'kill-buffer-hook #'emagent--kill-buffer nil t)
  (add-hook 'kill-buffer-query-functions #'emagent--kill-buffer-query nil t))

;;;; The input area

(defvar emagent--touched nil
  "The lowest position that the current render changed, or nil.")

(defun emagent--touch (position)
  "Note that the current render changed the text from POSITION."
  (setq emagent--touched (min position (or emagent--touched position))))

(defun emagent--protect-transcript (view)
  "Make the transcript of VIEW read-only, from the touched text to its input."
  (let ((end (emagent--view-output view)))
    (when (and emagent--touched (< emagent--touched end))
      ;; A property change is not an edit: no change hooks, no undo.
      (with-silent-modifications
        (add-text-properties emagent--touched end
                             '(read-only t front-sticky (read-only)
                               rear-nonsticky (read-only)))))))

(defun emagent--input (view)
  "Return the text of the input area of VIEW."
  (with-current-buffer (emagent--view-buffer view)
    (buffer-substring-no-properties (emagent--view-input view) (point-max))))

(defun emagent--set-input (view text)
  "Replace the input area of VIEW with TEXT."
  (with-current-buffer (emagent--view-buffer view)
    (delete-region (emagent--view-input view) (point-max))
    (goto-char (point-max))
    (insert text)))

(defun emagent-search-history ()
  "Replace the input with a prompt from the history that you pick.
The candidates are the prompts that you sent, newest first; narrow
them as you type."
  (interactive)
  (let ((view (emagent--view)))
    (emagent--history-load)
    (unless emagent-history (user-error "No prompt history"))
    (let* ((input (emagent--input view))
           (choice (completing-read
                    "History: "
                    (emagent--completion-table emagent-history :category 'emagent-history)
                    nil nil (and (not (string-search "\n" input)) input))))
      (emagent--set-input view choice)
      (setq emagent--history-index nil))))

(defvar-local emagent--history-index nil
  "The position in `emagent-history' of the input, or nil.")

(defun emagent-previous-prompt (n)
  "Replace the input with the Nth previous prompt of the history.
Outside the input area, run the command that \\`M-p' has in Org."
  (interactive "p")
  (let ((view (emagent--view)))
    (if (< (point) (emagent--view-input view))
        (call-interactively (lookup-key org-mode-map (kbd "M-p")))
      (emagent--history-load)
      (unless emagent-history (user-error "No prompt history"))
      (let ((index (max 0 (min (1- (length emagent-history))
                               (+ (or emagent--history-index -1) n)))))
        (setq emagent--history-index index)
        (emagent--set-input view (nth index emagent-history))))))

(defun emagent-next-prompt (n)
  "Replace the input with the Nth next prompt of the history."
  (interactive "p")
  (let ((view (emagent--view)))
    (if (< (point) (emagent--view-input view))
        (call-interactively (lookup-key org-mode-map (kbd "M-n")))
      (let ((index (- (or emagent--history-index 0) n)))
        (if (< index 0)
            (progn (setq emagent--history-index nil)
                   (emagent--set-input view ""))
          (setq emagent--history-index index)
          (emagent--set-input view (nth index emagent-history)))))))

;; Org sets its own index from `org-mode-hook', which runs before
;; `emagent-mode-hook' but after the body of `emagent-mode'.  Set the
;; index in the hook so that it also holds after `normal-mode'.
(defun emagent--setup-imenu ()
  "Use the imenu index of the chat in this buffer."
  (setq-local imenu-create-index-function #'emagent--imenu-index))

(add-hook 'emagent-mode-hook #'emagent--setup-imenu)

(defun emagent--make-view (connection directory &optional name)
  "Return a new view and chat buffer for CONNECTION in DIRECTORY.
NAME is the buffer name; the default names the agent and directory."
  (let* ((directory (directory-file-name (expand-file-name directory)))
         (buffer (generate-new-buffer
                  (or name
                      (format "*emagent: %s<%s>*" (file-name-nondirectory directory)
                              (emagent-acp-connection-name connection)))))
         (view (emagent--view-make :buffer buffer :connection connection
                                   :directory directory)))
    (with-current-buffer buffer
      (emagent-mode)
      (setq default-directory (file-name-as-directory directory))
      (setq emagent--buffer-view view)
      ;; Like ERC: the transcript ends at the output marker, then comes a
      ;; read-only prompt, then the input.  The renderer inserts at the
      ;; output marker, so output never moves what the user typed.
      (setf (emagent--view-output view) (copy-marker (point-min) nil))
      (insert (emagent--prompt-text view))
      (setf (emagent--view-input view) (copy-marker (point-max) nil)
            (emagent--view-placeholder view) (make-overlay (point-max) (point-max) nil t))
      (add-hook 'after-change-functions #'emagent--update-placeholder nil t)
      (emagent--update-placeholder)
      (goto-char (point-max)))
    (emagent--plist-put connection :emagent-views
                        (cons view (emagent--plist connection :emagent-views)))
    view))

(defun emagent--attach (view session)
  "Make VIEW show SESSION, with its transcript so far."
  (setf (emagent--view-session view) session
        (emagent--view-subscriber view)
        (lambda (session change) (emagent--on-change view session change)))
  (emagent-acp-session-subscribe session (emagent--view-subscriber view))
  (emagent--plist-put session :emagent-views
                      (cons view (emagent--plist session :emagent-views)))
  (dolist (entry (emagent-acp-session-transcript session))
    (cond
     ((emagent-acp-message-p entry)
      (unless (emagent--echoed-message-p session entry)
        (push (list 'message (emagent-acp-message-role entry)) (emagent--view-ops view))
        (push (emagent-acp-message-text entry) (emagent--view-ops view))
        (when (emagent-acp-message-done entry)
          (push '(finish) (emagent--view-ops view)))))
     (t (push (list 'tool (emagent-acp-tool-call-id entry)) (emagent--view-ops view)))))
  (emagent--schedule view 0)
  (run-at-time 0 nil #'emagent--notify-created view session)
  (run-hooks 'emagent--sessions-changed-hook))

(defun emagent--notify-created (view session)
  "Run `emagent-session-created-functions' for VIEW if SESSION is still attached."
  (when (eq (emagent--view-session view) session)
    (emagent--run-view-hook 'emagent-session-created-functions view)))

(defcustom emagent-create-session-on-first-prompt nil
  "Non-nil creates a chat's session when its first prompt is sent.
When nil, opening a chat creates the session at once, as before.
With this option, a chat closed without typing leaves no empty
session in the agent's session list.  Before the first prompt, such a
chat has no slash commands and no config options (C-c C-m), its mode
line does not show the model, and a login error shows only at the
first send."
  :type 'boolean
  :group 'emagent)

(defcustom emagent-keep-busy-session nil
  "Non-nil lets a busy session finish after its last chat buffer dies.
When nil, killing the last chat of a session that is prompting or
cancelling asks first and then closes the session, cancelling its
work; loading does not ask, as before.  When non-nil, it asks while
`emagent-session-busy-p' is true and, if the buffer is killed, keeps
the session until its work ends, then closes it.  If a permission
request arrives while no chat shows the session, it stays pending; the
echo area reports it and `emagent-list-sessions' lists the session,
where it can be answered or reopened."
  :type 'boolean
  :group 'emagent)

(defcustom emagent-delete-empty-session t
  "Non-nil deletes a never-used session when its last chat buffer dies.
A chat creates its session on the first prompt, so a chat closed
without typing leaves no session behind.  A session created up front,
such as one that `emagent-start' made with ON-SESSION, can still be
empty; closing its last chat deletes it, instead of leaving it in the
agent's `session/list'.  Deletion needs the agent's advertised
`sessionCapabilities.delete'; without it the empty session is closed
as usual and stays listed.  Only sessions created by this chat client
are eligible.  Loaded and resumed sessions, sessions that sent a
prompt, and sessions still visible in another chat are kept."
  :type 'boolean
  :group 'emagent)

(defun emagent--empty-session-p (session)
  "Return non-nil when SESSION was created here and never used.
Sending a prompt puts it in the transcript, so no entry means no
prompt was sent."
  (and (eq (emagent-acp-session-state session) 'idle)
       (emagent--plist session :emagent-created)
       (null (emagent-acp-session-entries session))
       (null (emagent-acp-session-pending-permissions session))))

(defun emagent--keep-busy-session (session)
  "Let SESSION finish after its last chat is gone, then close it.
A session with work in progress (`emagent-session-busy-p') is kept
until the work ends when `emagent-keep-busy-session' is non-nil."
  (when (and emagent-keep-busy-session
             (emagent-session-busy-p session))
    (unless (emagent--plist session :emagent-keep-watch)
      (let ((watch nil))
        (setq watch
              (lambda (session change)
                (when (or (eq (plist-get change :type) 'turn-end)
                          (and (eq (plist-get change :type) 'state)
                               (not (emagent-session-busy-p session))))
                  (emagent-acp-session-unsubscribe session watch)
                  (emagent--plist-put session :emagent-keep-watch nil)
                  (emagent--close-idle-session session))))
        (emagent--plist-put session :emagent-keep-watch watch)
        (emagent-acp-session-subscribe session watch)))
    t))

(defun emagent--close-idle-session (session)
  "Close SESSION after its last chat left, and disconnect unused CONNECTION."
  (when (null (emagent--session-views session))
    (let ((connection (emagent-acp-session-connection session)))
      (emagent-acp-terminal-release-session session)
      (emagent-acp-session-close
       session :delete (and emagent-delete-empty-session
                            (emagent--empty-session-p session)))
      (when (and (null (emagent--plist connection :emagent-views))
                 (null (emagent-acp-connection-session-list connection)))
        (emagent-acp-disconnect connection))
      (run-hooks 'emagent--sessions-changed-hook)
      (emagent--update-global-mode-line))))

(defun emagent--detach (view)
  "Stop VIEW: unsubscribe, and release its session and connection when unused.
The last view of a session stops its terminals and closes it, or
deletes it when it is empty (`emagent--empty-session-p')."
  (when-let* ((timer (emagent--view-timer view)))
    (cancel-timer timer))
  (when-let* ((timer (emagent--view-spinner view)))
    (cancel-timer timer)
    (setf (emagent--view-spinner view) nil))
  (when (emagent--view-session view)
    (emagent--run-view-hook 'emagent-session-closed-functions view))
  (maphash (lambda (id listener)
             (when-let* ((terminal (emagent-acp-terminal-get id)))
               (emagent-acp-terminal-unsubscribe terminal listener)))
           (emagent--view-terminals view))
  (let ((session (emagent--view-session view))
        (connection (emagent--view-connection view)))
    (when session
      (emagent-acp-session-unsubscribe session (emagent--view-subscriber view))
      (emagent--plist-put session :emagent-views
                          (delq view (emagent--plist session :emagent-views)))
      ;; The last view stops the terminals, then closes the session;
      ;; closing a closed session does nothing.  A busy session is kept
      ;; until its work ends when `emagent-keep-busy-session' is non-nil.
      (unless (emagent--session-views session)
        (unless (emagent--keep-busy-session session)
          (emagent-acp-terminal-release-session session)
          (emagent-acp-session-close
           session :delete (and emagent-delete-empty-session
                                (emagent--empty-session-p session)))))
      ;; A second detach must not run `emagent-session-closed-functions' again.
      (setf (emagent--view-session view) nil))
    (emagent--plist-put connection :emagent-views
                        (delq view (emagent--plist connection :emagent-views)))
    ;; Disconnecting runs the exit handler, `emagent--exited', which
    ;; drops the connection from `emagent--connections'.
    (when (and (null (emagent--plist connection :emagent-views))
               (null (emagent-acp-connection-session-list connection)))
      (emagent-acp-disconnect connection))
    (run-hooks 'emagent--sessions-changed-hook)
    (emagent--update-global-mode-line)))

(defun emagent--kill-buffer ()
  "Detach the view of this buffer."
  (when emagent--buffer-view
    (emagent--detach emagent--buffer-view)))

(defun emagent--kill-buffer-busy-p (session)
  "Return non-nil when killing the buffer should ask about SESSION.
When `emagent-keep-busy-session' is nil, only prompting and cancelling
count, as before; otherwise `emagent-session-busy-p' counts."
  (if emagent-keep-busy-session
      (emagent-session-busy-p session)
    (memq (emagent-acp-session-state session) '(prompting cancelling))))

(defun emagent--kill-buffer-query ()
  "Ask before killing a chat buffer while work is in progress."
  (let ((session (and emagent--buffer-view (emagent--view-session emagent--buffer-view))))
    (or (null session)
        (not (emagent--kill-buffer-busy-p session))
        (yes-or-no-p "The agent is working.  Kill the buffer? "))))

;;;; The prompt

(defconst emagent--prompt-properties
  '(read-only t front-sticky t rear-nonsticky t field emagent-prompt
    emagent-prompt t)
  "Text properties of the prompt, as the prompt of ERC has.
Read-only: it cannot be deleted.  Front-sticky and rear-nonsticky:
the user cannot type in it, and what the user types is not part of it.
A field: \\[move-beginning-of-line] stops after it.")

(defun emagent--prompt-display (view)
  "Return the text that the prompt of VIEW displays now."
  (if (and (emagent--busy-p view) emagent-spinner-frames)
      (concat (propertize (emagent--spinner-text view) 'face 'emagent-prompt-busy) " ")
    (propertize (if (functionp emagent-prompt-string)
                    (funcall emagent-prompt-string view)
                  emagent-prompt-string)
                'face 'emagent-prompt)))

(defun emagent--prompt-text (view)
  "Return the prompt string of VIEW to insert."
  (apply #'propertize (if (stringp emagent-prompt-string) emagent-prompt-string "❯ ")
         'face 'emagent-prompt
         'display (emagent--prompt-display view)
         emagent--prompt-properties))

(defun emagent--refresh-prompt (view)
  "Show the state of VIEW in its prompt: a spinner while the agent works.
Only the `display' property changes, so the text does not."
  (when (buffer-live-p (emagent--view-buffer view))
    (with-current-buffer (emagent--view-buffer view)
      (let ((display (emagent--prompt-display view))
            (start (emagent--view-output view))
            (end (emagent--view-input view)))
        (unless (equal display (get-text-property start 'display))
          (with-silent-modifications
            (put-text-property start end 'display display)))))))

(defun emagent--update-placeholder (&optional _beg end _len)
  "Show the hint of the input of this buffer when the input is empty.
For `after-change-functions': a change that ends at END above the
input, such as the output of the agent, is ignored.  The overlay is touched only
when the input becomes empty or stops being empty."
  (when-let* ((view emagent--buffer-view)
              (overlay (emagent--view-placeholder view))
              (input (emagent--view-input view))
              ((or (null end) (>= end input))))
    (let ((shown (overlay-get overlay 'after-string))
          (text (and (= input (point-max)) (emagent--placeholder-text))))
      (unless (eq (and shown t) (and text t))
        (move-overlay overlay input input)
        (overlay-put overlay 'after-string
                     (and text (propertize text 'face 'shadow 'cursor 0)))))))

;;;; Connections and sessions

(defun emagent--stderr (buffer line)
  "Append the stderr LINE to BUFFER and keep it bounded."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (save-excursion
        (goto-char (point-max))
        (insert (emagent-acp-terminal-display-text line) "\n")
        (when (> (buffer-size) emagent-stderr-max-size)
          (delete-region (point-min) (- (point-max) (/ emagent-stderr-max-size 2))))))))

(defun emagent--when-ready (connection on-ready on-error)
  "Call ON-READY when CONNECTION is ready, or ON-ERROR with an error plist."
  (pcase (emagent-acp-connection-state connection)
    ('ready (funcall on-ready))
    ('starting (emagent--plist-put connection :emagent-waiting
                                   (cons (cons on-ready on-error)
                                         (emagent--plist connection :emagent-waiting))))
    (_ (funcall on-error (or (emagent-acp-connection-error connection)
                             (list :message "The agent is not running"))))))

(defun emagent--run-waiting (connection error)
  "Call the waiting callbacks of CONNECTION: ready, or failed with ERROR."
  (let ((waiting (reverse (emagent--plist connection :emagent-waiting))))
    (emagent--plist-put connection :emagent-waiting nil)
    (dolist (callbacks waiting)
      (if error (funcall (cdr callbacks) error) (funcall (car callbacks))))))

(defun emagent--ready (connection)
  "Record when CONNECTION became ready and run its waiting callbacks."
  (emagent--plist-put connection :emagent-ready-at (current-time))
  (emagent--run-waiting connection nil))

(defun emagent--connect (name directory)
  "Start the registry agent NAME in DIRECTORY and return its connection."
  (let* ((agent (or (emagent-agent name) (user-error "Unknown agent: %s" name)))
         (stderr (generate-new-buffer (format " *emagent-stderr: %s*" name)))
         (started-at (current-time))
         connection)
    (unwind-protect
        (setq connection
              (emagent-acp-connect
               :name name
               :command (plist-get agent :command)
               :environment (plist-get agent :environment)
               :directory directory
               :permission-handler #'emagent--permission-handler
               :request-handlers (append (emagent-acp-fs-handlers) (emagent-acp-terminal-handlers))
               :stderr-function (lambda (line) (emagent--stderr stderr line))
               :on-ready #'emagent--ready
               :on-error #'emagent--run-waiting
               :on-exit #'emagent--exited))
      (unless connection
        (kill-buffer stderr)))
    (emagent--plist-put connection :emagent-stderr stderr)
    (emagent--plist-put connection :emagent-started-at started-at)
    (push connection emagent--connections)
    connection))

(defun emagent--exited (connection event)
  "Tell the views of CONNECTION that its agent exited with EVENT.
A connection that failed already reported the agent's error through
its start callback, so its exit is cleanup rather than news."
  (emagent--plist-put connection :emagent-exit (cons (current-time) event))
  (when-let* ((stop (emagent--plist connection :emagent-stop-traffic)))
    (funcall stop t))
  (setq emagent--connections (delq connection emagent--connections))
  (unless (eq (emagent-acp-connection-state connection) 'failed)
    (emagent--run-waiting connection (list :message (format "Agent exited: %s" event)))
    (dolist (view (emagent--plist connection :emagent-views))
      (emagent--note view (format "Agent exited: %s" event)))))

(defun emagent--error-text (err)
  "Return the message of the error plist ERR."
  (format "%s%s" (or (plist-get err :message) err)
          (if (plist-get err :code) (format " (%s)" (plist-get err :code)) "")))

(defun emagent--new-session (view &optional authenticated)
  "Create a session for VIEW on its connection, then attach it.
Ask for an advertised auth method when the agent needs it, unless
AUTHENTICATED.  The options in `emagent--session-options' of the
view's buffer go to `emagent-acp-session-new'.  Then send a prompt
that waited for the session (`emagent--pending-prompt'), and call
`emagent--on-session' of the buffer, if any, with the view.
Do nothing when VIEW's buffer is dead already: the chat was killed
while the connection was starting."
  (when (buffer-live-p (emagent--view-buffer view))
    (let ((connection (emagent--view-connection view)))
      (apply
       #'emagent-acp-session-new
       connection (emagent--view-directory view)
       :on-success (lambda (session)
                     (let ((buffer (emagent--view-buffer view)))
                       (if (not (buffer-live-p buffer))
                           ;; The chat was killed while the agent made it.
                           (emagent-acp-session-close session)
                         (emagent--plist-put session :emagent-created t)
                         (emagent--attach view session)
                         (emagent--flush-pending-prompt view)
                         (when-let* ((function (buffer-local-value
                                                'emagent--on-session buffer)))
                           (funcall function view)))))
       :on-error
       (lambda (err)
         (if (and (eql (plist-get err :code) emagent-acp-rpc-error-auth-required)
                  (not authenticated)
                  (> (length (emagent-acp-connection-auth-methods connection)) 0))
             ;; Ask outside the drain of the transport.
             (run-at-time 0 nil #'emagent--authenticate view)
           (emagent--clear-pending-prompt view)
           (emagent--note view (format "Session failed: %s" (emagent--error-text err)))))
       (let ((options (buffer-local-value 'emagent--session-options (emagent--view-buffer view))))
         (if (functionp options) (funcall options connection) options))))))

(defun emagent--authenticate (view)
  "Ask for an auth method of the connection of VIEW, then retry."
  (let* ((connection (emagent--view-connection view))
         (methods (mapcar (lambda (m) (cons (emagent--one-line (plist-get m :name))
                                            (plist-get m :id)))
                          (emagent-acp-connection-auth-methods connection)))
         (choice (completing-read "The agent needs a login.  Method: " methods nil t)))
    (emagent-acp-authenticate
     connection (cdr (assoc choice methods))
     :on-success (lambda () (emagent--new-session view t))
     :on-error (lambda (err)
                 (emagent--note view (format "Login failed: %s" (emagent--error-text err)))))))

(defun emagent--directory ()
  "Return the default directory for a new session."
  (if-let* ((project (project-current)))
      (project-root project)
    default-directory))

;;;###autoload
(defun emagent (agent directory &optional new)
  "Show the chat with AGENT about DIRECTORY, or start one.
DIRECTORY defaults to the project root.  An open chat with AGENT
in DIRECTORY is reused, as `project-shell' reuses its shell.  With
one prefix argument, ask for the agent and the directory, and
start a new chat.  With two, also start a new agent process; NEW
is then `process', else t for a new chat."
  (interactive
   (list (emagent--read-agent current-prefix-arg)
         (if current-prefix-arg
             (read-directory-name "Directory: " (emagent--directory))
           (emagent--directory))
         (cond ((equal current-prefix-arg '(16)) 'process)
               (current-prefix-arg t))))
  (let ((view (or (and (not new) (emagent--find-view agent directory))
                  (emagent-start agent directory :new-process (eq new 'process)))))
    (pop-to-buffer (emagent--view-buffer view))
    (goto-char (point-max))
    view))

(defun emagent--find-view (agent directory)
  "Return an open chat view of AGENT for DIRECTORY, or nil."
  (let ((directory (directory-file-name (expand-file-name directory))))
    (seq-find (lambda (view)
                (and (equal (emagent-acp-connection-name (emagent--view-connection view)) agent)
                     (equal (emagent--view-directory view) directory)
                     (emagent-acp-connection-live-p (emagent--view-connection view))))
              (emagent--all-views))))

;;;###autoload
(defun emagent-project ()
  "Show the chat of the current project, or start one.
`emagent-project-mode' binds it in `project-prefix-map', so that
\\[project-switch-project] can open the chat of another project."
  (interactive)
  (let ((default-directory (emagent--directory)))
    (call-interactively #'emagent)))

;;;###autoload
(define-minor-mode emagent-project-mode
  "Add the chat to `project-prefix-map' and `project-switch-commands'.
The key is \\`a' (\\[project-prefix-map] a); the switch menu entry
is \"Agent\"."
  :global t
  :group 'emagent
  (require 'project)
  (if emagent-project-mode
      (progn
        (keymap-set project-prefix-map "a" #'emagent-project)
        (when (listp project-switch-commands)
          (add-to-list 'project-switch-commands '(emagent-project "Agent" ?a) t)))
    (when (eq (keymap-lookup project-prefix-map "a") #'emagent-project)
      (keymap-unset project-prefix-map "a" t))
    (when (listp project-switch-commands)
      (setq project-switch-commands
            (seq-remove (lambda (entry) (eq (car-safe entry) #'emagent-project))
                        project-switch-commands)))))

(defun emagent--read-agent (&optional force)
  "Return `emagent-default-agent', or ask for an agent name.
With FORCE, always ask, with the default agent as the default."
  (or (and (not force) emagent-default-agent)
      (completing-read "Agent: "
                       (emagent--completion-table (mapcar #'car emagent-agents)
                                                  :category 'emagent-agent)
                       nil t nil nil
                       (or emagent-default-agent (caar emagent-agents)))))

(defun emagent--connection-for (agent directory &optional new-process)
  "Return a live connection to AGENT, or start one in DIRECTORY.
A connection is reused only for the same host, so a chat in a TRAMP
directory never talks to a local agent process.  NEW-PROCESS always
starts one."
  (let ((remote (emagent-acp-path-remote (expand-file-name directory))))
    (or (and (not new-process)
             (seq-find (lambda (c)
                         (and (equal (emagent-acp-connection-name c) agent)
                              (equal (emagent-acp-connection-remote c) remote)
                              (emagent-acp-connection-live-p c)))
                       emagent--connections))
        (emagent--connect agent directory))))

;;;###autoload
(cl-defun emagent-start (agent directory &key new-process buffer-name on-session
                                session-options)
  "Start a chat view for AGENT in DIRECTORY; return the view.
The buffer is not shown.  NEW-PROCESS starts a new agent process.
BUFFER-NAME names the buffer.  When
`emagent-create-session-on-first-prompt' is non-nil, no session is
created until the first prompt is sent, so a chat that is opened and
closed without a prompt leaves no session behind; with ON-SESSION,
which needs a session at once, one is created when the connection is
ready and ON-SESSION is called with the view.  SESSION-OPTIONS are
more keys for `emagent-acp-session-new', or a function of the
connection that returns them."
  (let* ((connection (emagent--connection-for agent directory new-process))
         (view (emagent--make-view connection directory buffer-name)))
    (with-current-buffer (emagent--view-buffer view)
      (setq emagent--on-session on-session
            emagent--session-options session-options))
    (emagent--when-ready connection
                         (lambda ()
                           (when (or on-session
                                     (not emagent-create-session-on-first-prompt))
                             (emagent--new-session view)))
                         (lambda (err)
                           (emagent--note view (format "Agent failed: %s"
                                                       (emagent--error-text err)))))
    view))

(defun emagent-open-session (session)
  "Show SESSION in a chat buffer and return the buffer."
  (let ((views (emagent--session-views session)))
    (if views
        (emagent--view-buffer (car views))
      (let ((view (emagent--make-view (emagent-acp-session-connection session)
                                      (emagent-acp-session-cwd session))))
        (emagent--attach view session)
        (emagent--view-buffer view)))))

(defcustom emagent-switch-replace-buffer t
  "Whether switching sessions closes the source chat by default.
When non-nil, a plain switch replaces the source chat and a prefix
argument keeps it open.  When nil, the prefix requests replacement.
Chats with a draft, attachments, or other windows stay open."
  :type 'boolean
  :group 'emagent)

(defun emagent-switch-session (&optional reverse)
  "Open a session that the agent lists.
By default, follow `emagent-switch-replace-buffer'.  With prefix argument
REVERSE, use the opposite behavior.  When replacing, show the target in
the current window before closing the source chat."
  (interactive "P")
  (let* ((view (emagent--view))
         (connection (emagent--view-connection view))
         (replace (if reverse
                      (not emagent-switch-replace-buffer)
                    emagent-switch-replace-buffer))
         (window (and replace (selected-window))))
    (unless (emagent-acp-agent-capability connection :sessionCapabilities :list)
      (user-error "The agent cannot list sessions"))
    (emagent-acp-session-list
     connection :cwd (emagent--view-directory view)
     :on-success (lambda (sessions _cursor)
                   (run-at-time 0 nil #'emagent--pick-session view sessions window))
     :on-error (lambda (err) (message "session/list: %s" (emagent--error-text err))))))

(defun emagent--session-choice (info)
  "Return (LABEL . INFO) for the listed SessionInfo INFO.
The label leads with the title that the agent gave, and it always
ends with the session id, so two choices never look or match the
same.  Without a title, the id identifies the choice on its own."
  (let* ((title (emagent-acp-json-value (plist-get info :title)))
         (name (and (stringp title)
                    (not (string-empty-p (emagent--one-line title)))
                    (emagent--one-line title)))
         (updated (emagent-acp-json-value (plist-get info :updatedAt)))
         (parts (delq nil (list name
                                (and (stringp updated) updated)
                                (format "(%s)" (plist-get info :sessionId))))))
    (cons (string-join parts "  ") info)))

(defun emagent--replace-session-view (view target window)
  "Replace VIEW with TARGET in WINDOW, then retire VIEW if safe."
  (let ((source (emagent--view-buffer view)))
    (when (and (buffer-live-p target)
               (not (eq source target))
               (window-live-p window)
               (eq (window-buffer window) source)
               (not (window-dedicated-p window)))
      (set-window-buffer window target)
      (when (and (buffer-live-p source)
                 (not (get-buffer-window-list source nil t))
                 (null (emagent--view-attachments view))
                 (with-current-buffer source
                   (save-restriction
                     (widen)
                     (string-empty-p (emagent--input view)))))
        (kill-buffer source)))))

(defun emagent--pick-session (view sessions &optional window)
  "Ask for one of SESSIONS (SessionInfo plists) and open it for VIEW.
With WINDOW, replace VIEW there when the selected session is ready."
  (let* ((connection (emagent--view-connection view))
         (choices (mapcar #'emagent--session-choice sessions))
         (info (cdr (assoc (completing-read
                            "Session: "
                            (emagent--completion-table
                             (mapcar #'car choices) :category 'emagent-session
                             :group (lambda (name)
                                      (abbreviate-file-name
                                       (or (plist-get (cdr (assoc name choices)) :cwd)
                                           (emagent--view-directory view)))))
                            nil t)
                           choices)))
         (id (plist-get info :sessionId))
         (directory (or (plist-get info :cwd) (emagent--view-directory view)))
         (open (gethash id (emagent-acp-connection-sessions connection))))
    (cond
     ((and window open (eq open (emagent--view-session view))) nil)
     (open
      (let ((target (emagent-open-session open)))
        (if window
            (emagent--replace-session-view view target window)
          (pop-to-buffer target))))
     ((or (emagent-acp-agent-capability connection :loadSession)
          (emagent-acp-agent-capability connection :sessionCapabilities :resume))
      (emagent--open-saved-session view info directory window))
     (t (user-error "The agent can neither load nor resume sessions")))))

(defun emagent--open-saved-session (view info directory window)
  "Load or resume the session of the SessionInfo INFO in DIRECTORY for VIEW.
Load when the agent can, else resume.  With WINDOW, replace VIEW
there when the session is ready; else show the new chat now."
  (let* ((connection (emagent--view-connection view))
         (id (plist-get info :sessionId))
         (load (emagent-acp-agent-capability connection :loadSession))
         (new (emagent--make-view connection directory))
         (title (emagent-acp-json-value (plist-get info :title)))
         (attach (lambda (session)
                   ;; The listing had a title that the agent may never
                   ;; send again; keep it until an update replaces it.
                   (when (and title (not (emagent-acp-session-title session)))
                     (setf (emagent-acp-session-title session) title))
                   (emagent--attach new session))))
    (apply (if load #'emagent-acp-session-load #'emagent-acp-session-resume)
           connection id directory
           :on-success (lambda (session)
                         (let ((target (emagent--view-buffer new)))
                           (when (buffer-live-p target)
                             (unless load (funcall attach session))
                             (when window
                               (run-at-time 0 nil #'emagent--replace-session-view
                                            view target window)))))
           :on-error (lambda (err)
                       (emagent--saved-session-failed
                        new window (format "%s failed: %s" (if load "Load" "Resume")
                                           (emagent--error-text err))))
           (when load (list :on-subscribe attach)))
    (unless window
      (pop-to-buffer (emagent--view-buffer new)))))

(defun emagent--saved-session-failed (view window reason)
  "Report REASON, why the session of VIEW failed to load or resume.
With WINDOW, the chat was never shown: kill it and echo REASON.
Else note REASON in the chat."
  (if (not window)
      (emagent--note view reason)
    (when (buffer-live-p (emagent--view-buffer view))
      (kill-buffer (emagent--view-buffer view)))
    (message "%s" reason)))

;;;; Prompts

(defun emagent--history-load ()
  "Read `emagent-history-file' once."
  (unless emagent--history-loaded
    (setq emagent--history-loaded t)
    (when (file-readable-p emagent-history-file)
      (let ((saved (ignore-errors
                     (with-temp-buffer
                       (insert-file-contents emagent-history-file)
                       (read (current-buffer))))))
        (when (listp saved)
          (setq emagent-history (seq-uniq (append emagent-history
                                                  (seq-filter #'stringp saved)))))))))

(defun emagent--history-add (text)
  "Add TEXT to the prompt history and save it."
  (emagent--history-load)
  (setq emagent-history (seq-take (cons text (delete text emagent-history))
                                  emagent-history-length))
  (ignore-errors
    (with-temp-file emagent-history-file
      (let ((print-length nil) (print-level nil))
        (insert ";; emagent prompt history -*- lisp-data -*-\n")
        (prin1 emagent-history (current-buffer))
        (insert "\n")))))

(defun emagent--file-text (file)
  "Return the text of FILE, from its buffer when it is visited."
  (if-let* ((buffer (find-buffer-visiting file)))
      (with-current-buffer buffer
        (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max))))
    (with-temp-buffer
      (insert-file-contents file)
      (buffer-string))))

(defun emagent--binary-file-p (file)
  "Check FILE for a binary coding or binary data in its first 8 KiB."
  (or (memq (assoc-default file auto-coding-alist #'string-match-p)
            '(no-conversion no-conversion-multibyte binary))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally file nil 0 8192)
        (goto-char (point-min))
        (re-search-forward "[\0-\10\16-\37\177]" nil t))))

(defun emagent--attachment-block (connection item)
  "Return the ContentBlock for the attachment ITEM on CONNECTION.
Binary files use resource links.  Embed text when CONNECTION supports
embedded context, otherwise link files and quote regions.  A local
file for a remote agent is quoted as text when the agent cannot take
it inline, because a link to a local path would not exist on its host."
  (let* ((file (plist-get item :file))
         (remote (emagent-acp-connection-remote connection))
         (local-only (and file
                          (not (emagent-acp-path-on-host-p
                                remote (expand-file-name file)))))
         (embedded (emagent-acp-agent-capability
                    connection :promptCapabilities :embeddedContext)))
    (cond
     (file
      (if (and local-only (not embedded)
               (not (emagent-acp-image-mime-type file))
               (not (emagent--binary-file-p file)))
          (emagent-acp-text-block
           (format "%s:\n%s" (abbreviate-file-name file)
                   (emagent--fence (emagent--file-text file))))
        (emagent-acp-file-block
         connection file
         (when (and embedded (not (emagent--binary-file-p file)))
           (emagent--file-text file)))))
     (embedded
      (emagent-acp-resource-block (plist-get item :uri) (plist-get item :text)))
     (t (emagent-acp-text-block
         (format "%s:\n%s" (plist-get item :label)
                 (emagent--fence (plist-get item :text))))))))

(defun emagent--fence (text)
  "Return TEXT in a Markdown code fence longer than any fence inside it."
  (let ((fence "```"))
    (while (string-search fence text)
      (setq fence (concat fence "`")))
    (concat fence "\n" (string-trim-right text "\n") "\n" fence)))

(defun emagent-send-text (view text &optional no-history)
  "Send the prompt TEXT and the attachments of VIEW to its session.
Unless NO-HISTORY, add TEXT to the prompt history.  With
`emagent-create-session-on-first-prompt', a chat whose session has
not started yet creates one first and sends TEXT when it is ready."
  (let ((session (emagent--view-session view)))
    (cond
     (session (emagent--send-prompt view session text no-history))
     (emagent-create-session-on-first-prompt (emagent--queue-first-prompt view text no-history))
     (t (user-error "The session is not ready yet")))))

(defun emagent--send-prompt (view session text no-history)
  "Send TEXT as a prompt of SESSION in VIEW.
NO-HISTORY is as in `emagent-send-text'."
  (let* ((connection (emagent-acp-session-connection session))
         (blocks (cons (emagent-acp-text-block text)
                       (mapcar (lambda (item) (emagent--attachment-block connection item))
                               (reverse (emagent--view-attachments view))))))
    (unless (eq (emagent-acp-session-state session) 'idle)
      (user-error "The agent is busy (%s); C-c C-k cancels"
                  (emagent-acp-session-state session)))
    (emagent-acp-prompt
     session blocks
     :on-error (lambda (_session err)
                 (emagent--note view (format "Error: %s" (emagent--error-text err)))))
    (dolist (view (emagent--session-views session))
      (emagent--echo-start view text))
    (setf (emagent--view-attachments view) nil)
    (unless no-history (emagent--history-add text))
    ;; Now, not from a timer: the reply comes through the filter and a
    ;; timer, so the start always precedes `emagent-turn-end-functions'.
    (emagent--run-view-hook 'emagent-turn-start-functions view text)))

(defun emagent--queue-first-prompt (view text no-history)
  "Create the first session of VIEW and send TEXT when it exists.
The attachments of VIEW wait for it too.  NO-HISTORY is as in
`emagent-send-text'."
  (let ((buffer (emagent--view-buffer view))
        (connection (emagent--view-connection view)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when emagent--pending-prompt
          (user-error "The session is starting; send again in a moment"))
        (setq emagent--pending-prompt (list text no-history))))
    (emagent--when-ready connection
                         (lambda () (emagent--new-session view))
                         (lambda (err)
                           (emagent--clear-pending-prompt view)
                           (emagent--note view (format "Agent failed: %s"
                                                       (emagent--error-text err)))))))

(defun emagent--flush-pending-prompt (view)
  "Send the prompt that waited for the first session of VIEW, if any."
  (let* ((buffer (emagent--view-buffer view))
         (pending (and (buffer-live-p buffer)
                       (buffer-local-value 'emagent--pending-prompt buffer))))
    (when pending
      (with-current-buffer buffer
        (setq emagent--pending-prompt nil))
      (emagent--send-prompt view (emagent--view-session view)
                            (car pending) (cadr pending)))))

(defun emagent--clear-pending-prompt (view)
  "Forget the prompt that waited for the first session of VIEW."
  (let ((buffer (emagent--view-buffer view)))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (setq emagent--pending-prompt nil)))))

(defun emagent--read-prompt (prompt &optional initial)
  "Read a prompt with PROMPT and INITIAL text and the prompt history."
  (emagent--history-load)
  (let ((text (read-string prompt initial 'emagent-history)))
    (if (string-blank-p text) (user-error "Empty prompt") text)))

(defun emagent--confirm-large-input (input)
  "Ask before sending INPUT of more lines than `emagent-large-input-lines'."
  (when emagent-large-input-lines
    ;; Stop counting once the input is over the limit.
    (let ((lines 1) (position 0))
      (while (and (<= lines emagent-large-input-lines)
                  (setq position (string-search "\n" input position)))
        (setq lines (1+ lines) position (1+ position)))
      (when (and (> lines emagent-large-input-lines)
                 (not (y-or-n-p (format "Send more than %d lines (%d characters)? "
                                        emagent-large-input-lines (length input)))))
        (user-error "Not sent")))))

(defun emagent--mentioned-files (view input)
  "Return the files that INPUT mentions as @PATH, in VIEW's session roots.
PATH is relative to the directory of VIEW.  Only an existing regular
file inside the roots counts; the roots are checked, not guessed."
  (let ((directory (emagent--view-directory view))
        (roots (if-let* ((session (emagent--view-session view)))
                   (emagent-acp-session-roots session)
                 (list (emagent--view-directory view))))
        (files nil) (start 0))
    (while (string-match "\\(?:\\`\\|[ \t\n]\\)@\\([^ \t\n]+\\)" input start)
      (setq start (match-end 0))
      (let ((file (expand-file-name
                   (string-trim-right (match-string 1 input) "[.,;:!?)]+") directory)))
        (when (and (file-regular-p file)
                   (emagent-acp-fs-inside-roots-p file roots))
          (cl-pushnew file files :test #'equal))))
    (nreverse files)))

(defun emagent--attach-mentions (view input)
  "Attach the files that INPUT mentions as @PATH to the next prompt of VIEW."
  (dolist (file (emagent--mentioned-files view input))
    (cond ((emagent-acp-fs-sensitive-p file)
           (message "Not attaching %s: it looks sensitive; use M-x emagent-attach-file"
                    (abbreviate-file-name file)))
          ((not (seq-find (lambda (item) (equal (plist-get item :file) file))
                          (emagent--view-attachments view)))
           (emagent--attach-item view (list :file file) (abbreviate-file-name file))))))

(defun emagent-complete-file ()
  "Complete the @PATH at point in the input with files below the chat directory.
For `completion-at-point-functions'.  A file named in the prompt as
@PATH goes to the agent as an attachment when the prompt is sent."
  (when-let* ((view emagent--buffer-view)
              ((emagent--in-input-p))
              (end (point))
              (start (save-excursion
                       (skip-chars-backward "^ \t\n" (emagent--view-input view))
                       (point)))
              ((eq (char-after start) ?@))
              (directory (file-name-as-directory (emagent--view-directory view))))
    (list (1+ start) end
          (lambda (string predicate action)
            (let ((default-directory directory))
              (if (eq action 'metadata)
                  '(metadata (category . file))
                (complete-with-action action #'completion-file-name-table string predicate))))
          :exclusive 'no)))

(defun emagent-send (&optional command)
  "Send the prompt in the input area at the end of the buffer.
When the input is empty, send the active region, else read a
prompt in the minibuffer.  With a prefix argument COMMAND, choose
an agent command first."
  (interactive "P")
  (let* ((view (emagent--view))
         (input (string-trim (emagent--input view))))
    (cond
     (command (emagent-send-command))
     ((not (string-empty-p input))
      (emagent--confirm-large-input input)
      (let ((before (emagent--view-attachments view)) (sent nil))
        ;; A send that fails must not leave the mentions for the next prompt.
        (unwind-protect
            (progn (emagent--attach-mentions view input)
                   (emagent-send-text view input)
                   (setq sent t))
          (unless sent (setf (emagent--view-attachments view) before))))
      (let ((inhibit-read-only t)) (emagent--set-input view ""))
      (setq emagent--history-index nil))
     ((use-region-p)
      (emagent-send-text view (prog1 (buffer-substring-no-properties
                                      (region-beginning) (region-end))
                                (deactivate-mark))))
     (t (emagent-send-text view (emagent--read-prompt "Prompt: "))))))

;;;###autoload
(defun emagent-send-buffer (&optional view)
  "Send the accessible text of the current buffer as a prompt to VIEW.
Respect narrowing.  When VIEW is nil, select an existing chat."
  (interactive)
  (let ((text (buffer-substring-no-properties (point-min) (point-max))))
    (when (string-blank-p text)
      (user-error "Nothing to send"))
    (let ((view (or view
                    (let ((emagent--buffer-view nil))
                      (emagent-read-view "Send buffer to chat: ")))))
      (emagent-send-text view text)
      (pop-to-buffer (emagent--view-buffer view)))))

(defun emagent-send-command ()
  "Send one of the commands that the agent advertises."
  (interactive)
  (let* ((view (emagent--view))
         (session (emagent--session view))
         (commands (append (emagent-acp-session-commands session) nil))
         (names (or (mapcar (lambda (c) (plist-get c :name)) commands)
                    (user-error "The agent advertises no commands")))
         (name (completing-read
                "Command: "
                (emagent--completion-table names :category 'emagent-command
                                           :annotate (emagent--command-annotation commands))
                nil t))
         (command (seq-find (lambda (c) (equal (plist-get c :name) name)) commands))
         (hint (emagent-acp-json-get command :input :hint))
         (input (if (stringp hint)
                    (read-string (format "/%s (%s): " name hint))
                  "")))
    (emagent-send-text view (string-trim-right (format "/%s %s" name input)))))

(defun emagent-cancel ()
  "Cancel the running turn of this session."
  (interactive)
  (unless (emagent-acp-cancel (emagent--session))
    (message "Nothing to cancel")))

(defun emagent--last-message (session role)
  "Return the text of the newest message of SESSION with ROLE, or nil."
  (when-let* ((message (seq-find (lambda (entry)
                                   (and (emagent-acp-message-p entry)
                                        (eq (emagent-acp-message-role entry) role)
                                        (not (emagent--echoed-message-p session entry))))
                                 (reverse (emagent-acp-session-transcript session)))))
    (emagent-acp-message-text message)))

(defun emagent-yank-last-response ()
  "Copy the newest agent message, as Markdown, to the kill ring."
  (interactive)
  (let ((text (or (emagent--last-message (emagent--session) 'agent)
                  (user-error "No agent response yet"))))
    (kill-new text)
    (message "Copied %d characters" (length text))))

(defun emagent-resend-last ()
  "Send the newest prompt of this session again."
  (interactive)
  (let ((view (emagent--view)))
    (emagent-send-text view (or (emagent--last-message (emagent--session view) 'user)
                                (user-error "No prompt yet")))))

(defun emagent--all-views ()
  "Return the live chat views of every connection."
  (seq-filter (lambda (view) (buffer-live-p (emagent--view-buffer view)))
              (seq-mapcat (lambda (c) (emagent--plist c :emagent-views))
                          emagent--connections)))

(defun emagent-read-view (&optional prompt)
  "Return the view of this chat buffer, or ask for a chat buffer.
PROMPT is the question.  With one chat buffer, use it without asking."
  (or emagent--buffer-view
      (let ((views (or (emagent--all-views) (user-error "No emagent chat buffer; M-x emagent"))))
        (if (null (cdr views))
            (car views)
          (let ((names (mapcar (lambda (v) (cons (buffer-name (emagent--view-buffer v)) v)) views)))
            (cdr (assoc (completing-read
                         (or prompt "Chat: ")
                         (emagent--completion-table
                          (mapcar #'car names) :category 'buffer
                          :annotate (lambda (name)
                                      (concat "  " (emagent--state-text (cdr (assoc name names))))))
                         nil t)
                        names)))))))

(defun emagent--attach-item (view item label)
  "Add the attachment ITEM, shown as LABEL, to VIEW."
  (push item (emagent--view-attachments view))
  (emagent--update-mode-line view)
  (message "Attached %s (%d for the next prompt of %s)" label
           (length (emagent--view-attachments view))
           (buffer-name (emagent--view-buffer view))))

;;;###autoload
(defun emagent-attach-file (file &optional view)
  "Attach FILE to the next prompt of VIEW (default: ask for a chat)."
  (interactive (list (read-file-name "Attach file: " nil nil t)))
  (emagent--attach-item (or view (emagent-read-view)) (list :file (expand-file-name file))
                        (abbreviate-file-name file)))

(defun emagent-region-item (start end)
  "Return (ITEM . LABEL): the attachment for the text from START to END."
  (let* ((file (buffer-file-name))
         (from (line-number-at-pos start t))
         (to (line-number-at-pos (max start (1- end)) t))
         (label (format "%s:%d-%d" (if file (abbreviate-file-name file) (buffer-name)) from to)))
    (cons (list :text (buffer-substring-no-properties start end)
                :uri (if file (format "file://%s#L%d-L%d" (expand-file-name file) from to)
                       (format "emacs-buffer:%s" (url-hexify-string (buffer-name))))
                :label label)
          label)))

;;;###autoload
(defun emagent-attach-region (start end &optional view)
  "Attach the text from START to END to the next prompt of VIEW.
Interactively, attach the region and ask for the chat when there
is more than one."
  (interactive "r")
  (let ((item (emagent-region-item start end)))
    (emagent--attach-item (or view (emagent-read-view "Attach to chat: "))
                          (car item) (cdr item))))

;;;; Configuration and status

(defun emagent--set-option (session option)
  "Ask for a value of the config OPTION of SESSION and set it.
A boolean option is toggled without asking."
  (pcase (plist-get option :type)
    ("boolean"
     (emagent-acp-set-config-option
      session (plist-get option :id)
      (if (eq (plist-get option :currentValue) t) :false t)))
    (_
     (let* ((values (mapcar (lambda (v) (cons (plist-get v :name) (plist-get v :value)))
                            (emagent-acp-config-option-values option)))
            (value (completing-read
                    (format "%s: " (plist-get option :name))
                    (emagent--completion-table
                     (mapcar #'car values) :category 'emagent-value
                     :annotate (lambda (name)
                                 (let ((v (seq-find (lambda (v) (equal (plist-get v :name) name))
                                                    (emagent-acp-config-option-values option))))
                                   (if-let* ((d (and v (plist-get v :description)))
                                             ((stringp d)))
                                       (concat "  " (emagent--one-line d))
                                     ""))))
                    nil t)))
       (emagent-acp-set-config-option session (plist-get option :id)
                                      (cdr (assoc value values)))))))

(defun emagent--set-mode (session)
  "Ask for one of the legacy modes of SESSION and set it."
  (let* ((modes (emagent-acp-session-modes session))
         (choices (mapcar (lambda (m) (cons (plist-get m :name) (plist-get m :id)))
                          (plist-get modes :availableModes)))
         (mode (completing-read "Mode: "
                                (emagent--completion-table (mapcar #'car choices)
                                                           :category 'emagent-value)
                                nil t)))
    (emagent-acp-set-mode session (cdr (assoc mode choices)))))

(defun emagent-config ()
  "Change a config option or the mode of this session.
The choices are built from the options that the agent advertises."
  (interactive)
  (let* ((session (emagent--session))
         (options (append (emagent-acp-session-config-options session) nil))
         (modes (emagent-acp-session-modes session)))
    (cond
     (options
      (let* ((choices (mapcar (lambda (o)
                                (cons (format "%s: %s" (plist-get o :name)
                                              (emagent--config-current o))
                                      o))
                              options))
             (option (cdr (assoc (completing-read
                                  "Option: "
                                  (emagent--completion-table (mapcar #'car choices)
                                                             :category 'emagent-option)
                                  nil t)
                                 choices))))
        (emagent--set-option session option)))
     (modes (emagent--set-mode session))
     (t (user-error "The agent advertises no options")))))

(defun emagent--config-current (option)
  "Return the display text of the current value of OPTION."
  (let ((current (plist-get option :currentValue)))
    (pcase (plist-get option :type)
      ("boolean" (if (eq current t) "on" "off"))
      (_ (or (plist-get (seq-find (lambda (v) (equal (plist-get v :value) current))
                                  (emagent-acp-config-option-values option))
                        :name)
             (format "%s" current))))))

(defun emagent--set-tools-folded (fold)
  "FOLD or unfold every tool section of this buffer."
  (let ((view (emagent--view)))
    (maphash (lambda (key region)
               (when (eq (car key) 'tool)
                 (emagent--fold (car region) (cdr region) fold)))
             (emagent--view-regions view))))

(defun emagent-fold-tool-calls ()
  "Fold every tool call section."
  (interactive)
  (emagent--set-tools-folded t))

(defun emagent-unfold-tool-calls ()
  "Unfold every tool call section."
  (interactive)
  (emagent--set-tools-folded nil))

;;;; Session list

(defun emagent--all-sessions ()
  "Return the live sessions of every connection."
  (seq-mapcat #'emagent-acp-connection-session-list emagent--connections))

(autoload 'emagent-list-sessions "emagent-sessions"
  "Show every live session of every agent connection." t)

;;;; Prefix map

;;;###autoload (autoload 'emagent-command-map "emagent" nil t 'keymap)
(defvar-keymap emagent-command-map
  :doc "Keymap of emagent commands for use from any buffer.
It has no default binding.  Bind it to a key of your choice:

  (keymap-global-set \"C-c a\" emagent-command-map)"
  :prefix 'emagent-command-map
  "a" #'emagent
  "p" #'emagent-project
  "l" #'emagent-list-sessions
  "r" #'emagent-refine
  "c" #'emagent-region
  "SPC" #'emagent-attach-region
  "f" #'emagent-attach-file
  "b" #'emagent-send-buffer
  "d" #'emagent-diff-review
  "w" #'emagent-show-side-panes
  "h" #'emagent-handoff)

(autoload 'emagent-refine "emagent-refine" nil t)
(autoload 'emagent-region "emagent-refine" nil t)

(provide 'emagent)

;;; emagent.el ends here
