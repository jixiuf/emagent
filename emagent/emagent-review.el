;;; emagent-review.el --- Review, side panes and export for emagent -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Review the work of an agent with the buffers Emacs already has:
;;
;; - `emagent-diff-review' (C-c C-d): the Git diff of the working tree
;;   in `diff-mode'.  The diff is made with a temporary index, so the
;;   real index does not change.
;; - `emagent-diff-mode': a minor mode for any `diff-mode' buffer, also
;;   `vc-diff' and patch files.  C-c C-c sends the diff, with the
;;   comments that you wrote into it, to a chat; C-c C-h sends the hunk
;;   at point.
;; - `emagent-transcript-review' (C-c C-v): the latest turn as Org, to
;;   annotate and send back as feedback (C-c C-c).
;; - `emagent-show-side-panes' (C-c C-w): the diff, the latest turn and
;;   `vc-dir' next to the chat, each shown with `display-buffer'.
;;   After a turn the panes update in the background; they appear only
;;   when you ask.
;; - `emagent-export-org' (C-c C-e): the whole conversation as Org.
;; - `emagent-handoff': the conversation as a briefing to another agent
;;   of the same directory, in an existing chat or a new session.  You
;;   write the instruction in an Org buffer, then send it with C-c C-c.
;;
;; The transcript and the export read the session model, not the chat
;; buffer.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'diff-mode)
(require 'org)
(declare-function vc-dir "vc-dir")
(require 'emagent)
(require 'emagent-acp-path)
(require 'emagent-org)

(defcustom emagent-side-panes-display-alist
  '((diff (side . bottom) (slot . 0) (window-height . 0.35))
    (transcript (side . right) (slot . 0) (window-width . 0.33))
    (vc (side . right) (slot . 1) (window-width . 0.33)))
  "Where `emagent-show-side-panes' shows each pane.
Each entry is (PANE . ALIST); PANE is `diff', `transcript' or `vc'.
ALIST goes to `display-buffer-in-side-window'.  A rule for the pane
buffers in `display-buffer-alist' takes precedence."
  :type '(alist :key-type symbol :value-type sexp)
  :group 'emagent)

(defcustom emagent-side-panes '(diff transcript vc)
  "The panes that `emagent-show-side-panes' shows.
A list of `diff' (the Git diff), `transcript' (the latest turn) and
`vc' (`vc-dir').  The diff and the transcript also update after each
turn when they are in the list."
  :type '(set (const :tag "Git diff" diff)
              (const :tag "Transcript of the latest turn" transcript)
              (const :tag "vc-dir" vc))
  :group 'emagent)

(defvar-local emagent-review--view nil
  "The chat view that this review buffer belongs to, or nil.")

(defun emagent-review--target (&optional choose)
  "Return the chat view for the prompt of this buffer.
That is the chat of the review buffer, else a chat that the user
chooses.  With CHOOSE non-nil, choose a chat even when this
buffer belongs to one."
  (let ((view (and (not choose) emagent-review--view)))
    (if (and view (buffer-live-p (emagent--view-buffer view)))
        view
      (let ((emagent--buffer-view nil))
        (emagent-read-view "Send to chat: ")))))

(defun emagent-review--send (text &optional choose)
  "Send TEXT to the chat of this buffer and show the chat.
With CHOOSE non-nil, choose the destination chat."
  (when (string-blank-p text)
    (user-error "Nothing to send"))
  (let ((view (emagent-review--target choose)))
    (emagent-send-text view (string-trim text))
    (pop-to-buffer (emagent--view-buffer view))))

(defun emagent-review--buffer (name mode view text)
  "Return the buffer NAME in MODE for VIEW, filled with TEXT.
An existing buffer with unsent edits is kept as it is."
  (let ((buffer (get-buffer-create name)))
    (with-current-buffer buffer
      (unless (and (buffer-modified-p) (eq major-mode mode))
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert text))
        (unless (eq major-mode mode) (funcall mode))
        (setq emagent-review--view view)
        (set-buffer-modified-p nil)
        (goto-char (point-min))))
    buffer))

(defun emagent-review--name (kind view)
  "Return the buffer name of the KIND pane of VIEW."
  (format "*emagent-%s: %s*" kind
          (string-trim (buffer-name (emagent--view-buffer view)) "\\*" "\\*")))

;;;; Git diff with a temporary index

(defun emagent-review--git (&rest args)
  "Run git with ARGS in `default-directory'; return its output or nil."
  (with-temp-buffer
    (when (eql 0 (apply #'process-file "git" nil (list t nil) nil args))
      (buffer-string))))

(defun emagent-review--temp-index (remote)
  "Return a fresh temporary index path on the host of REMOTE.
REMOTE is the TRAMP prefix, or nil for the local host."
  (let ((local (make-temp-file "emagent-index-")))
    (delete-file local)
    (if remote
        (emagent-acp-path-emacs remote
                                (concat "/tmp/" (file-name-nondirectory local)))
      local)))

(defun emagent-review--host-path (remote path)
  "Return PATH translated to an Emacs file name on the host of REMOTE."
  (if remote
      (emagent-acp-path-emacs remote path)
    (expand-file-name path)))

(defun emagent-git-diff (directory)
  "Return the Git diff of the working tree of DIRECTORY, or nil.
Untracked files that Git does not ignore are included as new files.
The diff is made with a copy of the index, so the real index of the
repository does not change.  DIRECTORY may be a TRAMP file name; Git
then runs on the remote host and the temporary index is there too.
Return nil outside a Git working tree."
  (let* ((remote (file-remote-p directory))
         (default-directory (file-name-as-directory directory))
         (root (emagent-review--git "rev-parse" "--show-toplevel")))
    (when root
      (let* ((root (if remote
                       (emagent-acp-path-emacs remote (string-trim root))
                     (string-trim root)))
             (default-directory (file-name-as-directory root))
             (git-dir-name (string-trim (emagent-review--git "rev-parse" "--git-dir")))
             (git-dir (if (file-name-absolute-p git-dir-name)
                          (emagent-review--host-path remote git-dir-name)
                        (expand-file-name git-dir-name default-directory)))
             (index (expand-file-name "index" git-dir))
             (temp (emagent-review--temp-index remote))
             (index-file (or (emagent-acp-path-agent remote temp) temp))
             (process-environment (cons (concat "GIT_INDEX_FILE=" index-file)
                                        process-environment)))
        (unwind-protect
            (progn
              (if (file-exists-p index)
                  ;; Keep the time: Git compares it with file times to
                  ;; catch a change made in the same second as the commit.
                  (copy-file index temp t t)
                ;; Git rejects an empty index file; let it make one.
                (when (file-exists-p temp) (delete-file temp)))
              (when (emagent-review--git "add" "-u" ".")
                (let ((tracked (or (emagent-review--git "diff" "--cached" "--no-ext-diff"
                                                        "--no-color")
                                   "")))
                  (emagent-review--git "add" "-N" ".")
                  (let ((untracked (or (emagent-review--git "diff" "--no-ext-diff" "--no-color")
                                       "")))
                    (string-trim-right (concat tracked untracked))))))
          (ignore-errors (delete-file temp)))))))

;;;; Diff review

(defvar-keymap emagent-diff-mode-map
  :doc "Keymap of `emagent-diff-mode'."
  "C-c C-c" #'emagent-diff-send
  "C-c C-h" #'emagent-diff-send-hunk)

;;;###autoload
(define-minor-mode emagent-diff-mode
  "Send a diff, or one hunk of it, with your comments to an emagent chat.
Use it in any `diff-mode' buffer: write comments into the diff,
then send the buffer with \\[emagent-diff-send], or the hunk at
point with \\[emagent-diff-send-hunk].

\\{emagent-diff-mode-map}"
  :lighter " emagent")

(defconst emagent-review--diff-preamble
  "# Goal\nAddress the review comments in the diff below.\n\n# Instructions\nI wrote comments directly into the diff.  Treat them as requested changes, and change the working tree to match.\n\n# Diff with comments\n\n"
  "The text before the diff in a diff prompt.")

(defun emagent-diff-send (&optional choose)
  "Send this diff, with the comments in it, to a chat.
With a prefix argument (CHOOSE), ask which chat to send it to."
  (interactive "P")
  (emagent-review--send
   (concat emagent-review--diff-preamble
           (emagent--fence (buffer-substring-no-properties (point-min) (point-max))))
   choose))

(defun emagent-review--diff-buffer (view)
  "Update the diff buffer of VIEW and return it, or nil without a diff."
  (let ((diff (emagent-git-diff (emagent--view-directory view))))
    (when (and diff (not (string-empty-p diff)))
      (let ((buffer (emagent-review--buffer (emagent-review--name "diff" view)
                                            #'diff-mode view (concat diff "\n"))))
        (with-current-buffer buffer
          (setq buffer-read-only nil)
          (setq-local diff-default-read-only nil)
          (setq default-directory (file-name-as-directory (emagent--view-directory view)))
          (emagent-diff-mode 1))
        buffer))))

;;;###autoload
(defun emagent-diff-review (&optional view)
  "Show the Git diff of the directory of VIEW (default: this chat, or ask).
The buffer is in `diff-mode' with `emagent-diff-mode'."
  (interactive)
  (let ((view (or view (emagent-read-view))))
    (pop-to-buffer (or (emagent-review--diff-buffer view)
                       (user-error "No Git diff to review")))))

(defun emagent-review--hunk-at-point ()
  "Return the diff hunk at point, with its file header, or nil."
  (save-excursion
    (ignore-errors
      (let* ((start (progn (diff-beginning-of-hunk) (point)))
             (end (progn (diff-end-of-hunk) (point)))
             (header (save-excursion
                       (goto-char start)
                       (diff-beginning-of-file)
                       (buffer-substring-no-properties (point) (progn (diff-hunk-next) (point))))))
        (concat header (buffer-substring-no-properties start end))))))

(defun emagent-diff-send-hunk (&optional choose)
  "Send the diff hunk at point, with its comments, to a chat.
With a prefix argument (CHOOSE), ask which chat to send it to."
  (interactive "P")
  (let ((hunk (or (emagent-review--hunk-at-point) (user-error "No diff hunk at point"))))
    (emagent-review--send (concat "# Goal\nAddress the comments in this hunk, or improve the change.\n\n# Hunk\n"
                                  (emagent--fence hunk))
                          choose)))

;;;; Transcript

(defun emagent-review--messages (session &optional latest-only)
  "Return the user and agent messages of SESSION as (ROLE . TEXT), oldest first.
With LATEST-ONLY, start at the last user message, if any.
Thoughts and tool calls are left out."
  (let* ((entries (emagent-acp-session-transcript session))
         (start entries))
    (when latest-only
      ;; Find the turn before joining the text chunks of its messages.
      (cl-loop for tail on entries
               for entry = (car tail)
               when (and (emagent-acp-message-p entry)
                         (eq (emagent-acp-message-role entry) 'user)
                         (not (emagent--echoed-message-p session entry)))
               do (setq start tail)))
    (cl-loop for entry in start
             when (and (emagent-acp-message-p entry)
                       (memq (emagent-acp-message-role entry) '(user agent))
                       (not (emagent--echoed-message-p session entry)))
             collect (cons (emagent-acp-message-role entry)
                           (emagent-acp-message-text entry)))))

(defun emagent-review--org (messages level)
  "Return MESSAGES as Org with role headings at LEVEL.
Consecutive agent messages share one heading."
  (let ((parts nil) (previous nil))
    (dolist (message messages)
      (unless (eq (car message) previous)
        (push (format "%s %s\n" (make-string level ?*)
                      (if (eq (car message) 'user) "You" "Assistant"))
              parts))
      (setq previous (car message))
      (let ((text (string-trim (cdr message))))
        (unless (string-empty-p text)
          (push (concat (emagent-org-convert text (1+ level)) "\n") parts))))
    (apply #'concat (nreverse parts))))

(defun emagent-transcript-send (&optional choose)
  "Send this transcript, with your feedback in it, to its chat.
With a prefix argument (CHOOSE), ask which chat to send it to."
  (interactive "P")
  (emagent-send-buffer (unless choose (emagent-review--target))))

(defvar-keymap emagent-transcript-review-mode-map
  :doc "Keymap of `emagent-transcript-review-mode'."
  "C-c C-c" #'emagent-transcript-send)

(define-derived-mode emagent-transcript-review-mode org-mode "emagent-transcript"
  "Major mode to give feedback on the latest turn of an emagent chat.
Write feedback into the transcript, then send it with
\\[emagent-transcript-send].

\\{emagent-transcript-review-mode-map}")

(defconst emagent-review--transcript-preamble
  "Feedback on your last reply.  My comments are inline in the transcript below.\n\n"
  "The text before the transcript in a transcript review buffer.")

(defun emagent-review--transcript-buffer (view)
  "Return the transcript review buffer of VIEW, or nil without messages."
  (when-let* ((session (emagent--view-session view))
              (messages (emagent-review--messages session t)))
    (emagent-review--buffer (emagent-review--name "transcript" view)
                            #'emagent-transcript-review-mode view
                            (concat emagent-review--transcript-preamble
                                    (emagent-review--org messages 1)))))

;;;###autoload
(defun emagent-transcript-review (&optional view)
  "Review the latest turn of VIEW (default: this chat, or ask) as Org."
  (interactive)
  (let ((view (or view (emagent-read-view))))
    (pop-to-buffer (or (emagent-review--transcript-buffer view)
                       (user-error "No messages yet")))))

;;;###autoload
(defun emagent-export-org (&optional view)
  "Show the whole conversation of VIEW (default: this chat, or ask) as Org."
  (interactive)
  (let* ((view (or view (emagent-read-view)))
         (session (emagent--session view))
         (messages (or (emagent-review--messages session) (user-error "No messages yet")))
         (buffer (generate-new-buffer (emagent-review--name "export" view))))
    (with-current-buffer buffer
      (insert (format "#+TITLE: %s\n#+DATE: %s\n#+PROPERTY: session %s\n\n* Conversation\n"
                      (or (emagent-acp-session-title session)
                          (format "emagent: %s" (emagent-acp-connection-name
                                                 (emagent--view-connection view))))
                      (format-time-string "%Y-%m-%d %H:%M")
                      (emagent-acp-session-id session))
              (emagent-review--org messages 2))
      (org-mode)
      (goto-char (point-min)))
    (pop-to-buffer buffer)))

;;;; Handoff

(defconst emagent-handoff--preamble
  "This session was handed over from %s, working in this directory:

%s

Take it over: read the transcript below, then do what the instruction
asks.  If the instruction is empty, continue the work where the
transcript stops.

Tool calls, tool output and thoughts are not in the transcript, so the
working tree may hold changes that it does not describe.  Check it, for
example with `git status' and `git diff', before you rely on the
transcript."
  "The text before the instruction in a handoff buffer.
The arguments are the name of the source agent and the directory.")

(defvar-local emagent-handoff--target nil
  "Where this handoff buffer goes: a chat view, or an agent name.
An agent name means a new session of that agent.")

(defun emagent-handoff-briefing (view)
  "Return the Org text that hands the conversation of VIEW to another agent.
The text is a preamble, an empty Instruction section for you to fill
in, and the conversation as `emagent-export-org' shows it.  Tool
calls, tool output and thoughts are not in it."
  (let* ((session (emagent--session view))
         (messages (or (emagent-review--messages session)
                       (user-error "No messages yet")))
         (agent (emagent-acp-connection-name (emagent--view-connection view)))
         (title (emagent-acp-session-title session)))
    (concat (format "#+TITLE: Handoff from %s\n\n"
                    (emagent--one-line (if title (format "%s: %s" agent title) agent)))
            (format emagent-handoff--preamble agent (emagent--view-directory view))
            "\n\n* Instruction\n\n* Transcript\n"
            (emagent-review--org messages 2))))

(defun emagent-handoff--chats (source)
  "Return the idle chats of the directory of SOURCE, except SOURCE."
  (seq-filter (lambda (view)
                (and (not (eq view source))
                     (equal (emagent--view-directory view) (emagent--view-directory source))
                     (when-let* ((session (emagent--view-session view)))
                       (eq (emagent-acp-session-state session) 'idle))))
              (emagent--all-views)))

(defun emagent-handoff--targets (source)
  "Return an alist (LABEL . TARGET) of the places to hand SOURCE off to.
TARGET is a chat view, or the name of an agent for a new session in
the directory of SOURCE."
  (append (mapcar (lambda (view) (cons (buffer-name (emagent--view-buffer view)) view))
                  (emagent-handoff--chats source))
          (mapcar (lambda (agent) (cons (format "%s (new session)" (car agent)) (car agent)))
                  emagent-agents)))

(defun emagent-handoff--read-target (source)
  "Ask where to hand SOURCE off to; return a chat view or an agent name."
  (let ((targets (or (emagent-handoff--targets source)
                     (user-error "No other chat and no agent to hand off to"))))
    (cdr (assoc (completing-read
                 "Hand off to: "
                 (emagent--completion-table (mapcar #'car targets)
                                            :category 'emagent-handoff-target)
                 nil t)
                targets))))

(defvar-keymap emagent-handoff-mode-map
  :doc "Keymap of `emagent-handoff-mode'."
  "C-c C-c" #'emagent-handoff-send
  "C-c C-k" #'emagent-handoff-cancel)

(define-derived-mode emagent-handoff-mode org-mode "emagent-handoff"
  "Major mode to write the instruction of a handoff to another agent.
Type your instruction under the Instruction heading, change the
transcript if you like, then send it with \\[emagent-handoff-send].

\\{emagent-handoff-mode-map}")

;;;###autoload
(defun emagent-handoff (&optional view)
  "Hand the conversation of VIEW over to another agent.
VIEW defaults to this chat, or a chat that you choose.  Choose an idle
chat in the same directory, or a new session of any agent in that
directory.  Then write your instruction in the Org buffer and send it
with \\<emagent-handoff-mode-map>\\[emagent-handoff-send].  The
buffer holds a preamble and the user and agent messages, not the tool
calls."
  (interactive)
  (let* ((view (or view (emagent-read-view "Hand off chat: ")))
         (briefing (emagent-handoff-briefing view))
         (target (emagent-handoff--read-target view))
         (buffer (generate-new-buffer (emagent-review--name "handoff" view))))
    (with-current-buffer buffer
      (insert briefing)
      (emagent-handoff-mode)
      (setq emagent-handoff--target target
            default-directory (file-name-as-directory (emagent--view-directory view)))
      (goto-char (point-min))
      (search-forward "\n* Instruction\n")
      (set-buffer-modified-p nil))
    (pop-to-buffer buffer)
    (message "Write your instruction, then C-c C-c to send, C-c C-k to cancel")))

(defvar-local emagent-handoff--pending nil
  "The new chat that waits to receive this handoff, or nil.")

(defun emagent-handoff--deliver (view buffer)
  "Send the text of the handoff BUFFER to the chat VIEW, then kill BUFFER.
The text is not added to the prompt history: it is a whole conversation."
  (emagent-send-text view (string-trim (with-current-buffer buffer
                                         (buffer-substring-no-properties (point-min) (point-max))))
                     t)
  (kill-buffer buffer))

(defun emagent-handoff--start-new (agent buffer)
  "Start a new session of AGENT that receives the handoff BUFFER; show it.
BUFFER is read when the session is ready, so edits meanwhile count.
Nothing is sent when BUFFER was killed.  On an error, the new chat
says so and BUFFER stays."
  (when-let* ((pending emagent-handoff--pending)
              ((buffer-live-p (emagent--view-buffer pending)))
              ((null (emagent--view-session pending))))
    (user-error "Still waiting for %s; kill that chat to try again"
                (buffer-name (emagent--view-buffer pending))))
  (let ((view (emagent-start
               agent default-directory
               :on-session
               (lambda (view)
                 (when (buffer-live-p buffer)
                   (condition-case err
                       (emagent-handoff--deliver view buffer)
                     (error (emagent--note
                             view (format "Handoff failed: %s" (error-message-string err))))))))))
    (setq emagent-handoff--pending view)
    (pop-to-buffer (emagent--view-buffer view))))

(defun emagent-handoff-send ()
  "Send this handoff to its chat, or to a new session, and show the chat.
This buffer is killed after the prompt is sent.  When the chat is busy,
or the new session fails, the buffer stays with your text.  Killing
the buffer while a new session starts cancels the handoff."
  (interactive)
  (let ((target emagent-handoff--target))
    (if (stringp target)
        (emagent-handoff--start-new target (current-buffer))
      (unless (buffer-live-p (emagent--view-buffer target))
        (user-error "The chat is gone; C-c C-k cancels"))
      (emagent-handoff--deliver target (current-buffer))
      (pop-to-buffer (emagent--view-buffer target)))))

(defun emagent-handoff-cancel ()
  "Throw this handoff away."
  (interactive)
  (kill-buffer (current-buffer)))

;;;; Side panes

(defun emagent-review--vc-buffer (view)
  "Return a `vc-dir' buffer for the Git root of VIEW, or nil."
  (let ((default-directory (file-name-as-directory (emagent--view-directory view))))
    (when-let* ((root (emagent-review--git "rev-parse" "--show-toplevel")))
      (require 'vc-dir)
      (save-window-excursion
        (vc-dir (string-trim root) 'Git)
        (current-buffer)))))

;;;###autoload
(defun emagent-show-side-panes (&optional view)
  "Show the side panes of VIEW (default: this chat, or ask).
The panes are the Git diff, the latest turn and `vc-dir'.  Each is
shown with `display-buffer', in the side window that
`emagent-side-panes-display-alist' names, unless a rule in
`display-buffer-alist' places it."
  (interactive)
  (let ((view (or view (emagent-read-view))))
    (dolist (pane (emagent-review--panes view))
      (display-buffer (cdr pane)
                      (cons '(display-buffer-reuse-window display-buffer-in-side-window)
                            (alist-get (car pane) emagent-side-panes-display-alist))))))

(defconst emagent-review--pane-builders
  '((diff . emagent-review--diff-buffer)
    (transcript . emagent-review--transcript-buffer)
    (vc . emagent-review--vc-buffer))
  "The function that builds the buffer of each pane, by pane name.")

(defun emagent-review--panes (view)
  "Update the pane buffers of VIEW; return them as (PANE . BUFFER)."
  (let (panes)
    (pcase-dolist (`(,pane . ,builder) emagent-review--pane-builders)
      (when (memq pane emagent-side-panes)
        (when-let* ((buffer (funcall builder view)))
          (push (cons pane buffer) panes))))
    (nreverse panes)))

;;;###autoload
(defun emagent-review-after-turn (view _reason)
  "Update the pane buffers of VIEW after a turn, without showing them.
Panes that are already in a window show the new state.  This is
the default of `emagent-turn-end-functions'."
  (when (memq 'diff emagent-side-panes) (emagent-review--diff-buffer view))
  (when (memq 'transcript emagent-side-panes)
    (emagent-review--transcript-buffer view)))

(provide 'emagent-review)

;;; emagent-review.el ends here
