;;; emagent-ui-test.el --- Tests of the chat interaction and the session overview -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Section-aware keys, turn navigation, imenu, completion metadata, the
;; header line and spinner, icon faces, the session overview, and the
;; transient menu.  Each feature has a success path, a path where the
;; agent does not offer it, and an error path.

;;; Code:

(require 'ert)
(require 'emagent-chat-test-helpers)
(require 'emagent-sessions)
(require 'emagent-menu)

;;;; Helpers

(defconst emagent-ui-test--permission
  '(:sessionId "s1"
    :toolCall (:toolCallId "t9" :title "Run rm" :status "pending")
    :options [(:optionId "ok" :name "Allow" :kind "allow_once")
              (:optionId "always" :name "Always" :kind "allow_always")
              (:optionId "no" :name "Deny" :kind "reject_once")
              (:optionId "never" :name "Never" :kind "reject_always")])
  "A permission request with all four option kinds.")

(defun emagent-ui-test--ask (chat id &optional params)
  "Feed the permission request ID (with PARAMS) to CHAT and render it."
  (emagent-test-feed (emagent-acp-connection-rpc (emagent-test-chat-connection chat))
                     (list :jsonrpc "2.0" :id id :method "session/request_permission"
                           :params (or params emagent-ui-test--permission)))
  (emagent-test--render chat))

(defun emagent-ui-test--answer (chat id)
  "Return the optionId that CHAT sent for the request ID, or nil."
  (when-let* ((message (seq-find (lambda (m) (and (equal (plist-get m :id) id)
                                                  (plist-get m :result)))
                                 (emagent-test-wire-messages (emagent-test-chat-wire chat)))))
    (emagent-acp-json-get message :result :outcome :optionId)))

(defun emagent-ui-test--buffer (chat)
  "Return the chat buffer of CHAT."
  (emagent--view-buffer (emagent-test-chat-view chat)))

(defun emagent-ui-test--wire-count (chat)
  "Return the number of messages on the wire of CHAT."
  (length (emagent-test-wire-messages (emagent-test-chat-wire chat))))

(defmacro emagent-ui-test--in (chat &rest body)
  "Run BODY in the buffer of CHAT."
  (declare (indent 1))
  `(with-current-buffer (emagent-ui-test--buffer ,chat) ,@body))

(defun emagent-ui-test--goto (regexp)
  "Move point to the first match of REGEXP in the buffer; return its start."
  (goto-char (point-min))
  (re-search-forward regexp)
  (goto-char (match-beginning 0)))

(defun emagent-ui-test--types-text-p (key)
  "Return non-nil when KEY inserts itself at point."
  (memq (key-binding (kbd key)) '(self-insert-command org-self-insert-command)))

(defun emagent-ui-test--tool (chat id title &rest more)
  "Feed a tool call ID with TITLE and the keys MORE to CHAT, and render."
  (apply #'emagent-test--update chat :sessionUpdate "tool_call" :toolCallId id
         :title title :status "pending" more)
  (emagent-test--render chat))

;;;; Section-aware keys

(ert-deftest emagent-ui-permission-keys-answer-by-kind ()
  "a, A, r and R answer the open request at point with an option of their kind."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "x")
    (pcase-dolist (`(,key ,command ,id ,option)
                   '(("a" emagent-permission-allow 10 "ok")
                     ("A" emagent-permission-allow-always 11 "always")
                     ("r" emagent-permission-reject 12 "no")
                     ("R" emagent-permission-reject-always 13 "never")))
      (emagent-ui-test--ask chat id)
      (emagent-ui-test--in chat
        ;; The request that waits is the last section.
        (goto-char (point-max))
        (re-search-backward "Permission: Run rm")
        (should (eq (key-binding (kbd key)) command))
        (call-interactively command))
      (should (equal (emagent-ui-test--answer chat id) option))
      (emagent-test--render chat))))

(ert-deftest emagent-ui-permission-keys-only-in-their-section ()
  "The keys type text in the input and do nothing in other transcript text."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "x")
    (emagent-ui-test--ask chat 20)
    (emagent-ui-test--in chat
      (goto-char (point-max))
      (should (emagent-ui-test--types-text-p "a"))
      (should (emagent-ui-test--types-text-p "r"))
      (emagent-ui-test--goto "^\\* You")
      (should-not (memq (key-binding (kbd "a")) '(emagent-permission-allow)))
      (should-error (emagent-permission-allow) :type 'user-error))
    (should-not (emagent-ui-test--answer chat 20))))

(ert-deftest emagent-ui-permission-key-without-that-option-errors ()
  "An agent that offers no allow_always option gets an error, not a guess."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "x")
    (emagent-ui-test--ask chat 30 '(:sessionId "s1"
                                    :toolCall (:toolCallId "t9" :title "Run rm" :status "pending")
                                    :options [(:optionId "ok" :name "Allow" :kind "allow_once")
                                              (:optionId "no" :name "Deny" :kind "reject_once")]))
    (emagent-ui-test--in chat
      (emagent-ui-test--goto "Permission: Run rm")
      (should-error (emagent-permission-allow-always) :type 'user-error)
      (should-error (emagent-permission-reject-always) :type 'user-error))
    (should-not (emagent-ui-test--answer chat 30))
    (emagent-ui-test--in chat
      (emagent-ui-test--goto "Permission: Run rm")
      (emagent-permission-reject))
    (should (equal (emagent-ui-test--answer chat 30) "no"))))

(ert-deftest emagent-ui-permission-keys-end-with-the-request ()
  "After the request is answered its section no longer binds the keys."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "x")
    (emagent-ui-test--ask chat 40)
    (emagent-ui-test--in chat
      (emagent-ui-test--goto "Permission: Run rm")
      (emagent-permission-allow))
    (emagent-test--render chat)
    (emagent-ui-test--in chat
      (emagent-ui-test--goto "Permission: Run rm")
      (should-not (eq (key-binding (kbd "a")) 'emagent-permission-allow)))))

(ert-deftest emagent-ui-section-property-follows-patches ()
  "A tool section carries its key, also after an update replaced its text."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "x")
    (emagent-ui-test--tool chat "t1" "Read file")
    (emagent-test--update chat :sessionUpdate "tool_call_update" :toolCallId "t1"
                          :status "completed"
                          :content [(:type "content" :content (:type "text" :text "body"))])
    (emagent-test--render chat)
    (emagent-ui-test--in chat
      (emagent-ui-test--goto "body")
      (should (equal (get-text-property (point) 'emagent-section) '(tool "t1")))
      (should (eq (key-binding (kbd "d")) 'emagent-tool-diff))
      (emagent-ui-test--goto "^\\* Assistant")
      (should-not (get-text-property (point) 'emagent-section)))))

;;;; Tool call commands

(ert-deftest emagent-ui-visit-location-inside-the-roots ()
  "RET on a tool call visits its first location, at its line."
  (emagent-test-with-chat chat
    (let ((file (make-temp-file "emagent-ui" nil ".txt" "one\ntwo\nthree\n"))
          (visited nil))
      (unwind-protect
          (progn
            (emagent-test--prompt chat "x")
            (emagent-ui-test--tool chat "t1" "Read" :locations (vector (list :path file :line 2)))
            (emagent-ui-test--in chat
              (emagent-ui-test--goto "\\*\\* ▸ Read")
              (should (eq (key-binding (kbd "RET")) 'emagent-return))
              (cl-letf (((symbol-function 'find-file-other-window)
                         (lambda (path &rest _)
                           (set-buffer (setq visited (find-file-noselect path))))))
                (emagent-visit-location)))
            (should (file-equal-p (buffer-file-name visited) file))
            (with-current-buffer visited (should (= 2 (line-number-at-pos)))))
        (when visited (kill-buffer visited))
        (delete-file file)))))

(ert-deftest emagent-ui-visit-location-outside-the-roots-asks ()
  "A location outside the session roots needs a yes from the user."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "x")
    (emagent-ui-test--tool chat "t1" "Read" :locations [(:path "/etc/hosts")])
    (let ((asked nil))
      (emagent-ui-test--in chat
        (emagent-ui-test--goto "\\*\\* ▸ Read")
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) (setq asked t) nil))
                  ((symbol-function 'find-file-other-window)
                   (lambda (&rest _) (ert-fail "Visited without a yes"))))
          (should-error (emagent-visit-location) :type 'user-error)))
      (should asked))))

(ert-deftest emagent-ui-visit-location-errors ()
  "No location, a relative path or a missing file are user errors."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "x")
    (emagent-ui-test--tool chat "none" "Think")
    (emagent-ui-test--tool chat "rel" "Rel" :locations [(:path "a/b.txt")])
    (emagent-ui-test--tool chat "gone" "Gone"
                           :locations (vector (list :path (expand-file-name "emagent-ui-missing"
                                                                            temporary-file-directory))))
    (emagent-ui-test--in chat
      (dolist (title '("Think" "Rel" "Gone"))
        (emagent-ui-test--goto (format "\\*\\* ▸ %s" title))
        (should-error (emagent-visit-location) :type 'user-error))
      (goto-char (point-max))
      (should-error (emagent-visit-location) :type 'user-error))))

(ert-deftest emagent-ui-tool-diff-shows-the-diff ()
  "d shows the diff content of the tool call; one without a diff is an error."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "x")
    (emagent-ui-test--tool chat "e" "Edit"
                           :content [(:type "diff" :path "/tmp/a.el" :oldText "a\n" :newText "b\n")])
    (emagent-ui-test--tool chat "r" "Read")
    (unwind-protect
        (save-window-excursion
          (emagent-ui-test--in chat
            (emagent-ui-test--goto "\\*\\* ▸ Edit")
            (emagent-tool-diff))
          (with-current-buffer "*emagent tool diff*"
            (should (derived-mode-p 'diff-mode))
            (should (string-search "-a\n+b\n" (buffer-string))))
          (emagent-ui-test--in chat
            (emagent-ui-test--goto "\\*\\* ▸ Read")
            (should-error (emagent-tool-diff) :type 'user-error)))
      (when (get-buffer "*emagent tool diff*") (kill-buffer "*emagent tool diff*")))))

(ert-deftest emagent-ui-tool-output-toggles ()
  "s shows all output of a long tool call, and cuts it again."
  (emagent-test-with-chat chat
    (let ((emagent-tool-output-lines 3))
      (emagent-test--prompt chat "x")
      (emagent-ui-test--tool chat "t1" "Run")
      (emagent-test--update chat :sessionUpdate "tool_call_update" :toolCallId "t1"
                            :status "completed"
                            :content (vector (list :type "content"
                                                   :content (list :type "text"
                                                                  :text (mapconcat (lambda (n) (format "line%d" n))
                                                                                   (number-sequence 1 10) "\n")))))
      (emagent-test--render chat)
      (should (string-search "[show all]" (emagent-test--body chat)))
      (should-not (string-search "line10" (emagent-test--body chat)))
      (emagent-ui-test--in chat
        (emagent-ui-test--goto "\\*\\* ✓ Run")
        (emagent-tool-toggle-output))
      (emagent-test--render chat)
      (should (string-search "line10" (emagent-test--body chat)))
      (emagent-ui-test--in chat
        (emagent-ui-test--goto "\\*\\* ✓ Run")
        (emagent-tool-toggle-output))
      (emagent-test--render chat)
      (should-not (string-search "line10" (emagent-test--body chat))))))

;;;; Turns and imenu

(ert-deftest emagent-ui-turn-navigation ()
  "n and p move between turns; n after the last turn goes to the input."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "first")
    (emagent-test--say chat "a\n")
    (emagent-test--end-turn chat)
    (emagent-test--prompt chat "second")
    (emagent-test--say chat "b\n")
    (emagent-test--end-turn chat)
    (emagent-ui-test--in chat
      (let ((view emagent--buffer-view))
        (goto-char (point-min))
        (should (eq (key-binding (kbd "n")) 'emagent-next-turn))
        (emagent-next-turn)
        (should (looking-at "\\* You\nsecond"))
        (emagent-next-turn)
        (should (= (point) (marker-position (emagent--view-input view))))
        (emagent-previous-turn)
        (should (looking-at "\\* You\nsecond"))
        (emagent-previous-turn)
        (should (looking-at "\\* You\nfirst"))
        (should-error (emagent-previous-turn) :type 'user-error)
        ;; In the input area the keys type text.
        (goto-char (point-max))
        (should (emagent-ui-test--types-text-p "n"))))))

(ert-deftest emagent-ui-imenu-lists-turns-and-tools ()
  "The imenu index has a numbered entry for each turn and each tool call."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "fix the thing")
    (emagent-ui-test--tool chat "t1" "Read file")
    (emagent-test--end-turn chat)
    (emagent-test--prompt chat "and another")
    (emagent-test--end-turn chat)
    (emagent-ui-test--in chat
      (let ((index (imenu--make-index-alist t)))
        (should (equal (mapcar #'car (cdr (assoc "Turns" index)))
                       '("1  fix the thing" "2  and another")))
        (should (equal (mapcar #'car (cdr (assoc "Tool calls" index)))
                       '("Read file")))
        (goto-char (cdr (car (cdr (assoc "Turns" index)))))
        (should (looking-at "\\* You"))))
    ;; The index stays when the major mode runs again.
    (emagent-ui-test--in chat
      (should (eq imenu-create-index-function #'emagent--imenu-index))
      (let ((view emagent--buffer-view))
        (emagent-mode)
        (setq emagent--buffer-view view))
      (should (eq imenu-create-index-function #'emagent--imenu-index)))))

(ert-deftest emagent-ui-imenu-of-an-empty-chat-is-empty ()
  "A chat without turns has no imenu entries."
  (emagent-test-with-chat chat
    (emagent-ui-test--in chat
      (should (null (emagent--imenu-index))))))

;;;; Completion

(ert-deftest emagent-ui-completion-table-metadata ()
  "The table has a category, annotations and keeps the order given."
  (let ((table (emagent--completion-table '("zeta" "alpha")
                                          :category 'emagent-test
                                          :annotate (lambda (c) (concat "<" c ">"))
                                          :group (lambda (c) (substring c 0 1)))))
    (let ((metadata (completion-metadata "" table nil)))
      (should (eq (completion-metadata-get metadata 'category) 'emagent-test))
      (should (equal (funcall (completion-metadata-get metadata 'annotation-function) "zeta")
                     "<zeta>"))
      (should (equal (funcall (completion-metadata-get metadata 'group-function) "zeta" nil) "z"))
      (should (equal (funcall (completion-metadata-get metadata 'group-function) "zeta" t) "zeta"))
      (should (eq (completion-metadata-get metadata 'display-sort-function) 'identity)))
    (should (equal (all-completions "" table) '("zeta" "alpha")))
    (should (equal (try-completion "al" table) "alpha"))
    (should (eq t (test-completion "alpha" table)))))

(ert-deftest emagent-ui-pickers-use-categories ()
  "The command, option and chat pickers pass a table with a category."
  (emagent-test-with-chat chat
    (emagent-test--update chat :sessionUpdate "available_commands_update"
                          :availableCommands [(:name "review" :description "Review"
                                               :input (:hint "focus"))])
    (let ((seen nil))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt table &rest _)
                   (push (completion-metadata-get (completion-metadata "" table nil) 'category)
                         seen)
                   (when (eq (car seen) 'emagent-command)
                     (should (string-search "Review"
                                            (funcall (completion-metadata-get
                                                      (completion-metadata "" table nil)
                                                      'annotation-function)
                                                     "review")))
                     (should (string-search "<focus>"
                                            (funcall (completion-metadata-get
                                                      (completion-metadata "" table nil)
                                                      'annotation-function)
                                                     "review"))))
                   "review"))
                ((symbol-function 'read-string) (lambda (&rest _) "")))
        (emagent-ui-test--in chat (emagent-send-command)))
      (should (equal seen '(emagent-command))))))

(ert-deftest emagent-ui-complete-command-in-the-input ()
  "/ at the start of the input completes the advertised commands."
  (emagent-test-with-chat chat
    (emagent-test--update chat :sessionUpdate "available_commands_update"
                          :availableCommands [(:name "review" :description "Review code")
                                              (:name "refactor" :description "Refactor")
                                              (:name "plan" :description "Plan")])
    (emagent-ui-test--in chat
      (goto-char (point-max))
      (insert "/re")
      (let ((result (emagent-complete-command)))
        (should result)
        (should (equal (buffer-substring (nth 0 result) (nth 1 result)) "re"))
        (should (equal (all-completions "re" (nth 2 result)) '("review" "refactor")))
        (should (eq (plist-get (nthcdr 3 result) :exclusive) 'no)))
      ;; Not in the middle of the prompt, not after a space.
      (delete-region (emagent--view-input emagent--buffer-view) (point-max))
      (insert "please /re")
      (should-not (emagent-complete-command))
      (delete-region (emagent--view-input emagent--buffer-view) (point-max))
      (insert "/review now")
      (should-not (emagent-complete-command)))))

(ert-deftest emagent-ui-complete-command-without-commands ()
  "An agent that advertises no commands gets no completion."
  (emagent-test-with-chat chat
    (emagent-ui-test--in chat
      (goto-char (point-max))
      (insert "/re")
      (should-not (emagent-complete-command))
      (should (memq #'emagent-complete-command completion-at-point-functions)))))

;;;; Header line and spinner

(defmacro emagent-ui-test--visible (&rest body)
  "Run BODY as if a window showed every chat buffer."
  (declare (indent 0))
  `(cl-letf (((symbol-function 'emagent--view-visible-p)
              (lambda (view) (buffer-live-p (emagent--view-buffer view)))))
     ,@body))

(defun emagent-ui-test--options (chat)
  "Give CHAT a model, a mode and a thought level option, and usage."
  (emagent-test--update chat :sessionUpdate "config_option_update"
                        :configOptions [(:id "m" :name "Model" :category "model" :type "select"
                                         :currentValue "big" :options [(:value "big" :name "Big One")])
                                        (:id "mo" :name "Mode" :category "mode" :type "select"
                                         :currentValue "plan" :options [(:value "plan" :name "Plan")])
                                        (:id "t" :name "Effort" :category "thought_level" :type "select"
                                         :currentValue "hi" :options [(:value "hi" :name "High")])])
  (emagent-test--update chat :sessionUpdate "usage_update" :used 12000 :size 200000))

(ert-deftest emagent-ui-header-line-shows-session-facts ()
  "The header line shows state, model, mode, thought level, usage and waiting requests."
  (emagent-test-with-chat chat
    (emagent-ui-test--options chat)
    (emagent-test--prompt chat "x")
    (emagent-ui-test--ask chat 50)
    (emagent-ui-test--in chat
      (let ((header (substring-no-properties (emagent--header-line))))
        (dolist (part '("fake" "ASK" "Big One" "Plan" "High" "12k/200k" "1 ask" "menu"))
          (should (string-search part header)))))
    (emagent-ui-test--in chat
      (emagent-ui-test--goto "Permission: Run rm")
      (emagent-permission-reject))
    (emagent-ui-test--in chat
      (should-not (string-search "ask" (substring-no-properties (emagent--header-line)))))))

(ert-deftest emagent-ui-header-line-without-options ()
  "An agent without options shows only what it has, and no empty separators."
  (emagent-test-with-chat chat
    (emagent-ui-test--in chat
      (let ((header (substring-no-properties (emagent--header-line))))
        (should (string-search "idle" header))
        (should-not (string-search "Big" header))
        (should-not (string-search " ·  · " header))))))

(ert-deftest emagent-ui-header-line-shows-legacy-mode ()
  "Modes from session/new show as the mode when there is no mode option."
  (emagent-test-with-chat chat
    (setf (emagent-acp-session-modes (emagent-test-chat-session chat))
          '(:currentModeId "ask" :availableModes [(:id "ask" :name "Ask first") (:id "code" :name "Code")]))
    (should (equal (emagent--mode-name (emagent-test-chat-session chat)) "Ask first"))))

(ert-deftest emagent-ui-spinner-runs-only-while-working ()
  "The spinner timer exists during a turn and is gone when the turn ends."
  (emagent-ui-test--visible
    (emagent-test-with-chat chat
      (let ((view (emagent-test-chat-view chat)))
        (should-not (emagent--view-spinner view))
        (emagent-test--prompt chat "x")
        (emagent-test--render chat)
        (should (timerp (emagent--view-spinner view)))
        (let ((timer (emagent--view-spinner view)))
          (should (memq timer timer-list))
          (emagent--spin view)
          (should (= 1 (emagent--view-frame view)))
          (emagent-ui-test--in chat
            (should (string-search (nth 1 emagent-spinner-frames)
                                   (substring-no-properties (emagent--header-line)))))
          (emagent-test--end-turn chat)
          (should-not (emagent--view-spinner view))
          (should-not (memq timer timer-list))
          (should (= 0 (emagent--view-frame view))))))))

(ert-deftest emagent-ui-spinner-pauses-while-a-request-waits ()
  "A session that waits for the user is not shown as working."
  (emagent-ui-test--visible
    (emagent-test-with-chat chat
      (let ((view (emagent-test-chat-view chat)))
        (emagent-test--prompt chat "x")
        (emagent-test--render chat)
        (should (emagent--view-spinner view))
        (emagent-ui-test--ask chat 60)
        (should-not (emagent--view-spinner view))
        (should-not (emagent--busy-p view))))))

(ert-deftest emagent-ui-spinner-can-be-turned-off ()
  "Without frames there is no timer at all."
  (emagent-test-with-chat chat
    (let ((emagent-spinner-frames nil)
          (view (emagent-test-chat-view chat)))
      (emagent-test--prompt chat "x")
      (emagent-test--render chat)
      (should-not (emagent--view-spinner view))
      (emagent-ui-test--in chat
        (should-not (string-search "⠋" (substring-no-properties (emagent--header-line))))))))

(ert-deftest emagent-ui-spinner-needs-a-visible-chat ()
  "A hidden chat has no spinner timer; showing it starts the timer."
  (emagent-test-with-chat chat
    (let ((view (emagent-test-chat-view chat))
          (shown nil))
      (cl-letf (((symbol-function 'emagent--view-visible-p) (lambda (_) shown)))
        (emagent-test--prompt chat "x")
        (emagent-test--render chat)
        (should (emagent--busy-p view))
        (should-not (emagent--view-spinner view))
        (setq shown t)
        (emagent-ui-test--in chat (run-hooks 'window-configuration-change-hook))
        (should (timerp (emagent--view-spinner view)))
        ;; The window goes away: the next tick stops the timer.
        (setq shown nil)
        (emagent--spin view)
        (should-not (emagent--view-spinner view))))))

(ert-deftest emagent-ui-killing-the-chat-stops-the-spinner ()
  "A killed chat leaves no timer behind."
  (emagent-ui-test--visible
    (let ((timer nil))
      (emagent-test-with-chat chat
        (emagent-test--prompt chat "x")
        (emagent-test--render chat)
        (setq timer (emagent--view-spinner (emagent-test-chat-view chat)))
        (should (timerp timer)))
      (should-not (memq timer timer-list)))))

  ;;;; Icons)

(ert-deftest emagent-ui-icons-have-faces-after-fontification ()
  "Org fontification keeps the color of tool and permission icons."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "x")
    (emagent-ui-test--tool chat "ok" "Good")
    (emagent-ui-test--tool chat "bad" "Bad")
    (emagent-ui-test--tool chat "run" "Going")
    (emagent-test--update chat :sessionUpdate "tool_call_update" :toolCallId "ok" :status "completed")
    (emagent-test--update chat :sessionUpdate "tool_call_update" :toolCallId "bad" :status "failed")
    (emagent-test--update chat :sessionUpdate "tool_call_update" :toolCallId "run" :status "in_progress")
    (emagent-ui-test--ask chat 70)
    (emagent-ui-test--in chat
      (font-lock-mode 1)
      (font-lock-ensure)
      (cl-flet ((face-at (regexp)
                  (emagent-ui-test--goto regexp)
                  (let ((face (get-text-property (+ (point) 3) 'face)))
                    (if (listp face) face (list face)))))
        (should (memq 'emagent-tool-done (face-at "\\*\\* ✓ Good")))
        (should (memq 'emagent-tool-failed (face-at "\\*\\* ✗ Bad")))
        (should (memq 'emagent-tool-running (face-at "\\*\\* ▸ Going")))
        (should (memq 'emagent-tool-running (face-at "\\*\\* \\? Permission")))
        ;; The heading keeps its own face.
        (should (memq 'org-level-2 (face-at "\\*\\* ✓ Good")))))))

;;;; Session overview

(defmacro emagent-ui-test--with-overview (chat &rest body)
  "Open the session overview for CHAT, run BODY in it, and kill it."
  (declare (indent 1))
  `(let ((emagent--connections (list (emagent-test-chat-connection ,chat))))
     (unwind-protect
         (progn (save-window-excursion (emagent-list-sessions))
                (with-current-buffer "*emagent sessions*" ,@body))
       (when (get-buffer "*emagent sessions*")
         (let ((kill-buffer-query-functions nil)) (kill-buffer "*emagent sessions*"))))))

(defun emagent-ui-test--overview-text ()
  "Return the text of the overview buffer."
  (buffer-substring-no-properties (point-min) (point-max)))

(ert-deftest emagent-ui-overview-groups-sessions-by-project ()
  "Sessions of one directory share a project heading, with their state."
  (emagent-test-with-chat one
    (let ((two (emagent-test-chat :id "s2" :connection (emagent-test-chat-connection one)
                                  :wire (emagent-test-chat-wire one))))
      (unwind-protect
          (progn
            (emagent-test--update two :sessionUpdate "session_info_update" :title "Second job")
            (emagent-test--prompt two "go")
            (emagent-ui-test--with-overview one
              (let ((text (emagent-ui-test--overview-text)))
                (should (string-search "2 live · 1 running · 0 asking" text))
                (should (= 1 (how-many "^\\* " (point-min) (point-max))))
                (should (string-search "(2)" text))
                (should (string-search "** ○ fake · untitled   idle" text))
                (should (string-search "** ● fake · Second job   run" text)))))
        (emagent-test--kill two)))))

(ert-deftest emagent-ui-overview-without-sessions ()
  "With no live session the overview says how to start one."
  (let ((emagent--connections nil))
    (unwind-protect
        (progn (save-window-excursion (emagent-list-sessions))
               (with-current-buffer "*emagent sessions*"
                 (should (string-search "No live sessions" (emagent-ui-test--overview-text)))
                 (should buffer-read-only)))
      (when (get-buffer "*emagent sessions*") (kill-buffer "*emagent sessions*")))))

(ert-deftest emagent-ui-overview-asks-first-and-answers ()
  "A session that waits sorts first, shows its request, and `a' answers it."
  (emagent-test-with-chat one
    (let ((two (emagent-test-chat :id "s2" :connection (emagent-test-chat-connection one)
                                  :wire (emagent-test-chat-wire one))))
      (unwind-protect
          (progn
            (emagent-test--prompt two "go")
            (emagent-test--update two :sessionUpdate "session_info_update" :title "Waiting one")
            (emagent-test-feed (emagent-acp-connection-rpc (emagent-test-chat-connection one))
                               (list :jsonrpc "2.0" :id 80 :method "session/request_permission"
                                     :params (plist-put (copy-sequence emagent-ui-test--permission)
                                                        :sessionId "s2")))
            (emagent-ui-test--with-overview one
              (let ((text (emagent-ui-test--overview-text)))
                (should (string-search "1 asking" text))
                (should (< (string-search "Waiting one" text) (string-search "untitled" text)))
                (should (string-search "Permission: Run rm  [Allow] [Always] [Deny] [Never]" text)))
              (goto-char (point-min))
              (re-search-forward "Permission: Run rm")
              (should (eq (key-binding (kbd "a")) 'emagent-sessions-allow))
              (emagent-sessions-allow))
            (should (equal (emagent-ui-test--answer one 80) "ok"))
            ;; Elsewhere the keys do nothing special, and the command is an error.
            (emagent-ui-test--with-overview one
              (goto-char (point-min))
              (should-not (eq (key-binding (kbd "a")) 'emagent-sessions-allow))
              (should-error (emagent-sessions-allow) :type 'user-error)))
        (emagent-test--kill two)))))

(ert-deftest emagent-ui-overview-shows-tools-and-changed-files ()
  "Tool counts come from the session; changed files come from diff content."
  (emagent-test-with-chat chat
    (let ((file (expand-file-name "a.el" temporary-file-directory)))
      (emagent-test--prompt chat "x")
      (emagent-ui-test--tool chat "e" "Edit"
                             :content (vector (list :type "diff" :path file
                                                    :oldText "a\n" :newText "b\n")))
      (emagent-test--update chat :sessionUpdate "tool_call_update" :toolCallId "e" :status "completed")
      (emagent-ui-test--tool chat "r" "Reading")
      (emagent-test--update chat :sessionUpdate "tool_call_update" :toolCallId "r" :status "in_progress")
      (emagent-ui-test--tool chat "f" "Failed edit"
                             :content (vector (list :type "diff" :path "/tmp/never.el"
                                                    :oldText "" :newText "x\n")))
      (emagent-test--update chat :sessionUpdate "tool_call_update" :toolCallId "f" :status "failed")
      (emagent-ui-test--with-overview chat
        (let ((text (emagent-ui-test--overview-text)))
          (should (string-search "Tools: 1 done, 1 running, 1 failed · Now: Reading" text))
          (should (string-search "*** Changed files (1)" text))
          (should (string-search "    - a.el" text))
          (should-not (string-search "never.el" text)))
        ;; The file list starts folded.
        (goto-char (point-min))
        (re-search-forward "    - a.el")
        (should (invisible-p (match-beginning 0)))))))

(ert-deftest emagent-ui-overview-without-tools-has-no-tool-lines ()
  "A session that ran no tool shows no tool or file lines."
  (emagent-test-with-chat chat
    (emagent-ui-test--with-overview chat
      (let ((text (emagent-ui-test--overview-text)))
        (should-not (string-search "Tools:" text))
        (should-not (string-search "Changed files" text))))))

(ert-deftest emagent-ui-overview-leaves-an-unchanged-buffer-alone ()
  "A refresh with the same text does not edit the buffer."
  (emagent-test-with-chat chat
    (emagent-ui-test--with-overview chat
      (let ((tick (buffer-chars-modified-tick)))
        (emagent-sessions-refresh)
        (should (= tick (buffer-chars-modified-tick)))))))

(ert-deftest emagent-ui-overview-keeps-point-and-folds-over-a-refresh ()
  "A change redraws the buffer, keeps point on its item and the folds the user set."
  (emagent-test-with-chat chat
    (let ((file (expand-file-name "a.el" temporary-file-directory)))
      (emagent-test--prompt chat "x")
      (emagent-ui-test--tool chat "e" "Edit"
                             :content (vector (list :type "diff" :path file :oldText "a\n" :newText "b\n")))
      (emagent-ui-test--with-overview chat
        (goto-char (point-min))
        (re-search-forward "^\\*\\*\\* Changed files")
        (beginning-of-line)
        (org-cycle)                     ; unfold
        (re-search-forward "    - a.el")
        (should-not (invisible-p (match-beginning 0)))
        (goto-char (point-min))
        (re-search-forward "^\\*\\* ")
        (beginning-of-line)
        (let ((before (emagent-sessions--where)))
          (emagent-test--update chat :sessionUpdate "session_info_update" :title "Renamed")
          (emagent-sessions-refresh)
          (should (string-search "Renamed" (emagent-ui-test--overview-text)))
          (should (equal (car before) (car (emagent-sessions--where))))
          (goto-char (point-min))
          (re-search-forward "    - a.el")
          (should-not (invisible-p (match-beginning 0))))))))

(ert-deftest emagent-ui-overview-refreshes-from-session-changes ()
  "A session change arms one refresh timer; message text does not."
  (emagent-test-with-chat chat
    (emagent-ui-test--with-overview chat
      (emagent-sessions-refresh)
      (should-not emagent-sessions--timer)
      (emagent-test--prompt chat "x")
      (should emagent-sessions--timer)
      (emagent-sessions-refresh)
      (should-not emagent-sessions--timer)
      (should (string-search "run" (emagent-ui-test--overview-text)))
      (emagent-test--say chat "text only\n")
      (should-not emagent-sessions--timer))))

(ert-deftest emagent-ui-overview-cleans-up-when-killed ()
  "Killing the overview unsubscribes it and removes its timer and hook."
  (emagent-test-with-chat chat
    (let ((session (emagent-test-chat-session chat))
          (before (length (emagent-acp-session-subscribers (emagent-test-chat-session chat)))))
      (emagent-ui-test--with-overview chat
        (should (= (1+ before) (length (emagent-acp-session-subscribers session))))
        (should (memq #'emagent-sessions--sessions-changed emagent--sessions-changed-hook))
        (emagent-test--prompt chat "x")
        (should emagent-sessions--timer))
      (should (= before (length (emagent-acp-session-subscribers session))))
      (should-not (memq #'emagent-sessions--sessions-changed emagent--sessions-changed-hook)))))

(ert-deftest emagent-ui-overview-watches-new-sessions ()
  "A chat that attaches later shows up without a manual refresh."
  (emagent-test-with-chat one
    (emagent-ui-test--with-overview one
      (should (string-search "1 live" (emagent-ui-test--overview-text)))
      (let ((two (emagent-test-chat :id "s2" :connection (emagent-test-chat-connection one)
                                    :wire (emagent-test-chat-wire one))))
        (unwind-protect
            (progn
              (should emagent-sessions--timer)
              (emagent-sessions-refresh)
              (should (string-search "2 live" (emagent-ui-test--overview-text))))
          (emagent-test--kill two))))))

(ert-deftest emagent-ui-overview-visit-and-cancel-and-close ()
  "RET shows the chat, c cancels the turn, k closes the session."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "x")
    (emagent-ui-test--with-overview chat
      (goto-char (point-min))
      (re-search-forward "^\\*\\* ")
      (let ((shown nil))
        (cl-letf (((symbol-function 'pop-to-buffer) (lambda (buffer &rest _) (setq shown buffer))))
          (emagent-sessions-visit))
        (should (eq shown (emagent-ui-test--buffer chat))))
      (emagent-sessions-cancel)
      (should (equal (plist-get (emagent-test-wire-last (emagent-test-chat-wire chat)) :method)
                     "session/cancel"))
      (goto-char (point-min))
      (should-error (emagent-sessions-visit) :type 'user-error)
      (should-error (emagent-sessions-cancel) :type 'user-error)
      (goto-char (point-min))
      (re-search-forward "^\\*\\* ")
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
        (emagent-sessions-close))
      (should-not (buffer-live-p (emagent-ui-test--buffer chat))))))

(ert-deftest emagent-ui-overview-visits-a-changed-file ()
  "RET on a changed file visits it through the root check."
  (emagent-test-with-chat chat
    (let ((file (make-temp-file "emagent-ui" nil ".el" "(ok)\n"))
          (visited nil))
      (unwind-protect
          (progn
            (emagent-test--prompt chat "x")
            (emagent-ui-test--tool chat "e" "Edit"
                                   :content (vector (list :type "diff" :path file
                                                          :oldText "a\n" :newText "b\n")))
            (emagent-ui-test--with-overview chat
              (goto-char (point-min))
              (re-search-forward "    - ")
              (cl-letf (((symbol-function 'find-file-other-window)
                         (lambda (path &rest _) (setq visited path))))
                (emagent-sessions-visit)))
            (should (equal visited file)))
        (delete-file file)))))

(ert-deftest emagent-ui-overview-does-not-show-agent-text-as-structure ()
  "A title with newlines or stars stays on its own item line."
  (emagent-test-with-chat chat
    (emagent-test--update chat :sessionUpdate "session_info_update" :title "a\n* b\n** c")
    (emagent-ui-test--with-overview chat
      (should (= 1 (how-many "^\\* " (point-min) (point-max))))
      (should (= 1 (how-many "^\\*\\* " (point-min) (point-max)))))))

;;;; Menu

(defmacro emagent-ui-test--with-menu (&rest body)
  "Run BODY with the menu open, then close it and restore the key maps.
In batch mode Transient does not run its post-command hooks, so
closing the menu leaves its key map behind; the binding undoes that."
  (declare (indent 0))
  `(let ((overriding-terminal-local-map overriding-terminal-local-map))
     (unwind-protect
         (progn (emagent-menu) ,@body)
       (transient-quit-all))))

(ert-deftest emagent-ui-menu-shows-session-options-and-commands ()
  "The menu reads the options and commands from the session."
  (emagent-test-with-chat chat
    (emagent-ui-test--options chat)
    (emagent-test--update chat :sessionUpdate "available_commands_update"
                          :availableCommands [(:name "review" :description "Review")])
    (emagent-ui-test--in chat
      (should (equal (emagent-menu--option-description 0) "Model: Big One"))
      (should (equal (emagent-menu--option-description 1) "Mode: Plan"))
      (should (equal (emagent-menu--option-description 2) "Effort: High"))
      (should-not (emagent-menu--option-description 3))
      (should (emagent-menu--has-commands-p))
      (should-not (emagent-menu--legacy-mode-p))
      (emagent-ui-test--with-menu
        (let ((text (with-current-buffer " *transient*"
                      (buffer-substring-no-properties (point-min) (point-max)))))
          (dolist (part '("Send" "Agent command" "Model: Big One" "Mode: Plan" "Effort: High"
                          "Cancel" "Diff of the changes" "Fold tool calls"))
            (should (string-search part text)))
          (should-not (string-search "4 " text)))))))

(ert-deftest emagent-ui-menu-hides-what-the-agent-lacks ()
  "Without commands, options or list support, the menu has no such entries."
  (emagent-test-with-chat chat
    (setf (emagent-acp-connection-agent-capabilities (emagent-test-chat-connection chat))
          '(:loadSession t))
    (emagent-ui-test--in chat
      (should-not (emagent-menu--has-commands-p))
      (should-not (emagent-menu--option 0))
      (should-not (emagent-menu--can-list-p))
      (emagent-ui-test--with-menu
        (let ((text (with-current-buffer " *transient*"
                      (buffer-substring-no-properties (point-min) (point-max)))))
          (should (string-search "Send" text))
          (should-not (string-search "Agent command" text))
          (should-not (string-search "Switch session" text))
          (should-not (string-search "Model" text)))))))

(ert-deftest emagent-ui-menu-legacy-mode-entry ()
  "An agent with modes but no mode option gets a Mode entry that sets it."
  (emagent-test-with-chat chat
    (setf (emagent-acp-session-modes (emagent-test-chat-session chat))
          '(:currentModeId "ask" :availableModes [(:id "ask" :name "Ask") (:id "code" :name "Code")]))
    (emagent-ui-test--in chat
      (should (emagent-menu--legacy-mode-p))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "Code")))
        (emagent-menu-mode)))
    (should (equal (plist-get (emagent-test-wire-last (emagent-test-chat-wire chat)) :method)
                   "session/set_mode"))))

(ert-deftest emagent-ui-menu-option-command-sets-the-option ()
  "The command behind key 1 asks for a value of the first option and sets it."
  (emagent-test-with-chat chat
    (emagent-test--update chat :sessionUpdate "config_option_update"
                          :configOptions [(:id "effort" :name "Effort" :type "select"
                                           :currentValue "low"
                                           :options [(:value "low" :name "Low")
                                                     (:value "high" :name "High")])])
    (emagent-ui-test--in chat
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "High")))
        (emagent-menu-option-0))
      (should-error (emagent-menu-option-1) :type 'user-error))
    (should (equal (plist-get (emagent-test-wire-last (emagent-test-chat-wire chat)) :params)
                   '(:sessionId "s1" :configId "effort" :value "high")))))

(ert-deftest emagent-ui-menu-is-bound ()
  "The menu has C-c C-g everywhere and ? in the transcript only."
  (emagent-test-with-chat chat
    (emagent-ui-test--in chat
      (should (eq (key-binding (kbd "C-c C-g")) 'emagent-menu))
      (emagent-test--prompt chat "x")
      (emagent-test--render chat)
      (goto-char (point-min))
      (should (eq (key-binding (kbd "?")) 'emagent-menu))
      (goto-char (point-max))
      (should (emagent-ui-test--types-text-p "?")))))

(ert-deftest emagent-ui-one-line-neutralizes-control-characters ()
  "Agent text for a heading has no newline, escape or other control character."
  (should (equal (emagent--one-line "a\n* Pwned\e[31m\r\tb\u0085c") "a * Pwned [31m b c"))
  (should (equal (emagent--one-line nil) "")))

(ert-deftest emagent-ui-overview-cannot-be-forged-by-agent-text ()
  "A path or a title with a newline adds no heading or item to the overview."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "x")
    (emagent-test--update chat :sessionUpdate "session_info_update"
                          :title "T\n* Fake title heading")
    (emagent-ui-test--tool chat "e" "Edit"
                           :content (vector (list :type "diff"
                                                  :path "/tmp/x\n* Pwned\n** Session fake\e[2J"
                                                  :oldText "" :newText "x\n")))
    (emagent-ui-test--with-overview chat
      (let ((text (emagent-ui-test--overview-text)))
        (should (= 1 (how-many "^\\* " (point-min) (point-max))))
        (should (= 1 (how-many "^\\*\\* " (point-min) (point-max))))
        (should-not (string-search "\e" text))
        (should (string-search "Pwned" text))
        ;; Every line of the text belongs to an item with a key.
        (goto-char (point-min))
        (forward-line 3)
        (while (not (eobp))
          (unless (looking-at-p "^$")
            (should (get-text-property (point) 'emagent-key)))
          (forward-line 1))))))

(ert-deftest emagent-ui-overview-redraws-for-a-new-identical-request ()
  "A new request with the same text gets its own actions in the overview."
  (emagent-test-with-chat chat
    (emagent-test--prompt chat "x")
    (emagent-ui-test--ask chat 90)
    (emagent-ui-test--with-overview chat
      (let ((before (get-text-property
                     (save-excursion (goto-char (point-min))
                                     (re-search-forward "Permission: Run rm")
                                     (line-beginning-position))
                     'emagent-permission)))
        (should before)
        (let* ((session (emagent-test-chat-session chat))
               (entry (car (emagent-acp-session-pending-permissions session))))
          (emagent--answer session (plist-get entry :params) "ok"))
        (emagent-ui-test--ask chat 91)
        (emagent-sessions-refresh)
        (goto-char (point-min))
        (re-search-forward "Permission: Run rm")
        (let ((after (get-text-property (line-beginning-position) 'emagent-permission)))
          (should after)
          (should-not (eq (cdr before) (cdr after)))
          (should (emagent--pending-entry (car after) (cdr after))))
        (emagent-sessions-allow)
        (should (equal (emagent-ui-test--answer chat 91) "ok"))))))

(ert-deftest emagent-ui-overview-timer-refresh-does-not-look-up-projects ()
  "A refresh from a timer shows the directory; an idle timer finds the project."
  (emagent-test-with-chat chat
    (let ((lookups 0))
      (cl-letf (((symbol-function 'project-current)
                 (lambda (&rest _) (cl-incf lookups) nil)))
        (let ((emagent--connections (list (emagent-test-chat-connection chat))))
          (unwind-protect
              (progn
                (with-current-buffer (get-buffer-create "*emagent sessions*")
                  (emagent-sessions-mode)
                  (emagent-sessions-refresh)
                  (should (= 0 lookups))
                  (should (string-search "untitled" (emagent-ui-test--overview-text)))
                  (should emagent-sessions--idle-timer)
                  (emagent-sessions--resolve-roots (current-buffer))
                  (should (= 1 lookups))
                  (should-not emagent-sessions--idle-timer)
                  ;; Cached now: a timer refresh does not look again.
                  (emagent-sessions-refresh)
                  (should (= 1 lookups))
                  ;; A user refresh forgets the roots.
                  (emagent-sessions-refresh nil t)
                  (should (= 2 lookups))))
            (when (get-buffer "*emagent sessions*")
              (let ((kill-buffer-query-functions nil)) (kill-buffer "*emagent sessions*")))))))))

(ert-deftest emagent-ui-menu-offers-more-than-six-options ()
  "With more options than keys the menu has an entry for all of them."
  (emagent-test-with-chat chat
    (emagent-ui-test--options chat)
    (emagent-ui-test--in chat (should-not (emagent-menu--many-options-p)))
    (emagent-test--update
     chat :sessionUpdate "config_option_update"
     :configOptions (vconcat (mapcar (lambda (n)
                                       (list :id (format "o%d" n) :name (format "Opt %d" n)
                                             :type "select" :currentValue "a"
                                             :options [(:value "a" :name "A")]))
                                     (number-sequence 1 8))))
    (emagent-ui-test--in chat (should (emagent-menu--many-options-p)))))


;;;; The prompt

(ert-deftest emagent-ui-prompt-is-read-only-and-not-a-heading ()
  "The prompt cannot be deleted or typed into, and typed text is not part of it."
  (emagent-test-with-chat chat
    (emagent-ui-test--in chat
      (let ((view emagent--buffer-view))
        (should (string-prefix-p "❯" (buffer-substring-no-properties
                                      (point-min) (emagent--view-input view))))
        (should (= (point) (point-max)))
        (should-error (delete-region (emagent--view-output view) (emagent--view-input view))
                      :type 'text-read-only)
        (should-error (progn (goto-char (point-min)) (insert "x")) :type 'text-read-only)
        (goto-char (point-max))
        (insert "hello")
        (should-not (get-text-property (1- (point)) 'read-only))
        (should-not (get-text-property (1- (point)) 'emagent-prompt))
        (should (equal (emagent--input view) "hello"))
        (goto-char (point-max))
        (move-beginning-of-line 1)
        (should (= (point) (marker-position (emagent--view-input view))))))))

(ert-deftest emagent-ui-return-sends-and-c-j-adds-a-line ()
  "RET in the input sends it, C-j adds a line; the option turns RET into a newline."
  (emagent-test-with-chat chat
    (emagent-ui-test--in chat
      (goto-char (point-max))
      (should (eq (key-binding (kbd "RET")) 'emagent-return))
      (should (eq (key-binding (kbd "C-j")) 'newline))
      (insert "one")
      (call-interactively (key-binding (kbd "C-j")))
      (insert "two")
      (should (equal (emagent--input emagent--buffer-view) "one\ntwo")))
    (with-current-buffer (emagent-ui-test--buffer chat) (emagent-return))
    (should (equal (emagent-acp-json-get (emagent-test-wire-last (emagent-test-chat-wire chat))
                                         :params :prompt)
                   [(:type "text" :text "one\ntwo")]))
    (emagent-test--end-turn chat)
    (let ((emagent-send-on-return nil)
          (count (emagent-ui-test--wire-count chat)))
      (emagent-ui-test--in chat
        (goto-char (point-max))
        (insert "draft")
        (emagent-return)
        (should (string-prefix-p "draft" (emagent--input emagent--buffer-view)))
        (should (= count (emagent-ui-test--wire-count chat)))))))

(ert-deftest emagent-ui-placeholder-shows-while-the-input-is-empty ()
  "The hint follows the prompt while the input is empty, and goes with the first key."
  (emagent-test-with-chat chat
    (emagent-ui-test--in chat
      (let* ((view emagent--buffer-view)
             (overlay (emagent--view-placeholder view)))
        (should (string-search "RET sends" (or (overlay-get overlay 'after-string) "")))
        (goto-char (point-max))
        (insert "a")
        (should-not (overlay-get overlay 'after-string))
        (delete-region (emagent--view-input view) (point-max))
        (should (overlay-get overlay 'after-string))
        (let ((emagent-placeholder nil))
          (insert "b")
          (delete-region (emagent--view-input view) (point-max))
          (should-not (overlay-get overlay 'after-string)))))))

(ert-deftest emagent-ui-prompt-shows-the-agent-works ()
  "While a turn runs the prompt shows a spinner frame, then the glyph again."
  (emagent-test-with-chat chat
    (let ((view (emagent-test-chat-view chat)))
      (emagent-test--prompt chat "x")
      (emagent--refresh-prompt view)
      (with-current-buffer (emagent--view-buffer view)
        (should-not (equal (substring-no-properties
                            (get-text-property (emagent--view-output view) 'display))
                           emagent-prompt-string)))
      (emagent-test--end-turn chat)
      (emagent--refresh-prompt view)
      (with-current-buffer (emagent--view-buffer view)
        (should (equal (substring-no-properties
                        (get-text-property (emagent--view-output view) 'display))
                       emagent-prompt-string))))))

;;;; Bounded transcript

(defun emagent-ui-test--turns (chat n)
  "Run N turns on CHAT, each with 30 lines of agent text and a code block."
  (dotimes (i n)
    (emagent-test--prompt chat (format "question %d" i))
    (emagent-test--say chat (concat (mapconcat (lambda (j) (format "answer %d line %d" i j))
                                               (number-sequence 1 30) "\n")
                                    "\n```sh\nls\n\nls\n```\n"))
    (emagent-test--end-turn chat)))

(ert-deftest emagent-ui-transcript-stays-bounded ()
  "Old turns go past the limit, a note says so, and the cut is at a heading."
  (emagent-test-with-chat chat
    (let ((emagent-transcript-max-size 3000))
      (emagent-ui-test--turns chat 40)
      (emagent-ui-test--in chat
        (let ((view emagent--buffer-view))
          (should (< (buffer-size) 4500))
          (should (> (emagent--view-trimmed view) 10000))
          (should (get-text-property (point-min) 'emagent-trim))
          (should (string-prefix-p "# Earlier output removed" (buffer-substring (point-min) (point-max))))
          (should (string-search "emagent-export-org" (buffer-substring (point-min) (line-end-position))))
          ;; The note is read-only and the newest turn is whole.
          (should-error (let ((inhibit-read-only nil)) (goto-char (point-min)) (insert "x"))
                        :type 'text-read-only)
          (should (string-search "answer 39 line 30" (emagent-test--text)))
          ;; The cut did not leave the end of a block at the top.
          (let ((first (save-excursion (goto-char (point-min)) (forward-line 1)
                                       (buffer-substring (point) (line-end-position)))))
            (should-not (string-prefix-p "#+end_src" first)))
          ;; The prompt and the input still work.
          (should (= (marker-position (emagent--view-input view)) (point-max)))))
      ;; The session still holds everything.
      (should (> (length (emagent-acp-session-transcript (emagent-test-chat-session chat))) 70)))))

(ert-deftest emagent-ui-no-limit-keeps-everything ()
  "A nil limit never trims."
  (emagent-test-with-chat chat
    (let ((emagent-transcript-max-size nil))
      (emagent-ui-test--turns chat 20)
      (emagent-ui-test--in chat
        (should (zerop (emagent--view-trimmed emagent--buffer-view)))
        (should (string-search "answer 0 line 1" (emagent-test--text)))))))

(ert-deftest emagent-ui-trim-waits-for-a-safe-cut ()
  "Nothing is cut past a tool call that still runs; it is cut once the tool ends."
  (emagent-test-with-chat chat
    (let ((emagent-transcript-max-size 800))
      (emagent-test--prompt chat "x")
      (emagent-ui-test--tool chat "t1" "Run" :status "in_progress")
      (emagent-test--say chat (mapconcat (lambda (i) (format "padding line %d" i))
                                         (number-sequence 1 80) "\n\n"))
      (emagent-test--render chat)
      (emagent-ui-test--in chat
        (let ((view emagent--buffer-view))
          (should (zerop (emagent--view-trimmed view)))
          (should (gethash '(tool "t1") (emagent--view-regions view)))
          (should (string-search "Run" (emagent-test--text)))
          (puthash "t1" t (emagent--view-expanded view))))
      ;; The tool ends; the next render may cut.
      (emagent-test--update chat :sessionUpdate "tool_call_update" :toolCallId "t1"
                            :status "completed")
      (emagent-test--say chat (mapconcat (lambda (i) (format "more line %d" i))
                                         (number-sequence 1 80) "\n\n"))
      (emagent-test--render chat)
      (emagent-ui-test--in chat
        (let ((view emagent--buffer-view))
          (should (> (emagent--view-trimmed view) 0))
          (should-not (gethash '(tool "t1") (emagent--view-regions view)))
          (should-not (gethash "t1" (emagent--view-expanded view))))))))

(ert-deftest emagent-ui-trim-keeps-an-open-permission ()
  "A permission request that waits is not cut away."
  (emagent-test-with-chat chat
    (let ((emagent-transcript-max-size 800))
      (emagent-test--prompt chat "x")
      (emagent-test--request-permission chat 4)
      (emagent-test--say chat (mapconcat (lambda (i) (format "padding line %d" i))
                                         (number-sequence 1 120) "\n\n"))
      (emagent-test--render chat)
      (emagent-ui-test--in chat
        (should (zerop (emagent--view-trimmed emagent--buffer-view)))
        (should (seq-find (lambda (key) (eq (car-safe key) 'permission))
                          (hash-table-keys (emagent--view-regions emagent--buffer-view))))))))

;;;; Following the output

(ert-deftest emagent-ui-scrolls-only-windows-in-the-input ()
  "A window with point in the input is recentered; one in the transcript is not."
  (emagent-test-with-chat chat
    (let ((view (emagent-test-chat-view chat)) (recentered 0) (point nil)
          (window (selected-window)))
      (save-window-excursion
        (set-window-buffer window (emagent--view-buffer view))
        (with-current-buffer (emagent--view-buffer view)
          (cl-letf (((symbol-function 'window-point) (lambda (_) point))
                    ((symbol-function 'pos-visible-in-window-p) (lambda (&rest _) nil))
                    ((symbol-function 'recenter) (lambda (&rest _) (cl-incf recentered))))
            (setq point (point-max))
            (emagent--keep-input-visible view)
            (should (= recentered 1))
            (setq point (point-min))
            (emagent--keep-input-visible view)
            (should (= recentered 1))
            (let ((emagent-keep-input-visible nil))
              (setq point (point-max))
              (emagent--keep-input-visible view)
              (should (= recentered 1)))))))))

;;;; Activity

(ert-deftest emagent-ui-unseen-turn-shows-in-the-mode-line-and-clears ()
  "A turn that ends while no window shows the chat counts as new, until shown."
  (emagent-test-with-chat chat
    (let ((view (emagent-test-chat-view chat)) (emagent--connections nil))
      (push (emagent-test-chat-connection chat) emagent--connections)
      (let ((emagent-mode-line-mode t) (emagent--global-text ""))
        (cl-letf (((symbol-function 'emagent--view-visible-p) (lambda (_) nil)))
          (emagent-test--prompt chat "x")
          (emagent-test--end-turn chat)
          ;; The turn end runs from a timer.
          (emagent-test-wait (lambda () (emagent--view-unseen view)) 2)
          (should (emagent--view-unseen view))
          (should (string-search "1 new" emagent--global-text)))
        (cl-letf (((symbol-function 'emagent--view-visible-p) (lambda (_) t)))
          (emagent-ui-test--in chat (emagent--window-change)))
        (should-not (emagent--view-unseen view))
        (should-not (string-search "new" emagent--global-text))))))

(ert-deftest emagent-ui-next-active-goes-to-a-chat-that-needs-a-look ()
  "The command shows the chat with new output, and says when none does."
  (emagent-test-with-chat chat
    (let ((view (emagent-test-chat-view chat)) (shown nil)
          (emagent--connections (list (emagent-test-chat-connection chat))))
      (cl-letf (((symbol-function 'pop-to-buffer) (lambda (buffer &rest _) (setq shown buffer))))
        (should-error (emagent-next-active) :type 'user-error)
        (setf (emagent--view-unseen view) t)
        (emagent-next-active)
        (should (eq shown (emagent--view-buffer view)))))))

;;;; Prompt, history and large input

(ert-deftest emagent-ui-prompt-function-shows-live-state ()
  "A prompt function changes what is shown, not the text of the buffer."
  (emagent-test-with-chat chat
    (let ((emagent-prompt-string #'emagent-prompt-with-agent)
          (view (emagent-test-chat-view chat)))
      (emagent--refresh-prompt view)
      (emagent-ui-test--in chat
        (should (equal (substring-no-properties
                        (get-text-property (point-min) 'display))
                       "fake ❯ "))
        (should (string-prefix-p "❯" (buffer-substring-no-properties
                                      (point-min) (emagent--view-input view))))
        (should (= (marker-position (emagent--view-input view)) (+ (point-min) 2)))))))

(ert-deftest emagent-ui-search-history-replaces-the-input ()
  "M-r picks a prompt from the history, in the input only."
  (emagent-test-with-chat chat
    (let ((emagent-history '("newest" "older")) (emagent--history-loaded t))
      (emagent-ui-test--in chat
        (goto-char (point-min))
        (should-not (eq (key-binding (kbd "M-r")) 'emagent-search-history))
        (goto-char (point-max))
        (should (eq (key-binding (kbd "M-r")) 'emagent-search-history))
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "older")))
          (emagent-search-history))
        (should (equal (emagent--input emagent--buffer-view) "older")))
      (let ((emagent-history nil))
        (emagent-ui-test--in chat (should-error (emagent-search-history) :type 'user-error))))))

(ert-deftest emagent-ui-large-input-asks-first ()
  "An input of many lines is sent only after a yes."
  (emagent-test-with-chat chat
    (let ((emagent-large-input-lines 2) (asked 0) (answer nil)
          (count (lambda () (emagent-ui-test--wire-count chat))))
      (emagent-test--type chat "a\nb\nc")
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) (cl-incf asked) answer)))
        (let ((before (funcall count)))
          (emagent-ui-test--in chat (should-error (emagent-send) :type 'user-error))
          (should (= asked 1))
          (should (= before (funcall count)))
          (should (equal (emagent-ui-test--in chat (emagent--input emagent--buffer-view)) "a\nb\nc"))
          (setq answer t)
          (emagent-ui-test--in chat (emagent-send))
          (should (> (funcall count) before)))))
    (emagent-test--end-turn chat)
    (let ((emagent-large-input-lines nil))
      (emagent-test--type chat "1\n2\n3\n4\n5")
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) (error "Asked"))))
        (emagent-ui-test--in chat (emagent-send))))))

;;;; @file

(ert-deftest emagent-ui-at-file-attaches-files-inside-the-roots ()
  "@PATH in the prompt attaches the file; a missing file or one outside the roots does not."
  (emagent-test-with-chat chat
    (let* ((file (make-temp-file "emagent-mention" nil ".txt" "hello\n"))
           (name (file-name-nondirectory file)))
      (unwind-protect
          (let ((view (emagent-test-chat-view chat)))
            (should (equal (emagent--mentioned-files view (format "look at @%s, please" name))
                           (list file)))
            (should-not (emagent--mentioned-files view "look at @nothing-here.txt"))
            (should-not (emagent--mentioned-files view "mail me@%s" ))
            (should-not (emagent--mentioned-files view "see @/etc/hosts"))
            (emagent-test--type chat (format "explain @%s and @%s" name name))
            (emagent-ui-test--in chat (emagent-send))
            (let ((blocks (emagent-acp-json-get (emagent-test-wire-last (emagent-test-chat-wire chat))
                                                :params :prompt)))
              (should (= (length blocks) 2))
              (should (equal (plist-get (aref blocks 0) :text)
                             (format "explain @%s and @%s" name name)))
              (should (string-search name (format "%S" (aref blocks 1))))))
        (delete-file file)))))

(ert-deftest emagent-ui-complete-file-in-the-input ()
  "@ at the start of a word completes file names below the chat directory."
  (emagent-test-with-chat chat
    (let* ((dir (make-temp-file "emagent-complete" t))
           (view (emagent-test-chat-view chat)))
      (unwind-protect
          (progn
            (write-region "x" nil (expand-file-name "alpha.txt" dir))
            (write-region "x" nil (expand-file-name "alpine.txt" dir))
            (setf (emagent--view-directory view) dir)
            (emagent-ui-test--in chat
              (goto-char (point-max))
              (insert "see @al")
              (let ((result (emagent-complete-file)))
                (should result)
                (should (equal (buffer-substring (nth 0 result) (nth 1 result)) "al"))
                (should (equal (sort (all-completions "al" (nth 2 result)) #'string<)
                               '("alpha.txt" "alpine.txt"))))
              (delete-region (emagent--view-input view) (point-max))
              (insert "mail me@al")
              (should-not (emagent-complete-file))
              (should (memq #'emagent-complete-file completion-at-point-functions))))
        (delete-directory dir t)))))

;;;; Input, activity and limits

(ert-deftest emagent-ui-return-on-an-empty-input-does-nothing ()
  "RET with a blank input neither asks in the minibuffer nor sends the region."
  (emagent-test-with-chat chat
    (let ((count (lambda () (emagent-ui-test--wire-count chat))))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) (error "Minibuffer asked"))))
        (let ((before (funcall count)))
          (emagent-ui-test--in chat
            (goto-char (point-max))
            (emagent-return)
            (insert "  \n ")
            (emagent-return)
            ;; With a region in the transcript, RET in the input still sends nothing.
            (let ((transient-mark-mode t))
              (push-mark (point-min) t t)
              (should (use-region-p))
              (emagent-return)))
          (should (= before (funcall count))))))))

(ert-deftest emagent-ui-failed-send-leaves-no-mention-behind ()
  "A send that fails drops the @file attachments it queued."
  (emagent-test-with-chat chat
    (let* ((file (make-temp-file "emagent-mention" nil ".txt" "x"))
           (view (emagent-test-chat-view chat)))
      (unwind-protect
          (progn
            (emagent-test--prompt chat "busy")
            (emagent-test--type chat (format "see @%s" (file-name-nondirectory file)))
            ;; The session works, so sending signals an error.
            (emagent-ui-test--in chat (should-error (emagent-send) :type 'user-error))
            (should-not (emagent--view-attachments view)))
        (delete-file file)))))

(ert-deftest emagent-ui-sensitive-files-are-not-attached ()
  "A file that looks sensitive is not attached by @path, and the user is told."
  (emagent-test-with-chat chat
    (let* ((dir (make-temp-file "emagent-sens" t))
           (secret (expand-file-name ".env" dir))
           (view (emagent-test-chat-view chat))
           (said nil))
      (unwind-protect
          (progn
            (write-region "KEY=1" nil secret)
            (setf (emagent--view-directory view) dir)
            (should (emagent-acp-fs-sensitive-p secret))
            (should (equal (emagent--mentioned-files view "see @.env") (list secret)))
            (cl-letf (((symbol-function 'message)
                       (lambda (format &rest args) (push (apply #'format format args) said))))
              (emagent--attach-mentions view "see @.env"))
            (should-not (emagent--view-attachments view))
            (should (seq-find (lambda (m) (string-search "sensitive" m)) said)))
        (delete-directory dir t)))))

(ert-deftest emagent-ui-request-while-hidden-counts-as-new-and-kill-clears ()
  "A permission request or a note in a hidden chat is new; killing the chat clears it."
  (emagent-test-with-chat chat
    (let ((view (emagent-test-chat-view chat))
          (emagent--connections (list (emagent-test-chat-connection chat)))
          (emagent-mode-line-mode t) (emagent--global-text ""))
      (cl-letf (((symbol-function 'emagent--view-visible-p) (lambda (_) nil)))
        (emagent--note view "Something failed")
        (should (emagent--view-unseen view))
        (should (equal emagent--global-text " ACP[1 new]")))
      (let ((buffer (emagent--view-buffer view)))
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
          (kill-buffer buffer)))
      (should (equal emagent--global-text "")))))

(ert-deftest emagent-ui-placeholder-follows-the-send-key ()
  "The hint says what RET does under `emagent-send-on-return'."
  (let ((emagent-placeholder 'default))
    (let ((emagent-send-on-return t))
      (should (string-search "RET sends" (emagent--placeholder-text))))
    (let ((emagent-send-on-return nil))
      (should (string-search "C-c C-c sends" (emagent--placeholder-text)))
      (should (string-search "RET adds a line" (emagent--placeholder-text)))))
  (let ((emagent-placeholder "custom")) (should (equal (emagent--placeholder-text) "custom")))
  (let ((emagent-placeholder nil)) (should-not (emagent--placeholder-text))))

(ert-deftest emagent-ui-keys-do-not-take-org-commands-in-the-transcript ()
  "The chat commands are on C-c C-LETTER, and M-r only in the input."
  (should (eq (keymap-lookup emagent-mode-map "C-c C-u") #'emagent-next-active))
  (should (eq (keymap-lookup emagent-mode-map "C-c C-h") #'emagent-search-history))
  (should-not (eq (keymap-lookup emagent-mode-map "C-c C-j") #'emagent-next-active))
  (emagent-test-with-chat chat
    (emagent-ui-test--in chat
      (goto-char (point-min))
      (should-not (eq (key-binding (kbd "M-r")) 'emagent-search-history)))))

(ert-deftest emagent-ui-point-in-the-input-follows-the-output ()
  "Point and the window point in the input stay at the end while text streams in."
  (emagent-test-with-chat chat
    (let ((emagent-keep-input-visible nil) (window (selected-window)))
      (save-window-excursion
        (emagent-ui-test--in chat
          (set-window-buffer window (current-buffer))
          (goto-char (point-max))
          (set-window-point window (point-max)))
        (emagent-test--prompt chat "x")
        (emagent-test--say chat "line one\nline two\n")
        (emagent-test--render chat)
        (emagent-ui-test--in chat
          (should (= (point) (point-max)))
          (should (= (window-point window) (point-max)))
          (should (= (point-max) (marker-position (emagent--view-input emagent--buffer-view)))))))))

(ert-deftest emagent-ui-scroll-check-runs-only-when-text-came ()
  "A render that inserts nothing does not look at the windows."
  (emagent-test-with-chat chat
    (let ((calls 0))
      (cl-letf (((symbol-function 'emagent--keep-input-visible) (lambda (_) (cl-incf calls))))
        (emagent-test--render chat)
        (should (= calls 0))
        (emagent-test--prompt chat "x")
        (emagent-test--render chat)
        (should (> calls 0))))))

(defun emagent-ui-test--ready (caps)
  "Return a plist (:connection :rpc :wire) on a fake transport that advertised CAPS."
  (let* ((pair (emagent-test-rpc))
         (rpc (car pair))
         (connection (emagent-acp-connect :rpc rpc :name "fake")))
    (emagent-test-feed rpc (list :jsonrpc "2.0" :id 0
                                 :result (list :protocolVersion 1
                                               :agentCapabilities caps)))
    (list :connection connection :rpc rpc :wire (cdr pair))))

(defmacro emagent-ui-test--with-view (caps attach &rest body)
  "Run BODY with a view on a fake agent that advertised CAPS.
`test', `wire' and `view' are bound, and the view's buffer is killed
afterwards, so another test's chat keeps its own name.  ATTACH goes
to `emagent--start-session'."
  (declare (indent 2))
  `(let* ((test (emagent-ui-test--ready ,caps))
          (wire (plist-get test :wire))
          (view (emagent--make-view (plist-get test :connection)
                                    (make-temp-file "emagent-attach" t))))
     (unwind-protect
         (progn (emagent--start-session view ,attach) ,@body)
       (when (buffer-live-p (emagent--view-buffer view))
         (kill-buffer (emagent--view-buffer view))))))

(defun emagent-ui-test--reply-last (test result)
  "Answer the last request sent on the wire of TEST with RESULT."
  (emagent-test-feed (plist-get test :rpc)
                     (list :jsonrpc "2.0"
                           :id (plist-get (emagent-test-wire-last
                                           (plist-get test :wire))
                                          :id)
                           :result result)))

(ert-deftest emagent-attach-picks-the-session-updated-last ()
  "The most recent session of the directory wins; others are left out."
  (let ((sessions (list (list :sessionId "old" :cwd "/p/"
                              :updatedAt "2026-01-01T00:00:00Z")
                        (list :sessionId "new" :cwd "/p/"
                              :updatedAt "2026-02-01T00:00:00Z")
                        (list :sessionId "elsewhere" :cwd "/q/"
                              :updatedAt "2026-03-01T00:00:00Z"))))
    (should (equal "new" (plist-get (emagent--most-recent-session sessions "/p/")
                                    :sessionId)))
    (should-not (emagent--most-recent-session sessions "/nowhere/"))))

(ert-deftest emagent-attach-loads-the-most-recent-session ()
  "A chat continues the directory's newest session when the agent lists one."
  (emagent-ui-test--with-view '(:loadSession t :sessionCapabilities (:list nil)) t
    (should (equal "session/list" (plist-get (emagent-test-wire-last wire) :method)))
    (emagent-ui-test--reply-last
     test (list :sessions (vector (list :sessionId "s7"
                                        :cwd (expand-file-name
                                              (emagent--view-directory view))
                                        :title "Earlier work"))))
    (let ((load (emagent-test-wire-last wire)))
      (should (equal "session/load" (plist-get load :method)))
      (should (equal "s7" (plist-get (plist-get load :params) :sessionId))))
    (emagent-ui-test--reply-last test (list :sessionId "s7"))
    (should (equal "s7" (emagent-acp-session-id (emagent--view-session view))))))

(ert-deftest emagent-attach-starts-new-when-nothing-is-listed ()
  "An empty listing gives the chat a new session."
  (emagent-ui-test--with-view '(:loadSession t :sessionCapabilities (:list nil)) t
    (should (equal "session/list" (plist-get (emagent-test-wire-last wire) :method)))
    (emagent-ui-test--reply-last test (list :sessions []))
    (should (equal "session/new" (plist-get (emagent-test-wire-last wire) :method)))))

(ert-deftest emagent-attach-without-list-starts-new-session ()
  "An agent that cannot list sessions starts a new one without asking."
  (emagent-ui-test--with-view '(:loadSession t) t
    (should (equal "session/new" (plist-get (emagent-test-wire-last wire) :method)))))

(ert-deftest emagent-attach-falls-back-to-a-new-session ()
  "A session that fails to load leaves the chat with a new one."
  (emagent-ui-test--with-view '(:loadSession t :sessionCapabilities (:list nil)) t
    (emagent-ui-test--reply-last
     test (list :sessions (vector (list :sessionId "busy"
                                        :cwd (expand-file-name
                                              (emagent--view-directory view))))))
    (should (equal "session/load" (plist-get (emagent-test-wire-last wire) :method)))
    (emagent-test-feed
     (plist-get test :rpc)
     (list :jsonrpc "2.0"
           :id (plist-get (emagent-test-wire-last wire) :id)
           :error (list :code -32000 :message "Session is busy")))
    (should (equal "session/new" (plist-get (emagent-test-wire-last wire) :method)))))

(ert-deftest emagent-ensure-session-terminal-opens-a-core-terminal ()
  "A chat without a terminal asks herdr-core to show its session in one."
  (emagent-test-with-chat chat
    (let ((calls nil))
      (cl-letf (((symbol-function 'executable-find)
                 (lambda (name) (and (equal name "hc") "/usr/bin/hc")))
                ((symbol-function 'emagent-agent)
                 (lambda (name)
                   (when (equal name "fake")
                     '(:command ("x") :resume-command ("grok" "--resume")))))
                ((symbol-function 'call-process)
                 (lambda (_program _infile destination _display &rest args)
                   (if (equal (car args) "ls")
                       (progn
                         (when (eq destination t)
                           (insert "{\"terminals\":[]}"))
                         0)
                     (setq calls args)
                     0))))
        (emagent--ensure-session-terminal (emagent-test-chat-session chat))
        (should (equal (seq-take calls 5)
                       '("run" "--bg" "--json" "--name" "fake-s1")))
        (should (member "--cwd" calls))
        (should (member "grok" calls))
        (should (member "--resume" calls))
        (should (equal (car (last calls)) "s1"))))))

(ert-deftest emagent-ensure-session-terminal-needs-a-resume-command ()
  "An agent without `:resume-command' opens no terminal."
  (emagent-test-with-chat chat
    (let ((calls nil))
      (cl-letf (((symbol-function 'executable-find)
                 (lambda (_name) "/usr/bin/hc"))
                ((symbol-function 'emagent-agent) (lambda (_name) '(:command ("x"))))
                ((symbol-function 'call-process) (lambda (&rest _) (setq calls t))))
        (emagent--ensure-session-terminal (emagent-test-chat-session chat))
        (should-not calls)))))

(ert-deftest emagent-ensure-session-terminal-honors-the-option ()
  "`emagent-mirror-sessions' nil opens no terminal."
  (emagent-test-with-chat chat
    (let ((calls nil)
          (emagent-mirror-sessions nil))
      (cl-letf (((symbol-function 'executable-find)
                 (lambda (_name) "/usr/bin/hc"))
                ((symbol-function 'emagent-agent)
                 (lambda (_name) '(:command ("x") :resume-command ("grok" "--resume"))))
                ((symbol-function 'call-process) (lambda (&rest _) (setq calls t))))
        (emagent--ensure-session-terminal (emagent-test-chat-session chat))
        (should-not calls)))))

(ert-deftest emagent-ensure-session-terminal-skips-an-existing-terminal ()
  "A terminal that already has the session name is not duplicated."
  (emagent-test-with-chat chat
    (let ((runs nil))
      (cl-letf (((symbol-function 'executable-find) (lambda (_name) "/usr/bin/hc"))
                ((symbol-function 'emagent-agent)
                 (lambda (_name) '(:command ("x") :resume-command ("grok" "--resume"))))
                ((symbol-function 'call-process)
                 (lambda (_program _infile destination _display &rest args)
                   (if (equal (car args) "ls")
                       (progn
                         (when (eq destination t)
                           (insert "{\"terminals\":[{\"name\":\"fake-s1\"}]}"))
                         0)
                     (when (equal (car args) "run") (setq runs t))
                     0))))
        (should-not (emagent--ensure-session-terminal (emagent-test-chat-session chat)))
        (should-not runs)))))

(ert-deftest emagent-ensure-session-terminal-skips-a-held-session ()
  "A session named by a live process in the holders file is not duplicated."
  (emagent-test-with-chat chat
    (let ((file (make-temp-file "emagent-holders" nil ".json"))
          (runs nil))
      (unwind-protect
          (progn
            (with-temp-file file
              (insert (format "[{\"session_id\":\"s1\",\"pid\":%d}]"
                              (emacs-pid))))
            (cl-letf (((symbol-function 'executable-find)
                       (lambda (_name) "/usr/bin/hc"))
                      ((symbol-function 'emagent-agent)
                       (lambda (_name)
                         (list :command '("x")
                               :resume-command '("grok" "--resume")
                               :session-holders-file file)))
                      ((symbol-function 'call-process)
                       (lambda (_program _infile _destination _display &rest args)
                         (when (equal (car args) "run") (setq runs t))
                         3)))
              (should-not (emagent--ensure-session-terminal
                           (emagent-test-chat-session chat)))
              (should-not runs)))
        (delete-file file)))))

(ert-deftest emagent-terminal-name-stays-within-herdr-core-limits ()
  "Terminal names hold only the characters herdr-core accepts."
  (let ((name (emagent--terminal-name "Grok/Agent" "01a27417-ff95-7d03")))
    (should (<= (length name) 32))
    (should (string-match-p "\\`[a-z0-9._-]+\\'" name))))

(provide 'emagent-ui-test)

;;; emagent-ui-test.el ends here
