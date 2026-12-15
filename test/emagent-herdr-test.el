;;; emagent-herdr-test.el --- Tests of the herdr-core terminal integration -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The herdr-core integration: starting a terminal for a session,
;; leaving alone a session or terminal that already shows it, and
;; closing the terminal emagent started when the last chat leaves.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'emagent-chat-test-helpers)
(require 'emagent-herdr)

(defconst emagent-herdr-test--entry
  '(:command ("x") :terminal (:command ("grok" "--resume")))
  "A registry entry that names a terminal command.")

(defvar emagent-herdr-test--calls nil
  "Arguments of the stubbed `hc' calls in the current test.")

(defun emagent-herdr-test--stub (table)
  "Return a `call-process' function that answers `hc' from TABLE.
TABLE maps a subcommand to (STATUS . OUTPUT).  OUTPUT is inserted when
it is a string and the destination is t.  Calls go to
`emagent-herdr-test--calls'."
  (lambda (_program _infile destination _display &rest args)
    (push args emagent-herdr-test--calls)
    (let ((answer (cdr (assoc (car args) table))))
      (when (and (stringp (cdr answer)) (eq destination t))
        (insert (cdr answer)))
      (car answer))))

(defmacro emagent-herdr-test--with (table &rest body)
  "Run BODY with `hc' stubbed by TABLE and a fresh owned table."
  (declare (indent 1))
  `(let ((emagent-herdr-test--calls nil)
         (emagent-herdr--owned (make-hash-table :test 'equal))
         (emagent-herdr--watchers (make-hash-table :test 'equal)))
     (cl-letf (((symbol-function 'executable-find)
                (lambda (name) (and (equal name "hc") "/usr/bin/hc")))
               ((symbol-function 'emagent-agent)
                (lambda (_name) emagent-herdr-test--entry))
               ((symbol-function 'call-process)
                (emagent-herdr-test--stub ,table)))
       ,@body)))

(defun emagent-herdr-test--call (subcommand)
  "Return the arguments of the first `hc' call of SUBCOMMAND."
  (seq-find (lambda (args) (equal (car args) subcommand))
            emagent-herdr-test--calls))

(ert-deftest emagent-herdr-ensure-starts-a-terminal ()
  "A session without a terminal gets one named after the agent and the id."
  (emagent-test-with-chat chat
    (emagent-herdr-test--with '(("ls" . (0 . "{\"terminals\":[]}"))
                                ("run" . (0)))
      (should (emagent-herdr--ensure (emagent-test-chat-session chat)))
      (let ((call (emagent-herdr-test--call "run")))
        (should call)
        (should (equal (seq-take call 5)
                       '("run" "--bg" "--json" "--name" "fake-s1")))
        (should (member "--cwd" call))
        (should (member "grok" call))
        (should (member "--resume" call))
        (should (equal (car (last call)) "s1")))
      (should (equal (gethash "s1" emagent-herdr--owned) "fake-s1")))))

(ert-deftest emagent-herdr-ensure-stores-the-address-hc-reports ()
  "A started terminal is owned, and later killed, by the address `hc' prints."
  (emagent-test-with-chat chat
    (emagent-herdr-test--with
        '(("ls" . (0 . "{\"terminals\":[]}"))
          ("run" . (0 . "{\"address\":\"t5\",\"state\":\"live\"}")))
      (should (emagent-herdr--ensure (emagent-test-chat-session chat)))
      (should (equal (gethash "s1" emagent-herdr--owned) "t5"))
      (emagent-herdr--close (emagent-test-chat-session chat))
      (should (equal (emagent-herdr-test--call "kill") '("kill" "t5"))))))

(ert-deftest emagent-herdr-ensure-labels-both-clients ()
  "The default labels classify a chat for herdrel/Android and herdr-app."
  (emagent-test-with-chat chat
    (emagent-herdr-test--with '(("ls" . (0 . "{\"terminals\":[]}"))
                                ("run" . (0)))
      (should (emagent-herdr--ensure (emagent-test-chat-session chat)))
      (let* ((call (emagent-herdr-test--call "run"))
             (dir (emagent-herdr-directory-name (emagent-test-chat-session chat)))
             (labels (cl-loop for rest on call
                              when (equal (car rest) "--label")
                              collect (cadr rest))))
        (should dir)
        (should (member (concat "herdrel.group=" dir) labels))
        (should (member "herdrel.client=emagent" labels))
        (should (member (concat "herdr.space=" dir) labels))
        (should (member "herdr.tab=emagent" labels))))))

(ert-deftest emagent-herdr-labels-take-functions-and-skip-nil ()
  "A label value can be a function of the session; nil skips the label."
  (emagent-test-with-chat chat
    (let ((emagent-herdr-labels
           '(("a" . "1")
             ("b" . (lambda (_session) nil))
             ("c" . (lambda (session) (emagent-acp-session-id session)))
             ("d" . ""))))
      (should (equal (emagent-herdr--labels (emagent-test-chat-session chat))
                     '("a=1" "c=s1"))))))

(ert-deftest emagent-herdr-ensure-does-not-own-a-failed-terminal ()
  "A terminal that `hc run' failed to start is not owned."
  (emagent-test-with-chat chat
    (emagent-herdr-test--with '(("ls" . (0 . "{\"terminals\":[]}"))
                                ("run" . (1)))
      (should-not (emagent-herdr--ensure (emagent-test-chat-session chat)))
      (should (emagent-herdr-test--call "run"))
      (should-not (gethash "s1" emagent-herdr--owned)))))

(ert-deftest emagent-herdr-ensure-needs-a-terminal-command ()
  "An agent without `:terminal' starts no terminal."
  (emagent-test-with-chat chat
    (let ((emagent-herdr--owned (make-hash-table :test 'equal))
          (calls nil))
      (cl-letf (((symbol-function 'executable-find)
                 (lambda (_name) "/usr/bin/hc"))
                ((symbol-function 'emagent-agent)
                 (lambda (_name) '(:command ("x"))))
                ((symbol-function 'call-process)
                 (lambda (&rest _) (setq calls t))))
        (should-not (emagent-herdr--ensure (emagent-test-chat-session chat)))
        (should-not calls)))))

(ert-deftest emagent-herdr-ensure-claims-a-terminal-it-started ()
  "A live terminal running the session command is reused, not duplicated."
  (emagent-test-with-chat chat
    (emagent-herdr-test--with
        '(("ls" . (0 . "{\"terminals\":[{\"name\":\"fake-s1\"}]}"))
          ("get" . (0 . "{\"name\":\"fake-s1\",\"argv\":[\"grok\",\"--resume\",\"s1\"]}"))
          ("run" . (1)))
      (should-not (emagent-herdr--ensure (emagent-test-chat-session chat)))
      (should-not (emagent-herdr-test--call "run"))
      (should (equal (gethash "s1" emagent-herdr--owned) "fake-s1")))))

(ert-deftest emagent-herdr-ensure-ignores-a-foreign-terminal ()
  "A terminal with the session's name but another command is not claimed."
  (emagent-test-with-chat chat
    (emagent-herdr-test--with
        '(("ls" . (0 . "{\"terminals\":[{\"name\":\"fake-s1\"}]}"))
          ("get" . (0 . "{\"name\":\"fake-s1\",\"argv\":[\"sh\"]}"))
          ("run" . (1)))
      (should-not (emagent-herdr--ensure (emagent-test-chat-session chat)))
      (should-not (emagent-herdr-test--call "run"))
      (should-not (gethash "s1" emagent-herdr--owned)))))

(ert-deftest emagent-herdr-ensure-skips-a-session-in-a-terminal ()
  "A session a live terminal process shows is not opened in a second one."
  (emagent-test-with-chat chat
    (let ((file (make-temp-file "emagent-terminal-sessions" nil ".json"))
          (emagent-herdr--owned (make-hash-table :test 'equal))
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
                               :terminal (list :command '("grok" "--resume")
                                               :sessions-file file))))
                      ((symbol-function 'call-process)
                       (lambda (_program _infile _destination _display &rest args)
                         (when (equal (car args) "run") (setq runs t))
                         3)))
              (should-not (emagent-herdr--ensure
                           (emagent-test-chat-session chat)))
              (should-not runs)
              (should-not (gethash "s1" emagent-herdr--owned))))
        (delete-file file)))))

(ert-deftest emagent-herdr-close-kills-an-owned-terminal ()
  "Closing a session kills the terminal emagent started for it."
  (emagent-test-with-chat chat
    (let ((owned (make-hash-table :test 'equal))
          (calls nil))
      (puthash "s1" "fake-s1" owned)
      (cl-letf (((symbol-function 'executable-find)
                 (lambda (_name) "/usr/bin/hc"))
                ((symbol-function 'call-process)
                 (lambda (_program _infile _destination _display &rest args)
                   (setq calls args)
                   0)))
        (let ((emagent-herdr--owned owned))
          (emagent-herdr--close (emagent-test-chat-session chat)))
        (should (equal calls '("kill" "fake-s1")))
        (should-not (gethash "s1" owned))))))

(ert-deftest emagent-herdr-close-leaves-a-foreign-terminal ()
  "A terminal emagent did not start is never closed."
  (emagent-test-with-chat chat
    (let ((emagent-herdr--owned (make-hash-table :test 'equal))
          (calls nil))
      (cl-letf (((symbol-function 'executable-find)
                 (lambda (_name) "/usr/bin/hc"))
                ((symbol-function 'call-process)
                 (lambda (&rest _) (setq calls t))))
        (emagent-herdr--close (emagent-test-chat-session chat))
        (should-not calls)))))

(ert-deftest emagent-herdr-detach-closes-only-the-last-chat ()
  "A session's terminal closes only when its last chat leaves."
  (emagent-test-with-chat chat
    (let ((closed nil))
      (cl-letf (((symbol-function 'emagent-herdr--close)
                 (lambda (_session) (setq closed t))))
        (emagent-herdr--detached (emagent-test-chat-view chat)
                                 (emagent-test-chat-session chat) nil)
        (should-not closed)
        (emagent-herdr--detached (emagent-test-chat-view chat)
                                 (emagent-test-chat-session chat) t)
        (should closed)))))

(ert-deftest emagent-herdr-detach-keeps-a-working-session-terminal ()
  "A working session keeps its terminal so the turn finishes there."
  (emagent-test-with-chat chat
    (let ((closed nil)
          (session (emagent-test-chat-session chat)))
      (cl-letf (((symbol-function 'emagent-herdr--close)
                 (lambda (_session) (setq closed t))))
        (setf (emagent-acp-session-state session) 'prompting)
        (emagent-herdr--detached (emagent-test-chat-view chat) session t)
        (should-not closed)
        (setf (emagent-acp-session-state session) 'idle)
        (emagent-herdr--detached (emagent-test-chat-view chat) session t)
        (should closed)))))

(ert-deftest emagent-herdr-detach-honors-the-option ()
  "`emagent-herdr-close-on-detach' nil leaves the terminal open."
  (emagent-test-with-chat chat
    (let ((closed nil)
          (emagent-herdr-close-on-detach nil))
      (cl-letf (((symbol-function 'emagent-herdr--close)
                 (lambda (_session) (setq closed t))))
        (emagent-herdr--detached (emagent-test-chat-view chat)
                                 (emagent-test-chat-session chat) t)
        (should-not closed)))))

(ert-deftest emagent-herdr-detach-keeps-a-loading-session-terminal ()
  "A session still loading keeps its terminal, as work in progress."
  (emagent-test-with-chat chat
    (let ((closed nil)
          (session (emagent-test-chat-session chat)))
      (cl-letf (((symbol-function 'emagent-herdr--close)
                 (lambda (_session) (setq closed t))))
        (setf (emagent-acp-session-state session) 'loading)
        (emagent-herdr--detached (emagent-test-chat-view chat) session t)
        (should-not closed)))))

(ert-deftest emagent-herdr-closes-the-terminal-when-the-session-closes ()
  "A terminal kept for work in progress closes when the session closes."
  (emagent-test-with-chat chat
    (let ((closed nil)
          (session (emagent-test-chat-session chat))
          (emagent-herdr--watchers (make-hash-table :test 'equal)))
      (cl-letf (((symbol-function 'emagent-herdr--close)
                 (lambda (_session) (setq closed t))))
        (emagent-herdr--watch session)
        (setf (emagent-acp-session-state session) 'closed)
        (emagent-acp--notify session (list :type 'state))
        (should closed)
        (should (zerop (hash-table-count emagent-herdr--watchers)))))))

(ert-deftest emagent-herdr-watcher-respects-the-option ()
  "With `emagent-herdr-close-on-detach' nil, closing keeps the terminal."
  (emagent-test-with-chat chat
    (let ((closed nil)
          (session (emagent-test-chat-session chat))
          (emagent-herdr--watchers (make-hash-table :test 'equal))
          (emagent-herdr-close-on-detach nil))
      (cl-letf (((symbol-function 'emagent-herdr--close)
                 (lambda (_session) (setq closed t))))
        (emagent-herdr--watch session)
        (setf (emagent-acp-session-state session) 'closed)
        (emagent-acp--notify session (list :type 'state))
        (should-not closed)))))

(ert-deftest emagent-herdr-installs-its-hooks ()
  "Loading the integration hooks session attach and detach."
  (should (memq 'emagent-herdr--attached emagent-session-created-functions))
  (should (memq 'emagent-herdr--detached emagent-session-closed-functions)))

(ert-deftest emagent-herdr-terminal-name-stays-within-limits ()
  "Terminal names hold only the characters herdr-core accepts."
  (let ((name (emagent-herdr--terminal-name "Grok/Agent" "01a27417-ff95-7d03")))
    (should (<= (length name) 32))
    (should (string-match-p "\\`[a-z0-9._-]+\\'" name))))

(ert-deftest emagent-herdr-goose-uses-leader-and-attach-terminal ()
  "The default Goose entry joins the leader and attaches its terminal."
  (let* ((entry (assoc "Goose" emagent-agents))
         (terminal (plist-get (cdr entry) :terminal)))
    (should entry)
    (should (equal (plist-get (cdr entry) :command)
                   '("goose" "acp" "--leader")))
    (should (equal (plist-get terminal :command)
                   '("goose" "session" "--resume" "--attach" "--session-id")))))

(ert-deftest emagent-herdr-terminal-name-keeps-prefix-sharing-ids-apart ()
  "Session ids that share a prefix get different terminal names.
Goose ids start with their date, so a prefix would name every session
of a day the same."
  (let ((one (emagent-herdr--terminal-name "goose" "20261215_23"))
        (two (emagent-herdr--terminal-name "goose" "20261215_24")))
    (should-not (equal one two))
    (should (string-prefix-p "goose-" one))))

(provide 'emagent-herdr-test)

;;; emagent-herdr-test.el ends here
