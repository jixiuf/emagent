;;; emagent-herdr-test.el --- Tests of the herdr-core terminal integration -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The herdr-core integration: starting a terminal for a session,
;; leaving alone a session that a terminal already shows, and closing
;; the terminal emagent started when the last chat leaves the session.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'emagent-chat-test-helpers)
(require 'emagent-herdr)

(defconst emagent-herdr-test--entry
  '(:command ("x") :resume-command ("grok" "--resume"))
  "A registry entry that names a resume command.")

(ert-deftest emagent-herdr-ensure-starts-a-terminal ()
  "A session without a terminal gets one named after the agent and the id."
  (emagent-test-with-chat chat
    (let ((emagent-herdr--owned (make-hash-table :test 'equal))
          (calls nil))
      (cl-letf (((symbol-function 'executable-find)
                 (lambda (name) (and (equal name "hc") "/usr/bin/hc")))
                ((symbol-function 'emagent-agent)
                 (lambda (_name) emagent-herdr-test--entry))
                ((symbol-function 'call-process)
                 (lambda (_program _infile destination _display &rest args)
                   (if (equal (car args) "ls")
                       (progn
                         (when (eq destination t)
                           (insert "{\"terminals\":[]}"))
                         0)
                     (setq calls args)
                     0))))
        (should (emagent-herdr--ensure (emagent-test-chat-session chat)))
        (should (equal (seq-take calls 5)
                       '("run" "--bg" "--json" "--name" "fake-s1")))
        (should (member "--cwd" calls))
        (should (member "grok" calls))
        (should (member "--resume" calls))
        (should (equal (car (last calls)) "s1"))
        (should (equal (gethash "s1" emagent-herdr--owned) "fake-s1"))))))

(ert-deftest emagent-herdr-ensure-needs-a-resume-command ()
  "An agent without `:resume-command' starts no terminal."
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

(ert-deftest emagent-herdr-ensure-honors-the-option ()
  "`emagent-herdr-mirror-sessions' nil starts no terminal."
  (emagent-test-with-chat chat
    (let ((emagent-herdr--owned (make-hash-table :test 'equal))
          (emagent-herdr-mirror-sessions nil)
          (calls nil))
      (cl-letf (((symbol-function 'executable-find)
                 (lambda (_name) "/usr/bin/hc"))
                ((symbol-function 'emagent-agent)
                 (lambda (_name) emagent-herdr-test--entry))
                ((symbol-function 'call-process)
                 (lambda (&rest _) (setq calls t))))
        (should-not (emagent-herdr--ensure (emagent-test-chat-session chat)))
        (should-not calls)))))

(ert-deftest emagent-herdr-ensure-claims-an-existing-terminal ()
  "A live terminal with the session's name is reused, not duplicated."
  (emagent-test-with-chat chat
    (let ((emagent-herdr--owned (make-hash-table :test 'equal))
          (runs nil))
      (cl-letf (((symbol-function 'executable-find)
                 (lambda (_name) "/usr/bin/hc"))
                ((symbol-function 'emagent-agent)
                 (lambda (_name) emagent-herdr-test--entry))
                ((symbol-function 'call-process)
                 (lambda (_program _infile destination _display &rest args)
                   (if (equal (car args) "ls")
                       (progn
                         (when (eq destination t)
                           (insert "{\"terminals\":[{\"name\":\"fake-s1\"}]}"))
                         0)
                     (when (equal (car args) "run") (setq runs t))
                     0))))
        (should-not (emagent-herdr--ensure (emagent-test-chat-session chat)))
        (should-not runs)
        (should (equal (gethash "s1" emagent-herdr--owned) "fake-s1"))))))

(ert-deftest emagent-herdr-ensure-skips-a-held-session ()
  "A session named by a live process in the holders file is not duplicated."
  (emagent-test-with-chat chat
    (let ((emagent-herdr--owned (make-hash-table :test 'equal))
          (file (make-temp-file "emagent-holders" nil ".json"))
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
  "A session keeps its terminal while another chat still shows it."
  (emagent-test-with-chat chat
    (let ((closed nil)
          (count 1))
      (cl-letf (((symbol-function 'emagent-session-chat-count)
                 (lambda (_session) count))
                ((symbol-function 'emagent-herdr--close)
                 (lambda (_session) (setq closed t))))
        (emagent-herdr--detached (emagent-test-chat-view chat))
        (should closed)
        (setq count 2
              closed nil)
        (emagent-herdr--detached (emagent-test-chat-view chat))
        (should-not closed)))))

(ert-deftest emagent-herdr-detach-honors-the-option ()
  "`emagent-herdr-close-on-detach' nil leaves the terminal open."
  (emagent-test-with-chat chat
    (let ((closed nil)
          (emagent-herdr-close-on-detach nil))
      (cl-letf (((symbol-function 'emagent-session-chat-count)
                 (lambda (_session) 1))
                ((symbol-function 'emagent-herdr--close)
                 (lambda (_session) (setq closed t))))
        (emagent-herdr--detached (emagent-test-chat-view chat))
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

(provide 'emagent-herdr-test)

;;; emagent-herdr-test.el ends here
