;;; emagent-tramp-test.el --- Tests for TRAMP support -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Offline tests of the path translation between Emacs TRAMP file names
;; and the paths an agent sees, and opt-in tests over a real TRAMP
;; connection when `EMAGENT_TRAMP_PARENT' names a remote directory, for
;; example "/ssh:host:/home/user/".

;;; Code:

(require 'ert)
(require 'emagent-test-helpers)
(require 'emagent-acp-client)
(require 'emagent-acp-fs)
(require 'emagent-acp-path)
(require 'emagent-acp-terminal)

(defconst emagent-tramp-test--remote "/ssh:host:"
  "A TRAMP prefix for the offline tests.  No connection is opened.")

(defun emagent-tramp-test--connect (&optional directory)
  "Return (CONNECTION . WIRE) on a fake transport for DIRECTORY.
DIRECTORY defaults to a path on `emagent-tramp-test--remote'."
  (let* ((pair (emagent-test-rpc))
         (connection (emagent-acp-connect
                      :rpc (car pair) :name "fake"
                      :directory (or directory "/ssh:host:/home/u/proj/"))))
    (emagent-test-feed
     (car pair)
     (list :jsonrpc "2.0" :id 0
           :result (list :protocolVersion 1
                         :agentCapabilities
                         (list :sessionCapabilities
                               (list :additionalDirectories t
                                     :list t :resume t)
                               :loadSession t))))
    (cons connection (cdr pair))))

;;;; Paths

(ert-deftest emagent-acp-path-translation ()
  "Emacs TRAMP names and agent paths translate in both directions."
  (let ((remote emagent-tramp-test--remote))
    (should (equal (emagent-acp-path-remote "/ssh:host:/home/u/a") remote))
    (should-not (emagent-acp-path-remote "/tmp/a"))
    (should (equal (emagent-acp-path-agent remote "/ssh:host:/home/u/a")
                   "/home/u/a"))
    (should (equal (emagent-acp-path-agent remote "/tmp/a") "/tmp/a"))
    (should (equal (emagent-acp-path-agent nil "/tmp/a") "/tmp/a"))
    (should (equal (emagent-acp-path-emacs remote "/home/u/a")
                   "/ssh:host:/home/u/a"))
    (should (equal (emagent-acp-path-emacs remote "/ssh:host:/home/u/a")
                   "/ssh:host:/home/u/a"))
    (should (equal (emagent-acp-path-emacs remote "relative/a") "relative/a"))
    (should (equal (emagent-acp-path-emacs nil "/home/u/a") "/home/u/a"))
    (should (emagent-acp-path-on-host-p remote "/ssh:host:/home/u/a"))
    (should-not (emagent-acp-path-on-host-p remote "/tmp/a"))
    (should (emagent-acp-path-on-host-p nil "/tmp/a"))))

(ert-deftest emagent-acp-path-file-uri ()
  "File URIs encode UTF-8 bytes and remove the TRAMP prefix."
  (let ((remote emagent-tramp-test--remote))
    (should (equal (emagent-acp-path-percent-encode "/home/a b/é#x")
                   "/home/a%20b/%C3%A9%23x"))
    (should (equal (emagent-acp-path-file-uri remote "/ssh:host:/home/a b.txt")
                   "file:///home/a%20b.txt"))
    (should (equal (emagent-acp-path-file-uri nil "/tmp/a b")
                   "file:///tmp/a%20b"))))

;;;; Sessions and paths on the wire

(ert-deftest emagent-acp-tramp-session-paths-translate ()
  "Outbound lifecycle paths are agent-local; inbound paths are TRAMP."
  (let* ((pair (emagent-test-rpc))
         (rpc (car pair))
         (wire (cdr pair))
         (connection (emagent-acp-connect
                      :rpc rpc :name "fake"
                      :directory "/ssh:host:/home/u/proj/")))
    (emagent-test-feed
     rpc (list :jsonrpc "2.0" :id 0
               :result (list :protocolVersion 1
                             :agentCapabilities
                             (list :sessionCapabilities
                                   (list :additionalDirectories t
                                         :list t :resume t)
                                   :loadSession t))))
    (should (equal (emagent-acp-connection-remote connection) "/ssh:host:"))
    (let ((session nil))
      (emagent-acp-session-new
       connection "/ssh:host:/home/u/proj/"
       :additional-directories '("/ssh:host:/home/u/lib/")
       :on-success (lambda (s) (setq session s)))
      (emagent-test-feed
       rpc (list :jsonrpc "2.0"
                 :id (plist-get (emagent-test-wire-last wire) :id)
                 :result (list :sessionId "s1")))
      (let ((params (plist-get (emagent-test-wire-last wire) :params)))
        (should (equal (plist-get params :cwd) "/home/u/proj"))
        (should (equal (plist-get params :additionalDirectories) ["/home/u/lib"])))
      (should session)
      (should (equal (emagent-acp-session-remote session) "/ssh:host:"))
      (should (equal (emagent-acp-session-cwd session)
                     "/ssh:host:/home/u/proj"))
      (should (equal (emagent-acp-session-roots session)
                     '("/ssh:host:/home/u/proj" "/ssh:host:/home/u/lib"))))
    (let ((items nil))
      (emagent-acp-session-list
       connection :cwd "/ssh:host:/home/u/proj/"
       :on-success (lambda (sessions _cursor) (setq items sessions)))
      (should (equal (plist-get (plist-get (emagent-test-wire-last wire) :params) :cwd)
                     "/home/u/proj"))
      (emagent-test-feed
       rpc (list :jsonrpc "2.0"
                 :id (plist-get (emagent-test-wire-last wire) :id)
                 :result
                 (list :sessions
                       (vector (list :sessionId "s1"
                                     :cwd "/home/u/proj"
                                     :additionalDirectories ["/home/u/lib"])))))
      (should (equal (list (plist-get (car items) :sessionId)
                           (plist-get (car items) :cwd)
                           (plist-get (car items) :additionalDirectories))
                     '("s1" "/ssh:host:/home/u/proj" ["/ssh:host:/home/u/lib"]))))))

(ert-deftest emagent-acp-tramp-session-rejects-other-host ()
  "A session directory on another host is refused before any request."
  (let* ((pair (emagent-test-rpc))
         (rpc (car pair))
         (wire (cdr pair))
         (remote (emagent-acp-connect
                  :rpc rpc :name "fake"
                  :directory "/ssh:host:/home/u/proj/"))
         (local (emagent-acp-connect :rpc rpc :name "fake" :directory "/tmp/")))
    (emagent-test-feed
     rpc (list :jsonrpc "2.0" :id 0
               :result (list :protocolVersion 1
                             :agentCapabilities
                             (list :sessionCapabilities
                                   (list :additionalDirectories t)))))
    (let ((before (length (emagent-test-wire-lines wire))))
      (should-error (emagent-acp-session-new remote "/tmp/proj")
                    :type 'emagent-acp-invalid-path)
      (should-error (emagent-acp-session-new remote "/ssh:host:/home/u/proj"
                                             :additional-directories '("/tmp"))
                    :type 'emagent-acp-invalid-path)
      (should-error (emagent-acp-session-new local "/ssh:host:/home/u/proj")
                    :type 'emagent-acp-invalid-path)
      (should (= before (length (emagent-test-wire-lines wire)))))))

(ert-deftest emagent-acp-tramp-tool-paths-translate-inbound ()
  "Tool call locations and diff content become TRAMP file names."
  (let* ((session (emagent-acp-session--make
                   :id "s1" :remote "/ssh:host:"
                   :cwd "/ssh:host:/home/u/proj"))
         (change (emagent-acp-session-apply
                  session
                  (list :sessionUpdate "tool_call" :toolCallId "t1"
                        :locations (vector (list :path "/home/u/proj/a.el" :line 3))
                        :content (vector (list :type "diff"
                                               :path "/home/u/proj/a.el"
                                               :oldText "a" :newText "b")))))
         (tool (plist-get change :entry)))
    (should (equal (plist-get (aref (emagent-acp-tool-call-locations tool) 0) :path)
                   "/ssh:host:/home/u/proj/a.el"))
    (should (equal (plist-get (aref (emagent-acp-tool-call-content tool) 0) :path)
                   "/ssh:host:/home/u/proj/a.el"))
    (emagent-acp-session-apply
     session
     (list :sessionUpdate "tool_call_update" :toolCallId "t1"
           :locations (vector (list :path "/home/u/proj/b.el" :line 1))))
    (should (equal (plist-get (aref (emagent-acp-tool-call-locations tool) 0) :path)
                   "/ssh:host:/home/u/proj/b.el"))))

(ert-deftest emagent-acp-tramp-fs-translates-params-path ()
  "The fs provider turns the agent path into a TRAMP file name."
  (let* ((session (emagent-acp-session--make
                   :id "s1" :remote "/ssh:host:"
                   :cwd "/ssh:host:/home/u/proj"
                   :roots '("/ssh:host:/home/u/proj")))
         (emagent-acp-fs-confirm-function (lambda (&rest _) nil)))
    (cl-letf (((symbol-function 'file-truename)
               (lambda (file &rest _) file))
              ((symbol-function 'file-regular-p) (lambda (&rest _) nil))
              ((symbol-function 'find-buffer-visiting) (lambda (&rest _) nil)))
      (let ((answer (emagent-acp-fs-read
                     session (list :path "/home/u/proj/none.txt"))))
        (should (equal (emagent-acp-json-get answer :error :code) -32002))
        (should (equal (emagent-acp-json-get answer :error :data :path)
                       "/ssh:host:/home/u/proj/none.txt")))
      (let ((answer (emagent-acp-fs-read
                     session (list :path "relative.txt"))))
        (should (equal (emagent-acp-json-get answer :error :code) -32602))))))

(ert-deftest emagent-acp-tramp-file-block-link-uses-agent-path ()
  "A resource link for a remote file has the path as the agent sees it."
  (let ((connection (car (emagent-tramp-test--connect))))
    (should (equal (plist-get (emagent-acp-file-block
                               connection "/ssh:host:/home/u/a b.txt" nil)
                              :uri)
                   "file:///home/u/a%20b.txt"))))

;;;; Remote process startup and shutdown

(ert-deftest emagent-acp-rpc-remote-command-wraps-with-marker ()
  "The remote wrapper waits for the FIFO, prints a marker, then execs."
  (let* ((token "marker-token")
         (fifo "/tmp/emagent-acp-test.fifo")
         (command (emagent-acp-rpc--remote-command
                   '("python3" "-u" "a b.py") token fifo))
         (script (nth 2 command)))
    (should (equal (car command) "sh"))
    (should (equal (cadr command) "-c"))
    (should (string-search fifo script))
    (should (string-search "[ ! -p" script))
    (should (string-search "exec 2>" script))
    (should (string-search token script))
    (should (string-search "exec" script))
    (should (string-search "python3" script))
    (should (string-search (shell-quote-argument "a b.py") script))))

(ert-deftest emagent-acp-rpc-remote-reader-command-creates-fifo ()
  "The remote stderr reader creates the FIFO and copies it to stdout."
  (let* ((fifo "/tmp/emagent-acp-test.fifo")
         (command (emagent-acp-rpc--remote-reader-command fifo))
         (script (nth 2 command)))
    (should (equal (car command) "sh"))
    (should (equal (cadr command) "-c"))
    (should (string-search "mkfifo" script))
    (should (string-search "cat" script))
    (should (string-search "trap" script))
    (should (string-search fifo script))))

(ert-deftest emagent-acp-rpc-remote-queues-until-ready ()
  "Outbound lines wait for the readiness marker and keep their order."
  (let* ((out (generate-new-buffer " *emagent-test-queue*"))
         (process (make-process
                   :name "emagent-test-queue"
                   :command '("cat")
                   :connection-type 'pipe
                   :coding 'utf-8-unix
                   :buffer out))
         (rpc (emagent-acp-rpc--make :name "queue")))
    (unwind-protect
        (progn
          (setf (emagent-acp-rpc-process rpc) process
                (emagent-acp-rpc-ready rpc) nil)
          (emagent-acp-rpc--send-line rpc "one\n")
          (emagent-acp-rpc--send-line rpc "two\n")
          (should (equal (emagent-acp-rpc-outbox rpc) '("two\n" "one\n")))
          (should (equal (with-current-buffer out (buffer-string)) ""))
          (emagent-acp-rpc--remote-ready rpc)
          (should (emagent-acp-rpc-ready rpc))
          (should-not (emagent-acp-rpc-outbox rpc))
          (should (emagent-test-wait
                   (lambda ()
                     (equal (with-current-buffer out (buffer-string))
                            "one\ntwo\n"))
                   5)))
      (ignore-errors (delete-process process))
      (when (buffer-live-p out) (kill-buffer out)))))

;;;; Opt-in integration over a real TRAMP connection

(defun emagent-tramp-test--parent ()
  "Return the remote parent directory from `EMAGENT_TRAMP_PARENT'."
  (or (getenv "EMAGENT_TRAMP_PARENT")
      (ert-skip "Set EMAGENT_TRAMP_PARENT to a remote directory to run TRAMP tests")))

(defun emagent-tramp-test--dir ()
  "Create and return a fresh remote test directory on the TRAMP host."
  (let* ((parent (file-name-as-directory (emagent-tramp-test--parent)))
         (dir (expand-file-name (make-temp-name "emagent-tramp-") parent)))
    (make-directory dir t)
    dir))

(defun emagent-tramp-test--install (dir)
  "Copy the fake agent into remote DIR and return its agent-local path."
  (let ((script (expand-file-name "fake-agent.py" emagent-test-dir))
        (remote (expand-file-name "fake-agent.py" dir)))
    (copy-file script remote t)
    (file-local-name remote)))

(ert-deftest emagent-acp-tramp-live-turn-and-providers ()
  "Connect an agent over TRAMP, run a turn, and serve fs/terminal requests."
  (let* ((dir (emagent-tramp-test--dir))
         (parent (file-name-as-directory (emagent-tramp-test--parent)))
         (script (emagent-tramp-test--install dir))
         (hello (expand-file-name "hello.txt" dir))
         (scenario (expand-file-name "scenario.jsonl" dir))
         (local-path (file-local-name (expand-file-name "hello.txt" dir)))
         (local-dir (file-local-name dir))
         (connection nil) (session nil) (done nil))
    (unwind-protect
        (progn
          (with-temp-file hello (insert "hello remote\n"))
          (let ((lines
                 (list
                  (json-serialize
                   '(:expect (:method "initialize" :params (:protocolVersion 1))))
                  (json-serialize
                   '(:reply (:result (:protocolVersion 1
                                      :agentCapabilities
                                      (:promptCapabilities (:embeddedContext t))))))
                  (json-serialize
                   '(:expect (:method "session/new")))
                  (json-serialize
                   '(:reply (:result (:sessionId "sess_fake_1"))))
                  (json-serialize
                   '(:expect (:method "session/prompt")))
                  (json-serialize
                   `(:request (:method "fs/read_text_file"
                               :params (:sessionId "sess_fake_1"
                                        :path ,local-path))
                              :as "read"))
                  (json-serialize
                   '(:expect_reply "read"
                     :match (:result (:content "hello remote\n"))))
                  (json-serialize
                   `(:request (:method "terminal/create"
                               :params (:sessionId "sess_fake_1"
                                        :command "sh"
                                        :args ["-c" "printf 'term-out\\n'"]
                                        :cwd ,local-dir))
                              :as "term"))
                  (json-serialize
                   '(:expect_reply "term"))
                  (json-serialize
                   '(:send (:method "session/update"
                            :params (:sessionId "sess_fake_1"
                                     :update (:sessionUpdate "agent_message_chunk"
                                              :content (:type "text" :text "Done."))))))
                  (json-serialize
                   '(:reply (:result (:stopReason "end_turn"))))
                  (json-serialize '(:exit 0)))))
            (with-temp-file scenario
              (dolist (line lines) (insert line "\n"))))
          (setq connection
                (emagent-acp-connect
                 :name "fake"
                 :command (list "python3" script (file-local-name scenario))
                 :directory dir
                 :permission-handler
                 (lambda (_session params respond)
                   (funcall respond (plist-get (car (plist-get params :options))
                                               :optionId)))
                 :request-handlers
                 (append (emagent-acp-fs-handlers)
                         (emagent-acp-terminal-handlers))))
          (should (emagent-test-wait
                   (lambda () (eq (emagent-acp-connection-state connection) 'ready))
                   30))
          (emagent-acp-session-new
           connection dir
           :on-success (lambda (s) (setq session s)))
          (should (emagent-test-wait (lambda () session) 20))
          (should (equal (emagent-acp-session-remote session)
                         (emagent-acp-path-remote dir)))
          (should (equal (emagent-acp-session-cwd session)
                         (directory-file-name dir)))
          (emagent-acp-prompt
           session (list (emagent-acp-text-block "hello"))
           :on-done (lambda (_s _reason) (setq done t)))
          (should (emagent-test-wait (lambda () done) 30))
          (let ((text (mapconcat
                       (lambda (entry)
                         (if (emagent-acp-message-p entry)
                             (emagent-acp-message-text entry)
                           ""))
                       (emagent-acp-session-transcript session) "")))
            (should (string-search "Done." text))))
      (when connection (emagent-acp-disconnect connection))
      (ignore-errors (delete-directory dir t)))))

(defun emagent-tramp-test--remote-alive-p (directory pid)
  "Return non-nil when remote process PID is alive on DIRECTORY's host."
  (let ((default-directory (file-name-as-directory directory)))
    (zerop (process-file "sh" nil nil nil "-c"
                         (format "kill -0 %d 2>/dev/null" pid)))))

(ert-deftest emagent-acp-tramp-live-shutdown-and-terminal ()
  "A remote agent and a remote terminal process are stopped remotely."
  (let* ((dir (emagent-tramp-test--dir))
         (remote (emagent-acp-path-remote dir))
         (stderr nil)
         (rpc nil) terminal tid pid)
    (unwind-protect
        (progn
          (setq rpc (emagent-acp-rpc-start
                     :name "sleep"
                     :command (list "sh" "-c"
                                    "echo remote-err >&2; exec sleep 300")
                     :directory dir
                     :stderr-function
                     (lambda (line) (push line stderr))))
          (should (emagent-test-wait
                   (lambda () (and (emagent-acp-rpc-remote-pid rpc)
                                   (member "remote-err" stderr)))
                   10))
          (setq pid (emagent-acp-rpc-remote-pid rpc))
          (should (emagent-tramp-test--remote-alive-p dir pid))
          (emagent-acp-rpc-shutdown rpc)
          (should (emagent-test-wait
                   (lambda () (not (emagent-tramp-test--remote-alive-p dir pid)))
                   10))
          (let* ((session (emagent-acp-session--make
                           :id "s1" :remote remote
                           :cwd (directory-file-name dir)
                           :roots (list (directory-file-name dir))))
                 (answer (emagent-acp-terminal-create
                          session
                          (list :command "sh"
                                :args ["-c" "echo remote-term; sleep 60"]
                                :cwd (file-local-name dir))))
                 (result (plist-get answer :result)))
            (setq tid (plist-get result :terminalId))
            (setq terminal (emagent-acp-terminal-get tid))
            (should terminal)
            (should (emagent-acp-terminal-remote terminal))
            (should (emagent-test-wait
                     (lambda ()
                       (string-search "remote-term"
                                      (emagent-acp-terminal-output terminal)))
                     10))
            (setq pid (emagent-acp-terminal-remote-pid terminal))
            (should (emagent-tramp-test--remote-alive-p dir pid))
            (let (reply)
              (emagent-acp-terminal-handle
               session "terminal/kill" (list :terminalId tid)
               (lambda (kind value) (setq reply (list kind value))))
              (should (eq (car reply) :result)))
            (let (exit-reply)
              (emagent-acp-terminal-handle
               session "terminal/wait_for_exit" (list :terminalId tid)
               (lambda (kind value) (setq exit-reply (list kind value))))
              (should (emagent-test-wait (lambda () exit-reply) 10))
              (should (eq (car exit-reply) :result))
              (should (plist-member (cadr exit-reply) :exitCode)))
            (should (emagent-test-wait
                     (lambda ()
                       (not (emagent-tramp-test--remote-alive-p dir pid)))
                     10))))
      (when rpc (emagent-acp-rpc-shutdown rpc))
      (when terminal (emagent-acp-terminal--stop terminal))
      (when tid (remhash tid emagent-acp-terminal--table))
      (ignore-errors (delete-directory dir t)))))
