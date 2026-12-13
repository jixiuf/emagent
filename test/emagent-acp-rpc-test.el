;;; emagent-acp-rpc-test.el --- Tests for emagent-acp-rpc -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Unit tests for the JSON helpers and the JSON-RPC core, and
;; integration tests over real pipes with the fake agent.

;;; Code:

(require 'ert)
(require 'emagent-test-helpers)

;;;; JSON

(ert-deftest emagent-acp-json-traps ()
  "The serializer handles the ACP representation of JSON values."
  (should (equal (emagent-acp-json-serialize nil) "{}"))
  (should (equal (emagent-acp-json-serialize (list :a [] :b :false :c :null :d t))
                 "{\"a\":[],\"b\":false,\"c\":null,\"d\":true}"))
  (should (equal (emagent-acp-json-serialize (list :s "a\nb")) "{\"s\":\"a\\nb\"}")))

(ert-deftest emagent-acp-json-parse-representation ()
  "The parser returns plists with :false, :null and vectors."
  (should (equal (emagent-acp-json-parse
                  "{\"a\":false,\"b\":null,\"c\":{},\"d\":[1],\"e\":true}")
                 '(:a :false :b :null :c nil :d [1] :e t))))

(ert-deftest emagent-acp-json-get-path ()
  "`emagent-acp-json-get' follows keys and treats null as absent."
  (let ((object '(:a (:b (:c 1)) :n :null :v [1])))
    (should (equal (emagent-acp-json-get object :a :b :c) 1))
    (should-not (emagent-acp-json-get object :a :x :c))
    (should-not (emagent-acp-json-get object :n))
    (should-not (emagent-acp-json-get object :v :x))
    (should (emagent-acp-json-true-p t))
    (should-not (emagent-acp-json-true-p :false))))

;;;; Framing

(ert-deftest emagent-acp-rpc-framing-split-and-joined ()
  "Lines split across chunks and several lines in one chunk both work."
  (let* ((seen nil)
         (pair (emagent-test-rpc
                :notification-handler (lambda (_rpc method params)
                                        (push (cons method params) seen))))
         (rpc (car pair)))
    (emagent-acp-rpc-receive rpc "{\"jsonrpc\":\"2.0\",\"meth")
    (emagent-acp-rpc-receive rpc "od\":\"a\",\"params\":{\"x\":1}}\n{\"jsonrpc\":\"2.0\",")
    (emagent-acp-rpc-receive rpc "\"method\":\"b\"}\n\n{\"jsonrpc\":\"2.0\",\"method\":\"c\"}\n")
    (emagent-acp-rpc-drain-now rpc)
    (should (equal (reverse seen) '(("a" :x 1) ("b") ("c"))))
    (should (equal (emagent-acp-rpc-partial rpc) ""))))

(ert-deftest emagent-acp-rpc-framing-multibyte ()
  "Multibyte text survives (the process decodes UTF-8 before the filter)."
  (let* ((seen nil)
         (rpc (car (emagent-test-rpc
                    :notification-handler (lambda (_r _m params)
                                            (push (plist-get params :t) seen))))))
    (emagent-test-feed rpc "{\"jsonrpc\":\"2.0\",\"method\":\"m\",\"params\":{\"t\":\"é中🙂\"}}\n")
    (should (equal seen '("é中🙂")))))

(ert-deftest emagent-acp-rpc-framing-large-line ()
  "A 1 MB line in 4 KB chunks parses once."
  (let* ((text (make-string (* 1024 1024) ?x))
         (line (concat (emagent-acp-json-serialize
                        (list :jsonrpc "2.0" :method "m" :params (list :t text)))
                       "\n"))
         (got nil)
         (rpc (car (emagent-test-rpc
                    :notification-handler (lambda (_r _m params)
                                            (setq got (plist-get params :t)))))))
    (let ((i 0) (n (length line)))
      (while (< i n)
        (emagent-acp-rpc-receive rpc (substring line i (min n (+ i 4096))))
        (setq i (+ i 4096))))
    (emagent-acp-rpc-drain-now rpc)
    (should (equal got text))))

(ert-deftest emagent-acp-rpc-parse-error-is-a-fault ()
  "Bad JSON is counted as a fault and does not stop later messages."
  (let* ((faults nil) (seen nil)
         (rpc (car (emagent-test-rpc
                    :error-handler (lambda (_r kind _d) (push kind faults))
                    :notification-handler (lambda (_r m _p) (push m seen))))))
    (emagent-test-feed rpc "not json\n{\"jsonrpc\":\"2.0\",\"method\":\"ok\"}\n")
    (should (equal faults '(parse-error)))
    (should (equal seen '("ok")))
    (should (= (emagent-acp-rpc-violations rpc) 1))))

;;;; Outgoing requests and responses

(ert-deftest emagent-acp-rpc-request-response ()
  "Responses go to the request with the same id, in any order."
  (let* ((pair (emagent-test-rpc)) (rpc (car pair)) (wire (cdr pair))
         (results nil))
    (let ((a (emagent-acp-rpc-request rpc "a" nil
                                      :on-success (lambda (r) (push (cons 'a r) results))))
          (b (emagent-acp-rpc-request rpc "b" '(:x 1)
                                      :on-error (lambda (e) (push (cons 'b e) results)))))
      (should (equal (emagent-test-wire-messages wire)
                     `((:jsonrpc "2.0" :id ,a :method "a")
                       (:jsonrpc "2.0" :id ,b :method "b" :params (:x 1)))))
      (emagent-test-feed rpc
                         (list :jsonrpc "2.0" :id b :error '(:code -32602 :message "bad"))
                         (list :jsonrpc "2.0" :id a :result nil))
      (should (equal (reverse results)
                     '((b :code -32602 :message "bad") (a))))
      (should (= (hash-table-count (emagent-acp-rpc-pending rpc)) 0)))))

(ert-deftest emagent-acp-rpc-unknown-response-is-a-fault ()
  "A response with an unknown id is a fault."
  (let* ((faults nil)
         (rpc (car (emagent-test-rpc
                    :error-handler (lambda (_r kind _d) (push kind faults))))))
    (emagent-test-feed rpc '(:jsonrpc "2.0" :id 99 :result nil))
    (should (equal faults '(unknown-response-id)))))

(ert-deftest emagent-acp-rpc-callback-error-does-not-stop-drain ()
  "An error in a callback is contained."
  (let* ((rpc (car (emagent-test-rpc
                    :notification-handler (lambda (_r m _p)
                                            (when (equal m "boom") (error "Boom"))))))
         (ok nil))
    (emagent-acp-rpc-request rpc "x" nil :on-success (lambda (_) (setq ok t)))
    (let ((debug-on-error nil))
      (emagent-test-feed rpc
                         '(:jsonrpc "2.0" :method "boom")
                         '(:jsonrpc "2.0" :id 0 :result nil)))
    (should ok)))

(ert-deftest emagent-acp-rpc-cancel-request ()
  "`$/cancel_request' is sent only for a pending request."
  (let* ((pair (emagent-test-rpc)) (rpc (car pair)) (wire (cdr pair))
         (id (emagent-acp-rpc-request rpc "slow" nil)))
    (emagent-acp-rpc-cancel-request rpc id)
    (should (equal (emagent-test-wire-last wire)
                   `(:jsonrpc "2.0" :method "$/cancel_request" :params (:requestId ,id))))
    (emagent-acp-rpc-cancel-request rpc 12345)
    (should (= (length (emagent-test-wire-lines wire)) 2))))

;;;; Incoming requests

(ert-deftest emagent-acp-rpc-incoming-request-async-reply ()
  "A handler can answer later, and only once."
  (let* ((saved nil)
         (pair (emagent-test-rpc
                :request-handler (lambda (_rpc _id _method _params reply)
                                   (setq saved reply))))
         (rpc (car pair)) (wire (cdr pair)))
    (emagent-test-feed rpc '(:jsonrpc "2.0" :id "r1" :method "session/request_permission"
                                      :params (:sessionId "s")))
    (should (null (emagent-test-wire-lines wire)))
    (should (funcall saved :result '(:outcome (:outcome "cancelled"))))
    (should-not (funcall saved :result '(:outcome (:outcome "cancelled"))))
    (should (equal (emagent-test-wire-messages wire)
                   '((:jsonrpc "2.0" :id "r1" :result (:outcome (:outcome "cancelled"))))))))

(ert-deftest emagent-acp-rpc-incoming-request-no-handler ()
  "Without a handler, a request gets -32601."
  (let* ((pair (emagent-test-rpc)) (rpc (car pair)) (wire (cdr pair)))
    (emagent-test-feed rpc '(:jsonrpc "2.0" :id 7 :method "_vendor/thing"))
    (should (equal (emagent-acp-json-get (emagent-test-wire-last wire) :error :code)
                   -32601))
    (should (equal (plist-get (emagent-test-wire-last wire) :id) 7))))

(ert-deftest emagent-acp-rpc-incoming-request-handler-error ()
  "A handler error answers -32603, once."
  (let* ((pair (emagent-test-rpc
                :request-handler (lambda (&rest _) (error "Oops"))))
         (rpc (car pair)) (wire (cdr pair)))
    (let ((debug-on-error nil))
      (emagent-test-feed rpc '(:jsonrpc "2.0" :id 0 :method "fs/read_text_file")))
    (should (equal (emagent-acp-json-get (emagent-test-wire-last wire) :error :code)
                   -32603))
    (should (= (length (emagent-test-wire-lines wire)) 1))))

(ert-deftest emagent-acp-rpc-bad-request-id-is-a-fault ()
  "A request with a null id is not answered and counts as a fault."
  (let* ((faults nil)
         (pair (emagent-test-rpc
                :error-handler (lambda (_r kind _d) (push kind faults))))
         (rpc (car pair)) (wire (cdr pair)))
    (emagent-test-feed rpc '(:jsonrpc "2.0" :id :null :method "x"))
    (should (equal faults '(bad-request-id)))
    (should (null (emagent-test-wire-lines wire)))))

;;;; Drain budget

(ert-deftest emagent-acp-rpc-drain-respects-budget ()
  "A drain stops after the budget and re-arms itself."
  (let* ((count 0)
         (rpc (car (emagent-test-rpc
                    :notification-handler (lambda (&rest _)
                                            (cl-incf count)
                                            (sleep-for 0.002))))))
    (dotimes (_ 50)
      (emagent-acp-rpc-receive rpc "{\"jsonrpc\":\"2.0\",\"method\":\"m\"}\n"))
    (should (emagent-acp-rpc-timer rpc))
    (let ((emagent-acp-drain-budget 0.01))
      (cancel-timer (emagent-acp-rpc-timer rpc))
      (emagent-acp-rpc--drain rpc))
    (should (< 0 count 50))
    (should (emagent-acp-rpc-timer rpc))
    (emagent-acp-rpc-drain-now rpc)
    (should (= count 50))))

(ert-deftest emagent-acp-rpc-drain-defers-during-redisplay ()
  "No message is routed while `inhibit-redisplay' is non-nil."
  (let* ((count 0)
         (rpc (car (emagent-test-rpc
                    :notification-handler (lambda (&rest _) (cl-incf count))))))
    (emagent-acp-rpc-receive rpc "{\"jsonrpc\":\"2.0\",\"method\":\"m\"}\n")
    (cancel-timer (emagent-acp-rpc-timer rpc))
    (setf (emagent-acp-rpc-timer rpc) nil)
    (let ((inhibit-redisplay t))
      (emagent-acp-rpc--drain rpc))
    (should (= count 0))
    (should (emagent-acp-rpc-timer rpc))
    (emagent-acp-rpc-drain-now rpc)
    (should (= count 1))))

;;;; Lifecycle

(ert-deftest emagent-acp-rpc-close-fails-pending ()
  "Closing fails pending requests and stops writes."
  (let* ((exited nil) (failure nil)
         (pair (emagent-test-rpc
                :exit-handler (lambda (_r event) (setq exited event))))
         (rpc (car pair)) (wire (cdr pair)))
    (emagent-acp-rpc-request rpc "x" nil :on-error (lambda (e) (setq failure e)))
    (emagent-acp-rpc--closed rpc "gone")
    (should (equal exited "gone"))
    (should (equal (plist-get failure :code) -32603))
    (should-not (emagent-acp-rpc-live-p rpc))
    (emagent-acp-rpc-notify rpc "late" nil)
    (should (= (length (emagent-test-wire-lines wire)) 1))))

;;;; Real pipes

(ert-deftest emagent-acp-rpc-pipe-round-trip ()
  "Over real pipes: request, response, notification, agent request, stderr."
  (let* ((notes nil) (stderr nil) (exited nil)
         (rpc (emagent-acp-rpc-start
               :command (emagent-test-fake-agent-command "rpc-round-trip")
               :notification-handler (lambda (_r m p) (push (cons m p) notes))
               :request-handler (lambda (_r _id method _p reply)
                                  (funcall reply :result (list :echo method)))
               :stderr-function (lambda (line) (push line stderr))
               :exit-handler (lambda (_r event) (setq exited event)))))
    (unwind-protect
        (progn
          (should (equal (emagent-acp-rpc-request-sync rpc "initialize" '(:protocolVersion 1) 10)
                         '(:protocolVersion 1)))
          (should (emagent-test-wait (lambda () (and exited stderr))))
          (should (equal (reverse notes) '(("hello" :n 1))))
          (should (member "fake stderr line" stderr))
          (should (string-match-p "finished" exited)))
      (emagent-acp-rpc-shutdown rpc))))

(ert-deftest emagent-acp-rpc-pipe-exit-fails-pending ()
  "Over real pipes: an agent exit fails the request in flight."
  (let* ((rpc (emagent-acp-rpc-start
               :command (emagent-test-fake-agent-command "rpc-exit"))))
    (unwind-protect
        (should (equal (plist-get
                        (cadr (should-error
                               (emagent-acp-rpc-request-sync rpc "initialize" nil 10)
                               :type 'emagent-acp-rpc-error))
                        :code)
                       -32603))
      (emagent-acp-rpc-shutdown rpc))))

(ert-deftest emagent-acp-rpc-environment-function ()
  "ENVIRONMENT may be a function; it runs when the agent starts."
  (let* ((called nil) (lines nil)
         (rpc (emagent-acp-rpc-start
               :command (list "sh" "-c"
                              "printf 'EMAGENT_ENV_TEST=%s\\n' \"$EMAGENT_ENV_TEST\" >&2")
               :directory temporary-file-directory
               :environment (lambda ()
                              (setq called t)
                              '("EMAGENT_ENV_TEST=inline"))
               :stderr-function (lambda (line) (push line lines)))))
    (unwind-protect
        (progn
          (should (emagent-test-wait
                   (lambda () (member "EMAGENT_ENV_TEST=inline" lines))))
          (should called))
      (emagent-acp-rpc-shutdown rpc))))

;;;; Attaching to a process someone else started

(ert-deftest emagent-acp-rpc-attach-speaks-over-the-process ()
  "An attached peer reads and writes the process the caller owns."
  (let* ((seen nil)
         (process (make-process
                   :name "emagent-attach-test"
                   :command (emagent-test-fake-agent-command "rpc-attach")
                   :connection-type 'pipe
                   :coding 'utf-8-unix :noquery t))
         (rpc (emagent-acp-rpc-attach
               :process process
               :request-handler (lambda (_r _id _m _p reply)
                                  (funcall reply :result (list :echo "ok")))
               :notification-handler (lambda (_r m p) (push (cons m p) seen)))))
    (unwind-protect
        (progn
          ;; The filter belongs to the caller, so the caller feeds what it reads.
          (set-process-filter process
                              (lambda (_p text) (emagent-acp-rpc-feed rpc text)))
          (process-send-string
           process "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}\n")
          ;; The agent answered our request and sent one of its own.
          (should (emagent-test-wait (lambda () (assoc "hello" seen))))
          ;; Shutdown ends the channel but leaves the caller's process alone.
          (emagent-acp-rpc-shutdown rpc)
          (should-not (emagent-acp-rpc-live-p rpc))
          (should (process-live-p process)))
      (when (process-live-p process) (delete-process process)))))

(provide 'emagent-acp-rpc-test)

;;; emagent-acp-rpc-test.el ends here
