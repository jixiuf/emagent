;;; emagent-acp-client-test.el --- Tests for emagent-acp-client -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Tests for the connection and session API, one for each client MUST
;; of docs/ACP-CLIENT.org section 9 (marked "MUST n"), the reducer, and
;; replays of the recorded agent probes.

;;; Code:

(require 'ert)
(require 'emagent-test-helpers)
(require 'emagent-acp-client)

;;;; Helpers

(defconst emagent-client-test--full-caps
  '(:loadSession t
    :promptCapabilities (:image t :embeddedContext t)
    :sessionCapabilities (:list nil :resume nil :close nil :delete nil
                          :additionalDirectories nil
                          :systemPrompt (:mode (:override nil))))
  "Agent capabilities with every optional feature.")

(cl-defun emagent-client-test-connect (&key (caps emagent-client-test--full-caps)
                                            permission request-handlers
                                            (version 1) auth-methods)
  "Return (CONNECTION . WIRE) after a scripted initialize.
CAPS, VERSION and AUTH-METHODS form the agent's reply.  PERMISSION
and REQUEST-HANDLERS go to `emagent-acp-connect'."
  (let* ((pair (emagent-test-rpc)) (rpc (car pair)) (wire (cdr pair))
         (connection (emagent-acp-connect
                      :rpc rpc :permission-handler permission
                      :request-handlers request-handlers)))
    (emagent-test-feed rpc (list :jsonrpc "2.0" :id 0
                                 :result (list :protocolVersion version
                                               :agentCapabilities caps
                                               :authMethods (or auth-methods []))))
    (cons connection wire)))

(defun emagent-client-test-rpc (connection)
  "Return the transport of CONNECTION."
  (emagent-acp-connection-rpc connection))

(defun emagent-client-test-session (connection wire &optional result)
  "Create a session on CONNECTION, answering on WIRE with RESULT."
  (let (session)
    (emagent-acp-session-new connection "/tmp/project/"
                             :on-success (lambda (s) (setq session s)))
    (emagent-test-feed (emagent-client-test-rpc connection)
                       (list :jsonrpc "2.0"
                             :id (plist-get (emagent-test-wire-last wire) :id)
                             :result (append (list :sessionId "s1") result)))
    session))

(defun emagent-client-test-update (connection update &optional session-id)
  "Feed a session/update with UPDATE for SESSION-ID to CONNECTION."
  (emagent-test-feed (emagent-client-test-rpc connection)
                     (list :jsonrpc "2.0" :method "session/update"
                           :params (list :sessionId (or session-id "s1")
                                         :update update))))

;;;; Initialize

(ert-deftest emagent-acp-client-initialize-first ()
  "MUST 1: initialize is the first message, with version 1."
  (let* ((pair (emagent-client-test-connect)) (wire (cdr pair))
         (first (car (emagent-test-wire-messages wire))))
    (should (equal (plist-get first :method) "initialize"))
    (should (equal (emagent-acp-json-get first :params :protocolVersion) 1))
    (should (eq (emagent-acp-connection-state (car pair)) 'ready))))

(ert-deftest emagent-acp-client-advertises-only-implemented ()
  "Rule 2 of the profile: only implemented capabilities, never _meta."
  (let* ((caps (emagent-acp-json-get
                (car (emagent-test-wire-messages (cdr (emagent-client-test-connect))))
                :params :clientCapabilities)))
    (should-not (plist-member caps :fs))
    (should-not (plist-member caps :terminal))
    (should-not (plist-member caps :_meta))
    (should (plist-member (plist-get (plist-get caps :session) :configOptions) :boolean)))
  (let ((caps (emagent-acp-client-capabilities
               (list :fs-read #'ignore :fs-write #'ignore :terminal #'ignore))))
    (should (equal (plist-get caps :fs) '(:readTextFile t :writeTextFile t)))
    (should (eq (plist-get caps :terminal) t))))

(ert-deftest emagent-acp-client-version-mismatch ()
  "MUST 2: an unsupported version fails the connection and closes it."
  (let* ((failure nil)
         (pair (emagent-test-rpc)) (rpc (car pair))
         (connection (emagent-acp-connect
                      :rpc rpc :on-error (lambda (_c e) (setq failure e)))))
    (emagent-test-feed rpc '(:jsonrpc "2.0" :id 0 :result (:protocolVersion 2)))
    (should (eq (emagent-acp-connection-state connection) 'failed))
    (should (string-match-p "version" (plist-get failure :message)))
    (should-not (emagent-acp-rpc-live-p rpc))))

(ert-deftest emagent-acp-client-error-comes-before-the-exit ()
  "A failed initialize reports the agent's error, not its shutdown.
Closing a failed connection runs the exit handler; when that ran
first, the caller heard \"Agent exited: shutdown\" and lost the
error that the agent had sent."
  (let* ((events nil)
         (pair (emagent-test-rpc)) (rpc (car pair))
         (connection (emagent-acp-connect
                      :rpc rpc
                      :on-error (lambda (_c err)
                                  (push (list 'error (plist-get err :message)) events)))))
    (setf (plist-get (emagent-acp-connection-handlers connection) :on-exit)
          (lambda (_c event) (push (list 'exit event) events)))
    (emagent-test-feed rpc '(:jsonrpc "2.0" :id 0
                                      :error (:code -32600 :message "no login")))
    (should (equal (nreverse events)
                   '((error "no login") (exit "shutdown"))))
    (should (eq (emagent-acp-connection-state connection) 'failed))
    (should-not (emagent-acp-rpc-live-p rpc))))

(ert-deftest emagent-acp-client-capability-lookup ()
  "Empty objects are present, null and false and absent are not."
  (let ((connection (car (emagent-client-test-connect
                          :caps '(:loadSession :false :a nil :b :null
                                  :sessionCapabilities (:list nil))))))
    (should-not (emagent-acp-agent-capability connection :loadSession))
    (should (emagent-acp-agent-capability connection :a))
    (should-not (emagent-acp-agent-capability connection :b))
    (should-not (emagent-acp-agent-capability connection :zzz))
    (should (emagent-acp-agent-capability connection :sessionCapabilities :list))
    (should-not (emagent-acp-agent-capability connection :sessionCapabilities :list :x))))

;;;; Capability gates

(ert-deftest emagent-acp-client-gated-methods ()
  "MUST 3: gated methods are not called without the capability."
  (let* ((pair (emagent-client-test-connect :caps nil))
         (connection (car pair)) (wire (cdr pair))
         (sent (length (emagent-test-wire-lines wire))))
    (should-error (emagent-acp-session-load connection "x" "/tmp") :type 'emagent-acp-unsupported)
    (should-error (emagent-acp-session-resume connection "x" "/tmp") :type 'emagent-acp-unsupported)
    (should-error (emagent-acp-session-list connection) :type 'emagent-acp-unsupported)
    (should-error (emagent-acp-session-delete connection "x") :type 'emagent-acp-unsupported)
    (should-error (emagent-acp-session-new connection "/tmp" :additional-directories '("/a"))
                  :type 'emagent-acp-unsupported)
    (should-error (emagent-acp-session-new connection "/tmp"
                                           :system-prompt '(:mode "append" :content []))
                  :type 'emagent-acp-unsupported)
    (should (= sent (length (emagent-test-wire-lines wire))))))

(ert-deftest emagent-acp-client-system-prompt-override-gate ()
  "Override needs its own capability; append does not."
  (let* ((connection (car (emagent-client-test-connect
                           :caps '(:sessionCapabilities (:systemPrompt nil))))))
    (should-error (emagent-acp-session-new connection "/tmp"
                                           :system-prompt '(:mode "override" :content []))
                  :type 'emagent-acp-unsupported)
    (emagent-acp-session-new connection "/tmp" :system-prompt '(:mode "append" :content []))))

(ert-deftest emagent-acp-client-prompt-block-gate ()
  "MUST 4: prompt blocks follow the prompt capabilities."
  (let* ((pair (emagent-client-test-connect :caps nil))
         (connection (car pair)) (wire (cdr pair))
         (session (emagent-client-test-session connection wire)))
    (should-error (emagent-acp-prompt session (list (emagent-acp-resource-block "file:///a" "x")))
                  :type 'emagent-acp-unsupported)
    (should (eq (emagent-acp-session-state session) 'idle))
    (should (equal (plist-get (emagent-acp-file-block connection "/tmp/a.txt" "x") :type)
                   "resource_link"))
    (emagent-acp-prompt session (list (emagent-acp-text-block "hi")
                                      (emagent-acp-resource-link-block "file:///a" "a")))
    (should (equal (plist-get (emagent-test-wire-last wire) :method) "session/prompt"))))

(ert-deftest emagent-acp-client-image-file-is-an-image-block ()
  "An image file is sent as image bytes when the agent accepts images."
  (let* ((file (make-temp-file "emagent-img" nil ".png"))
         (bytes (unibyte-string 137 80 78 71 0 255)))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'no-conversion))
            (write-region bytes nil file nil 'silent))
          (let* ((with (car (emagent-client-test-connect)))
                 (without (car (emagent-client-test-connect :caps '(:promptCapabilities (:embeddedContext t)))))
                 (block (emagent-acp-file-block with file nil)))
            (should (equal (plist-get block :type) "image"))
            (should (equal (plist-get block :mimeType) "image/png"))
            (should (equal (base64-decode-string (plist-get block :data)) bytes))
            (should (equal (plist-get block :uri) (concat "file://" file)))
            (should (emagent-acp-block-supported-p with block))
            (should (equal (plist-get (emagent-acp-file-block without file nil) :type)
                           "resource_link"))))
      (delete-file file))))

(ert-deftest emagent-acp-client-wire-is-one-line-per-message ()
  "MUST 5: every message is one line of JSON."
  (let* ((pair (emagent-client-test-connect)) (connection (car pair)) (wire (cdr pair))
         (session (emagent-client-test-session connection wire)))
    (emagent-acp-prompt session (list (emagent-acp-text-block "line 1\nline 2")))
    (dolist (line (emagent-test-wire-lines wire))
      (should (string-suffix-p "\n" line))
      (should-not (string-search "\n" (substring line 0 -1))))))

(ert-deftest emagent-acp-client-own-prompt-echo-is-dropped ()
  "A user_message_chunk repeating our prompt adds no second message."
  (let* ((pair (emagent-client-test-connect))
         (connection (car pair))
         (wire (cdr pair))
         (session (emagent-client-test-session connection wire))
         (changes nil))
    (emagent-acp-session-subscribe
     session (lambda (_session change) (push (plist-get change :type) changes)))
    (emagent-acp-prompt session (list (emagent-acp-text-block "hi there")))
    (setq changes nil)
    (emagent-client-test-update
     connection '(:sessionUpdate "user_message_chunk"
                  :content (:type "text" :text "hi ")) "s1")
    (emagent-client-test-update
     connection '(:sessionUpdate "user_message_chunk"
                  :content (:type "text" :text "there")) "s1")
    (should (null changes))
    (should (equal (mapcar #'emagent-acp-message-text
                           (emagent-acp-session-transcript session))
                   '("hi there")))
    (emagent-client-test-update
     connection '(:sessionUpdate "user_message_chunk"
                  :content (:type "text" :text "from another client")) "s1")
    (should (equal (mapcar #'emagent-acp-message-text
                           (emagent-acp-session-transcript session))
                   '("hi there" "from another client")))))

(ert-deftest emagent-acp-client-own-prompt-echo-ends-with-the-turn ()
  "After the turn ends, a repeated user message is shown again."
  (let* ((pair (emagent-client-test-connect))
         (connection (car pair))
         (wire (cdr pair))
         (session (emagent-client-test-session connection wire)))
    (emagent-acp-prompt session (list (emagent-acp-text-block "hi there")))
    (emagent-test-feed (emagent-client-test-rpc connection)
                       (list :jsonrpc "2.0"
                             :id (plist-get (emagent-test-wire-last wire) :id)
                             :result (list :stopReason "end_turn")))
    (emagent-client-test-update
     connection '(:sessionUpdate "user_message_chunk"
                  :content (:type "text" :text "hi there")) "s1")
    (should (equal (mapcar #'emagent-acp-message-text
                           (emagent-acp-session-transcript session))
                   '("hi there" "hi there")))))

;;;; Incoming requests

(ert-deftest emagent-acp-client-unknown-request ()
  "MUST 6: unknown and vendor methods get -32601; fs without a provider too."
  (let* ((pair (emagent-client-test-connect)) (connection (car pair)) (wire (cdr pair)))
    (dolist (method '("_vendor/x" "fs/read_text_file" "terminal/create" "elicitation/create"))
      (emagent-test-feed (emagent-client-test-rpc connection)
                         (list :jsonrpc "2.0" :id method :method method :params nil))
      (should (equal (emagent-test-wire-last wire)
                     (list :jsonrpc "2.0" :id method
                           :error (list :code -32601
                                        :message (concat "Method not found: " method))))))))

(ert-deftest emagent-acp-client-provider-gets-request ()
  "A provider answers its method."
  (let* ((pair (emagent-client-test-connect
                :request-handlers (list :fs-read (lambda (_c _m params reply)
                                                   (funcall reply :result
                                                            (list :content (plist-get params :path)))))))
         (wire (cdr pair)))
    (emagent-test-feed (emagent-client-test-rpc (car pair))
                       '(:jsonrpc "2.0" :id 5 :method "fs/read_text_file"
                                  :params (:sessionId "s1" :path "/p")))
    (should (equal (emagent-test-wire-last wire) '(:jsonrpc "2.0" :id 5 :result (:content "/p"))))))

;;;; Permissions and cancel

(defun emagent-client-test--permission (id)
  "Return a session/request_permission request with ID."
  (list :jsonrpc "2.0" :id id :method "session/request_permission"
        :params (list :sessionId "s1"
                      :toolCall (list :toolCallId "t1" :title "ls" :kind "execute")
                      :options [(:optionId "allow" :name "Allow" :kind "allow_once")
                                (:optionId "deny" :name "Deny" :kind "reject_once")])))

(ert-deftest emagent-acp-client-permission-selected ()
  "A permission is answered with the chosen option, once."
  (let* ((respond nil)
         (pair (emagent-client-test-connect
                :permission (lambda (_s _p r) (setq respond r))))
         (connection (car pair)) (wire (cdr pair))
         (session (emagent-client-test-session connection wire)))
    (emagent-test-feed (emagent-client-test-rpc connection) (emagent-client-test--permission 9))
    (should (emagent-acp-session-pending-permissions session))
    (should (equal (emagent-acp-tool-call-title (emagent-acp-session-tool-call session "t1")) "ls"))
    (funcall respond "allow")
    (funcall respond "deny")
    (should (equal (emagent-test-wire-last wire)
                   '(:jsonrpc "2.0" :id 9 :result (:outcome (:outcome "selected" :optionId "allow")))))
    (should-not (emagent-acp-session-pending-permissions session))))

(ert-deftest emagent-acp-client-permission-unknown-option-is-cancelled ()
  "An option id that the agent did not offer is never sent."
  (let* ((pair (emagent-client-test-connect :permission (lambda (_s _p r) (funcall r "yolo"))))
         (connection (car pair)) (wire (cdr pair)))
    (emagent-client-test-session connection wire)
    (emagent-test-feed (emagent-client-test-rpc connection) (emagent-client-test--permission 9))
    (should (equal (emagent-acp-json-get (emagent-test-wire-last wire) :result :outcome)
                   '(:outcome "cancelled")))))

(ert-deftest emagent-acp-client-permission-without-handler ()
  "Without a permission handler, requests are cancelled."
  (let* ((pair (emagent-client-test-connect)) (connection (car pair)) (wire (cdr pair)))
    (emagent-client-test-session connection wire)
    (emagent-test-feed (emagent-client-test-rpc connection) (emagent-client-test--permission 9))
    (should (equal (emagent-acp-json-get (emagent-test-wire-last wire) :result :outcome :outcome)
                   "cancelled"))))

(ert-deftest emagent-acp-client-permission-unknown-session ()
  "A permission for an unknown session gets -32002."
  (let* ((pair (emagent-client-test-connect)) (wire (cdr pair)))
    (emagent-test-feed (emagent-client-test-rpc (car pair)) (emagent-client-test--permission 9))
    (should (equal (emagent-acp-json-get (emagent-test-wire-last wire) :error :code) -32002))))

(ert-deftest emagent-acp-client-cancel ()
  "MUST 7, 8 and 9: cancel answers permissions, marks tools, ends cleanly."
  (let* ((pair (emagent-client-test-connect :permission #'ignore))
         (connection (car pair)) (wire (cdr pair))
         (session (emagent-client-test-session connection wire))
         (done nil) (failed nil))
    (emagent-acp-prompt session (list (emagent-acp-text-block "go"))
                        :on-done (lambda (_s reason) (setq done reason))
                        :on-error (lambda (&rest _) (setq failed t)))
    (let ((prompt-id (plist-get (emagent-test-wire-last wire) :id)))
      (emagent-client-test-update connection '(:sessionUpdate "tool_call" :toolCallId "t2"
                                                              :title "build" :status "in_progress"))
      (emagent-test-feed (emagent-client-test-rpc connection) (emagent-client-test--permission 9))
      (should (emagent-acp-cancel session))
      (let ((messages (emagent-test-wire-messages wire)))
        (should (member '(:jsonrpc "2.0" :method "session/cancel" :params (:sessionId "s1"))
                        messages))
        (should (member '(:jsonrpc "2.0" :id 9 :result (:outcome (:outcome "cancelled")))
                        messages)))
      (should (equal (emagent-acp-tool-call-status (emagent-acp-session-tool-call session "t2"))
                     "cancelled"))
      ;; A late update is still accepted.
      (emagent-client-test-update connection '(:sessionUpdate "tool_call_update" :toolCallId "t2"
                                                              :status "failed"))
      (should (equal (emagent-acp-tool-call-status (emagent-acp-session-tool-call session "t2"))
                     "failed"))
      (emagent-test-feed (emagent-client-test-rpc connection)
                         (list :jsonrpc "2.0" :id prompt-id :result '(:stopReason "cancelled"))))
    (should (equal done "cancelled"))
    (should-not failed)
    (should (eq (emagent-acp-session-state session) 'idle))))

(ert-deftest emagent-acp-client-prompt-turn ()
  "A prompt turn records the user message, the stop reason and usage."
  (let* ((pair (emagent-client-test-connect)) (connection (car pair)) (wire (cdr pair))
         (session (emagent-client-test-session connection wire))
         (done nil))
    (emagent-acp-prompt session (list (emagent-acp-text-block "hello"))
                        :on-done (lambda (_s reason) (setq done reason)))
    (should (eq (emagent-acp-session-state session) 'prompting))
    (should-error (emagent-acp-prompt session (list (emagent-acp-text-block "again"))))
    (emagent-client-test-update connection '(:sessionUpdate "agent_message_chunk"
                                                            :content (:type "text" :text "hi")))
    (emagent-test-feed (emagent-client-test-rpc connection)
                       (list :jsonrpc "2.0" :id (plist-get (emagent-test-wire-last wire) :id)
                             :result '(:stopReason "end_turn" :usage (:inputTokens 3))))
    (should (equal done "end_turn"))
    (should (equal (emagent-acp-session-turn-usage session) '(:inputTokens 3)))
    (should (equal (mapcar (lambda (m) (cons (emagent-acp-message-role m)
                                             (emagent-acp-message-text m)))
                           (emagent-acp-session-transcript session))
                   '((user . "hello") (agent . "hi"))))))

;;;; Config options

(defconst emagent-client-test--options
  [(:id "model" :name "Model" :type "select" :category "model" :currentValue "a"
    :options [(:value "a" :name "A")
              (:group "g" :name "G" :options [(:value "b" :name "B")])])
   (:id "fast" :name "Fast" :type "boolean" :currentValue :false)]
  "Config options for the tests.")

(ert-deftest emagent-acp-client-config-options ()
  "MUST 10: values come from the advertised options; the reply replaces all."
  (let* ((pair (emagent-client-test-connect)) (connection (car pair)) (wire (cdr pair))
         (session (emagent-client-test-session
                   connection wire (list :configOptions emagent-client-test--options))))
    (should (equal (mapcar (lambda (v) (plist-get v :value))
                           (emagent-acp-config-option-values
                            (emagent-acp-session-config-option session "model")))
                   '("a" "b")))
    (should-error (emagent-acp-set-config-option session "model" "zzz") :type 'args-out-of-range)
    (should-error (emagent-acp-set-config-option session "fast" "yes") :type 'wrong-type-argument)
    (should-error (emagent-acp-set-config-option session "nope" "a") :type 'emagent-acp-unsupported)
    (emagent-acp-set-config-option session "fast" t)
    (should (equal (plist-get (emagent-test-wire-last wire) :params)
                   '(:sessionId "s1" :configId "fast" :type "boolean" :value t)))
    (emagent-acp-set-config-option session "model" "b")
    (should (equal (plist-get (emagent-test-wire-last wire) :params)
                   '(:sessionId "s1" :configId "model" :value "b")))
    (emagent-test-feed (emagent-client-test-rpc connection)
                       (list :jsonrpc "2.0" :id (plist-get (emagent-test-wire-last wire) :id)
                             :result '(:configOptions [(:id "only" :type "boolean" :currentValue t)])))
    (should (equal (length (emagent-acp-session-config-options session)) 1))))

(ert-deftest emagent-acp-client-set-mode ()
  "The legacy mode API checks the advertised modes."
  (let* ((pair (emagent-client-test-connect)) (connection (car pair)) (wire (cdr pair))
         (session (emagent-client-test-session
                   connection wire
                   '(:modes (:currentModeId "a" :availableModes [(:id "a" :name "A") (:id "b" :name "B")])))))
    (should-error (emagent-acp-set-mode session "c") :type 'emagent-acp-unsupported)
    (emagent-acp-set-mode session "b")
    (emagent-test-feed (emagent-client-test-rpc connection)
                       (list :jsonrpc "2.0" :id (plist-get (emagent-test-wire-last wire) :id) :result nil))
    (should (equal (plist-get (emagent-acp-session-modes session) :currentModeId) "b"))))

;;;; Sessions

(ert-deftest emagent-acp-client-load-replays-into-session ()
  "Load creates the session first, so replayed updates land in it."
  (let* ((pair (emagent-client-test-connect)) (connection (car pair)) (wire (cdr pair))
         (changes nil) (loaded nil))
    (emagent-acp-session-load connection "old" "/tmp/p"
                              :on-subscribe (lambda (s)
                                              (emagent-acp-session-subscribe
                                               s (lambda (_s c) (push (plist-get c :type) changes))))
                              :on-success (lambda (s) (setq loaded s)))
    (let ((id (plist-get (emagent-test-wire-last wire) :id)))
      (emagent-client-test-update connection '(:sessionUpdate "user_message_chunk"
                                                              :content (:type "text" :text "q"))
                                  "old")
      (emagent-client-test-update connection '(:sessionUpdate "agent_message_chunk"
                                                              :content (:type "text" :text "a"))
                                  "old")
      (emagent-test-feed (emagent-client-test-rpc connection)
                         (list :jsonrpc "2.0" :id id :result nil)))
    (should loaded)
    (should (equal (reverse changes) '(message-new message-new state)))
    (should (equal (mapcar #'emagent-acp-message-text (emagent-acp-session-transcript loaded))
                   '("q" "a")))))

(ert-deftest emagent-acp-client-list-and-close ()
  "List returns plain lists; close uses session/close when supported."
  (let* ((pair (emagent-client-test-connect)) (connection (car pair)) (wire (cdr pair))
         (session (emagent-client-test-session connection wire))
         (listed nil) (closed nil))
    (emagent-acp-session-list connection :cwd "/tmp/p/"
                              :on-success (lambda (s c) (setq listed (list s c))))
    (should (equal (plist-get (emagent-test-wire-last wire) :params) '(:cwd "/tmp/p")))
    (emagent-test-feed (emagent-client-test-rpc connection)
                       (list :jsonrpc "2.0" :id (plist-get (emagent-test-wire-last wire) :id)
                             :result '(:sessions [(:sessionId "a" :cwd "/tmp/p")] :nextCursor :null)))
    (should (equal listed '(((:sessionId "a" :cwd "/tmp/p")) nil)))
    (emagent-acp-session-close session :on-done (lambda () (setq closed t)))
    (should (equal (plist-get (emagent-test-wire-last wire) :method) "session/close"))
    (emagent-test-feed (emagent-client-test-rpc connection)
                       (list :jsonrpc "2.0" :id (plist-get (emagent-test-wire-last wire) :id)
                             :error '(:code -32002 :message "gone")))
    (should closed)
    (should-not (emagent-acp-connection-session-list connection))))

(ert-deftest emagent-acp-client-close-with-delete ()
  "DELETE sends session/delete when advertised and forgets the session at once.
Pending permissions are cancelled first, as for a plain close, and
ON-DONE runs on the reply, an error included."
  (let* ((respond nil)
         (pair (emagent-client-test-connect
                :caps '(:sessionCapabilities (:close nil :delete nil))
                :permission (lambda (_s _p r) (setq respond r))))
         (connection (car pair)) (wire (cdr pair))
         (session (emagent-client-test-session connection wire))
         (done nil))
    (emagent-test-feed (emagent-client-test-rpc connection) (emagent-client-test--permission 9))
    (should (emagent-acp-session-pending-permissions session))
    (emagent-acp-session-close session :delete t :on-done (lambda () (setq done t)))
    (let ((sent (emagent-test-wire-last wire)))
      (should (equal (plist-get sent :method) "session/delete"))
      (should (equal (plist-get (plist-get sent :params) :sessionId) "s1"))
      (should (eq (emagent-acp-session-state session) 'closed))
      (should-not (emagent-acp-session-pending-permissions session))
      (should respond)
      (should-not (emagent-acp-connection-session-list connection))
      (should-not done)
      (emagent-test-feed (emagent-client-test-rpc connection)
                         (list :jsonrpc "2.0" :id (plist-get sent :id)
                               :error '(:code -32603 :message "no")))
      (should done))))

(ert-deftest emagent-acp-client-close-picks-one-method ()
  "Close sends the one teardown request the agent supports, or none.
DELETE prefers session/delete, then falls back to session/close.  A
second close sends nothing and only calls ON-DONE."
  (pcase-dolist (`(,caps ,delete ,expected)
                 '(((:close nil :delete nil) t "session/delete")
                   ((:close nil :delete nil) nil "session/close")
                   ((:close nil) t "session/close")
                   (nil t nil)))
    (let* ((pair (emagent-client-test-connect :caps (list :sessionCapabilities caps)))
           (connection (car pair)) (wire (cdr pair))
           (session (emagent-client-test-session connection wire))
           (count (length (emagent-test-wire-messages wire)))
           (done 0))
      (dotimes (_ 2)
        (emagent-acp-session-close session :delete delete :on-done (lambda () (cl-incf done))))
      (ert-info ((format "%S" (list caps delete)))
        (should (equal (mapcar (lambda (m) (plist-get m :method))
                               (nthcdr count (emagent-test-wire-messages wire)))
                       (and expected (list expected))))
        ;; The request, when sent, is still waiting for its reply.
        (should (= done (if expected 1 2)))
        (should (eq (emagent-acp-session-state session) 'closed))
        (should-not (emagent-acp-connection-session-list connection))))))

(ert-deftest emagent-acp-client-list-follows-next-cursor ()
  "MUST follow nextCursor until it is missing, including empty pages.
A page may list nothing and still carry a cursor, so the picker
must not stop after an empty first page."
  (let* ((pair (emagent-client-test-connect)) (connection (car pair)) (wire (cdr pair))
         (listed nil))
    (emagent-acp-session-list connection :cwd "/tmp/p"
                              :on-success (lambda (s c) (setq listed (list s c))))
    ;; Page 1: empty but paginated, like a discovery in progress.
    (emagent-test-feed (emagent-client-test-rpc connection)
                       (list :jsonrpc "2.0" :id (plist-get (emagent-test-wire-last wire) :id)
                             :result '(:sessions [] :nextCursor "c2")))
    (should (equal (plist-get (emagent-test-wire-last wire) :params)
                   '(:cwd "/tmp/p" :cursor "c2")))
    ;; Page 2: some sessions, still more to come.
    (emagent-test-feed (emagent-client-test-rpc connection)
                       (list :jsonrpc "2.0" :id (plist-get (emagent-test-wire-last wire) :id)
                             :result '(:sessions [(:sessionId "a")] :nextCursor "c3")))
    (should (equal (plist-get (emagent-test-wire-last wire) :params)
                   '(:cwd "/tmp/p" :cursor "c3")))
    ;; Page 3: the end, without a cursor.
    (emagent-test-feed (emagent-client-test-rpc connection)
                       (list :jsonrpc "2.0" :id (plist-get (emagent-test-wire-last wire) :id)
                             :result '(:sessions [(:sessionId "b")])))
    (should (equal listed '(((:sessionId "a") (:sessionId "b")) nil)))))

(ert-deftest emagent-acp-client-list-single-page-with-cursor ()
  "An explicit CURSOR asks for one page and the callbacks get it raw."
  (let* ((pair (emagent-client-test-connect)) (connection (car pair)) (wire (cdr pair))
         (listed nil))
    (emagent-acp-session-list connection :cwd "/tmp/p" :cursor "c2"
                              :on-success (lambda (s c) (setq listed (list s c))))
    (should (equal (plist-get (emagent-test-wire-last wire) :params)
                   '(:cwd "/tmp/p" :cursor "c2")))
    (emagent-test-feed (emagent-client-test-rpc connection)
                       (list :jsonrpc "2.0" :id (plist-get (emagent-test-wire-last wire) :id)
                             :result '(:sessions [(:sessionId "a")] :nextCursor "c3")))
    (should (equal listed '(((:sessionId "a")) "c3")))))

(ert-deftest emagent-acp-client-list-stops-at-the-page-limit ()
  "A cursor loop stops after `emagent-acp-session-list-page-limit' pages."
  (let* ((pair (emagent-client-test-connect)) (connection (car pair)) (wire (cdr pair))
         (listed nil)
         (emagent-acp-session-list-page-limit 3))
    (emagent-acp-session-list connection
                              :on-success (lambda (s c) (setq listed t)))
    (dotimes (_ 3)
      (emagent-test-feed (emagent-client-test-rpc connection)
                         (list :jsonrpc "2.0" :id (plist-get (emagent-test-wire-last wire) :id)
                               :result '(:sessions [] :nextCursor "again"))))
    (should listed)
    (should (equal (length (emagent-test-wire-messages wire)) 4))))

(ert-deftest emagent-acp-client-list-error-stops-the-pages ()
  "A failed page reports the error and sends no further requests."
  (let* ((pair (emagent-client-test-connect)) (connection (car pair)) (wire (cdr pair))
         (failure nil) (success nil))
    (emagent-acp-session-list connection
                              :on-success (lambda (&rest _) (setq success t))
                              :on-error (lambda (err) (setq failure err)))
    (emagent-test-feed (emagent-client-test-rpc connection)
                       (list :jsonrpc "2.0" :id (plist-get (emagent-test-wire-last wire) :id)
                             :error '(:code -32001 :message "unavailable")))
    (should (equal failure '(:code -32001 :message "unavailable")))
    (should-not success)
    (should (equal (length (emagent-test-wire-messages wire)) 2))))

(ert-deftest emagent-acp-client-new-session-params ()
  "session/new sends absolute paths and an empty mcpServers array."
  (let* ((pair (emagent-client-test-connect)) (connection (car pair)) (wire (cdr pair)))
    (emagent-acp-session-new connection "/tmp/p/" :additional-directories '("/tmp/q/"))
    (should (equal (emagent-acp-json-serialize (plist-get (emagent-test-wire-last wire) :params))
                   "{\"cwd\":\"/tmp/p\",\"mcpServers\":[],\"additionalDirectories\":[\"/tmp/q\"]}"))))

(ert-deftest emagent-acp-client-authenticate ()
  "Authenticate accepts only an advertised method."
  (let* ((pair (emagent-client-test-connect :auth-methods [(:id "key" :name "API key")]))
         (connection (car pair)) (wire (cdr pair)))
    (should-error (emagent-acp-authenticate connection "other") :type 'emagent-acp-unsupported)
    (emagent-acp-authenticate connection "key")
    (should (equal (plist-get (emagent-test-wire-last wire) :params) '(:methodId "key")))))

;;;; Multi-session

(ert-deftest emagent-acp-client-sessions-are-isolated ()
  "Updates for one session never change another; unknown ids are faults."
  (let* ((pair (emagent-client-test-connect)) (connection (car pair)) (wire (cdr pair))
         (a (emagent-client-test-session connection wire))
         (b nil))
    (emagent-acp-session-new connection "/tmp/other" :on-success (lambda (s) (setq b s)))
    (emagent-test-feed (emagent-client-test-rpc connection)
                       (list :jsonrpc "2.0" :id (plist-get (emagent-test-wire-last wire) :id)
                             :result '(:sessionId "s2")))
    (dotimes (i 3)
      (emagent-client-test-update connection
                                  (list :sessionUpdate "agent_message_chunk"
                                        :content (list :type "text" :text (format "a%d" i))) "s1")
      (emagent-client-test-update connection
                                  (list :sessionUpdate "agent_message_chunk"
                                        :content (list :type "text" :text (format "b%d" i))) "s2"))
    (emagent-client-test-update connection '(:sessionUpdate "agent_message_chunk"
                                                            :content (:type "text" :text "x"))
                                "nobody")
    (should (equal (mapcar #'emagent-acp-message-text (emagent-acp-session-transcript a)) '("a0a1a2")))
    (should (equal (mapcar #'emagent-acp-message-text (emagent-acp-session-transcript b)) '("b0b1b2")))
    (should (equal (emagent-acp-session-cwd b) "/tmp/other"))
    (should (= (emagent-acp-connection-violations connection) 1))))

(ert-deftest emagent-acp-client-exit-closes-sessions ()
  "When the agent exits, sessions close and permissions are cancelled."
  (let* ((exited nil) (respond nil)
         (pair (emagent-client-test-connect :permission (lambda (_s _p r) (setq respond r))))
         (connection (car pair)) (wire (cdr pair))
         (session (emagent-client-test-session connection wire)))
    (setf (plist-get (emagent-acp-connection-handlers connection) :on-exit)
          (lambda (_c e) (setq exited e)))
    (emagent-test-feed (emagent-client-test-rpc connection) (emagent-client-test--permission 9))
    (emagent-acp-rpc--closed (emagent-client-test-rpc connection) "killed")
    (should (equal exited "killed"))
    (should (eq (emagent-acp-session-state session) 'closed))
    (should-not (emagent-acp-session-pending-permissions session))
    (should respond)))

;;;; Reducer

(defun emagent-client-test--session ()
  "Return a bare session for reducer tests."
  (emagent-acp-session--make :id "s"))

(ert-deftest emagent-acp-session-message-grouping ()
  "Chunks group by role and messageId; a new id or role starts a message."
  (let ((s (emagent-client-test--session)))
    (dolist (u '((:sessionUpdate "agent_message_chunk" :content (:type "text" :text "a"))
                 (:sessionUpdate "agent_message_chunk" :content (:type "text" :text "b"))
                 (:sessionUpdate "agent_thought_chunk" :content (:type "text" :text "t"))
                 (:sessionUpdate "agent_message_chunk" :messageId "m2" :content (:type "text" :text "c"))
                 (:sessionUpdate "agent_message_chunk" :messageId "m3" :content (:type "text" :text "d"))
                 (:sessionUpdate "agent_message_chunk" :messageId "m3" :content (:type "image" :data "x"))))
      (emagent-acp-session-apply s u))
    (should (equal (mapcar (lambda (m) (list (emagent-acp-message-role m)
                                             (emagent-acp-message-text m)
                                             (length (emagent-acp-message-blocks m))))
                           (emagent-acp-session-transcript s))
                   '((agent "ab" 0) (thought "t" 0) (agent "c" 0) (agent "d" 1))))))

(ert-deftest emagent-acp-session-tool-call-patching ()
  "Tool call updates patch only the fields they carry."
  (let ((s (emagent-client-test--session)))
    (emagent-acp-session-apply s '(:sessionUpdate "tool_call" :toolCallId "t" :title "Terminal"
                                                  :rawInput nil :content [(:type "content")]))
    (let ((tool (emagent-acp-session-tool-call s "t")))
      (should (equal (emagent-acp-tool-call-status tool) "pending"))
      (emagent-acp-session-apply s '(:sessionUpdate "tool_call_update" :toolCallId "t"
                                                    :title "ls -la" :rawInput (:command "ls")))
      (emagent-acp-session-apply s '(:sessionUpdate "tool_call_update" :toolCallId "t"
                                                    :status "completed" :rawInput :null
                                                    :content [(:type "diff" :path "/a" :newText "x")]))
      (should (equal (emagent-acp-tool-call-title tool) "ls -la"))
      (should (equal (emagent-acp-tool-call-raw-input tool) '(:command "ls")))
      (should (equal (emagent-acp-tool-call-status tool) "completed"))
      (should (equal (emagent-acp-tool-call-content tool) [(:type "diff" :path "/a" :newText "x")])))
    ;; An update for an unknown id creates the entry.
    (emagent-acp-session-apply s '(:sessionUpdate "tool_call_update" :toolCallId "u" :status "failed"))
    (should (equal (emagent-acp-tool-call-status (emagent-acp-session-tool-call s "u")) "failed"))
    (should (= (length (emagent-acp-session-transcript s)) 2))))

(ert-deftest emagent-acp-session-state-updates ()
  "Plan, commands, config, info and usage updates replace their state."
  (let ((s (emagent-client-test--session)))
    (emagent-acp-session-apply s '(:sessionUpdate "plan" :entries [(:content "x" :priority "high" :status "pending")]))
    (emagent-acp-session-apply s '(:sessionUpdate "available_commands_update"
                                                  :availableCommands [(:name "review" :description "r")]))
    (emagent-acp-session-apply s '(:sessionUpdate "config_option_update" :configOptions []))
    (emagent-acp-session-apply s '(:sessionUpdate "session_info_update" :title "T"))
    (emagent-acp-session-apply s '(:sessionUpdate "session_info_update" :updatedAt "now"))
    (emagent-acp-session-apply s '(:sessionUpdate "usage_update" :used 5 :size 10 :cost :null))
    (should (= (length (emagent-acp-session-plan s)) 1))
    (should (= (length (emagent-acp-session-commands s)) 1))
    (should (equal (emagent-acp-session-config-options s) []))
    (should (equal (emagent-acp-session-title s) "T"))
    (should (equal (emagent-acp-session-updated-at s) "now"))
    (should (equal (emagent-acp-session-usage s) '(:used 5 :size 10 :cost nil)))
    (emagent-acp-session-apply s '(:sessionUpdate "session_info_update" :title :null))
    (should-not (emagent-acp-session-title s))))

(ert-deftest emagent-acp-session-ignores-unknown ()
  "Unknown variants and gated variants that we did not ask for are ignored."
  (let ((s (emagent-client-test--session)))
    (dolist (kind '("notice" "compaction_update" "subagent_update" "plan_removed" "x_future"))
      (should-not (emagent-acp-session-apply s (list :sessionUpdate kind :title "n"))))
    (should-not (emagent-acp-session-transcript s))))

;;;; Probe replays

(defun emagent-client-test--replay (file)
  "Reduce every session/update of the probe FILE into a fresh session.
Return the session."
  (let ((session (emagent-client-test--session)))
    (with-temp-buffer
      (insert-file-contents (expand-file-name (concat "../docs/probes/" file)
                                              emagent-test-dir))
      (goto-char (point-min))
      (while (not (eobp))
        (let ((message (emagent-acp-json-parse
                        (buffer-substring (point) (line-end-position)))))
          (when (equal (plist-get message :method) "session/update")
            (emagent-acp-session-apply session (emagent-acp-json-get message :params :update))))
        (forward-line 1)))
    session))

(defun emagent-client-test--tree-has-meta-p (value)
  "Return non-nil when VALUE contains the key `:_meta' anywhere."
  (cond ((vectorp value) (seq-some #'emagent-client-test--tree-has-meta-p value))
        ((and (consp value) (keywordp (car value)))
         (or (plist-member value :_meta)
             (cl-loop for (_k v) on value by #'cddr
                      thereis (emagent-client-test--tree-has-meta-p v))))
        (t nil)))

(ert-deftest emagent-acp-session-probe-replays ()
  "Every recorded agent turn reduces to a transcript with a finished tool."
  (dolist (probe '(("claude-prompt-turn.jsonl" . "completed")
                   ("codex-prompt-turn.jsonl" . "completed")
                   ("codex-exec-turn.jsonl" . "completed")
                   ("agy-prompt-turn.jsonl" . "failed")
                   ("agy-exec-turn.jsonl" . "completed")))
    (let* ((session (emagent-client-test--replay (car probe)))
           (entries (emagent-acp-session-transcript session))
           (tools (seq-filter #'emagent-acp-tool-call-p entries)))
      (should (= (length tools) 1))
      (should (equal (emagent-acp-tool-call-status (car tools)) (cdr probe)))
      (should (stringp (emagent-acp-tool-call-title (car tools))))
      (dolist (entry entries)
        (when (emagent-acp-message-p entry)
          (should (> (length (emagent-acp-message-text entry)) 0)))))))

(ert-deftest emagent-acp-session-model-has-no-meta ()
  "Profile rule 4: the canonical model never holds `_meta' at its top level."
  (dolist (file (directory-files (expand-file-name "../docs/probes" emagent-test-dir)
                                 nil "-turn\\.jsonl\\'"))
    (let ((session (emagent-client-test--replay file)))
      (dolist (tool (seq-filter #'emagent-acp-tool-call-p
                                (emagent-acp-session-transcript session)))
        ;; Only standard slots exist; the payloads inside them may carry
        ;; _meta, which no code reads.
        (should (emagent-acp-tool-call-id tool)))
      (should-not (emagent-client-test--tree-has-meta-p (emagent-acp-session-usage session))))))

;;;; Real pipes

(ert-deftest emagent-acp-client-pipe-full-turn ()
  "Over real pipes: initialize, new, prompt, permission, updates, stop."
  (let* ((ready nil) (session nil) (stop nil) (asked nil)
         (connection
          (emagent-acp-connect
           :command (emagent-test-fake-agent-command "client-turn")
           :permission-handler (lambda (_s params respond)
                                 (setq asked (plist-get params :options))
                                 (funcall respond "ok"))
           :on-ready (lambda (_c) (setq ready t)))))
    (unwind-protect
        (progn
          (should (emagent-test-wait (lambda () ready)))
          (emagent-acp-session-new connection temporary-file-directory
                                   :on-success (lambda (s) (setq session s)))
          (should (emagent-test-wait (lambda () session)))
          (should (emagent-acp-session-config-option session "model"))
          (emagent-acp-prompt session (list (emagent-acp-text-block "list files"))
                              :on-done (lambda (_s reason) (setq stop reason)))
          (should (emagent-test-wait (lambda () stop)))
          (should (equal stop "end_turn"))
          (should (= (length asked) 2))
          (should (equal (mapcar (lambda (e)
                                   (if (emagent-acp-message-p e)
                                       (emagent-acp-message-text e)
                                     (emagent-acp-tool-call-status e)))
                                 (emagent-acp-session-transcript session))
                         '("list files" "Let me check.\n" "completed" "Done."))))
      (emagent-acp-disconnect connection))))

(provide 'emagent-acp-client-test)

;;; emagent-acp-client-test.el ends here
