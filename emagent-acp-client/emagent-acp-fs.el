;;; emagent-acp-fs.el --- fs/* provider for emagent-acp-client -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; The client side of `fs/read_text_file' and `fs/write_text_file'.
;;
;; Reads come from the buffer that visits the file when there is one,
;; so the agent sees unsaved edits.  Writes go through that buffer
;; and save it, so undo and auto-revert work; otherwise they write
;; the file.
;;
;; Every path is checked against the roots of the session (its cwd and
;; additional directories).  A path outside the roots, or a sensitive
;; path inside them, needs approval from `emagent-acp-fs-confirm-function'.
;;
;; Install with:
;;
;;   (emagent-acp-connect ... :request-handlers (emagent-acp-fs-handlers))

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emagent-acp-json)
(require 'emagent-acp-path)
(require 'emagent-acp-rpc)
(require 'emagent-acp-session)

(defcustom emagent-acp-fs-sensitive-regexps
  '("/\\.git/" "/\\.dir-locals\\(-2\\)?\\.el\\'" "/\\.envrc\\'" "/\\.env\\'"
    "/\\.mcp\\.json\\'" "/\\.vscode/" "/\\.idea/" "/AGENTS\\.md\\'"
    "/\\.[a-z]+/settings[^/]*\\.json\\'")
  "Regexps for paths that control execution or approval.
A write to a matching path asks for approval first, as the ACP
security notes recommend.  The match is on the absolute path."
  :type '(repeat regexp)
  :group 'emagent-acp)

(defcustom emagent-acp-fs-confirm-function #'emagent-acp-fs-yes-or-no
  "Function that approves a risky file operation.
It is called with OPERATION (`read' or `write'), the absolute PATH,
and REASON (`outside-roots' or `sensitive').  Return non-nil to
allow.  It may block; it runs from a timer, not the process filter."
  :type 'function
  :group 'emagent-acp)

(defcustom emagent-acp-fs-max-read-bytes (* 8 1024 1024)
  "Largest file in bytes that `fs/read_text_file' returns."
  :type 'integer
  :group 'emagent-acp)

(defun emagent-acp-fs-yes-or-no (operation path reason)
  "Ask the user to allow OPERATION on PATH for REASON."
  (yes-or-no-p (format "Agent wants to %s %s (%s).  Allow? "
                       operation (abbreviate-file-name path)
                       (if (eq reason 'outside-roots)
                           "outside the session roots"
                         "a file that controls execution"))))

(defun emagent-acp-fs--true-name (path)
  "Return the true name of PATH, or an expanded PATH on an error."
  (or (ignore-errors (file-truename path))
      (and (stringp path) (expand-file-name path))))

(defun emagent-acp-fs-inside-roots-p (path roots &optional truename)
  "Return non-nil when the absolute PATH is inside one of ROOTS.
Symbolic links are resolved on both sides, so a link cannot leave
the roots.  TRUENAME, when non-nil, is the resolved PATH."
  (let ((true (or truename (emagent-acp-fs--true-name path))))
    (seq-some (lambda (root)
                (let ((root (file-name-as-directory
                             (emagent-acp-fs--true-name root))))
                  (or (string-prefix-p root true)
                      (equal (file-name-as-directory true) root))))
              roots)))

(defun emagent-acp-fs--inside-true-roots-p (true true-roots)
  "Return non-nil when TRUE is inside one of TRUE-ROOTS."
  (seq-some (lambda (root)
              (or (string-prefix-p root true)
                  (equal (file-name-as-directory true) root)))
            true-roots))

(defun emagent-acp-fs--true-roots (session)
  "Return the true names of the roots of SESSION, cached in SESSION."
  (let ((roots (emagent-acp-session-roots session))
        (cache (emagent-acp-session-roots-cache session)))
    (if (and cache (equal (car cache) roots))
        (cdr cache)
      (let ((true (mapcar (lambda (root)
                            (file-name-as-directory
                             (emagent-acp-fs--true-name root)))
                          roots)))
        (setf (emagent-acp-session-roots-cache session) (cons roots true))
        true))))

(defun emagent-acp-fs-sensitive-p (path &optional truename)
  "Return non-nil when PATH matches `emagent-acp-fs-sensitive-regexps'.
The match ignores case, because many file systems do, and it tests
both the expanded PATH and its true name, so neither \"..\" nor a
symbolic link can hide a sensitive target.  TRUENAME, when non-nil,
is the resolved PATH."
  (let ((case-fold-search t)
        (names (delete-dups (list path (expand-file-name path)
                                  (or truename (emagent-acp-fs--true-name path))))))
    (seq-some (lambda (name)
                (seq-some (lambda (regexp) (string-match-p regexp name))
                          emagent-acp-fs-sensitive-regexps))
              names)))

(defun emagent-acp-fs-check (session operation path)
  "Check that SESSION may OPERATION the file PATH.
Return nil when allowed, or an error plist."
  (cond
   ((not (and (stringp path) (file-name-absolute-p path)))
    (emagent-acp-rpc-error emagent-acp-rpc-error-invalid-params
                           "Path must be absolute"))
   (t
    (let ((true (emagent-acp-fs--true-name path)))
      (cond
       ((and (not (emagent-acp-fs--inside-true-roots-p
                   true (emagent-acp-fs--true-roots session)))
             (not (funcall emagent-acp-fs-confirm-function operation path
                           'outside-roots)))
        (emagent-acp-rpc-error emagent-acp-rpc-error-invalid-params
                               "Path is outside the session roots"))
       ((and (eq operation 'write)
             (emagent-acp-fs-sensitive-p path true)
             (not (funcall emagent-acp-fs-confirm-function operation path
                           'sensitive)))
        (emagent-acp-rpc-error emagent-acp-rpc-error-invalid-params
                               "Write rejected by the user")))))))

(defun emagent-acp-fs--lines (text line limit)
  "Return LIMIT lines of TEXT from the 1-based LINE.
A nil LINE or LIMIT means from the start or to the end."
  (if (and (null line) (null limit))
      text
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (forward-line (1- (max 1 (or line 1))))
      (let ((start (point)))
        (if limit (forward-line (max 0 limit)) (goto-char (point-max)))
        (buffer-substring-no-properties start (point))))))

(defun emagent-acp-fs-read (session params)
  "Serve `fs/read_text_file' PARAMS for SESSION.
Return (:result RESULT) or (:error ERROR)."
  (let* ((path (emagent-acp-path-emacs
                (emagent-acp-session-remote session)
                (plist-get params :path)))
         (line (emagent-acp-json-value (plist-get params :line)))
         (limit (emagent-acp-json-value (plist-get params :limit)))
         (denied (emagent-acp-fs-check session 'read path))
         (buffer (and (not denied) (find-buffer-visiting path))))
    (cond
     (denied (list :error denied))
     (buffer
      (list :result
            (list :content
                  (emagent-acp-fs--lines
                   (with-current-buffer buffer
                     (save-restriction
                       (widen)
                       (buffer-substring-no-properties (point-min) (point-max))))
                   line limit))))
     ((not (file-regular-p path))
      (list :error (emagent-acp-rpc-error emagent-acp-rpc-error-not-found
                                          "File not found" (list :path path))))
     ((> (file-attribute-size (file-attributes path)) emagent-acp-fs-max-read-bytes)
      (list :error (emagent-acp-rpc-error emagent-acp-rpc-error-invalid-params
                                          "File is too large")))
     (t
      (list :result
            (list :content
                  (emagent-acp-fs--lines
                   (with-temp-buffer
                     (let ((coding-system-for-read 'utf-8))
                       (insert-file-contents path))
                     (buffer-string))
                   line limit)))))))

(defun emagent-acp-fs-write (session params)
  "Serve `fs/write_text_file' PARAMS for SESSION.
Return (:result RESULT) or (:error ERROR)."
  (let* ((path (emagent-acp-path-emacs
                (emagent-acp-session-remote session)
                (plist-get params :path)))
         (content (plist-get params :content))
         (denied (or (emagent-acp-fs-check session 'write path)
                     (unless (stringp content)
                       (emagent-acp-rpc-error emagent-acp-rpc-error-invalid-params
                                              "Content must be a string")))))
    (if denied
        (list :error denied)
      (let ((buffer (find-buffer-visiting path)))
        (if buffer
            (with-current-buffer buffer
              (save-restriction
                (widen)
                ;; Replace in place: keeps markers, undo and point roughly.
                (let ((inhibit-read-only t))
                  (replace-region-contents (point-min) (point-max)
                                           (lambda () content)))
                (save-buffer)))
          (make-directory (file-name-directory path) t)
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region content nil path nil 'silent))))
      (list :result nil))))

(defun emagent-acp-fs--session-or-reply (connection params reply)
  "Return the session of PARAMS on CONNECTION, or answer REPLY with -32002.
Shared by the fs and terminal providers."
  (or (gethash (plist-get params :sessionId) (emagent-acp-connection-sessions connection))
      (progn (funcall reply :error
                      (emagent-acp-rpc-error emagent-acp-rpc-error-not-found
                                             "Unknown session"
                                             (list :sessionId (plist-get params :sessionId))))
             nil)))

(defun emagent-acp-fs--handler (function)
  "Return a request handler that serves FUNCTION for a session."
  (lambda (connection _method params reply)
    (let ((session (emagent-acp-fs--session-or-reply connection params reply)))
      (when session
        (let ((answer (condition-case err
                          (funcall function session params)
                        (file-error
                         (list :error (emagent-acp-rpc-error
                                       emagent-acp-rpc-error-internal
                                       (error-message-string err)))))))
          (apply reply answer))))))

(declare-function emagent-acp-connection-sessions "emagent-acp-client")

(defun emagent-acp-fs-handlers ()
  "Return the request handlers plist for the fs provider."
  (list :fs-read (emagent-acp-fs--handler #'emagent-acp-fs-read)
        :fs-write (emagent-acp-fs--handler #'emagent-acp-fs-write)))

(provide 'emagent-acp-fs)

;;; emagent-acp-fs.el ends here
