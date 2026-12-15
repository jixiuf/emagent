;;; emagent-acp-path.el --- Path and remote process helpers for emagent-acp-client -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Path helpers for connections to an agent on a TRAMP host.
;;
;; An ACP agent sees the file system of the host where it runs.  Emacs
;; sees a remote file as /ssh:user@host:/path.  This file converts
;; between the two views:
;;
;;   Emacs file name  --`emagent-acp-path-agent'-->  agent path
;;   agent path       --`emagent-acp-path-emacs'-->  Emacs file name
;;
;; The Emacs file name is canonical inside emagent: sessions, views,
;; the chat buffer and tool call locations keep the TRAMP prefix, so
;; `find-file' and every other Emacs command works on them.  Only the
;; protocol boundary translates.
;;
;; The functions are pure string operations, so they are also safe in
;; the process filter and the timer that renders.
;;
;; `emagent-acp-path--kill-remote' sends a signal to a process on the
;; remote host.  TRAMP has no `signal-process' for a remote pid; a
;; `kill' run with `process-file' in the remote directory does it.

;;; Code:

(require 'cl-lib)

(defun emagent-acp-path-remote (path)
  "Return the TRAMP prefix of PATH, or nil when PATH is local."
  (and (stringp path) (file-remote-p path)))

(defun emagent-acp-path-agent (remote path)
  "Return PATH as an agent on the host of REMOTE sees it.
PATH is an Emacs file name.  When PATH belongs to REMOTE, remove the
TRAMP prefix; otherwise return PATH unchanged."
  (if (and remote (stringp path) (string-prefix-p remote path))
      (file-local-name path)
    path))

(defun emagent-acp-path-emacs (remote path)
  "Return PATH as an Emacs file name on the host of REMOTE.
REMOTE is the TRAMP prefix of the connection, or nil for a local
connection.  An absolute agent path gets the prefix.  A path that
already has a TRAMP prefix, or a relative path, is returned as is."
  (cond
   ((or (null remote) (not (stringp path))) path)
   ((or (string-prefix-p remote path) (file-remote-p path)) path)
   ((file-name-absolute-p path) (concat remote path))
   (t path)))

(defun emagent-acp-path-on-host-p (remote path)
  "Return non-nil when the Emacs file name PATH is on the host of REMOTE.
A local connection (REMOTE nil) has every path on its host."
  (or (null remote)
      (and (stringp path)
           (string-prefix-p remote (expand-file-name path)))))

(defun emagent-acp-path--uri-safe-p (byte)
  "Return non-nil when BYTE is safe unencoded in a URI path."
  (or (and (>= byte ?A) (<= byte ?Z))
      (and (>= byte ?a) (<= byte ?z))
      (and (>= byte ?0) (<= byte ?9))
      (memq byte '(?/ ?- ?. ?_ ?~))))

(defun emagent-acp-path-percent-encode (path)
  "Percent-encode the UTF-8 bytes of PATH for a file: URI.
Slash and the URI unreserved characters stay as they are."
  (let ((bytes (encode-coding-string path 'utf-8)))
    (mapconcat (lambda (byte)
                 (if (emagent-acp-path--uri-safe-p byte)
                     (char-to-string byte)
                   (format "%%%02X" byte)))
               (string-to-list bytes) "")))

(defun emagent-acp-path-file-uri (remote path)
  "Return a file: URI for PATH as seen on the host of REMOTE.
PATH is an Emacs file name.  When PATH belongs to REMOTE, the TRAMP
prefix is removed first.  A local PATH for a remote connection keeps
its name: callers use that only for content that travels inline."
  (let ((local (if (and remote (stringp path) (string-prefix-p remote path))
                   (file-local-name path)
                 (if remote path (expand-file-name path)))))
    (concat "file://" (emagent-acp-path-percent-encode local))))

(defun emagent-acp-path--signal-name (signal)
  "Return the kill signal name for the Lisp SIGNAL symbol."
  (pcase signal
    ('SIGKILL "KILL")
    ('SIGTERM "TERM")
    (_ "TERM")))

(defun emagent-acp-path--kill-remote (directory pid signal)
  "Send SIGNAL to the remote process PID on the host of DIRECTORY.
DIRECTORY is the remote directory that names the TRAMP connection.
Return non-nil when the kill command succeeded."
  (when (and (stringp directory) (integerp pid) (file-remote-p directory))
    (condition-case nil
        (let ((default-directory (file-name-as-directory directory)))
          (zerop (process-file "kill" nil nil nil
                               (format "-%s" (emagent-acp-path--signal-name signal))
                               (format "-%d" pid))))
      (error nil))))

(provide 'emagent-acp-path)

;;; emagent-acp-path.el ends here
