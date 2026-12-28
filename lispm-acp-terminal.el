;;; lispm-acp-terminal.el --- Scoped client-side terminal manager for ACP -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-acp
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: processes, tools
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Implements ACP client-hosted terminal RPCs (`terminal/create',
;; `terminal/output', `terminal/wait_for_exit', `terminal/kill', and
;; `terminal/release') scoped to a session working directory.
;;
;; All child processes run asynchronously via `make-process'; output is
;; retained in a bounded string buffer (`outputByteLimit'), and
;; `terminal/wait_for_exit' settles via callbacks without blocking Emacs.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-acp)

(defvar lispm-acp-terminal-default-byte-limit (* 512 1024)
  "Default maximum bytes retained per ACP client-hosted terminal.")

(cl-defstruct (lispm-acp-terminal-entry (:constructor lispm-acp-terminal-entry--make))
  "Runtime state of one ACP client-hosted terminal subprocess."
  id
  process
  (output "")
  (truncated nil)
  (byte-limit (* 512 1024))
  (exited nil)
  (exit-code nil)
  (signal-name nil)
  (waiters nil))

(cl-defstruct (lispm-acp-terminal-manager (:constructor lispm-acp-terminal-manager--make))
  "Directory-scoped registry of live ACP client-hosted terminals."
  directory
  scope-predicate
  (next-id 1)
  (entries (make-hash-table :test #'equal)))

;;;; Semantic predicates & pure helpers

(defun lispm-acp-terminal-entry-live-p (entry)
  "Return non-nil when terminal ENTRY's subprocess is still running."
  (and (lispm-acp-terminal-entry-p entry)
       (not (lispm-acp-terminal-entry-exited entry))
       (let ((proc (lispm-acp-terminal-entry-process entry)))
         (and (processp proc) (process-live-p proc)))))

(defun lispm-acp-terminal--truncate-output (text limit)
  "Keep at most the trailing LIMIT bytes of TEXT on a UTF-8 boundary.
Return a cons `(KEPT-TEXT . TRUNCATED-P)'."
  (if (and (integerp limit) (> limit 0) (> (string-bytes text) limit))
      (let* ((raw (encode-coding-string text 'utf-8))
             (sliced (substring raw (- (length raw) limit)))
             (len (length sliced))
             (idx 0))
        ;; Skip any leading UTF-8 continuation bytes (0x80..0xBF).
        (while (and (< idx len)
                    (<= #x80 (aref sliced idx))
                    (<= (aref sliced idx) #xbf))
          (setq idx (1+ idx)))
        (cons (decode-coding-string (if (> idx 0) (substring sliced idx) sliced) 'utf-8) t))
    (cons text nil)))

(defun lispm-acp-terminal--exit-status-alist (entry)
  "Build an ACP `exitStatus' alist from exited terminal ENTRY, or nil."
  (when (lispm-acp-terminal-entry-exited entry)
    (let ((code (lispm-acp-terminal-entry-exit-code entry))
          (sig (lispm-acp-terminal-entry-signal-name entry)))
      (append (when (integerp code) `((exitCode . ,code)))
              (when (stringp sig) `((signal . ,sig)))))))

(defun lispm-acp-terminal--env-overrides (env-list)
  "Convert ACP `env' parameter list ENV-LIST into `process-environment' entries."
  (delq nil
        (mapcar (lambda (item)
                  (let ((name (plist-get item :name))
                        (val (plist-get item :value)))
                    (when (and (stringp name) (not (string-empty-p name)))
                      (format "%s=%s" name (or val "")))))
                env-list)))

(defun lispm-acp-terminal--resolve-cwd (manager raw-cwd)
  "Resolve RAW-CWD against MANAGER's root directory and verify scope."
  (let* ((root (file-name-as-directory
                (expand-file-name (lispm-acp-terminal-manager-directory manager))))
         (target (if (and (stringp raw-cwd) (not (string-blank-p raw-cwd)))
                     (file-name-as-directory (expand-file-name raw-cwd root))
                   root))
         (pred (lispm-acp-terminal-manager-scope-predicate manager))
         (allowed (if pred
                      (funcall pred root target)
                    (or (equal (file-truename root) (file-truename target))
                        (file-in-directory-p (file-truename target)
                                             (file-truename root))))))
    (unless allowed
      (signal 'lispm-acp-protocol-error
              (list (format "Terminal cwd is outside session directory: %s" raw-cwd))))
    (unless (file-directory-p target)
      (signal 'lispm-acp-protocol-error
              (list (format "Terminal cwd does not exist: %s" target))))
    target))

;;;; Subprocess effects

(defun lispm-acp-terminal--append-output (entry chunk)
  "Append CHUNK to terminal ENTRY while enforcing its byte limit."
  (let* ((combined (concat (lispm-acp-terminal-entry-output entry) chunk))
         (res (lispm-acp-terminal--truncate-output
               combined (lispm-acp-terminal-entry-byte-limit entry))))
    (setf (lispm-acp-terminal-entry-output entry) (car res))
    (when (cdr res)
      (setf (lispm-acp-terminal-entry-truncated entry) t))))

(defun lispm-acp-terminal--settle-exit (entry proc)
  "Record exit status on ENTRY from PROC and notify queued waiters."
  (unless (lispm-acp-terminal-entry-exited entry)
    (let ((status (process-status proc))
          (code (process-exit-status proc)))
      (setf (lispm-acp-terminal-entry-exited entry) t)
      (if (eq status 'signal)
          (setf (lispm-acp-terminal-entry-signal-name entry) (format "SIG%d" code))
        (setf (lispm-acp-terminal-entry-exit-code entry) code)))
    (let ((waiters (nreverse (lispm-acp-terminal-entry-waiters entry)))
          (payload (lispm-acp-terminal--exit-status-alist entry)))
      (setf (lispm-acp-terminal-entry-waiters entry) nil)
      (dolist (respond waiters)
        (with-demoted-errors "lispm-acp terminal waiter: %S"
          (funcall respond payload))))))

(defun lispm-acp-terminal--fail-waiters (entry reason)
  "Reject any pending `wait_for_exit' waiters on ENTRY with REASON."
  (when-let* ((waiters (nreverse (lispm-acp-terminal-entry-waiters entry))))
    (setf (lispm-acp-terminal-entry-waiters entry) nil)
    (let ((err `((code . -32000) (message . ,reason))))
      (dolist (respond waiters)
        (with-demoted-errors "lispm-acp terminal waiter error: %S"
          (funcall respond nil err))))))

(defun lispm-acp-terminal--create (manager params)
  "Create a new scoped terminal in MANAGER from ACP PARAMS."
  (let* ((command (plist-get params :command))
         (has-args (plist-member params :args))
         (args (plist-get params :args))
         (cwd (lispm-acp-terminal--resolve-cwd manager (plist-get params :cwd)))
         (env-overrides (lispm-acp-terminal--env-overrides (plist-get params :env)))
         (limit (or (plist-get params :outputByteLimit)
                    lispm-acp-terminal-default-byte-limit))
         (id (format "term-%d" (lispm-acp-terminal-manager-next-id manager)))
         (entry (lispm-acp-terminal-entry--make :id id :byte-limit limit)))
    (unless (and (stringp command) (not (string-blank-p command)))
      (signal 'lispm-acp-protocol-error (list "Missing command in terminal/create")))
    (setf (lispm-acp-terminal-manager-next-id manager)
          (1+ (lispm-acp-terminal-manager-next-id manager)))
    (let* ((default-directory cwd)
           (process-environment (if env-overrides
                                    (append env-overrides process-environment)
                                  process-environment))
           (argv (if has-args
                     (cons command (mapcar (lambda (a) (format "%s" a)) args))
                   (list shell-file-name shell-command-switch command)))
           (proc (make-process
                  :name (format "lispm-acp-term:%s" id)
                  :buffer nil
                  :command argv
                  :connection-type 'pipe
                  :coding 'utf-8-unix
                  :noquery t
                  :filter (lambda (_p chunk)
                            (lispm-acp-terminal--append-output entry chunk))
                  :sentinel (lambda (p _event)
                              (unless (process-live-p p)
                                (lispm-acp-terminal--settle-exit entry p))))))
      (setf (lispm-acp-terminal-entry-process entry) proc)
      (puthash id entry (lispm-acp-terminal-manager-entries manager))
      `((terminalId . ,id)))))

(defun lispm-acp-terminal--lookup (manager params)
  "Look up terminal entry in MANAGER by `:terminalId' in PARAMS."
  (let ((id (plist-get params :terminalId)))
    (or (and (stringp id) (gethash id (lispm-acp-terminal-manager-entries manager)))
        (error "Unknown terminalId: %s" id))))

;;;; Public API

(defun lispm-acp-terminal-manager-create (directory &optional scope-predicate)
  "Create a `lispm-acp-terminal-manager' rooted at DIRECTORY.
Optional SCOPE-PREDICATE receives `(ROOT TARGET)' and returns non-nil
when TARGET lies inside ROOT."
  (lispm-acp-terminal-manager--make
   :directory (file-name-as-directory (expand-file-name directory))
   :scope-predicate scope-predicate))

(defun lispm-acp-terminal-handle (manager method params respond)
  "Handle ACP terminal RPC METHOD with PARAMS on MANAGER via RESPOND.
RESPOND accepts `(RESULT &optional ERROR-ALIST)'."
  (pcase method
    ("terminal/create"
     (funcall respond (lispm-acp-terminal--create manager params)))
    ("terminal/output"
     (let* ((entry (lispm-acp-terminal--lookup manager params))
            (exit-status (lispm-acp-terminal--exit-status-alist entry)))
       (funcall respond
                (append `((output . ,(lispm-acp-terminal-entry-output entry))
                          (truncated . ,(if (lispm-acp-terminal-entry-truncated entry)
                                            t
                                          :false)))
                        (when exit-status
                          `((exitStatus . ,exit-status)))))))
    ("terminal/wait_for_exit"
     (let ((entry (lispm-acp-terminal--lookup manager params)))
       (if (lispm-acp-terminal-entry-exited entry)
           (funcall respond (lispm-acp-terminal--exit-status-alist entry))
         (push respond (lispm-acp-terminal-entry-waiters entry)))))
    ("terminal/kill"
     (let ((entry (lispm-acp-terminal--lookup manager params)))
       (when (lispm-acp-terminal-entry-live-p entry)
         (delete-process (lispm-acp-terminal-entry-process entry)))
       (funcall respond (make-hash-table))))
    ("terminal/release"
     (let* ((entry (lispm-acp-terminal--lookup manager params))
            (id (lispm-acp-terminal-entry-id entry)))
       (lispm-acp-terminal--fail-waiters entry "Terminal released")
       (when (lispm-acp-terminal-entry-live-p entry)
         (delete-process (lispm-acp-terminal-entry-process entry)))
       (remhash id (lispm-acp-terminal-manager-entries manager))
       (funcall respond (make-hash-table))))
    (_
     (funcall respond nil
              `((code . -32601)
                (message . ,(format "Unsupported terminal method: %s" method)))))))

(defun lispm-acp-terminal-cleanup (manager)
  "Kill and release all live terminals owned by MANAGER."
  (when (lispm-acp-terminal-manager-p manager)
    (let ((entries (lispm-acp-terminal-manager-entries manager)))
      (maphash (lambda (_id entry)
                 (lispm-acp-terminal--fail-waiters entry "ACP session closed")
                 (when (lispm-acp-terminal-entry-live-p entry)
                   (delete-process (lispm-acp-terminal-entry-process entry))))
               entries)
      (clrhash entries))))

(provide 'lispm-acp-terminal)
;;; lispm-acp-terminal.el ends here
