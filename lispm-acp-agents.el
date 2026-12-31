;;; lispm-acp-agents.el --- LispM agent backend for ACP harnesses -*- lexical-binding: t; -*-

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

;; Integrates `lispm-acp' (with `lispm-acp-terminal', `lispm-acp-adapters',
;; and `lispm-acp-store') into `lispm-agent' (`lispm-agents-define',
;; `lispm-agents-mcp', `lispm-agents-bridge', `lispm-job', and
;; `lispm-agents-status-functions').
;;
;; Runtime guarantees:
;;
;;   - `lispm-acp-agents-deliver' sends `session/prompt' immediately when
;;     ready or queues prompts in FIFO order while starting/busy;
;;   - `lispm-acp-agents-answer' collects streamed `agent_message_chunk'
;;     text in a bounded `lispm-chunk-collector' and invokes its callback
;;     once `session/prompt' settles;
;;   - in-flight prompts register with `lispm-job' so unified cancellation
;;     sends `session/cancel';
;;   - `session/request_permission' queues asynchronously without blocking
;;     the process filter and marks status `(:state blocked :kind permission)';
;;   - `fs/*' and `terminal/*' callbacks enforce the session's working
;;     directory boundary via `lispm-agents-context-visible-p';
;;   - session metadata persists across Emacs restarts via `lispm-acp-store'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-acp)
(require 'lispm-acp-terminal)
(require 'lispm-acp-adapters)
(require 'lispm-acp-store)
(require 'lispm-acp-ui)
(require 'lispm-agents-context)
(require 'lispm-core)
(require 'lispm-job)
(require 'lispm-agents-core)
(require 'lispm-agents-terminals)
(require 'lispm-agents)
(require 'lispm-agents-mcp)

;;;; Configuration

(defvar lispm-acp-agents-permission-function nil
  "Optional function deciding ACP `session/request_permission' requests.
Called with `(BUFFER PARAMS)'.  May return an explicit `optionId' string,
non-nil to approve using the default allow option, or nil to reject.
When nil, permission requests enqueue asynchronously and resolve via
`lispm-acp-agents-approve' or `lispm-acp-agents-deny'.")

(defvar lispm-acp-agents-render-interval 0.025
  "Seconds to coalesce streamed ACP text chunks before inserting into buffer.
When nil or non-positive, chunks are inserted immediately.")

(defvar lispm-acp-agents-max-reply-bytes (* 2 1024 1024)
  "Maximum characters retained by `lispm-chunk-collector' per ACP turn reply.")

(defvar lispm-acp-agents-prompt-timeout nil
  "Optional timeout in seconds for ACP `session/prompt' requests.")

(defcustom lispm-acp-agents-register-defaults-on-load t
  "When non-nil, register built-in ACP harness presets when loaded.
Each preset remains hidden until its binary is found on variable `exec-path'."
  :type 'boolean
  :group 'lispm-acp-ui)

(defvar lispm-acp-agents--configs (make-hash-table :test #'eq)
  "Registered ACP agent configurations keyed by agent symbol.")

;;;; Per-session MCP server

(cl-defstruct (lispm-acp-agents-mcp (:include lispm-agents-mcp)
                                    (:constructor lispm-acp-agents-mcp--make))
  "Local HTTP MCP server bound to one ACP agent session buffer.")

(defun lispm-acp-agents--mcp-url (server)
  "Return the loopback MCP endpoint URL for SERVER."
  (format "http://127.0.0.1:%d/mcp" (lispm-agents-mcp-port server)))

;;;; Session state

(cl-defstruct (lispm-acp-agents-prompt-handle
               (:constructor lispm-acp-agents-prompt-handle--make))
  "Opaque handle tracking one delivered or queued ACP prompt."
  id
  buffer
  (state 'queued))

(cl-defstruct (lispm-acp-agents-session (:constructor lispm-acp-agents-session--make))
  "Buffer-local runtime state for one live ACP agent session."
  agent
  config
  directory
  client
  terminal-manager
  mcp-server
  (queue nil)
  (next-prompt-id 0)
  (active-handle nil)
  (reply-collector nil)
  (active-callback nil)
  (active-job nil)
  (pending-permissions nil)
  (pending-calls nil)
  (recent-calls nil)
  (turn-count 0)
  (turn-time nil)
  (turn-ended t))

(defvar-local lispm-acp-agents--session nil
  "The `lispm-acp-agents-session' struct for the current ACP buffer.")
(put 'lispm-acp-agents--session 'permanent-local t)

;;;; Semantic predicates & status

(defun lispm-acp-agents-buffer-p (buffer &optional agent)
  "Return non-nil when BUFFER is a live ACP session buffer.
When AGENT is non-nil, require that BUFFER belongs to AGENT."
  (and (buffer-live-p buffer)
       (when-let* ((sess (buffer-local-value 'lispm-acp-agents--session buffer)))
         (and (lispm-acp-agents-session-p sess)
              (or (null agent)
                  (eq (lispm-acp-agents-session-agent sess) agent))))))

(defun lispm-acp-agents-ready-p (buffer)
  "Return non-nil when the ACP agent in BUFFER is ready for a prompt."
  (and (lispm-acp-agents-buffer-p buffer)
       (let ((sess (buffer-local-value 'lispm-acp-agents--session buffer)))
         (lispm-acp-ready-p (lispm-acp-agents-session-client sess)))))

(defun lispm-acp-agents-pending-permissions (buffer)
  "Return the list of pending ACP permission plists for BUFFER."
  (when (lispm-acp-agents-buffer-p buffer)
    (copy-sequence
     (lispm-acp-agents-session-pending-permissions
      (buffer-local-value 'lispm-acp-agents--session buffer)))))

(defun lispm-acp-agents-buffer-status (buffer)
  "Return status plist for ACP BUFFER, or nil if BUFFER is not an ACP session.
Registered on `lispm-agents-status-functions'."
  (when (lispm-acp-agents-buffer-p buffer)
    (let* ((sess (buffer-local-value 'lispm-acp-agents--session buffer))
           (client (lispm-acp-agents-session-client sess)))
      (cond
       ((not (lispm-acp-live-p client)) nil)
       ((lispm-acp-agents-session-pending-permissions sess)
        '(:state blocked :kind permission))
       ((memq (lispm-acp-client-state client) '(starting busy))
        '(:state working))
       ((eq (lispm-acp-client-state client) 'ready)
        '(:state idle))))))

(add-hook 'lispm-agents-status-functions #'lispm-acp-agents-buffer-status)

;;;; Work tracking & update handling

(defun lispm-acp-agents--record-tool-call (sess event)
  "Update SESS pending/recent tool call lists from ACP EVENT."
  (let* ((id (plist-get event :tool-call-id))
         (title (or (plist-get event :title) (plist-get event :tool-kind) "tool"))
         (status-str (or (plist-get event :status) "in_progress"))
         (done-p (member status-str '("completed" "failed" "cancelled")))
         (status (if done-p (intern status-str) 'running))
         (existing (seq-find (lambda (c) (equal (plist-get c :id) id))
                             (lispm-acp-agents-session-pending-calls sess)))
         (entry (list :id id
                      :name title
                      :input-summary (when-let* ((raw (plist-get event :raw-input)))
                                       (truncate-string-to-width
                                        (format "%s" raw) 120 nil nil "..."))
                      :status status)))
    (if done-p
        (progn
          (setf (lispm-acp-agents-session-pending-calls sess)
                (seq-remove (lambda (c) (equal (plist-get c :id) id))
                            (lispm-acp-agents-session-pending-calls sess)))
          (setf (lispm-acp-agents-session-recent-calls sess)
                (seq-take (cons entry (lispm-acp-agents-session-recent-calls sess)) 20)))
      (if existing
          (progn
            (setf (plist-get existing :name) title)
            (setf (plist-get existing :status) status))
        (setf (lispm-acp-agents-session-pending-calls sess)
              (append (lispm-acp-agents-session-pending-calls sess) (list entry)))))))

(defun lispm-acp-agents--handle-update (buffer _client event)
  "Handle normalized ACP update EVENT for BUFFER."
  (when (lispm-acp-agents-buffer-p buffer)
    (let ((sess (buffer-local-value 'lispm-acp-agents--session buffer)))
      (pcase (plist-get event :kind)
        ('agent_message_chunk
         (let ((text (or (plist-get event :text) "")))
           (when-let* ((collector (lispm-acp-agents-session-reply-collector sess)))
             (lispm-chunk-collector-push collector text))
           (lispm-acp-ui-append-text buffer text)))
        ('agent_thought_chunk
         (lispm-acp-ui-append-thought buffer (or (plist-get event :text) "")))
        ((or 'tool_call 'tool_call_update)
         (lispm-acp-agents--record-tool-call sess event)
         (lispm-acp-ui-upsert-tool
          buffer
          (plist-get event :tool-call-id)
          (or (plist-get event :title) (plist-get event :tool-kind) "tool")
          (or (plist-get event :status) "in_progress")
          (when-let* ((raw (plist-get event :raw-input)))
            (truncate-string-to-width (format "%s" raw) 80 nil nil "…"))
          (plist-get event :text))
         (lispm-emit-change buffer '(calls)))
        ('plan
         (lispm-acp-ui-set-plan buffer (plist-get event :entries)))
        ('current_mode_update
         (when-let* ((mode-id (plist-get event :mode-id)))
           (lispm-acp-ui-set-metadata buffer :mode-id mode-id)
           (lispm-acp-ui-push-note buffer (format "Mode switched to %s" mode-id) 'accent t)))
        ('available_commands_update
         (lispm-acp-ui-set-metadata buffer :available-commands (plist-get event :commands)))
        (_ nil)))))

;;;; Asynchronous permission & scoped filesystem callbacks

(defun lispm-acp-agents--permission-outcome (options decision)
  "Convert DECISION against OPTIONS into an ACP permission outcome alist."
  (let ((option-id (cond
                    ((stringp decision) decision)
                    (decision (lispm-acp-permission-option-id options t))
                    (t (lispm-acp-permission-option-id options nil)))))
    (if option-id
        `((outcome . "selected") (optionId . ,option-id))
      '((outcome . "cancelled")))))

(defun lispm-acp-agents--settle-permission (entry outcome)
  "Resolve permission ENTRY with OUTCOME at most once.
Return non-nil when ENTRY transitioned from unsettled to settled."
  (unless (plist-get entry :settled)
    (plist-put entry :settled t)
    (when-let* ((respond (plist-get entry :respond)))
      (with-demoted-errors "lispm-acp-agents permission respond: %S"
        (funcall respond outcome)))
    t))

(defun lispm-acp-agents--retire-pending-permissions (buffer sess &optional reason)
  "Retire all outstanding permissions on SESS in BUFFER.
Settle each unsettled callback once with ACP cancellation semantics,
clear the active permission UI, and note REASON when provided."
  (let ((pending (lispm-acp-agents-session-pending-permissions sess)))
    (when pending
      (setf (lispm-acp-agents-session-pending-permissions sess) nil)
      (dolist (entry pending)
        (lispm-acp-agents--settle-permission entry '((outcome . "cancelled")))
        (lispm-acp-ui-push-note
         buffer
         (format "Permission retired (%s): %s"
                 (or reason "turn ended")
                 (or (plist-get entry :title) (plist-get entry :id) "request"))
         'dim t))
      (lispm-acp-ui-set-permission buffer nil)
      t)))

(defun lispm-acp-agents--handle-permission (buffer _client params respond)
  "Handle ACP `session/request_permission' PARAMS for BUFFER via RESPOND."
  (when (lispm-acp-agents-buffer-p buffer)
    (let* ((sess (buffer-local-value 'lispm-acp-agents--session buffer))
           (options (plist-get params :options))
           (tool-call (plist-get params :toolCall))
           (title (or (plist-get tool-call :title)
                      (plist-get tool-call :kind)
                      "ACP tool action")))
      (if lispm-acp-agents-permission-function
          (let ((decision (funcall lispm-acp-agents-permission-function buffer params)))
            (funcall respond (lispm-acp-agents--permission-outcome options decision)))
        (let ((entry (list :id (or (plist-get tool-call :toolCallId) (lispm-agents-uuid))
                           :title title
                           :kind (plist-get tool-call :kind)
                           :raw-input (plist-get tool-call :rawInput)
                           :options options
                           :respond respond
                           :turn (lispm-acp-agents-session-turn-count sess)
                           :settled nil)))
          (setf (lispm-acp-agents-session-pending-permissions sess)
                (append (lispm-acp-agents-session-pending-permissions sess) (list entry)))
          (lispm-acp-ui-set-permission
           buffer (car (lispm-acp-agents-session-pending-permissions sess)))
          (lispm-emit-change buffer '(status)))))))

(defun lispm-acp-agents-resolve-permission (buffer allow-p &optional option-id id)
  "Resolve a pending ACP permission request in BUFFER.
ALLOW-P approves when non-nil and rejects otherwise; explicit OPTION-ID
overrides the selected ACP option id.  When ID is non-nil, only resolve
the pending permission with matching `:id' so a delayed decision cannot
affect a newer turn's request.  Return non-nil if a request existed."
  (when (lispm-acp-agents-buffer-p buffer)
    (let* ((sess (buffer-local-value 'lispm-acp-agents--session buffer))
           (pending (lispm-acp-agents-session-pending-permissions sess))
           (entry (if id
                      (cl-find id pending
                               :key (lambda (item) (plist-get item :id))
                               :test #'equal)
                    (car pending))))
      (when entry
        (setf (lispm-acp-agents-session-pending-permissions sess)
              (cl-remove entry pending :test #'eq :count 1))
        (let ((outcome (lispm-acp-agents--permission-outcome
                        (plist-get entry :options)
                        (or option-id allow-p))))
          (lispm-acp-ui-push-note
           buffer
           (format "Permission %s: %s"
                   (if allow-p "approved" "denied")
                   (plist-get entry :title))
           (if allow-p 'dim 'warning) t)
          (lispm-acp-ui-set-permission
           buffer (car (lispm-acp-agents-session-pending-permissions sess)))
          (lispm-acp-agents--settle-permission entry outcome)
          (lispm-emit-change buffer '(status))
          t)))))

(defun lispm-acp-agents-approve ()
  "Approve the oldest pending ACP permission request in the current buffer."
  (interactive)
  (unless (lispm-acp-agents-resolve-permission (current-buffer) t)
    (message "No pending ACP permission request")))

(defun lispm-acp-agents-deny ()
  "Deny the oldest pending ACP permission request in the current buffer."
  (interactive)
  (unless (lispm-acp-agents-resolve-permission (current-buffer) nil)
    (message "No pending ACP permission request")))

(defun lispm-acp-agents--resolve-scoped-path (directory raw-path)
  "Resolve RAW-PATH against DIRECTORY and verify it lies inside DIRECTORY."
  (let ((expanded (expand-file-name raw-path directory)))
    (unless (lispm-agents-context-visible-p directory expanded)
      (error "Path is outside session directory: %s" raw-path))
    expanded))

(defun lispm-acp-agents--slice-lines (content start-line limit)
  "Slice string CONTENT from 1-based START-LINE for at most LIMIT lines."
  (if (and (null start-line) (null limit))
      content
    (let* ((lines (split-string content "\n"))
           (offset (max 0 (1- (or start-line 1))))
           (tail (nthcdr offset lines))
           (sliced (if limit (seq-take tail (max 0 limit)) tail)))
      (string-join sliced "\n"))))

(defun lispm-acp-agents--handle-fs-read (directory _client params)
  "Handle ACP `fs/read_text_file' PARAMS bounded to DIRECTORY."
  (let* ((raw-path (or (plist-get params :path)
                       (error "Missing path in fs/read_text_file")))
         (file (lispm-acp-agents--resolve-scoped-path directory raw-path))
         (line (plist-get params :line))
         (limit (plist-get params :limit))
         (buf (find-buffer-visiting file))
         (content (if (buffer-live-p buf)
                      (with-current-buffer buf
                        (save-restriction
                          (widen)
                          (buffer-substring-no-properties (point-min) (point-max))))
                    (with-temp-buffer
                      (insert-file-contents file)
                      (buffer-string)))))
    `((content . ,(lispm-acp-agents--slice-lines content line limit)))))

(defun lispm-acp-agents--handle-fs-write (directory _client params)
  "Handle ACP `fs/write_text_file' PARAMS bounded to DIRECTORY."
  (let* ((raw-path (or (plist-get params :path)
                       (error "Missing path in fs/write_text_file")))
         (content (or (plist-get params :content) ""))
         (file (lispm-acp-agents--resolve-scoped-path directory raw-path))
         (coding-system-for-write 'utf-8-unix))
    (make-directory (file-name-directory file) t)
    (write-region content nil file nil 'silent)
    (when-let* ((buf (find-buffer-visiting file)))
      (when (and (buffer-live-p buf) (not (buffer-modified-p buf)))
        (with-current-buffer buf
          (revert-buffer :ignore-auto :noconfirm :preserve-modes))))
    (make-hash-table)))

;;;; Deterministic prompt delivery, FIFO queue, & lispm-job integration

(defun lispm-acp-agents--finish-active-job (sess)
  "Mark SESS's active `lispm-job' finished if one is registered."
  (when-let* ((job (lispm-acp-agents-session-active-job sess)))
    (setf (lispm-acp-agents-session-active-job sess) nil)
    (lispm-job-finish job)))

(defun lispm-acp-agents--send-now (buffer sess text callback &optional handle)
  "Dispatch TEXT immediately on SESS in BUFFER and settle CALLBACK on finish.
When HANDLE is non-nil, transition it to `running' and track it on SESS."
  (let ((client (lispm-acp-agents-session-client sess)))
    (lispm-acp-agents--finish-active-job sess)
    (when handle
      (setf (lispm-acp-agents-prompt-handle-state handle) 'running))
    (setf (lispm-acp-agents-session-active-handle sess) handle
          (lispm-acp-agents-session-reply-collector sess)
          (lispm-chunk-collector-create lispm-acp-agents-max-reply-bytes)
          (lispm-acp-agents-session-active-callback sess) callback
          (lispm-acp-agents-session-pending-calls sess) nil
          (lispm-acp-agents-session-turn-count sess)
          (1+ (lispm-acp-agents-session-turn-count sess))
          (lispm-acp-agents-session-turn-time sess) (float-time)
          (lispm-acp-agents-session-turn-ended sess) nil
          (lispm-acp-agents-session-active-job sess)
          (lispm-job-register buffer 'acp-prompt
                              (lambda () (lispm-acp-cancel client))
                              (list :agent (lispm-acp-agents-session-agent sess))))
    (lispm-acp-ui-push-user buffer text)
    (lispm-acp-ui-set-busy buffer t)
    (lispm-emit-change buffer '(turn status))
    (lispm-acp-prompt
     client
     text
     (lambda (_result)
       (lispm-acp-agents--finish-turn buffer nil))
     (lambda (err)
       (lispm-acp-agents--finish-turn
        buffer (format "ACP prompt error: %s"
                       (or (plist-get err :message) err))))
     lispm-acp-agents-prompt-timeout)))

(defun lispm-acp-agents--finish-turn (buffer error-text)
  "Finalize the active turn in BUFFER, settle callback, and drain queue.
When ERROR-TEXT is non-nil, report it instead of streamed chunks."
  (when (lispm-acp-agents-buffer-p buffer)
    (let* ((sess (buffer-local-value 'lispm-acp-agents--session buffer))
           (collector (lispm-acp-agents-session-reply-collector sess))
           (reply (or error-text
                      (if collector (lispm-chunk-collector-string collector) "")))
           (cb (lispm-acp-agents-session-active-callback sess))
           (handle (lispm-acp-agents-session-active-handle sess)))
      (lispm-acp-agents--finish-active-job sess)
      (lispm-acp-agents--retire-pending-permissions
       buffer sess (if error-text "turn ended with error" "turn ended"))
      (when (and handle (eq (lispm-acp-agents-prompt-handle-state handle) 'running))
        (setf (lispm-acp-agents-prompt-handle-state handle) 'finished))
      (setf (lispm-acp-agents-session-active-handle sess) nil
            (lispm-acp-agents-session-reply-collector sess) nil
            (lispm-acp-agents-session-active-callback sess) nil
            (lispm-acp-agents-session-pending-calls sess) nil
            (lispm-acp-agents-session-turn-time sess) (float-time)
            (lispm-acp-agents-session-turn-ended sess) t)
      (when error-text
        (lispm-acp-ui-push-note buffer error-text 'error t))
      (lispm-acp-ui-set-busy buffer nil)
      (lispm-emit-change buffer '(turn status calls))
      (when cb
        (with-demoted-errors "lispm-acp-agents answer callback: %S"
          (funcall cb reply)))
      (lispm-acp-agents--drain-queue buffer))))

(defun lispm-acp-agents--drain-queue (buffer)
  "Send the next queued prompt in BUFFER when its ACP client is ready."
  (when (lispm-acp-agents-ready-p buffer)
    (let ((sess (buffer-local-value 'lispm-acp-agents--session buffer)))
      (when-let* ((next (pop (lispm-acp-agents-session-queue sess))))
        (lispm-acp-agents--send-now buffer sess
                                    (plist-get next :text)
                                    (plist-get next :callback)
                                    (plist-get next :handle))))))

(defun lispm-acp-agents-enqueue (buffer text &optional callback)
  "Deliver or enqueue TEXT to the ACP agent in BUFFER, returning a handle.
Send immediately if the ACP session is ready; otherwise append to the
FIFO queue.  When CALLBACK is non-nil, call it once with the final reply
or cancellation text.  The returned `lispm-acp-agents-prompt-handle' can
be passed to `lispm-acp-agents-cancel-queued' while queued."
  (unless (lispm-acp-agents-buffer-p buffer)
    (error "Not a live ACP agent buffer: %s" buffer))
  (let* ((sess (buffer-local-value 'lispm-acp-agents--session buffer))
         (client (lispm-acp-agents-session-client sess)))
    (unless (lispm-acp-live-p client)
      (error "ACP session has ended"))
    (let ((handle (lispm-acp-agents-prompt-handle--make
                   :id (format "acp-prompt-%d"
                               (cl-incf (lispm-acp-agents-session-next-prompt-id sess)))
                   :buffer buffer
                   :state 'queued)))
      (if (lispm-acp-ready-p client)
          (lispm-acp-agents--send-now buffer sess text callback handle)
        (setf (lispm-acp-agents-session-queue sess)
              (append (lispm-acp-agents-session-queue sess)
                      (list (list :handle handle :text text :callback callback)))))
      handle)))

(defun lispm-acp-agents-cancel-queued (buffer handle &optional reason)
  "Cancel one queued prompt identified by HANDLE in BUFFER.
Return `cancelled' when HANDLE was waiting in the queue and removed,
invoking its callback once with REASON (or a default cancellation
message).  Otherwise leave the session untouched and report the handle's
transition explicitly: `already-started', `already-finished',
`already-cancelled', or `not-found'."
  (if (not (and (lispm-acp-agents-buffer-p buffer)
                (lispm-acp-agents-prompt-handle-p handle)
                (eq (lispm-acp-agents-prompt-handle-buffer handle) buffer)))
      'not-found
    (let* ((sess (buffer-local-value 'lispm-acp-agents--session buffer))
           (queue (lispm-acp-agents-session-queue sess))
           (entry (cl-find handle queue
                           :key (lambda (item) (plist-get item :handle))
                           :test #'eq)))
      (if entry
          (progn
            (setf (lispm-acp-agents-session-queue sess)
                  (cl-remove entry queue :test #'eq :count 1)
                  (lispm-acp-agents-prompt-handle-state handle) 'cancelled)
            (when-let* ((cb (plist-get entry :callback)))
              (with-demoted-errors "lispm-acp-agents cancelled callback: %S"
                (funcall cb (or reason "ACP queued prompt cancelled"))))
            'cancelled)
        (pcase (lispm-acp-agents-prompt-handle-state handle)
          ('running 'already-started)
          ('finished 'already-finished)
          ('cancelled 'already-cancelled)
          (_ 'not-found))))))

(defun lispm-acp-agents-deliver (buffer text &optional callback)
  "Deliver TEXT to the ACP agent in BUFFER.
Send immediately if the ACP session is ready and return non-nil;
otherwise enqueue in FIFO order and return nil.  When CALLBACK is
non-nil, call it with the agent's final reply text once the turn ends."
  (let ((handle (lispm-acp-agents-enqueue buffer text callback)))
    (eq (lispm-acp-agents-prompt-handle-state handle) 'running)))

(defun lispm-acp-agents-answer (buffer text callback)
  "Deliver TEXT to ACP BUFFER and invoke CALLBACK with its final reply."
  (lispm-acp-agents-deliver buffer text callback))

(defun lispm-acp-agents-work-details (buffer)
  "Return the live work plist for ACP BUFFER without touching disk."
  (when (lispm-acp-agents-buffer-p buffer)
    (let ((sess (buffer-local-value 'lispm-acp-agents--session buffer)))
      (list :turn (format "acp-%d" (lispm-acp-agents-session-turn-count sess))
            :turn-time (lispm-acp-agents-session-turn-time sess)
            :time (or (lispm-acp-agents-session-turn-time sess) (float-time))
            :turn-ended (lispm-acp-agents-session-turn-ended sess)
            :pending-calls (copy-sequence (lispm-acp-agents-session-pending-calls sess))
            :recent-calls (copy-sequence (lispm-acp-agents-session-recent-calls sess))
            :files nil))))

;;;; Interactive mode & commands

(define-derived-mode lispm-acp-agents-mode lispm-acp-ui-mode "LispM-ACP"
  "Major mode for interacting with an ACP coding agent inside Emacs.")

(defun lispm-acp-agents-prompt-interactive (text)
  "Prompt the user for TEXT and deliver it to the current ACP buffer."
  (interactive "sPrompt: ")
  (unless (string-blank-p text)
    (lispm-acp-agents-deliver (current-buffer) text)))

(defun lispm-acp-agents--read-mode (sess)
  "Prompt interactively for an ACP mode id on SESS."
  (let* ((modes (plist-get (lispm-acp-client-modes
                            (lispm-acp-agents-session-client sess))
                           :availableModes))
         (ids (mapcar (lambda (m) (plist-get m :id)) modes)))
    (if ids
        (completing-read "ACP mode: " ids nil nil)
      (read-string "ACP mode id: "))))

(defun lispm-acp-agents-set-mode (&optional mode-id)
  "Switch the current ACP session to MODE-ID."
  (interactive)
  (let* ((sess (or lispm-acp-agents--session
                   (user-error "Not in an ACP session buffer")))
         (chosen (or (and (stringp mode-id) (not (string-blank-p mode-id)) mode-id)
                     (lispm-acp-agents--read-mode sess)))
         (buf (current-buffer))
         (client (lispm-acp-agents-session-client sess)))
    (lispm-acp-session-set-mode
     client chosen
     (lambda (_res)
       (lispm-acp-ui-set-metadata buf :mode-id chosen)
       (lispm-acp-ui-push-note buf (format "Mode switched to %s" chosen) 'accent t))
     (lambda (err)
       (lispm-acp-ui-push-note
        buf (format "Mode error: %s" (or (plist-get err :message) err)) 'error t)))))

(defun lispm-acp-agents--read-model (sess)
  "Prompt interactively for an ACP model id on SESS."
  (let* ((models (plist-get (lispm-acp-client-models
                             (lispm-acp-agents-session-client sess))
                            :availableModels))
         (ids (mapcar (lambda (m) (or (plist-get m :modelId) (plist-get m :id)))
                      models)))
    (if ids
        (completing-read "ACP model: " ids nil nil)
      (read-string "ACP model id: "))))

(defun lispm-acp-agents-set-model (&optional model-id)
  "Switch the current ACP session to MODEL-ID."
  (interactive)
  (let* ((sess (or lispm-acp-agents--session
                   (user-error "Not in an ACP session buffer")))
         (chosen (or (and (stringp model-id) (not (string-blank-p model-id)) model-id)
                     (lispm-acp-agents--read-model sess)))
         (buf (current-buffer))
         (client (lispm-acp-agents-session-client sess)))
    (lispm-acp-session-set-model
     client chosen
     (lambda (_res)
       (lispm-acp-ui-set-metadata buf :model-id chosen)
       (lispm-acp-ui-push-note buf (format "Model switched to %s" chosen) 'accent t))
     (lambda (err)
       (lispm-acp-ui-push-note
        buf (format "Model error: %s" (or (plist-get err :message) err)) 'error t)))))

(defun lispm-acp-agents-cancel-current ()
  "Cancel the active ACP turn in the current buffer."
  (interactive)
  (when (lispm-acp-agents-buffer-p (current-buffer))
    (let ((sess lispm-acp-agents--session))
      (if-let* ((job (lispm-acp-agents-session-active-job sess)))
          (progn
            (setf (lispm-acp-agents-session-active-job sess) nil)
            (lispm-job-cancel job))
        (lispm-acp-cancel (lispm-acp-agents-session-client sess)))
      (lispm-acp-ui-push-note (current-buffer) "Interrupted" 'warning t))))

;;;; Session lifecycle

(defun lispm-acp-agents--fail-queue (sess reason)
  "Drain SESS's queued prompts and notify each callback with REASON."
  (let ((queued (lispm-acp-agents-session-queue sess)))
    (setf (lispm-acp-agents-session-queue sess) nil)
    (dolist (item queued)
      (when-let* ((handle (plist-get item :handle)))
        (setf (lispm-acp-agents-prompt-handle-state handle) 'cancelled))
      (when-let* ((cb (plist-get item :callback)))
        (with-demoted-errors "lispm-acp-agents queued callback: %S"
          (funcall cb reason))))))

(defun lispm-acp-agents--retire-active-handle (sess)
  "Mark SESS's running prompt handle as `cancelled' and clear the slot."
  (when-let* ((handle (lispm-acp-agents-session-active-handle sess)))
    (setf (lispm-acp-agents-session-active-handle sess) nil)
    (when (eq (lispm-acp-agents-prompt-handle-state handle) 'running)
      (setf (lispm-acp-agents-prompt-handle-state handle) 'cancelled))))

(defun lispm-acp-agents--cleanup-buffer ()
  "Stop the ACP client, terminals, timers, jobs, and context servers on kill."
  (let ((buf (current-buffer)))
    (when-let* ((sess lispm-acp-agents--session))
      (lispm-acp-agents--retire-pending-permissions buf sess "session closed")
      (lispm-acp-agents--retire-active-handle sess)
      (lispm-acp-agents--finish-active-job sess)
      (lispm-acp-agents--fail-queue sess "ACP session buffer killed")
      (lispm-acp-terminal-cleanup (lispm-acp-agents-session-terminal-manager sess))
      (setq lispm-acp-agents--session nil)
      (lispm-acp-stop (lispm-acp-agents-session-client sess)))
    (lispm-acp-ui-cleanup buf)
    (lispm-agents-context-release buf)))

(defun lispm-acp-agents--on-exit (buffer _client event)
  "Handle ACP transport exit EVENT for BUFFER."
  (when (buffer-live-p buffer)
    (when-let* ((sess (buffer-local-value 'lispm-acp-agents--session buffer)))
      (lispm-acp-agents--retire-pending-permissions buffer sess "process exited")
      (lispm-acp-agents--retire-active-handle sess)
      (lispm-acp-agents--finish-active-job sess)
      (lispm-acp-agents--fail-queue
       sess (format "ACP process exited: %s" (string-trim event)))
      (lispm-acp-terminal-cleanup (lispm-acp-agents-session-terminal-manager sess)))
    (lispm-acp-ui-set-permission buffer nil)
    (lispm-acp-ui-set-busy buffer nil)
    (lispm-acp-ui-push-note
     buffer (format "ACP process exited: %s" (string-trim event)) 'warning t)
    (lispm-agents-context-release buffer)
    (lispm-emit-change buffer '(agents status))))

(defun lispm-acp-agents--session-cwd (config local-dir)
  "Resolve the ACP `cwd' for CONFIG given LOCAL-DIR.
When CONFIG's `:cwd' is a non-empty string, return it verbatim; when it is
a function, call it with LOCAL-DIR and fall back to LOCAL-DIR if nil."
  (let ((opt (plist-get config :cwd)))
    (cond
     ((and (stringp opt) (not (string-empty-p opt))) opt)
     ((functionp opt)
      (let ((mapped (funcall opt local-dir)))
        (if (and (stringp mapped) (not (string-empty-p mapped)))
            mapped
          local-dir)))
     (t local-dir))))

(defun lispm-acp-agents--open-session (buffer sess mcp-specs started resume-session-id)
  "Open or load the ACP session for SESS in BUFFER.
Pass MCP-SPECS, record STARTED, and resume RESUME-SESSION-ID when non-nil."
  (let* ((client (lispm-acp-agents-session-client sess))
         (agent (lispm-acp-agents-session-agent sess))
         (config (lispm-acp-agents-session-config sess))
         (dir (lispm-acp-agents-session-directory sess))
         (session-cwd (lispm-acp-agents--session-cwd config dir))
         (name (or (plist-get config :name)
                   (symbol-name agent)))
         (on-ready
          (lambda (res)
            (when (buffer-live-p buffer)
              (let ((sid (or (plist-get res :sessionId) resume-session-id)))
                (with-current-buffer buffer
                  (setq lispm-agents-buffer-session-id sid))
                (lispm-acp-ui-set-metadata
                 buffer
                 :mode-id (lispm-acp-client-current-mode-id client)
                 :model-id (lispm-acp-client-current-model-id client)
                 :available-modes (plist-get (lispm-acp-client-modes client) :availableModes)
                 :available-models (plist-get (lispm-acp-client-models client) :availableModels))
                (lispm-acp-store-upsert
                 agent sid dir
                 (format "%s · %s" name
                         (file-name-nondirectory (directory-file-name dir)))
                 started)
                (lispm-emit-change buffer '(agents key status))
                (lispm-acp-agents--drain-queue buffer)))))
         (on-err
          (lambda (err)
            (lispm-acp-ui-push-note
             buffer
             (format "ACP session error: %s" (or (plist-get err :message) err))
             'error t))))
    (if resume-session-id
        (lispm-acp-session-load client resume-session-id session-cwd mcp-specs on-ready on-err)
      (lispm-acp-session-new client session-cwd mcp-specs on-ready on-err))))

(defun lispm-acp-agents--handshake (buffer sess mcp-specs started resume-session-id)
  "Run ACP `initialize', optional `authenticate', and session open for SESS.
Operates on BUFFER with MCP-SPECS, STARTED timestamp, and RESUME-SESSION-ID."
  (let* ((client (lispm-acp-agents-session-client sess))
         (config (lispm-acp-agents-session-config sess))
         (auth-method (plist-get config :auth-method))
         (auth-params (plist-get config :auth-params)))
    (lispm-acp-initialize
     client
     (lambda (_init)
       (when (buffer-live-p buffer)
         (if auth-method
             (lispm-acp-authenticate
              client auth-method
              (lambda (_auth)
                (when (buffer-live-p buffer)
                  (lispm-acp-agents--open-session
                   buffer sess mcp-specs started resume-session-id)))
              (lambda (err)
                (lispm-acp-ui-push-note
                 buffer
                 (format "ACP authenticate error: %s" (or (plist-get err :message) err))
                 'error t))
              auth-params)
           (lispm-acp-agents--open-session
            buffer sess mcp-specs started resume-session-id))))
     (lambda (err)
       (lispm-acp-ui-push-note
        buffer
        (format "ACP initialize error: %s" (or (plist-get err :message) err))
        'error t)))))

(defun lispm-acp-agents-start (agent directory &optional resume-session-id transport)
  "Start an ACP session for AGENT in DIRECTORY; return its buffer.
When RESUME-SESSION-ID is non-nil, call `session/load' instead of
`session/new'.  Optional TRANSPORT overrides the agent's default transport."
  (let* ((config (or (gethash agent lispm-acp-agents--configs)
                     (signal 'lispm-acp-error (list (format "Unknown ACP agent: %s" agent)))))
         (dir (file-name-as-directory (expand-file-name directory)))
         (use-mcp (if (plist-member config :mcp) (plist-get config :mcp) t))
         (use-fs (if (plist-member config :fs) (plist-get config :fs) t))
         (use-term (if (plist-member config :terminal) (plist-get config :terminal) t))
         (name (or (plist-get config :name) (symbol-name agent)))
         (buffer (generate-new-buffer
                  (format "*%s:%s*" agent
                          (file-name-nondirectory (directory-file-name dir)))))
         (started (float-time))
         (term-mgr (when use-term
                     (lispm-acp-terminal-manager-create
                      dir #'lispm-agents-context-visible-p)))
         mcp-server client)
    (condition-case err
        (progn
          (when use-mcp
            (setq mcp-server
                  (lispm-agents-mcp-start
                   (format "lispm-acp-mcp:%s" agent)
                   #'lispm-acp-agents-mcp--make dir))
            (lispm-agents-context-bind mcp-server buffer))
          (let* ((mcp-specs (when mcp-server
                              (list (lispm-acp-mcp-server-spec
                                     "emacs"
                                     (lispm-acp-agents--mcp-url mcp-server)
                                     (lispm-agents-mcp-token mcp-server)))))
                 (env (when mcp-server
                        (list (lispm-agents-mcp-bypass-proxy "NO_PROXY")
                              (lispm-agents-mcp-bypass-proxy "no_proxy"))))
                 (process-environment
                  (lispm-agents-independent-environment process-environment)))
            (setq client
                  (lispm-acp-start
                   (plist-get config :program)
                   :args (plist-get config :args)
                   :directory dir
                   :buffer buffer
                   :environment env
                   :transport (or transport (plist-get config :transport))
                   :notification-adapter (plist-get config :notification-adapter)
                   :on-update (lambda (c ev) (lispm-acp-agents--handle-update buffer c ev))
                   :on-permission (lambda (c p r)
                                    (lispm-acp-agents--handle-permission buffer c p r))
                   :on-fs-read (when use-fs
                                 (lambda (c p) (lispm-acp-agents--handle-fs-read dir c p)))
                   :on-fs-write (when use-fs
                                  (lambda (c p) (lispm-acp-agents--handle-fs-write dir c p)))
                   :on-terminal (when term-mgr
                                  (lambda (_c method params respond)
                                    (lispm-acp-terminal-handle term-mgr method params respond)))
                   :on-state-change (lambda (_c _old _new)
                                      (when (buffer-live-p buffer)
                                        (lispm-emit-change buffer '(status))))
                   :on-exit (lambda (c ev) (lispm-acp-agents--on-exit buffer c ev))))
            (let ((sess (lispm-acp-agents-session--make
                         :agent agent :config config :directory dir
                         :client client :terminal-manager term-mgr :mcp-server mcp-server)))
              (with-current-buffer buffer
                (lispm-acp-agents-mode)
                (setq default-directory dir
                      lispm-agents-buffer-agent agent
                      lispm-agents-buffer-session-id resume-session-id
                      lispm-agents-buffer-launched started
                      lispm-acp-agents--session sess)
                (add-hook 'kill-buffer-hook #'lispm-acp-agents--cleanup-buffer nil t)
                (lispm-acp-ui-init
                 buffer
                 :title name
                 :directory dir
                 :on-submit (lambda (text) (lispm-acp-agents-deliver buffer text))
                 :on-cancel (lambda ()
                              (when (buffer-live-p buffer)
                                (with-current-buffer buffer
                                  (lispm-acp-agents-cancel-current))))
                 :on-permission (lambda (allow-p opt-id)
                                  (lispm-acp-agents-resolve-permission buffer allow-p opt-id))
                 :on-set-mode (lambda (m)
                                (when (buffer-live-p buffer)
                                  (with-current-buffer buffer
                                    (lispm-acp-agents-set-mode m))))
                 :on-set-model (lambda (m)
                                 (when (buffer-live-p buffer)
                                   (with-current-buffer buffer
                                     (lispm-acp-agents-set-model m))))))
              (unless mcp-server
                (lispm-agents-context-bind (lispm-agents-context-presence-make) buffer))
              (lispm-acp-agents--handshake buffer sess mcp-specs started resume-session-id)
              (lispm-emit-change buffer '(agents))
              buffer)))
      (error
       (when client (lispm-acp-stop client))
       (when term-mgr (lispm-acp-terminal-cleanup term-mgr))
       (lispm-agents-context-release buffer)
       (when (buffer-live-p buffer) (kill-buffer buffer))
       (signal (car err) (cdr err))))))

;;;; Agent registration API

(cl-defun lispm-acp-agents-define (agent &key name program args key icon text-icon
                                         built-in command transport auth-method
                                         auth-params notification-adapter cwd
                                         (mcp t) (fs t) (terminal t))
  "Register AGENT as an ACP-backed coding agent with `lispm-agents-define'.
NAME is its display name; PROGRAM and ARGS launch the ACP server.  KEY,
ICON, TEXT-ICON, BUILT-IN, and COMMAND pass through to `lispm-agents-define'.
Optional TRANSPORT overrides stdio spawning; AUTH-METHOD and AUTH-PARAMS
trigger `authenticate' after `initialize'; NOTIFICATION-ADAPTER normalizes
vendor `session/update' quirks.  Optional CWD overrides the working
directory sent to `session/new' and `session/load' (a string or a function
receiving the local directory) for remote SSH agents while keeping the
local directory for process spawning and persistence.  MCP, FS, and
TERMINAL control per-session HTTP MCP injection, scoped `fs/*', and
scoped `terminal/*' support."
  (let* ((display-name (or name (capitalize (symbol-name agent))))
         (cmd (or command (intern (format "lispm-agents-%s-new" agent))))
         (adapter (or notification-adapter #'lispm-acp-adapters-normalize-raw-output))
         (config (list :name display-name :program program :args args
                       :transport transport :auth-method auth-method
                       :auth-params auth-params :notification-adapter adapter
                       :cwd cwd :mcp mcp :fs fs :terminal terminal)))
    (puthash agent config lispm-acp-agents--configs)
    (unless (fboundp cmd)
      (fset cmd
            (lambda (&optional directory)
              (interactive)
              (lispm-agents-new agent directory))))
    (apply #'lispm-agents-define
           agent
           :name display-name
           :program program
           :command cmd
           :sessions (lambda () (lispm-acp-store-sessions agent))
           :rename (lambda (session title)
                     (lispm-acp-store-rename agent (plist-get session :id) title))
           :delete (lambda (session)
                     (lispm-acp-store-delete agent (plist-get session :id)))
           :new (lambda (directory) (lispm-acp-agents-start agent directory))
           :resume (lambda (session)
                     (lispm-acp-agents-start agent
                                             (plist-get session :cwd)
                                             (plist-get session :id)))
           :buffer-p (lambda (buffer) (lispm-acp-agents-buffer-p buffer agent))
           :send (lambda (buffer text)
                   (when (buffer-live-p buffer)
                     (with-current-buffer buffer
                       (lispm-acp-ui-insert-input text))))
           :submit (lambda (buffer text)
                     (lispm-acp-agents-deliver buffer text))
           :ready #'lispm-acp-agents-ready-p
           :deliver (lambda (buffer text)
                      (lispm-acp-agents-deliver buffer text))
           :answer #'lispm-acp-agents-answer
           :work-details #'lispm-acp-agents-work-details
           (append (when key (list :key key))
                   (when icon (list :icon icon))
                   (when text-icon (list :text-icon text-icon))
                   (when built-in (list :built-in built-in))))))

(defun lispm-acp-agents-register-defaults ()
  "Register all built-in ACP harness presets from `lispm-acp-adapters-builtins'.
Each agent stays hidden in `lispm-agents-available' until its executable
is present on variable `exec-path'."
  (dolist (entry lispm-acp-adapters-builtins)
    (let* ((agent (car entry))
           (props (cdr entry))
           (prog (or (lispm-acp-adapters-resolve-program props)
                     (plist-get props :program))))
      (lispm-acp-agents-define
       agent
       :name (plist-get props :name)
       :program prog
       :args (plist-get props :args)
       :text-icon (plist-get props :text-icon)
       :notification-adapter (plist-get props :notification-adapter)
       :mcp (if (plist-member props :mcp) (plist-get props :mcp) t)
       :fs (if (plist-member props :fs) (plist-get props :fs) t)
       :terminal (if (plist-member props :terminal) (plist-get props :terminal) t)))))

(defun lispm-acp-agents-unload-function ()
  "Undefine all registered ACP agents when unloading `lispm-acp-agents'."
  (remove-hook 'lispm-agents-status-functions #'lispm-acp-agents-buffer-status)
  (maphash (lambda (agent _cfg)
             (lispm-agents-undefine agent))
           lispm-acp-agents--configs)
  (clrhash lispm-acp-agents--configs)
  nil)

(when lispm-acp-agents-register-defaults-on-load
  (lispm-acp-agents-register-defaults))

(provide 'lispm-acp-agents)
;;; lispm-acp-agents.el ends here
