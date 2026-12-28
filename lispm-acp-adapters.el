;;; lispm-acp-adapters.el --- Built-in ACP harness presets and normalizers -*- lexical-binding: t; -*-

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

;; Pure registry of well-known ACP coding agent presets (launch commands,
;; arguments, capability hints, and vendor notification adapters).
;;
;; Notification adapters normalize vendor-specific `session/update' quirks
;; (such as placing shell stdout/stderr under `rawOutput' instead of
;; standard `content' blocks) before `lispm-acp-parse-update' runs.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

;;;; Pure notification adapters

(defun lispm-acp-adapters--format-raw-output (raw)
  "Format vendor RAW tool output plist/string into plain text, or nil."
  (cond
   ((and (stringp raw) (not (string-empty-p raw))) raw)
   ((listp raw)
    (let* ((stdout (plist-get raw :stdout))
           (stderr (plist-get raw :stderr))
           (output (plist-get raw :output))
           (exit-code (plist-get raw :exitCode))
           (parts (delq nil
                        (list (and (stringp stdout) (not (string-empty-p stdout)) stdout)
                              (and (stringp output) (not (string-empty-p output)) output)
                              (and (stringp stderr) (not (string-empty-p stderr))
                                   (format "[stderr]\n%s" stderr))
                              (and (integerp exit-code) (/= exit-code 0)
                                   (format "[exit %d]" exit-code))))))
      (when parts
        (string-join parts "\n"))))
   (t nil)))

(defun lispm-acp-adapters-normalize-raw-output (params)
  "Normalize `tool_call_update' PARAMS that emit `rawOutput' without `content'.
Returns a fresh plist copy when normalization applies, or PARAMS unchanged."
  (let* ((update (or (plist-get params :update) params))
         (kind (or (plist-get update :sessionUpdate) (plist-get update :type)))
         (content (plist-get update :content))
         (raw-output (plist-get update :rawOutput)))
    (if (and (member kind '("tool_call" "tool_call_update"))
             (null content)
             raw-output)
        (if-let* ((text (lispm-acp-adapters--format-raw-output raw-output)))
            (let ((patched-update (plist-put (copy-sequence update)
                                             :content
                                             (list (list :type "content"
                                                         :content (list :type "text"
                                                                        :text text))))))
              (if (plist-member params :update)
                  (plist-put (copy-sequence params) :update patched-update)
                patched-update))
          params)
      params)))

(defun lispm-acp-adapters-compose (&rest adapters)
  "Compose notification ADAPTERS left-to-right into a single adapter function."
  (let ((fns (delq nil adapters)))
    (lambda (params)
      (seq-reduce (lambda (acc fn) (or (funcall fn acc) acc))
                  fns
                  params))))

;;;; Preset catalog

(defconst lispm-acp-adapters-builtins
  `((codex-acp
     :name "Codex (ACP)"
     :program "codex-acp"
     :args nil
     :text-icon "X"
     :mcp t
     :fs t
     :terminal t
     :notification-adapter ,#'lispm-acp-adapters-normalize-raw-output)
    (claude-acp
     :name "Claude Code (ACP)"
     :program "claude-agent-acp"
     :fallback-programs ("claude-code-acp")
     :args nil
     :text-icon "C"
     :mcp t
     :fs t
     :terminal t
     :notification-adapter ,#'lispm-acp-adapters-normalize-raw-output)
    (gemini-acp
     :name "Gemini CLI (ACP)"
     :program "gemini"
     :args ("--experimental-acp")
     :text-icon "G"
     :mcp t
     :fs t
     :terminal t
     :notification-adapter ,#'lispm-acp-adapters-normalize-raw-output)
    (opencode-acp
     :name "OpenCode (ACP)"
     :program "opencode"
     :args ("acp")
     :text-icon "O"
     :mcp t
     :fs t
     :terminal t
     :notification-adapter ,#'lispm-acp-adapters-normalize-raw-output)
    (copilot-acp
     :name "Copilot CLI (ACP)"
     :program "copilot"
     :args ("--acp")
     :text-icon "P"
     :mcp t
     :fs t
     :terminal t
     :notification-adapter ,#'lispm-acp-adapters-normalize-raw-output)
    (goose-acp
     :name "Goose (ACP)"
     :program "goose"
     :args ("acp")
     :text-icon "S"
     :mcp t
     :fs t
     :terminal t
     :notification-adapter ,#'lispm-acp-adapters-normalize-raw-output)
    (qwen-acp
     :name "Qwen Code (ACP)"
     :program "qwen"
     :args ("--acp")
     :text-icon "Q"
     :mcp t
     :fs t
     :terminal t
     :notification-adapter ,#'lispm-acp-adapters-normalize-raw-output)
    (cursor-acp
     :name "Cursor (ACP)"
     :program "cursor-agent"
     :args ("acp")
     :text-icon "U"
     :mcp t
     :fs t
     :terminal t
     :notification-adapter ,#'lispm-acp-adapters-normalize-raw-output))
  "Alist of built-in ACP harness presets keyed by agent symbol.")

(defun lispm-acp-adapters-list ()
  "Return a fresh list of all built-in ACP adapter entries."
  (mapcar (lambda (entry) (cons (car entry) (copy-sequence (cdr entry))))
          lispm-acp-adapters-builtins))

(defun lispm-acp-adapters-get (agent)
  "Return a fresh property plist for built-in ACP AGENT, or nil."
  (when-let* ((props (alist-get agent lispm-acp-adapters-builtins)))
    (copy-sequence props)))

(defun lispm-acp-adapters-resolve-program (props)
  "Return the first executable on variable `exec-path' for adapter PROPS.
Checks `:program' first, then any entries in `:fallback-programs'."
  (seq-some (lambda (prog)
              (when (and (stringp prog) (executable-find prog))
                prog))
            (cons (plist-get props :program)
                  (plist-get props :fallback-programs))))

(defun lispm-acp-adapters-available ()
  "Return built-in ACP adapter entries whose executable is on variable `exec-path'."
  (delq nil
        (mapcar (lambda (entry)
                  (when-let* ((prog (lispm-acp-adapters-resolve-program (cdr entry))))
                    (cons (car entry)
                          (plist-put (copy-sequence (cdr entry)) :program prog))))
                lispm-acp-adapters-builtins)))

(provide 'lispm-acp-adapters)
;;; lispm-acp-adapters.el ends here
