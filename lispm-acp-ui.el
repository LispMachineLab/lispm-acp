;;; lispm-acp-ui.el --- Claude-Code / LispM-style chat UI for ACP -*- lexical-binding: t; -*-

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

;; Native Emacs chat UI for ACP sessions matching LispM's `lispm-chat'
;; layout and interaction style:
;;
;;   λ >> what you asked
;;
;;   ⏺ What the agent said.
;;
;;   ⏺ Read(lispm-acp.el)
;;     ⎿  Read 241 lines
;;
;;   ✻ Working… (4s · C-c C-c to interrupt)
;;   ──────────────────────────────────────
;;   λ >> your next message
;;   ──────────────────────────────────────
;;     / for commands · RET send · S-RET newline · TAB expand · C-c C-c interrupt
;;
;; Zero external dependencies beyond Emacs 29.1+.  The transcript above the
;; composer is read-only and redrawn incrementally from a pure item list;
;; the composer at the bottom stays editable at all times.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

;;;; Customization & faces

(defgroup lispm-acp-ui nil
  "Chat UI for ACP agent sessions."
  :group 'tools
  :prefix "lispm-acp-ui-")

(defface lispm-acp-ui-user '((t :inherit shadow))
  "Face for user prompts in the ACP transcript."
  :group 'lispm-acp-ui)

(defface lispm-acp-ui-dim '((t :inherit shadow))
  "Face for rules, hints, notes, and secondary output."
  :group 'lispm-acp-ui)

(defface lispm-acp-ui-thought '((t :inherit shadow :slant italic))
  "Face for agent reasoning and thinking blocks."
  :group 'lispm-acp-ui)

(defface lispm-acp-ui-tool '((t :weight bold))
  "Face for tool call names."
  :group 'lispm-acp-ui)

(defface lispm-acp-ui-ok '((t :inherit success))
  "Face for completed tool call markers."
  :group 'lispm-acp-ui)

(defface lispm-acp-ui-error '((t :inherit error))
  "Face for failed tool calls and error notes."
  :group 'lispm-acp-ui)

(defface lispm-acp-ui-pending '((t :inherit warning))
  "Face for running tool calls and pending permission prompts."
  :group 'lispm-acp-ui)

(defface lispm-acp-ui-code '((t :inherit font-lock-constant-face))
  "Face for inline and fenced code in agent replies."
  :group 'lispm-acp-ui)

(defface lispm-acp-ui-accent '((t :inherit font-lock-keyword-face))
  "Face for the input prompt, spinner, and active menu selection."
  :group 'lispm-acp-ui)

(defcustom lispm-acp-ui-prompt "λ >> "
  "Prompt prefix displayed before user input."
  :type 'string
  :group 'lispm-acp-ui)

(defcustom lispm-acp-ui-preview-lines 3
  "Maximum lines of tool output shown before expanding with TAB."
  :type 'natnum
  :group 'lispm-acp-ui)

(defcustom lispm-acp-ui-menu-lines 8
  "Maximum slash-command menu items displayed at once."
  :type 'natnum
  :group 'lispm-acp-ui)

(defcustom lispm-acp-ui-render-interval 0.025
  "Seconds to coalesce rapid streaming redraws, or nil for immediate."
  :type '(choice (const :tag "Immediate" nil) number)
  :group 'lispm-acp-ui)

(defconst lispm-acp-ui--spinner ["·" "✢" "✳" "✶" "✻" "✽" "✻" "✶" "✳" "✢"]
  "Frames of the working indicator spinner.")

(defconst lispm-acp-ui--builtin-commands
  '(("mode"    "Switch ACP session mode")
    ("model"   "Switch ACP session model")
    ("approve" "Approve pending permission request")
    ("deny"    "Deny pending permission request")
    ("cancel"  "Interrupt the active turn")
    ("clear"   "Clear displayed transcript items")
    ("help"    "Show keyboard shortcuts and commands"))
  "Built-in slash commands available in the ACP chat composer.")

;;;; UI state model

(cl-defstruct (lispm-acp-ui-state (:constructor lispm-acp-ui-state--make))
  "Buffer-local UI state for one ACP chat buffer."
  title
  directory
  mode-id
  model-id
  (items nil)
  (expanded (make-hash-table :test #'equal))
  (busy-since nil)
  (spinner-index 0)
  (spinner-timer nil)
  (permission nil)
  (perm-choice 0)
  (history nil)
  (history-index nil)
  (saved-draft nil)
  (menu-choice 0)
  (available-commands nil)
  prompt-start
  input-start
  footer-overlay
  (render-timer nil)
  (redraw-pending nil)
  on-submit
  on-cancel
  on-permission
  on-set-mode
  on-set-model)

(defvar-local lispm-acp-ui--state nil
  "The `lispm-acp-ui-state' for the current ACP chat buffer.")
(put 'lispm-acp-ui--state 'permanent-local t)

;;;; Semantic predicates

(defun lispm-acp-ui-buffer-p (buffer)
  "Return non-nil when BUFFER is initialized with `lispm-acp-ui'."
  (and (buffer-live-p buffer)
       (lispm-acp-ui-state-p (buffer-local-value 'lispm-acp-ui--state buffer))))

(defun lispm-acp-ui-in-input-p ()
  "Return non-nil when point lies inside the editable composer region."
  (when-let* ((st lispm-acp-ui--state)
              (start (lispm-acp-ui-state-input-start st)))
    (and (markerp start) (marker-position start) (>= (point) start))))

(defun lispm-acp-ui-prompting-p ()
  "Return non-nil when a permission prompt is awaiting user choice."
  (and (lispm-acp-ui-state-p lispm-acp-ui--state)
       (not (null (lispm-acp-ui-state-permission lispm-acp-ui--state)))))

;;;; Pure formatting & Markdown rendering

(defun lispm-acp-ui--width ()
  "Return column width for rules and header boxes in the current buffer."
  (let ((win (get-buffer-window (current-buffer) t)))
    (max 40 (min 100 (1- (if win (window-max-chars-per-line win) 80))))))

(defun lispm-acp-ui--rule (&optional width)
  "Return a horizontal divider line of WIDTH columns."
  (propertize (make-string (or width (lispm-acp-ui--width)) ?─)
              'face 'lispm-acp-ui-dim))

(defun lispm-acp-ui--indent (text prefix &optional first)
  "Prefix each line of TEXT with PREFIX (or FIRST on line 1)."
  (let* ((lines (split-string text "\n"))
         (pad (make-string (string-width prefix) ?\s))
         (result (concat (or first prefix) (car lines)
                         (mapconcat (lambda (l) (concat "\n" prefix l))
                                    (cdr lines) ""))))
    (propertize result 'wrap-prefix pad)))

(defun lispm-acp-ui--render-inline (line)
  "Apply basic inline Markdown faces (headings, bold, inline code) to LINE."
  (save-match-data
    (let ((s (if (string-match "\\`#+ +\\(.*\\)\\'" line)
                 (propertize (match-string 1 line) 'face 'bold)
               line)))
      (setq s (replace-regexp-in-string
               "\\*\\*\\([^*\n]+\\)\\*\\*"
               (lambda (m) (propertize (match-string 1 m) 'face 'bold))
               s t t))
      (replace-regexp-in-string
       "`\\([^`\n]+\\)`"
       (lambda (m) (propertize (match-string 1 m) 'face 'lispm-acp-ui-code))
       s t t))))

(defun lispm-acp-ui--render-markdown (text)
  "Render Markdown TEXT with fenced code blocks and inline emphasis."
  (let ((lines (split-string text "\n"))
        (in-code nil)
        (out nil))
    (dolist (line lines)
      (cond
       ((string-prefix-p "```" (string-trim-left line))
        (setq in-code (not in-code))
        (push (propertize line 'face 'lispm-acp-ui-dim) out))
       (in-code
        (push (propertize line 'face 'lispm-acp-ui-code) out))
       (t
        (push (lispm-acp-ui--render-inline line) out))))
    (string-join (nreverse out) "\n")))

(defun lispm-acp-ui--render-header (st)
  "Render the session banner for UI state ST."
  (let* ((title (or (lispm-acp-ui-state-title st) "ACP"))
         (dir (abbreviate-file-name (or (lispm-acp-ui-state-directory st) default-directory)))
         (mode (lispm-acp-ui-state-mode-id st))
         (model (lispm-acp-ui-state-model-id st))
         (meta (delq nil (list (and mode (format "mode: %s" mode))
                               (and model (format "model: %s" model))))))
    (concat (propertize "◈ " 'face 'lispm-acp-ui-accent)
            (propertize title 'face 'bold)
            (propertize (format " · %s" dir) 'face 'lispm-acp-ui-dim)
            (if meta
                (propertize (format "  [%s]" (string-join meta " · "))
                            'face 'lispm-acp-ui-dim)
              "")
            "\n")))

(defun lispm-acp-ui--render-collapsible (key header body face expanded-p)
  "Render a collapsible item with KEY, HEADER, BODY, FACE, and EXPANDED-P."
  (let* ((trimmed (string-trim (or body "")))
         (lines (unless (string-empty-p trimmed) (split-string trimmed "\n")))
         (total (length lines))
         (preview (when lines
                    (if (or expanded-p (<= total lispm-acp-ui-preview-lines))
                        trimmed
                      (concat (string-join (seq-take lines lispm-acp-ui-preview-lines) "\n")
                              (format "\n… (%d more lines · TAB to expand)"
                                      (- total lispm-acp-ui-preview-lines))))))
         (block (concat header
                        (when preview
                          (concat "\n"
                                  (lispm-acp-ui--indent
                                   (propertize preview 'face face)
                                   "     " "  ⎿  "))))))
    (propertize block 'lispm-acp-item-key key)))

(defun lispm-acp-ui--tool-dot (status)
  "Return a status-colored bullet for tool STATUS string."
  (let ((face (cond
               ((member status '("completed" "done")) 'lispm-acp-ui-ok)
               ((member status '("failed" "cancelled" "error")) 'lispm-acp-ui-error)
               (t 'lispm-acp-ui-pending))))
    (propertize "⏺ " 'face face)))

(defun lispm-acp-ui--render-item (st item)
  "Render a single transcript ITEM for state ST into a propertized string."
  (let* ((kind (plist-get item :kind))
         (key (plist-get item :key))
         (expanded-p (and key (gethash key (lispm-acp-ui-state-expanded st)))))
    (pcase kind
      ('user
       (lispm-acp-ui--indent
        (propertize (or (plist-get item :text) "") 'face 'lispm-acp-ui-user)
        (make-string (string-width lispm-acp-ui-prompt) ?\s)
        (propertize lispm-acp-ui-prompt 'face 'lispm-acp-ui-accent)))
      ('text
       (lispm-acp-ui--indent
        (lispm-acp-ui--render-markdown (or (plist-get item :text) ""))
        "  "
        (propertize "⏺ " 'face 'lispm-acp-ui-accent)))
      ('thought
       (let* ((text (string-trim (or (plist-get item :text) "")))
              (first-line (car (split-string text "\n")))
              (label (if expanded-p
                         (propertize "✻ Thinking" 'face 'lispm-acp-ui-thought)
                       (propertize (format "✻ Thinking: %s"
                                           (truncate-string-to-width first-line 60 nil nil "…"))
                                   'face 'lispm-acp-ui-thought))))
         (if expanded-p
             (lispm-acp-ui--render-collapsible key label text 'lispm-acp-ui-thought t)
           (propertize label 'lispm-acp-item-key key))))
      ('tool
       (let* ((title (or (plist-get item :title) "tool"))
              (status (or (plist-get item :status) "in_progress"))
              (input (plist-get item :input))
              (output (plist-get item :text))
              (header (concat (lispm-acp-ui--tool-dot status)
                              (propertize title 'face 'lispm-acp-ui-tool)
                              (when (and (stringp input) (not (string-empty-p input)))
                                (propertize (format " (%s)" input) 'face 'lispm-acp-ui-dim)))))
         (lispm-acp-ui--render-collapsible
          key header output
          (if (member status '("failed" "cancelled" "error"))
              'lispm-acp-ui-error
            'lispm-acp-ui-dim)
          expanded-p)))
      ('plan
       (let* ((entries (plist-get item :entries))
              (body (mapconcat
                     (lambda (e)
                       (format "[%s] %s"
                               (or (plist-get e :status) "pending")
                               (or (plist-get e :content) "")))
                     entries "\n")))
         (concat (propertize "⏺ " 'face 'lispm-acp-ui-accent)
                 (propertize "Plan" 'face 'lispm-acp-ui-tool)
                 (when (not (string-empty-p body))
                   (concat "\n" (lispm-acp-ui--indent
                                 (propertize body 'face 'lispm-acp-ui-dim)
                                 "     " "  ⎿  "))))))
      ('note
       (let ((face (pcase (plist-get item :level)
                     ('error 'lispm-acp-ui-error)
                     ('warning 'lispm-acp-ui-pending)
                     ('accent 'lispm-acp-ui-accent)
                     (_ 'lispm-acp-ui-dim))))
         (propertize (or (plist-get item :text) "") 'face face)))
      (_ ""))))

(defun lispm-acp-ui--render-status (st)
  "Render the working spinner or pending permission card for state ST."
  (let ((parts nil))
    (when-let* ((since (lispm-acp-ui-state-busy-since st)))
      (let ((frame (aref lispm-acp-ui--spinner
                         (mod (lispm-acp-ui-state-spinner-index st)
                              (length lispm-acp-ui--spinner))))
            (secs (max 0 (floor (- (float-time) since)))))
        (push (concat (propertize (format "%s Working…" frame) 'face 'lispm-acp-ui-accent)
                      (propertize (format " (%ds · C-c C-c to interrupt)" secs)
                                  'face 'lispm-acp-ui-dim))
              parts)))
    (when-let* ((perm (lispm-acp-ui-state-permission st)))
      (let* ((title (or (plist-get perm :title) "Tool action"))
             (options (or (plist-get perm :options)
                          '((:optionId "allow" :name "Allow" :kind "allow_once")
                            (:optionId "deny" :name "Deny" :kind "reject_once"))))
             (choice (min (lispm-acp-ui-state-perm-choice st)
                          (max 0 (1- (length options)))))
             (opt-lines
              (cl-loop for opt in options
                       for idx from 0
                       for label = (format "%d. %s" (1+ idx)
                                           (or (plist-get opt :name)
                                               (plist-get opt :kind)
                                               (plist-get opt :optionId)))
                       collect (if (= idx choice)
                                   (propertize (concat "  ❯ " label) 'face 'lispm-acp-ui-accent)
                                 (propertize (concat "    " label) 'face 'lispm-acp-ui-dim)))))
        (push (concat (propertize (format "⚠ Permission required: %s" title)
                                  'face 'lispm-acp-ui-pending)
                      "\n" (string-join opt-lines "\n"))
              parts)))
    (when parts
      (string-join (nreverse parts) "\n"))))

;;;; Slash-command menu & footer

(defun lispm-acp-ui--all-commands (st)
  "Return combined built-in and agent-advertised slash commands for ST."
  (let ((dynamic (mapcar (lambda (cmd)
                           (list (or (plist-get cmd :name) "")
                                 (or (plist-get cmd :description) "Agent command")))
                         (lispm-acp-ui-state-available-commands st))))
    (append lispm-acp-ui--builtin-commands
            (seq-remove (lambda (c)
                          (or (string-empty-p (car c))
                              (assoc (car c) lispm-acp-ui--builtin-commands)))
                        dynamic))))

(defun lispm-acp-ui-input ()
  "Return the current text in the composer."
  (if-let* ((st lispm-acp-ui--state)
            (start (lispm-acp-ui-state-input-start st))
            ((marker-position start)))
      (buffer-substring-no-properties start (point-max))
    ""))

(defun lispm-acp-ui-set-input (text)
  "Replace the composer text with TEXT."
  (when-let* ((st lispm-acp-ui--state)
              (start (lispm-acp-ui-state-input-start st))
              ((marker-position start)))
    (let ((inhibit-read-only t))
      (delete-region start (point-max))
      (goto-char (point-max))
      (insert text))
    (lispm-acp-ui--update-footer)))

(defun lispm-acp-ui-insert-input (text)
  "Insert TEXT into the composer of the current ACP buffer without submitting."
  (when-let* ((st lispm-acp-ui--state)
              (start (lispm-acp-ui-state-input-start st))
              ((marker-position start)))
    (let ((inhibit-read-only t))
      (goto-char (point-max))
      (insert text))
    (lispm-acp-ui--update-footer)))

(defun lispm-acp-ui--menu ()
  "Return matching slash commands when the composer starts with `/', else nil."
  (when-let* ((st lispm-acp-ui--state)
              (input (lispm-acp-ui-input)))
    (save-match-data
      (when (let ((case-fold-search nil))
              (string-match "\\`/\\([A-Za-z0-9_-]*\\)\\'" input))
        (let* ((word (downcase (match-string 1 input)))
               (all (lispm-acp-ui--all-commands st))
               (prefix (seq-filter (lambda (c) (string-prefix-p word (car c))) all)))
          (append prefix
                  (seq-filter (lambda (c)
                                (and (not (memq c prefix)) (string-search word (car c))))
                              all)))))))

(defun lispm-acp-ui--menu-lines (menu choice)
  "Format slash-command MENU with CHOICE highlighted."
  (let* ((chosen (min choice (max 0 (1- (length menu)))))
         (start (max 0 (- chosen (1- lispm-acp-ui-menu-lines))))
         (end (min (1- (length menu)) (+ start lispm-acp-ui-menu-lines -1)))
         (width (+ 2 (apply #'max 8 (mapcar (lambda (c) (string-width (car c))) menu)))))
    (mapconcat
     (lambda (idx)
       (pcase-let* ((`(,name ,doc) (nth idx menu))
                    (line (concat "/" name (make-string (max 1 (- width (string-width name))) ?\s)
                                  doc)))
         (if (= idx chosen)
             (propertize (concat "❯ " line) 'face 'lispm-acp-ui-accent)
           (concat "  " (propertize line 'face 'lispm-acp-ui-dim)))))
     (number-sequence start end)
     "\n")))

(defun lispm-acp-ui--update-footer (&rest changed)
  "Update the bottom rule, placeholder, hints, or slash-command menu overlay.
When CHANGED is non-nil (such as from `after-change-functions'), reset
the active slash-menu selection to the first item."
  (when-let* ((st lispm-acp-ui--state)
              (ov (lispm-acp-ui-state-footer-overlay st))
              ((overlayp ov)))
    (when changed
      (setf (lispm-acp-ui-state-menu-choice st) 0))
    (save-match-data
      (let* ((menu (lispm-acp-ui--menu))
             (empty-p (string-empty-p (lispm-acp-ui-input)))
             (hint (if (display-graphic-p)
                       "  / for commands · RET send · S-RET newline · TAB expand · C-c C-c interrupt"
                     "  / for commands · RET send · C-j newline · TAB expand · C-c C-c interrupt"))
             (placeholder
              (if empty-p
                  (propertize
                   (if (lispm-acp-ui-prompting-p)
                       "Choose above with 1..9 or C-c C-a / C-c C-d"
                     "Ask anything, or type / for commands")
                   'face 'lispm-acp-ui-dim)
                ""))
             (below (if menu
                        (lispm-acp-ui--menu-lines menu (lispm-acp-ui-state-menu-choice st))
                      (propertize hint 'face 'lispm-acp-ui-dim))))
        (move-overlay ov (point-max) (point-max))
        (overlay-put ov 'after-string
                     (concat placeholder "\n" (lispm-acp-ui--rule) "\n" below))))))

;;;; Coalesced redraw & spinner

(defun lispm-acp-ui-redraw (buffer)
  "Redraw the read-only transcript area of ACP chat BUFFER."
  (when (lispm-acp-ui-buffer-p buffer)
    (with-current-buffer buffer
      (let ((st lispm-acp-ui--state))
        (when-let* ((timer (lispm-acp-ui-state-render-timer st)))
          (cancel-timer timer)
          (setf (lispm-acp-ui-state-render-timer st) nil))
        (setf (lispm-acp-ui-state-redraw-pending st) nil)
        (let* ((inhibit-read-only t)
               (inhibit-modification-hooks t)
               (old-start (marker-position (lispm-acp-ui-state-prompt-start st)))
               (old-input-start (marker-position (lispm-acp-ui-state-input-start st)))
               (was-in-input (>= (point) old-input-start))
               (input-offset (- (point) old-input-start))
               (old-point (point))
               (rendered-items (delq nil (mapcar (lambda (it)
                                                   (let ((s (lispm-acp-ui--render-item st it)))
                                                     (unless (string-empty-p s) s)))
                                                 (lispm-acp-ui-state-items st))))
               (status (lispm-acp-ui--render-status st))
               (body (concat (lispm-acp-ui--render-header st)
                             (when rendered-items
                               (concat "\n" (string-join rendered-items "\n\n") "\n"))
                             (when status (concat "\n" status "\n"))
                             "\n" (lispm-acp-ui--rule) "\n")))
          (delete-region (point-min) old-start)
          (goto-char (point-min))
          (insert body)
          (add-text-properties (point-min) (point)
                               '(read-only t front-sticky (read-only) rear-nonsticky (read-only)))
          (set-marker (lispm-acp-ui-state-prompt-start st) (point))
          (let ((prompt-len (length lispm-acp-ui-prompt)))
            (set-marker (lispm-acp-ui-state-input-start st)
                        (min (point-max) (+ (point) prompt-len))))
          (if was-in-input
              (goto-char (min (point-max)
                              (+ (marker-position (lispm-acp-ui-state-input-start st))
                                 (max 0 input-offset))))
            (goto-char (min old-point (marker-position (lispm-acp-ui-state-prompt-start st)))))
          (lispm-acp-ui--update-footer)
          (when was-in-input
            (when-let* ((win (get-buffer-window buffer)))
              (set-window-point win (point)))))))))

(defun lispm-acp-ui--schedule-redraw (buffer &optional immediate)
  "Schedule a coalesced redraw for BUFFER (or run immediately when IMMEDIATE)."
  (when (lispm-acp-ui-buffer-p buffer)
    (let ((st (buffer-local-value 'lispm-acp-ui--state buffer)))
      (setf (lispm-acp-ui-state-redraw-pending st) t)
      (if (or immediate
              (not (and (numberp lispm-acp-ui-render-interval)
                        (> lispm-acp-ui-render-interval 0))))
          (lispm-acp-ui-redraw buffer)
        (unless (lispm-acp-ui-state-render-timer st)
          (setf (lispm-acp-ui-state-render-timer st)
                (run-at-time lispm-acp-ui-render-interval nil
                             #'lispm-acp-ui-redraw buffer)))))))

(defun lispm-acp-ui--tick-spinner (buffer)
  "Advance spinner animation in BUFFER while busy."
  (if (not (lispm-acp-ui-buffer-p buffer))
      nil
    (let ((st (buffer-local-value 'lispm-acp-ui--state buffer)))
      (if (lispm-acp-ui-state-busy-since st)
          (progn
            (cl-incf (lispm-acp-ui-state-spinner-index st))
            (when (get-buffer-window buffer t)
              (lispm-acp-ui-redraw buffer)))
        (when-let* ((timer (lispm-acp-ui-state-spinner-timer st)))
          (cancel-timer timer)
          (setf (lispm-acp-ui-state-spinner-timer st) nil))))))

;;;; Interactive commands & keymap

(defun lispm-acp-ui--run-slash-command (name arg)
  "Execute built-in slash command NAME with ARG, or forward to `on-submit'."
  (let ((st lispm-acp-ui--state))
    (pcase name
      ("mode"
       (if-let* ((fn (lispm-acp-ui-state-on-set-mode st)))
           (funcall fn (unless (string-blank-p arg) (string-trim arg)))
         (message "Mode switching is not configured")))
      ("model"
       (if-let* ((fn (lispm-acp-ui-state-on-set-model st)))
           (funcall fn (unless (string-blank-p arg) (string-trim arg)))
         (message "Model switching is not configured")))
      ("approve" (lispm-acp-ui-approve))
      ("deny" (lispm-acp-ui-deny))
      ("cancel" (lispm-acp-ui-cancel))
      ("clear"
       (setf (lispm-acp-ui-state-items st) nil)
       (lispm-acp-ui-redraw (current-buffer)))
      ("help"
       (lispm-acp-ui-push-note
        (current-buffer)
        (concat "Commands: /mode, /model, /approve, /deny, /cancel, /clear, /help\n"
                "Keys: RET send · S-RET/C-j newline · TAB expand · M-p/M-n history · C-c C-c cancel")
        'dim t))
      (_
       (when-let* ((fn (lispm-acp-ui-state-on-submit st)))
         (funcall fn (string-trim (concat "/" name (if (string-empty-p arg) "" (concat " " arg))))))))))

(defun lispm-acp-ui-submit ()
  "Submit composer input, execute a slash command, or toggle item at point."
  (interactive)
  (let ((st lispm-acp-ui--state))
    (cond
     ((not (lispm-acp-ui-in-input-p))
      (if (get-text-property (point) 'lispm-acp-item-key)
          (lispm-acp-ui-toggle-expand)
        (goto-char (point-max))))
     ((lispm-acp-ui--menu)
      (let* ((menu (lispm-acp-ui--menu))
             (idx (min (lispm-acp-ui-state-menu-choice st) (1- (length menu))))
             (cmd (car (nth idx menu))))
        (lispm-acp-ui-set-input "")
        (lispm-acp-ui--run-slash-command cmd "")))
     ((and (lispm-acp-ui-prompting-p) (string-empty-p (lispm-acp-ui-input)))
      (lispm-acp-ui--choose-permission (lispm-acp-ui-state-perm-choice st)))
     (t
      (let ((raw (string-trim (lispm-acp-ui-input))))
        (unless (string-empty-p raw)
          (push raw (lispm-acp-ui-state-history st))
          (setf (lispm-acp-ui-state-history-index st) nil
                (lispm-acp-ui-state-saved-draft st) nil)
          (lispm-acp-ui-set-input "")
          (if (string-match "\\`/\\([A-Za-z0-9_-]+\\)\\(?:[ \t]+\\(.*\\)\\)?\\'" raw)
              (lispm-acp-ui--run-slash-command (match-string 1 raw)
                                               (or (match-string 2 raw) ""))
            (when-let* ((fn (lispm-acp-ui-state-on-submit st)))
              (funcall fn raw)))))))))

(defun lispm-acp-ui-newline ()
  "Insert a newline inside the composer."
  (interactive)
  (unless (lispm-acp-ui-in-input-p)
    (goto-char (point-max)))
  (insert "\n")
  (lispm-acp-ui--update-footer))

(defun lispm-acp-ui-toggle-expand ()
  "Toggle expanded view for the collapsible item at point."
  (interactive)
  (when-let* ((st lispm-acp-ui--state))
    (if (and (lispm-acp-ui-in-input-p) (lispm-acp-ui--menu))
        (let* ((menu (lispm-acp-ui--menu))
               (idx (min (lispm-acp-ui-state-menu-choice st) (1- (length menu)))))
          (lispm-acp-ui-set-input (concat "/" (car (nth idx menu)) " ")))
      (when-let* ((key (get-text-property (point) 'lispm-acp-item-key)))
        (let ((table (lispm-acp-ui-state-expanded st)))
          (if (gethash key table)
              (remhash key table)
            (puthash key t table))
          (lispm-acp-ui-redraw (current-buffer)))))))

(defun lispm-acp-ui-history-prev ()
  "Replace composer text with the previous sent message."
  (interactive)
  (when-let* ((st lispm-acp-ui--state)
              (hist (lispm-acp-ui-state-history st)))
    (let* ((idx (lispm-acp-ui-state-history-index st))
           (next (if idx (min (1+ idx) (1- (length hist))) 0)))
      (unless idx
        (setf (lispm-acp-ui-state-saved-draft st) (lispm-acp-ui-input)))
      (setf (lispm-acp-ui-state-history-index st) next)
      (lispm-acp-ui-set-input (nth next hist)))))

(defun lispm-acp-ui-history-next ()
  "Replace composer text with the next sent message or saved draft."
  (interactive)
  (when-let* ((st lispm-acp-ui--state)
              (idx (lispm-acp-ui-state-history-index st)))
    (if (> idx 0)
        (let ((next (1- idx)))
          (setf (lispm-acp-ui-state-history-index st) next)
          (lispm-acp-ui-set-input (nth next (lispm-acp-ui-state-history st))))
      (setf (lispm-acp-ui-state-history-index st) nil)
      (lispm-acp-ui-set-input (or (lispm-acp-ui-state-saved-draft st) "")))))

(defun lispm-acp-ui-next-line ()
  "Move down in the slash menu or permission prompt, else `next-line'."
  (interactive)
  (let ((st lispm-acp-ui--state))
    (cond
     ((and (lispm-acp-ui-in-input-p) (lispm-acp-ui--menu))
      (let ((len (length (lispm-acp-ui--menu))))
        (setf (lispm-acp-ui-state-menu-choice st)
              (mod (1+ (lispm-acp-ui-state-menu-choice st)) len))
        (lispm-acp-ui--update-footer)))
     ((and (lispm-acp-ui-prompting-p) (string-empty-p (lispm-acp-ui-input)))
      (let ((len (max 1 (length (plist-get (lispm-acp-ui-state-permission st) :options)))))
        (setf (lispm-acp-ui-state-perm-choice st)
              (mod (1+ (lispm-acp-ui-state-perm-choice st)) len))
        (lispm-acp-ui-redraw (current-buffer))))
     (t (call-interactively #'next-line)))))

(defun lispm-acp-ui-previous-line ()
  "Move up in the slash menu or permission prompt, else `previous-line'."
  (interactive)
  (let ((st lispm-acp-ui--state))
    (cond
     ((and (lispm-acp-ui-in-input-p) (lispm-acp-ui--menu))
      (let ((len (length (lispm-acp-ui--menu))))
        (setf (lispm-acp-ui-state-menu-choice st)
              (mod (1- (lispm-acp-ui-state-menu-choice st)) len))
        (lispm-acp-ui--update-footer)))
     ((and (lispm-acp-ui-prompting-p) (string-empty-p (lispm-acp-ui-input)))
      (let ((len (max 1 (length (plist-get (lispm-acp-ui-state-permission st) :options)))))
        (setf (lispm-acp-ui-state-perm-choice st)
              (mod (1- (lispm-acp-ui-state-perm-choice st)) len))
        (lispm-acp-ui-redraw (current-buffer))))
     (t (call-interactively #'previous-line)))))

(defun lispm-acp-ui--choose-permission (index)
  "Resolve the pending permission prompt using 0-based option INDEX."
  (when-let* ((st lispm-acp-ui--state)
              (perm (lispm-acp-ui-state-permission st))
              (fn (lispm-acp-ui-state-on-permission st)))
    (let* ((options (plist-get perm :options))
           (opt (nth index options))
           (opt-id (plist-get opt :optionId))
           (allow-p (not (member (plist-get opt :kind) '("reject_once" "reject_always")))))
      (funcall fn allow-p opt-id))))

(defun lispm-acp-ui-digit-choice ()
  "Choose numbered permission option when prompting, else insert the digit."
  (interactive)
  (let ((idx (- last-command-event ?1)))
    (if (and (lispm-acp-ui-prompting-p)
             (lispm-acp-ui-in-input-p)
             (string-empty-p (lispm-acp-ui-input))
             (>= idx 0)
             (< idx (length (plist-get (lispm-acp-ui-state-permission lispm-acp-ui--state) :options))))
        (lispm-acp-ui--choose-permission idx)
      (call-interactively #'self-insert-command))))

(defun lispm-acp-ui-approve ()
  "Approve the oldest pending ACP permission request."
  (interactive)
  (when-let* ((st lispm-acp-ui--state)
              (fn (lispm-acp-ui-state-on-permission st)))
    (funcall fn t nil)))

(defun lispm-acp-ui-deny ()
  "Deny the oldest pending ACP permission request."
  (interactive)
  (when-let* ((st lispm-acp-ui--state)
              (fn (lispm-acp-ui-state-on-permission st)))
    (funcall fn nil nil)))

(defun lispm-acp-ui-cancel ()
  "Cancel the active ACP turn."
  (interactive)
  (when-let* ((st lispm-acp-ui--state)
              (fn (lispm-acp-ui-state-on-cancel st)))
    (funcall fn)))

(defun lispm-acp-ui-mode-command ()
  "Invoke the mode-switching callback."
  (interactive)
  (when-let* ((st lispm-acp-ui--state)
              (fn (lispm-acp-ui-state-on-set-mode st)))
    (funcall fn nil)))

(defun lispm-acp-ui-model-command ()
  "Invoke the model-switching callback."
  (interactive)
  (when-let* ((st lispm-acp-ui--state)
              (fn (lispm-acp-ui-state-on-set-model st)))
    (funcall fn nil)))

(defvar-keymap lispm-acp-ui-mode-map
  :doc "Keymap for `lispm-acp-ui-mode'."
  "RET" #'lispm-acp-ui-submit
  "S-<return>" #'lispm-acp-ui-newline
  "C-j" #'lispm-acp-ui-newline
  "TAB" #'lispm-acp-ui-toggle-expand
  "M-p" #'lispm-acp-ui-history-prev
  "M-n" #'lispm-acp-ui-history-next
  "C-n" #'lispm-acp-ui-next-line
  "C-p" #'lispm-acp-ui-previous-line
  "C-c C-a" #'lispm-acp-ui-approve
  "C-c C-d" #'lispm-acp-ui-deny
  "C-c C-m" #'lispm-acp-ui-mode-command
  "C-c C-M" #'lispm-acp-ui-model-command
  "C-c C-c" #'lispm-acp-ui-cancel
  "1" #'lispm-acp-ui-digit-choice
  "2" #'lispm-acp-ui-digit-choice
  "3" #'lispm-acp-ui-digit-choice
  "4" #'lispm-acp-ui-digit-choice)

(define-derived-mode lispm-acp-ui-mode text-mode "LispM-ACP"
  "Major mode for interacting with an ACP coding agent in chat layout."
  (setq-local truncate-lines nil)
  (setq-local word-wrap t)
  (add-hook 'after-change-functions #'lispm-acp-ui--update-footer nil t))

;;;; Public event-push & lifecycle API

(cl-defun lispm-acp-ui-init (buffer &key title directory mode-id model-id
                                    on-submit on-cancel on-permission
                                    on-set-mode on-set-model)
  "Initialize BUFFER with the ACP chat UI and return BUFFER.
TITLE, DIRECTORY, MODE-ID, and MODEL-ID populate the header.  ON-SUBMIT,
ON-CANCEL, ON-PERMISSION, ON-SET-MODE, and ON-SET-MODEL wire interactive
actions to the caller's ACP session."
  (with-current-buffer buffer
    (unless (derived-mode-p 'lispm-acp-ui-mode)
      (lispm-acp-ui-mode))
    (let ((inhibit-read-only t)
          (inhibit-modification-hooks t))
      (erase-buffer)
      (let* ((prompt-mark (copy-marker (point-min)))
             (prompt-str (propertize lispm-acp-ui-prompt
                                     'face 'lispm-acp-ui-accent
                                     'read-only t
                                     'front-sticky '(read-only)
                                     'rear-nonsticky '(read-only face)))
             (_ (insert prompt-str))
             (input-mark (copy-marker (point)))
             (ov (make-overlay (point-max) (point-max) nil t t))
             (st (lispm-acp-ui-state--make
                  :title title
                  :directory (or directory default-directory)
                  :mode-id mode-id
                  :model-id model-id
                  :prompt-start prompt-mark
                  :input-start input-mark
                  :footer-overlay ov
                  :on-submit on-submit
                  :on-cancel on-cancel
                  :on-permission on-permission
                  :on-set-mode on-set-mode
                  :on-set-model on-set-model)))
        (setq lispm-acp-ui--state st)
        (goto-char input-mark)))
    (lispm-acp-ui-redraw buffer))
  buffer)

(defun lispm-acp-ui-cleanup (buffer)
  "Cancel UI timers owned by BUFFER."
  (when (lispm-acp-ui-buffer-p buffer)
    (let ((st (buffer-local-value 'lispm-acp-ui--state buffer)))
      (when-let* ((timer (lispm-acp-ui-state-render-timer st)))
        (cancel-timer timer)
        (setf (lispm-acp-ui-state-render-timer st) nil))
      (when-let* ((timer (lispm-acp-ui-state-spinner-timer st)))
        (cancel-timer timer)
        (setf (lispm-acp-ui-state-spinner-timer st) nil)))))

(defun lispm-acp-ui-push-user (buffer text)
  "Append user prompt TEXT to BUFFER's transcript."
  (when (lispm-acp-ui-buffer-p buffer)
    (let ((st (buffer-local-value 'lispm-acp-ui--state buffer)))
      (setf (lispm-acp-ui-state-items st)
            (append (lispm-acp-ui-state-items st)
                    (list (list :kind 'user :text text))))
      (lispm-acp-ui--schedule-redraw buffer t))))

(defun lispm-acp-ui-append-text (buffer chunk)
  "Append streaming assistant text CHUNK to BUFFER."
  (when (and (lispm-acp-ui-buffer-p buffer) (stringp chunk) (not (string-empty-p chunk)))
    (let* ((st (buffer-local-value 'lispm-acp-ui--state buffer))
           (items (lispm-acp-ui-state-items st))
           (last-item (car (last items))))
      (if (and last-item (eq (plist-get last-item :kind) 'text))
          (plist-put last-item :text (concat (or (plist-get last-item :text) "") chunk))
        (setf (lispm-acp-ui-state-items st)
              (append items (list (list :kind 'text :text chunk)))))
      (lispm-acp-ui--schedule-redraw buffer))))

(defun lispm-acp-ui-append-thought (buffer chunk)
  "Append streaming assistant reasoning CHUNK to BUFFER."
  (when (and (lispm-acp-ui-buffer-p buffer) (stringp chunk) (not (string-empty-p chunk)))
    (let* ((st (buffer-local-value 'lispm-acp-ui--state buffer))
           (items (lispm-acp-ui-state-items st))
           (last-item (car (last items))))
      (if (and last-item (eq (plist-get last-item :kind) 'thought))
          (plist-put last-item :text (concat (or (plist-get last-item :text) "") chunk))
        (setf (lispm-acp-ui-state-items st)
              (append items (list (list :kind 'thought
                                        :key (format "thought-%d" (length items))
                                        :text chunk)))))
      (lispm-acp-ui--schedule-redraw buffer))))

(defun lispm-acp-ui-upsert-tool (buffer id title status &optional input text)
  "Insert or update tool call ID in BUFFER with TITLE, STATUS, INPUT, and TEXT."
  (when (lispm-acp-ui-buffer-p buffer)
    (let* ((st (buffer-local-value 'lispm-acp-ui--state buffer))
           (key (format "tool-%s" (or id (length (lispm-acp-ui-state-items st)))))
           (existing (seq-find (lambda (it)
                                 (and (eq (plist-get it :kind) 'tool)
                                      (equal (plist-get it :key) key)))
                               (lispm-acp-ui-state-items st))))
      (if existing
          (progn
            (when title (plist-put existing :title title))
            (when status (plist-put existing :status status))
            (when input (plist-put existing :input input))
            (when (and (stringp text) (not (string-empty-p text)))
              (plist-put existing :text text)))
        (setf (lispm-acp-ui-state-items st)
              (append (lispm-acp-ui-state-items st)
                      (list (list :kind 'tool :key key :title title
                                  :status status :input input :text text)))))
      (lispm-acp-ui--schedule-redraw buffer))))

(defun lispm-acp-ui-set-plan (buffer entries)
  "Display ACP plan ENTRIES in BUFFER."
  (when (and (lispm-acp-ui-buffer-p buffer) (listp entries) entries)
    (let* ((st (buffer-local-value 'lispm-acp-ui--state buffer))
           (items (lispm-acp-ui-state-items st))
           (last-item (car (last items))))
      (if (and last-item (eq (plist-get last-item :kind) 'plan))
          (plist-put last-item :entries entries)
        (setf (lispm-acp-ui-state-items st)
              (append items (list (list :kind 'plan :entries entries)))))
      (lispm-acp-ui--schedule-redraw buffer))))

(defun lispm-acp-ui-push-note (buffer text &optional level immediate)
  "Append system note TEXT to BUFFER with optional LEVEL.
LEVEL is one of `dim', `accent', `warning', or `error'.  Flush
immediately when IMMEDIATE is non-nil."
  (when (and (lispm-acp-ui-buffer-p buffer) (stringp text) (not (string-empty-p text)))
    (let ((st (buffer-local-value 'lispm-acp-ui--state buffer)))
      (setf (lispm-acp-ui-state-items st)
            (append (lispm-acp-ui-state-items st)
                    (list (list :kind 'note :text text :level (or level 'dim)))))
      (lispm-acp-ui--schedule-redraw buffer immediate))))

(defun lispm-acp-ui-set-busy (buffer busy-p)
  "Set working indicator state in BUFFER to BUSY-P."
  (when (lispm-acp-ui-buffer-p buffer)
    (let ((st (buffer-local-value 'lispm-acp-ui--state buffer)))
      (if busy-p
          (unless (lispm-acp-ui-state-busy-since st)
            (setf (lispm-acp-ui-state-busy-since st) (float-time)
                  (lispm-acp-ui-state-spinner-index st) 0)
            (unless (lispm-acp-ui-state-spinner-timer st)
              (setf (lispm-acp-ui-state-spinner-timer st)
                    (run-at-time 0.15 0.15 #'lispm-acp-ui--tick-spinner buffer))))
        (setf (lispm-acp-ui-state-busy-since st) nil)
        (when-let* ((timer (lispm-acp-ui-state-spinner-timer st)))
          (cancel-timer timer)
          (setf (lispm-acp-ui-state-spinner-timer st) nil)))
      (lispm-acp-ui--schedule-redraw buffer t))))

(defun lispm-acp-ui-set-permission (buffer permission)
  "Show or clear inline PERMISSION prompt in BUFFER."
  (when (lispm-acp-ui-buffer-p buffer)
    (let ((st (buffer-local-value 'lispm-acp-ui--state buffer)))
      (setf (lispm-acp-ui-state-permission st) permission
            (lispm-acp-ui-state-perm-choice st) 0)
      (lispm-acp-ui--schedule-redraw buffer t))))

(cl-defun lispm-acp-ui-set-metadata (buffer &key mode-id model-id available-commands)
  "Update header metadata and available slash commands in BUFFER.
MODE-ID, MODEL-ID, and AVAILABLE-COMMANDS update the corresponding slots."
  (when (lispm-acp-ui-buffer-p buffer)
    (let ((st (buffer-local-value 'lispm-acp-ui--state buffer)))
      (when mode-id (setf (lispm-acp-ui-state-mode-id st) mode-id))
      (when model-id (setf (lispm-acp-ui-state-model-id st) model-id))
      (when available-commands
        (setf (lispm-acp-ui-state-available-commands st) available-commands))
      (lispm-acp-ui--schedule-redraw buffer t))))

(provide 'lispm-acp-ui)
;;; lispm-acp-ui.el ends here
