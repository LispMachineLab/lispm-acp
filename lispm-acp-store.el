;;; lispm-acp-store.el --- Persistent session index for ACP agents -*- lexical-binding: t; -*-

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

;; Atomic, read-safe `.eld' persistence for ACP session metadata so recorded
;; ACP sessions survive Emacs restarts and can be resumed via `session/load'.

;;; Code:

(require 'cl-lib)
(require 'seq)

(defvar lispm-acp-store-file
  (expand-file-name "lispm-acp-sessions.eld" user-emacs-directory)
  "File storing recorded ACP session metadata as an Emacs Lisp data list.
When nil, session persistence is disabled and records stay in memory only.")

(defvar lispm-acp-store--records (make-hash-table :test #'equal)
  "In-memory ACP session records keyed by `(AGENT . SESSION-ID)'.")

(defvar lispm-acp-store--loaded-file nil
  "Path of the store file last loaded into `lispm-acp-store--records'.")

;;;; Pure record helpers

(defun lispm-acp-store--valid-record-p (record)
  "Return non-nil when RECORD is a well-formed ACP session plist."
  (and (listp record)
       (symbolp (plist-get record :agent))
       (stringp (plist-get record :id))
       (stringp (plist-get record :cwd))))

(defun lispm-acp-store--normalize-record (record)
  "Return a fresh canonical plist copy of RECORD."
  (list :agent (plist-get record :agent)
        :id (plist-get record :id)
        :cwd (plist-get record :cwd)
        :title (plist-get record :title)
        :started (plist-get record :started)
        :time (or (plist-get record :time) (plist-get record :started) 0.0)
        :file (plist-get record :file)))

;;;; Persistence effects

(defun lispm-acp-store-load (&optional force)
  "Load ACP session records from `lispm-acp-store-file' into memory.
When FORCE is non-nil, reload even if the same file was already loaded."
  (when (and (stringp lispm-acp-store-file)
             (or force (not (equal lispm-acp-store--loaded-file lispm-acp-store-file))))
    (clrhash lispm-acp-store--records)
    (setq lispm-acp-store--loaded-file lispm-acp-store-file)
    (when (file-readable-p lispm-acp-store-file)
      (condition-case nil
          (let ((data (with-temp-buffer
                        (insert-file-contents lispm-acp-store-file)
                        (goto-char (point-min))
                        (read (current-buffer)))))
            (when (listp data)
              (dolist (rec data)
                (when (lispm-acp-store--valid-record-p rec)
                  (let ((norm (lispm-acp-store--normalize-record rec)))
                    (puthash (cons (plist-get norm :agent) (plist-get norm :id))
                             norm
                             lispm-acp-store--records))))))
        ((file-error end-of-file invalid-read-syntax) nil))))
  lispm-acp-store--records)

(defun lispm-acp-store-save ()
  "Atomically write all in-memory ACP session records to `lispm-acp-store-file'."
  (when (stringp lispm-acp-store-file)
    (let ((dir (file-name-directory lispm-acp-store-file))
          (records nil)
          (coding-system-for-write 'utf-8-unix))
      (make-directory dir t)
      (let ((tmp (make-temp-file (expand-file-name ".lispm-acp-sessions-" dir))))
        (maphash (lambda (_k rec) (push (copy-sequence rec) records))
                 lispm-acp-store--records)
        (setq records (sort records
                            (lambda (a b)
                              (> (or (plist-get a :time) 0)
                                 (or (plist-get b :time) 0)))))
        (unwind-protect
            (progn
              (with-temp-file tmp
                (let ((print-length nil)
                      (print-level nil))
                  (prin1 records (current-buffer))
                  (insert "\n")))
              (rename-file tmp lispm-acp-store-file t)
              (setq lispm-acp-store--loaded-file lispm-acp-store-file))
          (when (file-exists-p tmp)
            (delete-file tmp)))))))

;;;; Public store operations

(defun lispm-acp-store-upsert (agent id cwd title started &optional time)
  "Insert or update the ACP session record for AGENT and ID.
CWD, TITLE, STARTED, and optional TIME populate the stored plist.
Preserves an existing custom title when updating an already known session
unless TITLE is explicitly provided and no record exists yet."
  (lispm-acp-store-load)
  (when (and (symbolp agent) (stringp id) (stringp cwd))
    (let* ((key (cons agent id))
           (existing (gethash key lispm-acp-store--records))
           (record (list :agent agent
                         :id id
                         :cwd cwd
                         :title (or (and existing (plist-get existing :title)) title)
                         :started (or (and existing (plist-get existing :started)) started)
                         :time (or time (float-time))
                         :file nil)))
      (puthash key record lispm-acp-store--records)
      (lispm-acp-store-save)
      (copy-sequence record))))

(defun lispm-acp-store-rename (agent id title)
  "Set TITLE on recorded ACP session for AGENT and ID.
Return the updated record copy, or nil if no record exists."
  (lispm-acp-store-load)
  (when-let* ((existing (gethash (cons agent id) lispm-acp-store--records)))
    (let ((updated (plist-put (copy-sequence existing) :title title)))
      (puthash (cons agent id) updated lispm-acp-store--records)
      (lispm-acp-store-save)
      (copy-sequence updated))))

(defun lispm-acp-store-delete (agent id)
  "Delete recorded ACP session for AGENT and ID.
Return non-nil if a record was removed."
  (lispm-acp-store-load)
  (let ((key (cons agent id)))
    (when (gethash key lispm-acp-store--records)
      (remhash key lispm-acp-store--records)
      (lispm-acp-store-save)
      t)))

(defun lispm-acp-store-sessions (agent)
  "Return a fresh list of recorded ACP sessions for AGENT, newest first."
  (lispm-acp-store-load)
  (let (result)
    (maphash (lambda (key record)
               (when (eq (car key) agent)
                 (push (copy-sequence record) result)))
             lispm-acp-store--records)
    (sort result (lambda (a b)
                   (> (or (plist-get a :time) 0)
                      (or (plist-get b :time) 0))))))

(defun lispm-acp-store-clear ()
  "Clear in-memory ACP session records and reset loaded-file tracking."
  (clrhash lispm-acp-store--records)
  (setq lispm-acp-store--loaded-file nil))

(provide 'lispm-acp-store)
;;; lispm-acp-store.el ends here
