;;; lispm-acp-test.el --- Tests for lispm-acp protocol, terminal, store, and agents -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K
;; SPDX-License-Identifier: AGPL-3.0-or-later

;;; Commentary:

;; Standalone unit and end-to-end ERT tests for `lispm-acp',
;; `lispm-acp-terminal', `lispm-acp-adapters', `lispm-acp-store', and
;; (when `lispm-agent' is on `load-path') `lispm-acp-agents'.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'lispm-acp)
(require 'lispm-acp-terminal)
(require 'lispm-acp-adapters)
(require 'lispm-acp-store)
(require 'lispm-acp-ui)

(defconst lispm-acp-test--server
  (expand-file-name "fake_acp_server.py"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Path to the deterministic Python fake ACP server.")

(defun lispm-acp-test--wait (pred &optional timeout)
  "Poll process output until PRED returns non-nil or TIMEOUT seconds pass."
  (let ((deadline (+ (float-time) (or timeout 5.0))))
    (while (and (not (funcall pred)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (funcall pred)))

;;;; Pure protocol, framing, and adapter tests

(ert-deftest lispm-acp-test-extract-frames-handles-partial-and-crlf ()
  "NDJSON framing handles arbitrary chunk boundaries, CRLF, and blank lines."
  (pcase-let* ((`(,f1 . ,r1) (lispm-acp-extract-frames "" "{\"a\":1}\r\n\n{\"b\":"))
               (`(,f2 . ,r2) (lispm-acp-extract-frames r1 "2}\n{\"c\":3}\n")))
    (should (equal f1 '("{\"a\":1}")))
    (should (equal r1 "{\"b\":"))
    (should (equal f2 '("{\"b\":2}" "{\"c\":3}")))
    (should (equal r2 ""))))

(ert-deftest lispm-acp-test-parse-update-normalizes-events ()
  "ACP session/update payloads normalize into structured event plists."
  (let ((msg (lispm-acp-parse-update
              '(:sessionId "s1"
                :update (:sessionUpdate "agent_message_chunk"
                         :content (:type "text" :text "hello")))))
        (mode (lispm-acp-parse-update
               '(:sessionId "s1"
                 :update (:sessionUpdate "current_mode_update"
                          :currentModeId "architect")))))
    (should (eq (plist-get msg :kind) 'agent_message_chunk))
    (should (equal (plist-get msg :text) "hello"))
    (should (eq (plist-get mode :kind) 'current_mode_update))
    (should (equal (plist-get mode :mode-id) "architect"))))

(ert-deftest lispm-acp-test-adapter-normalizes-raw-output-non-destructively ()
  "Vendor rawOutput normalizer converts stdout/stderr without mutating input."
  (let* ((orig (list :sessionId "s1"
                     :update (list :sessionUpdate "tool_call_update"
                                   :toolCallId "tc-1"
                                   :status "completed"
                                   :rawOutput (list :stdout "ok" :stderr "warn" :exitCode 1))))
         (norm (lispm-acp-adapters-normalize-raw-output orig))
         (ev (lispm-acp-parse-update norm)))
    (should-not (plist-get (plist-get orig :update) :content))
    (should (equal (plist-get ev :text) "ok\n[stderr]\nwarn\n[exit 1]"))
    (should (lispm-acp-adapters-get 'gemini-acp))
    (should (lispm-acp-adapters-get 'opencode-acp))))

(ert-deftest lispm-acp-test-permission-option-selection ()
  "Permission option picker selects allow_once/reject_once accurately."
  (let ((opts '((:optionId "opt-a" :kind "allow_once")
                (:optionId "opt-r" :kind "reject_once"))))
    (should (equal (lispm-acp-permission-option-id opts t) "opt-a"))
    (should (equal (lispm-acp-permission-option-id opts nil) "opt-r"))))

(ert-deftest lispm-acp-test-mcp-server-spec ()
  "HTTP MCP server spec encodes URL and Bearer Authorization header."
  (let* ((spec (lispm-acp-mcp-server-spec "emacs" "http://127.0.0.1:9999/mcp" "tok-1"))
         (parsed (json-parse-string (json-serialize spec)
                                    :object-type 'plist :array-type 'list)))
    (should (equal (plist-get parsed :type) "http"))
    (should (equal (plist-get parsed :name) "emacs"))
    (should (equal (plist-get (car (plist-get parsed :headers)) :value) "Bearer tok-1"))))

;;;; Persistent session store tests

(ert-deftest lispm-acp-test-store-persists-across-reload ()
  "Session store persists records atomically and survives full cache reset."
  (let* ((dir (make-temp-file "lispm-acp-store-" t))
         ;; Nested non-existent parent directory exercises make-directory before make-temp-file.
         (lispm-acp-store-file (expand-file-name "nested/sub/sessions.eld" dir)))
    (unwind-protect
        (progn
          (lispm-acp-store-clear)
          (lispm-acp-store-upsert 'gemini-acp "s-1" dir "Initial title" 100.0 100.0)
          (lispm-acp-store-rename 'gemini-acp "s-1" "Custom title")
          (lispm-acp-store-upsert 'gemini-acp "s-1" dir "Ignored overwrite" 100.0 200.0)
          (lispm-acp-store-clear)
          (let ((sessions (lispm-acp-store-sessions 'gemini-acp)))
            (should (= (length sessions) 1))
            (should (equal (plist-get (car sessions) :title) "Custom title"))
            (should (= (plist-get (car sessions) :time) 200.0)))
          (should (lispm-acp-store-delete 'gemini-acp "s-1"))
          (lispm-acp-store-clear)
          (should (null (lispm-acp-store-sessions 'gemini-acp))))
      (lispm-acp-store-clear)
      (delete-directory dir t))))

(ert-deftest lispm-acp-test-terminal-utf8-truncation-and-release-waiters ()
  "Terminal truncation preserves UTF-8 boundaries and release settles waiters."
  (let* ((text "你好世界")
         (res (lispm-acp-terminal--truncate-output text 5)))
    (should (cdr res))
    ;; Last 5 bytes of 12-byte UTF-8 string split inside a 3-byte char;
    ;; skipping continuation bytes yields the intact trailing character "界".
    (should (equal (car res) "界")))
  ;; Release settles any pending wait_for_exit callback and explicit :args nil runs directly.
  (let* ((dir (make-temp-file "lispm-acp-term-" t))
         (mgr (lispm-acp-terminal-manager-create dir))
         (tid nil)
         (wait-err nil))
    (unwind-protect
        (progn
          (lispm-acp-terminal-handle
           mgr "terminal/create" (list :command "sleep" :args '("30"))
           (lambda (r &optional _e) (setq tid (alist-get 'terminalId r))))
          (should (stringp tid))
          (lispm-acp-terminal-handle
           mgr "terminal/wait_for_exit" (list :terminalId tid)
           (lambda (_r &optional err) (setq wait-err err)))
          (lispm-acp-terminal-handle
           mgr "terminal/release" (list :terminalId tid)
           (lambda (_r &optional _e) nil))
          (should wait-err)
          (should (string-match-p "released" (alist-get 'message wait-err))))
      (lispm-acp-terminal-cleanup mgr)
      (delete-directory dir t))))

(ert-deftest lispm-acp-test-start-failure-cleans-internal-buffers ()
  "Failed lispm-acp-start cleans up internal frame and stderr buffers."
  (let ((before (length (buffer-list))))
    (should-error
     (lispm-acp-start "definitely-nonexistent-acp-binary-xyz"
                      :directory temporary-file-directory))
    (should (= (length (buffer-list)) before))))

;;;; Chat UI tests

(ert-deftest lispm-acp-test-ui-layout-composer-slash-menu-and-permissions ()
  "Chat UI renders LispM layout, preserves draft on redraw, runs slash commands, and resolves permissions."
  (let ((buf (generate-new-buffer " *lispm-acp-ui-test*"))
        (submitted nil)
        (mode-arg nil)
        (perm-choice nil)
        (lispm-acp-ui-render-interval nil))
    (unwind-protect
        (with-current-buffer buf
          (lispm-acp-ui-init
           buf
           :title "Gemini CLI (ACP)"
           :directory temporary-file-directory
           :mode-id "code"
           :model-id "gemini-2.5"
           :on-submit (lambda (txt) (push txt submitted))
           :on-set-mode (lambda (m) (setq mode-arg (or m 'prompt)))
           :on-permission (lambda (allow opt) (setq perm-choice (cons allow opt))))
          ;; Type an unsent draft in the composer, then stream transcript updates.
          (lispm-acp-ui-insert-input "draft text")
          (lispm-acp-ui-push-user buf "explain this")
          (lispm-acp-ui-append-thought buf "line1\nline2")
          (lispm-acp-ui-upsert-tool buf "t1" "Read(a.el)" "completed" "a.el" "l1\nl2\nl3\nl4\nl5")
          (lispm-acp-ui-append-text buf "Hello **world** `code`")
          ;; Draft must survive transcript redraws intact.
          (should (equal (lispm-acp-ui-input) "draft text"))
          (let ((content (buffer-string)))
            (should (string-match-p "λ >> explain this" content))
            (should (string-match-p "TAB to expand" content))
            (should (string-match-p "Hello world code" content)))
          ;; Submit composer text records history and invokes on-submit.
          (lispm-acp-ui-set-input "hello agent")
          (lispm-acp-ui-submit)
          (should (equal (car submitted) "hello agent"))
          (should (equal (lispm-acp-ui-input) ""))
          ;; History navigation restores previous message and draft.
          (lispm-acp-ui-set-input "wip")
          (lispm-acp-ui-history-prev)
          (should (equal (lispm-acp-ui-input) "hello agent"))
          (lispm-acp-ui-history-next)
          (should (equal (lispm-acp-ui-input) "wip"))
          ;; Slash menu filters /mo and dispatches /mode.
          (lispm-acp-ui-set-input "/mode")
          (should (assoc "mode" (lispm-acp-ui--menu)))
          (lispm-acp-ui-submit)
          (should (eq mode-arg 'prompt))
          ;; Inline permission prompt renders and resolves via choice index.
          (lispm-acp-ui-set-permission
           buf '(:title "Run ls"
                 :options ((:optionId "opt-allow" :name "Allow once" :kind "allow_once")
                           (:optionId "opt-deny" :name "Reject" :kind "reject_once"))))
          (should (string-match-p "Run ls" (buffer-string)))
          (lispm-acp-ui--choose-permission 1)
          (should (equal perm-choice '(nil . "opt-deny"))))
      (lispm-acp-ui-cleanup buf)
      (when (buffer-live-p buf) (kill-buffer buf)))))

;;;; Standalone client + terminal + auth + mode/model + session/list tests

(ert-deftest lispm-acp-test-standalone-auth-mode-model-list-and-terminal ()
  "Standalone client supports auth, session/list, set_mode/model, and terminal/*."
  (let* ((dir (make-temp-file "lispm-acp-std-" t))
         (outside (make-temp-file "lispm-acp-out-" t))
         (term-mgr (lispm-acp-terminal-manager-create dir))
         (traffic nil)
         (updates nil)
         (done nil)
         (listed nil)
         (client
          (lispm-acp-start
           "python3"
           :args (list lispm-acp-test--server)
           :directory dir
           :notification-adapter #'lispm-acp-adapters-normalize-raw-output
           :on-traffic (lambda (_c d _r) (push d traffic))
           :on-terminal (lambda (_c m p r) (lispm-acp-terminal-handle term-mgr m p r))
           :on-update (lambda (_c ev) (push ev updates)))))
    (unwind-protect
        (progn
          (lispm-acp-initialize
           client
           (lambda (_init)
             (lispm-acp-authenticate
              client "api-key"
              (lambda (_auth)
                (lispm-acp-session-new
                 client dir nil
                 (lambda (_s) (setq done t)))))))
          (should (lispm-acp-test--wait (lambda () done)))
          (should (lispm-acp-supports-load-session-p client))
          (should (lispm-acp-supports-session-list-p client))
          (should (equal (lispm-acp-client-current-mode-id client) "code"))
          (should (equal (lispm-acp-client-current-model-id client) "model-a"))
          (should (memq 'send traffic))
          (should (memq 'recv traffic))
          ;; Verify authenticate & terminal capability reached server.
          (let ((chunks nil)
                (prompt-done nil))
            (setf (lispm-acp-client-on-update client)
                  (lambda (_c ev)
                    (when (eq (plist-get ev :kind) 'agent_message_chunk)
                      (push (plist-get ev :text) chunks))))
            (lispm-acp-prompt client "AUTH_INFO" (lambda (_r) (setq prompt-done t)))
            (should (lispm-acp-test--wait (lambda () prompt-done)))
            (let ((info (json-parse-string (apply #'concat (nreverse chunks))
                                           :object-type 'plist)))
              (should (equal (plist-get info :auth) "api-key"))
              (should (eq t (plist-get info :terminalCap)))))
          ;; Switch mode & model.
          (let ((mode-done nil)
                (model-done nil))
            (lispm-acp-session-set-mode client "architect" (lambda (_r) (setq mode-done t)))
            (should (lispm-acp-test--wait (lambda () mode-done)))
            (should (equal (lispm-acp-client-current-mode-id client) "architect"))
            (lispm-acp-session-set-model client "model-b" (lambda (_r) (setq model-done t)))
            (should (lispm-acp-test--wait (lambda () model-done)))
            (should (equal (lispm-acp-client-current-model-id client) "model-b")))
          ;; session/list returns created session.
          (lispm-acp-session-list client dir nil (lambda (r) (setq listed r)))
          (should (lispm-acp-test--wait (lambda () listed)))
          (should (= (length (plist-get listed :sessions)) 1))
          ;; Scoped terminal/create + wait_for_exit + output + release.
          (let ((chunks nil)
                (term-done nil))
            (setf (lispm-acp-client-on-update client)
                  (lambda (_c ev)
                    (when (eq (plist-get ev :kind) 'agent_message_chunk)
                      (push (plist-get ev :text) chunks))))
            (lispm-acp-prompt client "TERM:echo hello-acp" (lambda (_r) (setq term-done t)))
            (should (lispm-acp-test--wait (lambda () term-done)))
            (should (equal (apply #'concat (nreverse chunks)) "term:0:hello-acp")))
          ;; Scoped terminal rejects cwd outside session directory.
          (let ((chunks nil)
                (bad-done nil))
            (setf (lispm-acp-client-on-update client)
                  (lambda (_c ev)
                    (when (eq (plist-get ev :kind) 'agent_message_chunk)
                      (push (plist-get ev :text) chunks))))
            (lispm-acp-prompt client (concat "TERM_BAD_CWD:" outside)
                              (lambda (_r) (setq bad-done t)))
            (should (lispm-acp-test--wait (lambda () bad-done)))
            (should (string-prefix-p "term-err:" (apply #'concat (nreverse chunks)))))
          ;; Vendor rawOutput quirk normalized via notification-adapter.
          (let ((tool-text nil)
                (raw-done nil))
            (setf (lispm-acp-client-on-update client)
                  (lambda (_c ev)
                    (when (eq (plist-get ev :kind) 'tool_call_update)
                      (setq tool-text (plist-get ev :text)))))
            (lispm-acp-prompt client "RAW_OUTPUT_QUIRK" (lambda (_r) (setq raw-done t)))
            (should (lispm-acp-test--wait (lambda () raw-done)))
            (should (equal tool-text "vendor-stdout"))))
      (lispm-acp-terminal-cleanup term-mgr)
      (lispm-acp-stop client)
      (delete-directory dir t)
      (delete-directory outside t))))

(ert-deftest lispm-acp-test-custom-transport-and-chunked-framing ()
  "Custom lispm-acp-transport receives O(n) buffer-framed multi-chunk messages."
  (let* ((sent nil)
         (closed nil)
         (live t)
         (updates nil)
         (done-res nil)
         (client
          (lispm-acp-start
           "kernel-acp"
           :directory temporary-file-directory
           :transport (lispm-acp-transport-make
                       :send-fn (lambda (payload) (push payload sent))
                       :live-p-fn (lambda () live)
                       :close-fn (lambda () (setq live nil closed t)))
           :on-update (lambda (_c ev) (push ev updates)))))
    (unwind-protect
        (progn
          (lispm-acp-initialize client (lambda (_r)
                                         (lispm-acp-session-new
                                          client temporary-file-directory nil
                                          (lambda (_s)
                                            (lispm-acp-prompt
                                             client "hi"
                                             (lambda (res) (setq done-res res)))))))
          (let ((init-resp "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"protocolVersion\":1}}\n"))
            (dotimes (i (length init-resp))
              (lispm-acp-receive-chunk client (substring init-resp i (1+ i)))))
          (lispm-acp-receive-chunk
           client "{\"jsonrpc\":\"2.0\",\"id\":2,\"result\":{\"sessionId\":\"k-1\"}}\n")
          (lispm-acp-receive-chunk
           client
           (concat "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":"
                   "{\"sessionId\":\"k-1\",\"update\":{\"sessionUpdate\":\"agent_message_chunk\","
                   "\"content\":{\"type\":\"text\",\"text\":\"from-kernel\"}}}}\n"
                   "{\"jsonrpc\":\"2.0\",\"id\":3,\"result\":{\"stopReason\":\"end_turn\"}}\n"))
          (should (equal (plist-get done-res :stopReason) "end_turn"))
          (should (equal (plist-get (car updates) :text) "from-kernel"))
          (should (= (length sent) 3)))
      (lispm-acp-stop client))
    (should closed)
    (should-not (lispm-acp-live-p client))))

;;;; Optional lispm-agent integration tests (run when lispm-agent is on load-path)

(when (and (locate-library "lispm-agents")
           (require 'lispm-acp-agents nil t)
           (require 'lispm-agents-bridge nil t))
  (ert-deftest lispm-acp-test-agents-auto-registers-defaults-on-load ()
    "Loading `lispm-acp-agents' registers built-in presets for App Store zero-config."
    (should (assq 'codex-acp lispm-agents-defined))
    (should (assq 'gemini-acp lispm-agents-defined))
    (should (assq 'opencode-acp lispm-agents-defined)))
  (ert-deftest lispm-acp-test-agents-e2e-stream-mcp-store-and-bridge ()
    "lispm-acp-agents integrates MCP, persistent store, permissions, and bridge."
    (let* ((dir (make-temp-file "lispm-acp-agents-" t))
           (lispm-acp-store-file (expand-file-name "sessions.eld" dir))
           (lispm-agents-defined (copy-sequence lispm-agents-defined))
           (lispm-acp-agents-permission-function nil)
           (replies nil)
           buf)
      (unwind-protect
          (progn
            (lispm-acp-store-clear)
            (lispm-acp-agents-define 'test-acp-int
                                     :name "Test ACP Int"
                                     :program "python3"
                                     :args (list lispm-acp-test--server)
                                     :auth-method "api-key"
                                     :mcp nil)
            (setq buf (lispm-acp-agents-start 'test-acp-int dir))
            (should-not (lispm-acp-agents-answer
                         buf "first" (lambda (r) (push r replies))))
            (should (lispm-acp-test--wait (lambda () (= (length replies) 1))))
            (should (equal (car replies) "echo:first"))
            ;; Persistent store recorded the session.
            (should (= (length (lispm-acp-store-sessions 'test-acp-int)) 1))
            ;; Async permission queues without blocking and reports blocked status.
            (let ((perm-reply nil))
              (lispm-acp-agents-answer buf "PERM:ls" (lambda (r) (setq perm-reply r)))
              (should (lispm-acp-test--wait
                       (lambda () (= (length (lispm-acp-agents-pending-permissions buf)) 1))))
              (should (equal (lispm-agents-buffer-status buf)
                             '(:state blocked :kind permission)))
              (should (lispm-acp-agents-resolve-permission buf t))
              (should (lispm-acp-test--wait (lambda () perm-reply)))
              (should (equal perm-reply "perm:allow-once")))
            ;; Bridge discovers ACP buffer as peer.
            (let* ((peers (lispm-agents-bridge-peers))
                   (peer (seq-find (lambda (p)
                                     (equal (lispm-peer-kind p) "Test ACP Int"))
                                   peers))
                   (peer-reply nil))
              (should peer)
              (should (equal (funcall (lispm-peer-state peer)) "idle"))
              (should (functionp (lispm-peer-answer peer)))
              (funcall (lispm-peer-answer peer) "ping" (lambda (r) (setq peer-reply r)))
              (should (lispm-acp-test--wait (lambda () peer-reply)))
              (should (equal peer-reply "echo:ping")))
            ;; lispm-job-cancel-owner cancels in-flight prompt.
            (let ((cancel-reply nil))
              (lispm-acp-agents-answer buf "SLOW_CANCEL" (lambda (r) (setq cancel-reply r)))
              (should (lispm-acp-test--wait
                       (lambda () (= (lispm-job-active-count buf 'acp-prompt) 1))))
              (lispm-job-cancel-owner buf)
              (should (lispm-acp-test--wait (lambda () cancel-reply)))
              (should (equal cancel-reply "cancelled-ok"))))
        (when (buffer-live-p buf) (kill-buffer buf))
        (lispm-acp-store-clear)
        (delete-directory dir t))))

  (ert-deftest lispm-acp-test-agents-e2e-mcp-injection ()
    "lispm-acp-agents starts a per-session HTTP MCP server and passes it via session/new."
    (let* ((dir (make-temp-file "lispm-acp-mcp-" t))
           (lispm-acp-store-file (expand-file-name "sessions.eld" dir))
           (lispm-agents-defined (copy-sequence lispm-agents-defined))
           (reply nil)
           buf)
      (unwind-protect
          (progn
            (lispm-acp-store-clear)
            (lispm-acp-agents-define 'test-acp-mcp
                                     :name "Test ACP MCP"
                                     :program "python3"
                                     :args (list lispm-acp-test--server)
                                     :mcp t)
            (setq buf (lispm-acp-agents-start 'test-acp-mcp dir))
            (lispm-acp-agents-answer buf "MCP_INFO" (lambda (r) (setq reply r)))
            (should (lispm-acp-test--wait (lambda () reply)))
            (let ((info (json-parse-string reply :object-type 'plist :array-type 'list)))
              (should (member "emacs" (plist-get info :names)))
              (should (string-prefix-p "http://127.0.0.1:" (car (plist-get info :urls))))))
        (when (buffer-live-p buf) (kill-buffer buf))
        (lispm-acp-store-clear)
        (delete-directory dir t))))

  (ert-deftest lispm-acp-test-agents-cleanup-fails-queued-callbacks-and-start-errors ()
    "Killing a busy buffer settles queued callbacks, and failed start leaks no resources."
    (let* ((dir (make-temp-file "lispm-acp-clean-" t))
           (lispm-acp-store-file (expand-file-name "sessions.eld" dir))
           (lispm-agents-defined (copy-sequence lispm-agents-defined))
           (queued-reply nil)
           buf)
      (unwind-protect
          (progn
            ;; Failed start cleans up buffer and MCP server.
            (lispm-acp-agents-define 'test-acp-bad
                                     :name "Bad ACP"
                                     :program "definitely-nonexistent-acp-binary-xyz"
                                     :mcp t)
            (let ((before-bufs (length (buffer-list)))
                  (before-terms (length (lispm-agents-context-terminals))))
              (should-error (lispm-acp-agents-start 'test-acp-bad dir))
              (should (= (length (buffer-list)) before-bufs))
              (should (= (length (lispm-agents-context-terminals)) before-terms)))
            ;; Killing buffer settles queued answer callbacks instead of hanging.
            (lispm-acp-agents-define 'test-acp-q
                                     :name "Queued ACP"
                                     :program "python3"
                                     :args (list lispm-acp-test--server)
                                     :mcp nil)
            (setq buf (lispm-acp-agents-start 'test-acp-q dir))
            (should (lispm-acp-test--wait (lambda () (lispm-acp-agents-ready-p buf))))
            (lispm-acp-agents-answer buf "HANG" #'ignore)
            (lispm-acp-agents-answer buf "queued-after-hang"
                                     (lambda (r) (setq queued-reply r)))
            (kill-buffer buf)
            (setq buf nil)
            (should (stringp queued-reply))
            (should (string-match-p "killed" queued-reply)))
        (when (buffer-live-p buf) (kill-buffer buf))
        (lispm-acp-store-clear)
        (delete-directory dir t))))

  (ert-deftest lispm-acp-test-agents-remote-cwd-option ()
    "`:cwd' overrides session/new and session/load cwd without affecting sessionId or store."
    (should (equal (lispm-acp--normalize-cwd "/home/remote/proj/") "/home/remote/proj"))
    (should (equal (lispm-acp--normalize-cwd "/") "/"))
    (let* ((dir (file-name-as-directory (make-temp-file "lispm-acp-rcwd-" t)))
           (lispm-acp-store-file (expand-file-name "sessions.eld" dir))
           (lispm-agents-defined (copy-sequence lispm-agents-defined))
           (calls nil)
           (client (lispm-acp-client--make))
           (buf (generate-new-buffer " *lispm-acp-rcwd-test*")))
      (unwind-protect
          (cl-letf (((symbol-function 'lispm-acp-session-new)
                     (lambda (_client cwd _mcp on-ready _on-err)
                       (push (list :op 'new :cwd cwd) calls)
                       (funcall on-ready (list :sessionId "sess-new-1"))))
                    ((symbol-function 'lispm-acp-session-load)
                     (lambda (_client sid cwd _mcp on-ready _on-err)
                       (push (list :op 'load :sid sid :cwd cwd) calls)
                       (funcall on-ready (list :sessionId sid))))
                    ((symbol-function 'lispm-acp-ui-set-metadata) #'ignore)
                    ((symbol-function 'lispm-emit-change) #'ignore)
                    ((symbol-function 'lispm-acp-agents--drain-queue) #'ignore))
            (lispm-acp-store-clear)
            ;; 1. String :cwd
            (lispm-acp-agents-define 'test-remote-str
                                     :name "Remote Hermes"
                                     :program "ssh"
                                     :cwd "/home/ubuntu/workspace/"
                                     :mcp nil :fs nil :terminal nil)
            (let* ((cfg (gethash 'test-remote-str lispm-acp-agents--configs))
                   (sess (lispm-acp-agents-session--make
                          :agent 'test-remote-str :config cfg :directory dir :client client)))
              (lispm-acp-agents--open-session buf sess nil 1.0 nil)
              (should (equal (car calls) '(:op new :cwd "/home/ubuntu/workspace/")))
              (lispm-acp-agents--open-session buf sess nil 2.0 "sess-existing-9")
              (should (equal (car calls)
                             '(:op load :sid "sess-existing-9" :cwd "/home/ubuntu/workspace/")))
              ;; Persistent store still records local dir so :resume spawns ssh locally.
              (let ((stored (car (lispm-acp-store-sessions 'test-remote-str))))
                (should (equal (plist-get stored :cwd) dir))))
            ;; 2. Function :cwd
            (lispm-acp-agents-define 'test-remote-fn
                                     :name "Remote Fn"
                                     :program "ssh"
                                     :cwd (lambda (local)
                                            (concat "/srv/work/"
                                                    (file-name-nondirectory
                                                     (directory-file-name local))))
                                     :mcp nil :fs nil :terminal nil)
            (let* ((cfg (gethash 'test-remote-fn lispm-acp-agents--configs))
                   (sess (lispm-acp-agents-session--make
                          :agent 'test-remote-fn :config cfg :directory dir :client client))
                   (expected (concat "/srv/work/"
                                     (file-name-nondirectory (directory-file-name dir)))))
              (lispm-acp-agents--open-session buf sess nil 3.0 nil)
              (should (equal (car calls) (list :op 'new :cwd expected)))
              (lispm-acp-agents--open-session buf sess nil 4.0 "sess-fn-2")
              (should (equal (car calls)
                             (list :op 'load :sid "sess-fn-2" :cwd expected))))
            ;; 3. Function returning nil falls back to local dir
            (lispm-acp-agents-define 'test-remote-fallback
                                     :name "Remote Fallback"
                                     :program "ssh"
                                     :cwd (lambda (_local) nil)
                                     :mcp nil :fs nil :terminal nil)
            (let* ((cfg (gethash 'test-remote-fallback lispm-acp-agents--configs))
                   (sess (lispm-acp-agents-session--make
                          :agent 'test-remote-fallback :config cfg :directory dir :client client)))
              (lispm-acp-agents--open-session buf sess nil 5.0 nil)
              (should (equal (car calls) (list :op 'new :cwd dir)))))
        (when (buffer-live-p buf) (kill-buffer buf))
        (lispm-acp-store-clear)
        (delete-directory dir t))))

  (ert-deftest lispm-acp-test-agents-retire-permissions-on-turn-end ()
    "Pending permissions retire on normal and error turn completion without affecting later turns."
    (dolist (err '(nil "cancelled"))
      (with-temp-buffer
        (let* ((buf (current-buffer))
               (perm-a-outcomes nil)
               (perm-b-outcomes nil)
               (ui-perms nil)
               (notes nil)
               (sess (lispm-acp-agents-session--make :turn-count 1)))
          (setq-local lispm-acp-agents--session sess)
          (cl-letf (((symbol-function 'lispm-acp-ui-set-busy) #'ignore)
                    ((symbol-function 'lispm-acp-ui-set-permission)
                     (lambda (_b p) (push p ui-perms)))
                    ((symbol-function 'lispm-acp-ui-push-note)
                     (lambda (_b text &rest _) (push text notes)))
                    ((symbol-function 'lispm-acp-agents--drain-queue) #'ignore)
                    ((symbol-function 'lispm-emit-change) #'ignore))
            ;; Turn A requests permission A and leaves it unanswered.
            (lispm-acp-agents--handle-permission
             buf nil
             (list :toolCall (list :toolCallId "A" :title "run A")
                   :options (list (list :optionId "allow" :kind "allow_once")))
             (lambda (outcome) (push outcome perm-a-outcomes)))
            (should (= (length (lispm-acp-agents-pending-permissions buf)) 1))
            ;; Ending turn A retires A once with cancelled outcome and clears UI.
            (lispm-acp-agents--finish-turn buf err)
            (should (= (length (lispm-acp-agents-pending-permissions buf)) 0))
            (should (equal perm-a-outcomes '(((outcome . "cancelled")))))
            (should (null (car ui-perms)))
            (should (cl-some (lambda (n) (string-match-p "Permission retired" n)) notes))
            ;; Turn B requests permission B; delayed decision for A cannot touch B.
            (lispm-acp-agents--handle-permission
             buf nil
             (list :toolCall (list :toolCallId "B" :title "run B")
                   :options (list (list :optionId "allow-b" :kind "allow_once")))
             (lambda (outcome) (push outcome perm-b-outcomes)))
            (should-not (lispm-acp-agents-resolve-permission buf t nil "A"))
            (should (= (length (lispm-acp-agents-pending-permissions buf)) 1))
            (should (null perm-b-outcomes))
            (should (= (length perm-a-outcomes) 1))
            ;; Resolving B succeeds once.
            (should (lispm-acp-agents-resolve-permission buf t nil "B"))
            (should (= (length (lispm-acp-agents-pending-permissions buf)) 0))
            (should (equal perm-b-outcomes
                           '(((outcome . "selected") (optionId . "allow-b"))))))))))

  (ert-deftest lispm-acp-test-agents-cancel-queued-by-handle ()
    "Cancelling one queued prompt by handle skips it without affecting siblings."
    (with-temp-buffer
      (let* ((buf (current-buffer))
             (ready t)
             (sent nil)
             (a-replies nil)
             (b-replies nil)
             (c-replies nil)
             (sess (lispm-acp-agents-session--make :client 'stub-client)))
        (setq-local lispm-acp-agents--session sess)
        (cl-letf (((symbol-function 'lispm-acp-live-p) (lambda (_) t))
                  ((symbol-function 'lispm-acp-ready-p) (lambda (_) ready))
                  ((symbol-function 'lispm-acp-prompt)
                   (lambda (_client text _on-ok _on-err _timeout)
                     (setq ready nil)
                     (push text sent)))
                  ((symbol-function 'lispm-job-register) (lambda (&rest _) nil))
                  ((symbol-function 'lispm-acp-ui-push-user) #'ignore)
                  ((symbol-function 'lispm-acp-ui-set-busy) #'ignore)
                  ((symbol-function 'lispm-acp-ui-push-note) #'ignore)
                  ((symbol-function 'lispm-emit-change) #'ignore))
          ;; Enqueue A (runs immediately), then identical queued prompts B and C.
          (let* ((h-a (lispm-acp-agents-enqueue buf "prompt-A" (lambda (r) (push r a-replies))))
                 (h-b (lispm-acp-agents-enqueue buf "same" (lambda (r) (push r b-replies))))
                 (h-c (lispm-acp-agents-enqueue buf "same" (lambda (r) (push r c-replies)))))
            (should (lispm-acp-agents-prompt-handle-p h-a))
            (should (lispm-acp-agents-prompt-handle-p h-b))
            (should (lispm-acp-agents-prompt-handle-p h-c))
            (should (equal sent '("prompt-A")))
            ;; Running prompt cannot be cancelled as queued.
            (should (eq (lispm-acp-agents-cancel-queued buf h-a) 'already-started))
            ;; Cancel B twice: first cancels once, second reports already-cancelled.
            (should (eq (lispm-acp-agents-cancel-queued buf h-b "withdrawn") 'cancelled))
            (should (eq (lispm-acp-agents-cancel-queued buf h-b "withdrawn") 'already-cancelled))
            (should (equal b-replies '("withdrawn")))
            ;; Finish A -> C runs next, B never reaches server.
            (setq ready t)
            (lispm-acp-agents--finish-turn buf nil)
            (should (eq (lispm-acp-agents-cancel-queued buf h-a) 'already-finished))
            (should (equal (reverse sent) '("prompt-A" "same")))
            (should (eq (lispm-acp-agents-cancel-queued buf h-c) 'already-started))
            ;; Finish C -> C completes cleanly.
            (setq ready t)
            (lispm-acp-agents--finish-turn buf nil)
            (should (= (length a-replies) 1))
            (should (= (length b-replies) 1))
            (should (= (length c-replies) 1))
            (should (eq (lispm-acp-agents-cancel-queued buf h-c) 'already-finished))
            ;; Process exit mid-turn retires the active handle as cancelled.
            (setq ready t)
            (let ((h-d (lispm-acp-agents-enqueue buf "mid-exit" #'ignore)))
              (should (eq (lispm-acp-agents-cancel-queued buf h-d) 'already-started))
              (cl-letf (((symbol-function 'lispm-acp-terminal-cleanup) #'ignore)
                        ((symbol-function 'lispm-acp-ui-set-permission) #'ignore)
                        ((symbol-function 'lispm-agents-context-release) #'ignore))
                (lispm-acp-agents--on-exit buf 'stub-client "exited abnormally"))
              (should (eq (lispm-acp-agents-cancel-queued buf h-d) 'already-cancelled)))))))))

(provide 'lispm-acp-test)
;;; lispm-acp-test.el ends here
