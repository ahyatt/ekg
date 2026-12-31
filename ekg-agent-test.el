;;; ekg-agent-test.el --- Tests for ekg-agent  -*- lexical-binding: t; -*-

;; Copyright (c) 2026 Andrew Hyatt <ahyatt@gmail.com>

;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This program is free software; you can redistribute it and/or
;; modify it under the terms of the GNU General Public License as
;; published by the Free Software Foundation; either version 3 of the
;; License, or (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Tests for ekg-agent functionality.

;;; Code:

(require 'ert)
(require 'ekg-agent)
(require 'ekg-test-utils)

;; Note responses

(ekg-deftest-with-db ekg-agent-test-response-requires-notes-buffer ()
  (let ((note (ekg-note-create :text "Question" :tags '("topic"))))
    (ekg-save-note note)
    (ekg-edit note)
    (should-error (ekg-agent-note-response) :type 'user-error)
    (should-not (ekg-note-child-notes note))))

(ekg-deftest-with-db ekg-agent-test-notes-response ()
  (let ((note (ekg-note-create :text "Question" :tags '("topic")))
        received-note received-instructions received-provider)
    (ekg-save-note note)
    (ekg-show-notes-with-tag "topic")
    (should (eq (lookup-key ekg-notes-mode-map (kbd "."))
                #'ekg-agent-notes-respond))
    (cl-letf (((symbol-function 'read-string)
               (lambda (&rest _) "Answer briefly"))
              ((symbol-function 'ekg-agent--read-provider-for-prefix)
               (lambda (arg)
                 (and arg 'selected-provider)))
              ((symbol-function 'ekg-agent--respond-to-note)
               (lambda (parent instructions provider)
                 (setq received-note parent
                       received-instructions instructions
                       received-provider provider))))
      (let ((current-prefix-arg '(4)))
        (call-interactively (lookup-key ekg-notes-mode-map (kbd ".")))))
    (should (equal (ekg-note-id received-note) (ekg-note-id note)))
    (should (string-match-p "Answer briefly" received-instructions))
    (should (eq received-provider 'selected-provider))))

(ekg-deftest-with-db ekg-agent-test-notes-response-saves-visible-child ()
  (let ((note (ekg-note-create :text "Question" :tags '("topic"))))
    (ekg-save-note note)
    (ekg-show-notes-with-tag "topic")
    (cl-letf (((symbol-function 'ekg-agent--iterate)
               (lambda (prompt _iteration &rest options)
                 (let ((tool
                        (seq-find
                         (lambda (candidate)
                           (equal (llm-tool-name candidate)
                                  "respond_to_current_note"))
                         (llm-chat-prompt-tools prompt))))
                   (funcall (llm-tool-function tool) "Agent answer")
                   (funcall (plist-get options :status-callback) "Done")))))
      (ekg-agent-notes-respond "Answer briefly" nil))
    (let ((responses (ekg-note-child-notes note)))
      (should (= (length responses) 1))
      (should (equal (ekg-note-text (car responses)) "Agent answer"))
      (should (member ekg-agent-author-tag
                      (ekg-note-tags (car responses)))))
    (should (eq major-mode 'ekg-notes-mode))
    (should (string-match-p "Agent answer" (buffer-string)))))

(ekg-deftest-with-db ekg-agent-test-notes-response-shows-failure ()
  (let ((note (ekg-note-create :text "Question" :tags '("topic")))
        failure-kind failure-message)
    (ekg-save-note note)
    (ekg-show-notes-with-tag "topic")
    (cl-letf (((symbol-function 'ekg-agent--iterate)
               (lambda (_prompt _iteration &rest options)
                 (setq ekg-agent--last-error
                       '(llm-request-authentication-error . "Bad API key"))
                 (funcall (plist-get options :status-callback) 'error)))
              ((symbol-function 'ekg-llm--set-response-failure)
               (lambda (_overlay kind message)
                 (setq failure-kind kind
                       failure-message message))))
      (ekg-agent-notes-respond "Answer briefly" nil))
    (should-not (ekg-note-child-notes note))
    (should (equal failure-kind "Agent"))
    (should (equal failure-message
                   "LLM request authentication failed: Bad API key"))))

;; Indentation adjustment

(ekg-deftest ekg-agent-test-adjust-indentation-strip-extra ()
             "Extra leading whitespace in the replacement is stripped."
             (should (equal "    (defun foo ()\n      (bar))"
                            (ekg-agent--adjust-indentation
                             "        (defun foo ()\n          (bar))" 4))))

(ekg-deftest ekg-agent-test-adjust-indentation-no-change ()
             "Replacement already at the correct indentation is unchanged."
             (should (equal "    (defun foo ()\n      (bar))"
                            (ekg-agent--adjust-indentation
                             "    (defun foo ()\n      (bar))" 4))))

(ekg-deftest ekg-agent-test-adjust-indentation-add-whitespace ()
             "Whitespace is added when the replacement is under-indented."
             (should (equal "    (defun foo ()\n      (bar))"
                            (ekg-agent--adjust-indentation
                             "  (defun foo ()\n    (bar))" 4))))

(ekg-deftest ekg-agent-test-adjust-indentation-empty-lines ()
             "Empty lines in the replacement are preserved as-is."
             (should (equal "    line1\n\n    line3"
                            (ekg-agent--adjust-indentation
                             "        line1\n\n        line3" 4))))

(ekg-deftest ekg-agent-test-adjust-indentation-zero-target ()
             "Adjustment to column zero strips all common indentation."
             (should (equal "(foo)\n  (bar)"
                            (ekg-agent--adjust-indentation
                             "    (foo)\n      (bar)" 0))))

(ekg-deftest ekg-agent-test-adjust-indentation-single-line ()
             "A single line replacement is adjusted correctly."
             (should (equal "  hello"
                            (ekg-agent--adjust-indentation "      hello" 2))))

;; Error-as-text macro

(ekg-deftest ekg-agent-test-error-as-text-on-error ()
             "Errors are caught and returned as a descriptive string."
             (should (equal "Error: something broke"
                            (ekg-agent--with-error-as-text
                              (error "something broke")))))

(ekg-deftest ekg-agent-test-error-as-text-on-success ()
             "Successful results pass through unchanged."
             (should (equal 42
                            (ekg-agent--with-error-as-text
                              (+ 40 2)))))

(ekg-deftest ekg-agent-test-current-buffer-context-is-lightweight ()
             "Current buffer context includes metadata but not full contents."
             (let ((buf (get-buffer-create "*ekg-agent-test-context*")))
               (unwind-protect
                   (with-current-buffer buf
                     (erase-buffer)
                     (emacs-lisp-mode)
                     (insert "SECRET-CONTENT-SHOULD-NOT-BE-IN-CONTEXT\n")
                     (let ((context (ekg-agent--current-buffer-context)))
                       (should (string-match-p "Current buffer:" context))
                       (should (string-match-p "name: \\*ekg-agent-test-context\\*"
                                               context))
                       (should (string-match-p "major mode: emacs-lisp-mode" context))
                       (should (string-match-p "search_buffer" context))
                       (should-not (string-match-p "SECRET-CONTENT" context))))
                 (kill-buffer buf))))

(ekg-deftest-with-db ekg-agent-test-latest-note-previews-are-bounded ()
                     "Default ask context includes bounded latest-note previews."
                     (let ((ekg-agent-ask-latest-note-preview-words 5))
                       (ekg-save-note
                        (ekg-note-create
                         :text "one two three four five six seven eight nine ten"
                         :mode 'text-mode
                         :tags '("preview-test")))
                       (let ((context (ekg-agent--latest-note-previews-context)))
                         (should (string-match-p "first 5 words" context))
                         (should (string-match-p "one two three four five" context))
                         (should-not (string-match-p "six seven eight" context)))))

(ekg-deftest ekg-agent-test-ask-defers-startup ()
             "`ekg-agent-ask' schedules startup so preprocessing is not immediate."
             (let (scheduled ask-called)
               (cl-letf (((symbol-function 'run-at-time)
                          (lambda (&rest args)
                            (setq scheduled args)
                            'ekg-agent-test-timer))
                         ((symbol-function 'ekg-agent--read-provider-for-prefix)
                          (lambda (_arg) 'provider))
                         ((symbol-function 'ekg-agent--ask)
                          (lambda (&rest _args)
                            (setq ask-called t))))
                 (ekg-agent-ask "Question?" nil)
                 (should scheduled)
                 (should-not ask-called))))

(ekg-deftest ekg-agent-test-prompt-id-async-renames-log-buffer ()
             "Prompt IDs use a fallback immediately and LLM naming runs async."
             (let* ((prompt (llm-make-chat-prompt "Explain org sync behavior"))
                    (log-buf (get-buffer-create "*ekg agent log: explain-org-sync-behavior*"))
                    (async-called nil))
               (unwind-protect
                   (progn
                     (cl-letf (((symbol-function 'llm-chat)
                                (lambda (&rest _args)
                                  (error "llm-chat should not be called"))))
                       (should (equal "explain-org-sync-behavior"
                                      (ekg-agent--prompt-id prompt))))
                     (cl-letf (((symbol-function 'llm-chat-async)
                                (lambda (_provider name-prompt response-callback
                                                   _error-callback &optional _multi-output)
                                  (setq async-called t)
                                  (let ((tool (car (llm-chat-prompt-tools name-prompt))))
                                    (funcall (llm-tool-function tool) "better-run-name"))
                                  (funcall response-callback nil)
                                  'mock-name-request)))
                       (ekg-agent--prompt-id-async prompt log-buf (make-llm-fake)))
                     (should async-called)
                     (should (get-buffer "*ekg agent log: better-run-name*")))
                 (dolist (name '("*ekg agent log: explain-org-sync-behavior*"
                                 "*ekg agent log: better-run-name*"))
                   (when-let* ((buf (get-buffer name)))
                     (kill-buffer buf))))))

(ekg-deftest ekg-agent-test-prompt-id-async-not-scheduled-by-default ()
             "LLM naming is opt-in so startup does not start an extra request."
             (let ((ekg-agent-llm-name-log-buffer nil)
                   (prompt (llm-make-chat-prompt "Explain org sync behavior"))
                   (log-buf (get-buffer-create "*ekg-agent-test-name-log*")))
               (unwind-protect
                   (cl-letf (((symbol-function 'run-at-time)
                              (lambda (&rest _args)
                                (error "run-at-time should not be called"))))
                     (should-not (ekg-agent--schedule-prompt-id-async
                                  prompt log-buf (make-llm-fake))))
                 (kill-buffer log-buf))))

(ekg-deftest ekg-agent-test-prompt-id-async-schedules-when-enabled ()
             "Optional LLM naming is scheduled instead of run during setup."
             (let ((ekg-agent-llm-name-log-buffer t)
                   (prompt (llm-make-chat-prompt "Explain org sync behavior"))
                   (log-buf (get-buffer-create "*ekg-agent-test-name-log*"))
                   scheduled)
               (unwind-protect
                   (cl-letf (((symbol-function 'run-at-time)
                              (lambda (&rest args)
                                (setq scheduled args)
                                'mock-timer)))
                     (should (ekg-agent--schedule-prompt-id-async
                              prompt log-buf (make-llm-fake)))
                     (should scheduled)
                     (should (= 0 (car scheduled))))
                 (kill-buffer log-buf))))

(ekg-deftest ekg-agent-test-status-reminder-adds-prompt-when-overdue ()
             "An overdue session gets a prompt reminder to summarize state."
             (let ((buf (get-buffer-create "*ekg-agent-test-reminder*"))
                   (prompt (llm-make-chat-prompt
                            "Work on the task."
                            :tools (list ekg-agent-tool-summarize-state)))
                   (ekg-agent-status-reminder-seconds 60)
                   (ekg-agent--current-log-buffer nil))
               (unwind-protect
                   (let ((ekg-agent--current-log-buffer buf))
                     (with-current-buffer buf
                       (setq ekg-agent--running-p t)
                       (setq ekg-agent--last-status-update-time 100.0)
                       (setq ekg-agent--last-status-reminder-time nil))
                     (cl-letf (((symbol-function 'float-time)
                                (lambda (&optional _time) 161.0)))
                       (should (ekg-agent--maybe-remind-status-update prompt)))
                     (with-current-buffer buf
                       (should (= 161.0 ekg-agent--last-status-reminder-time)))
                     (let* ((interactions (llm-chat-prompt-interactions prompt))
                            (last-message
                             (llm-chat-prompt-interaction-content (car (last interactions)))))
                       (should (string-match-p "summarize_state" last-message))
                       (should (string-match-p "what you finished" last-message))))
                 (kill-buffer buf))))

(ekg-deftest ekg-agent-test-status-reminder-skips-recent-status ()
             "A recent status update does not add another reminder."
             (let ((buf (get-buffer-create "*ekg-agent-test-no-reminder*"))
                   (prompt (llm-make-chat-prompt "Work on the task."))
                   (ekg-agent-status-reminder-seconds 60)
                   (ekg-agent--current-log-buffer nil))
               (unwind-protect
                   (let ((ekg-agent--current-log-buffer buf))
                     (with-current-buffer buf
                       (setq ekg-agent--running-p t)
                       (setq ekg-agent--last-status-update-time 100.0)
                       (setq ekg-agent--last-status-reminder-time nil))
                     (cl-letf (((symbol-function 'float-time)
                                (lambda (&optional _time) 150.0)))
                       (should-not (ekg-agent--maybe-remind-status-update prompt)))
                     (should (= 1 (length (llm-chat-prompt-interactions prompt))))
                     (with-current-buffer buf
                       (should-not ekg-agent--last-status-reminder-time)))
                 (kill-buffer buf))))

(ekg-deftest ekg-agent-test-status-reminder-skips-unavailable-tool ()
             "A restricted agent is not told to call a missing status tool."
             (let ((buf (get-buffer-create "*ekg-agent-test-restricted-reminder*"))
                   (prompt (llm-make-chat-prompt "Research a plan."))
                   (ekg-agent-status-reminder-seconds 60))
               (unwind-protect
                   (let ((ekg-agent--current-log-buffer buf))
                     (with-current-buffer buf
                       (setq ekg-agent--running-p t
                             ekg-agent--last-status-update-time 100.0
                             ekg-agent--last-status-reminder-time nil))
                     (cl-letf (((symbol-function 'float-time)
                                (lambda (&optional _time) 161.0)))
                       (should-not (ekg-agent--maybe-remind-status-update
                                    prompt)))
                     (should (= 1 (length
                                   (llm-chat-prompt-interactions prompt)))))
                 (kill-buffer buf))))

(ekg-deftest ekg-agent-test-status-reminder-repeats-if-ignored ()
             "If the model ignores a reminder, another one is sent later."
             (let ((buf (get-buffer-create "*ekg-agent-test-repeat-reminder*"))
                   (prompt (llm-make-chat-prompt
                            "Work on the task."
                            :tools (list ekg-agent-tool-summarize-state)))
                   (ekg-agent-status-reminder-seconds 60)
                   (ekg-agent--current-log-buffer nil))
               (unwind-protect
                   (let ((ekg-agent--current-log-buffer buf))
                     (with-current-buffer buf
                       (setq ekg-agent--running-p t)
                       (setq ekg-agent--last-status-update-time 100.0)
                       (setq ekg-agent--last-status-reminder-time 161.0))
                     (cl-letf (((symbol-function 'float-time)
                                (lambda (&optional _time) 221.0)))
                       (should (ekg-agent--maybe-remind-status-update prompt)))
                     (should (= 2 (length (llm-chat-prompt-interactions prompt))))
                     (with-current-buffer buf
                       (should (= 221.0 ekg-agent--last-status-reminder-time))))
                 (kill-buffer buf))))

(ekg-deftest ekg-agent-test-repeat-read-only-guard-removed ()
             "Repeated read-only calls are no longer short-circuited by the wrapper."
             (should-not (fboundp 'ekg-agent--repeat-read-only-result))
             (should-not (boundp 'ekg-agent--repeatable-read-only-tools))
             (let ((log-buf (get-buffer-create "*ekg-agent-test-repeat-read-log*"))
                   (origin-buf (get-buffer-create "*ekg-agent-test-repeat-read-origin*"))
                   (calls 0))
               (unwind-protect
                   (let* ((tool (make-llm-tool
                                 :function (lambda (&rest _args)
                                             (cl-incf calls)
                                             (format "call-%d" calls))
                                 :name "read_buffer"
                                 :description "Test read tool."
                                 :args '()))
                          (wrapped (ekg-agent--wrap-tool-function
                                    tool log-buf origin-buf))
                          (fn (llm-tool-function wrapped)))
                     (with-current-buffer log-buf
                       (setq ekg-agent--tool-call-history nil))
                     (should (equal "call-1" (funcall fn)))
                     (should (equal "call-2" (funcall fn)))
                     (should (= calls 2)))
                 (kill-buffer log-buf)
                 (kill-buffer origin-buf))))

(ekg-deftest ekg-agent-test-export-debug-json-includes-conversation ()
             "The debug export includes prompt interactions and tool history."
             (let ((buf (get-buffer-create "*ekg-agent-test-debug-json*"))
                   (file (make-temp-file "ekg-agent-debug-test" nil ".json")))
               (unwind-protect
                   (progn
                     (with-current-buffer buf
                       (erase-buffer)
                       (insert "2026-01-01 00:00:00 STARTED read_file\n")
                       (setq-local ekg-agent--prompt
                                   (llm-make-chat-prompt
                                    "Inspect the file."
                                    :context "Agent instructions."
                                    :tools (list
                                            (make-llm-tool
                                             :function (lambda (_path) "contents")
                                             :name "read_file"
                                             :description "Read a file."
                                             :args '((:name "path" :type string))))
                                    :tool-options
                                    (make-llm-tool-options :tool-choice 'any)))
                       (setf (llm-chat-prompt-interactions ekg-agent--prompt)
                             (append
                              (llm-chat-prompt-interactions ekg-agent--prompt)
                              (list
                               (make-llm-chat-prompt-interaction
                                :role 'assistant
                                :content
                                (list
                                 (make-llm-provider-utils-tool-use
                                  :id "call-1"
                                  :name "read_file"
                                  :args '((path . "/tmp/example.txt")))))
                               (make-llm-chat-prompt-interaction
                                :role 'tool-results
                                :tool-results
                                (list
                                 (make-llm-chat-prompt-tool-result
                                  :call-id "call-1"
                                  :tool-name "read_file"
                                  :result "file contents"))))))
                       (setq-local ekg-agent--end-tools '("end"))
                       (setq-local ekg-agent--tool-call-history
                                   (list (list :name "read_file"
                                               :args '("/tmp/example.txt")
                                               :result "file contents"
                                               :time 1700000000.0)))
                       (ekg-agent-export-debug-json file))
                     (let* ((json-object-type 'hash-table)
                            (json-array-type 'list)
                            (json-key-type 'string)
                            (data (json-read-file file))
                            (prompt (gethash "prompt" data))
                            (session (gethash "session" data))
                            (interactions (gethash "interactions" prompt))
                            (tools (gethash "tools" prompt))
                            (assistant (nth 1 interactions))
                            (tool-results (nth 2 interactions))
                            (history (gethash "tool_call_history" data)))
                       (should (equal "ekg-agent-debug-session"
                                      (gethash "schema" data)))
                       (should (= 1 (gethash "schema_version" data)))
                       (should (equal '("end") (gethash "end_tools" session)))
                       (should (equal "Inspect the file."
                                      (gethash "user_text" prompt)))
                       (should (equal "tool_uses"
                                      (gethash "content_type" assistant)))
                       (should (equal "read_file"
                                      (gethash
                                       "name"
                                       (car (gethash "tool_uses" assistant)))))
                       (should (equal "path"
                                      (gethash "name"
                                               (car (gethash "args" (car tools))))))
                       (should (equal "file contents"
                                      (gethash
                                       "result"
                                       (car (gethash "tool_results" tool-results)))))
                       (should (equal "read_file"
                                      (gethash "name" (car history))))))
                 (when (buffer-live-p buf)
                   (kill-buffer buf))
                 (when (file-exists-p file)
                   (delete-file file)))))

(ekg-deftest ekg-agent-test-log-mode-debug-export-keybinding ()
             "The agent log exposes the debug export command."
             (should (eq (lookup-key ekg-agent-log-mode-map (kbd "C-c C-d"))
                         #'ekg-agent-export-debug-json)))

;; Line ID generation

(ekg-deftest ekg-agent-test-line-ids-unique ()
             "Line IDs for different lines of the same file are unique."
             (let ((ids (mapcar (lambda (n) (ekg-agent--line-id "/tmp/test.txt" n))
                                (number-sequence 1 100))))
               (should (= (length ids)
                          (length (delete-dups (copy-sequence ids)))))))

(ekg-deftest ekg-agent-test-line-ids-three-chars ()
             "Every line ID is exactly 3 characters."
             (let ((ids (mapcar (lambda (n) (ekg-agent--line-id "/tmp/test.txt" n))
                                (number-sequence 1 50))))
               (should (cl-every (lambda (id) (= 3 (length id))) ids))))

(ekg-deftest ekg-agent-test-line-ids-deterministic ()
             "The same path and line number always produce the same ID."
             (should (equal (ekg-agent--line-id "/tmp/test.txt" 42)
                            (ekg-agent--line-id "/tmp/test.txt" 42))))

;; File read/edit round-trip

(ekg-deftest ekg-agent-test-read-file-with-line-ids ()
             "Reading a file returns content prefixed with 3-char identifiers."
             (let ((path (make-temp-file "ekg-agent-test")))
               (unwind-protect
                   (progn
                     (with-temp-file path
                       (insert "alpha\nbeta\ngamma\n"))
                     (let ((result (ekg-agent--read-file path)))
                       (should (stringp result))
                       (dolist (line (split-string result "\n"))
                         (when (not (string-empty-p line))
                           (should (string-match "\\`...: " line))))))
                 (delete-file path))))

(ekg-deftest ekg-agent-test-read-file-from-buffer ()
             "Reading a file that is open in a buffer reflects buffer content."
             (let ((path (make-temp-file "ekg-agent-test")))
               (unwind-protect
                   (progn
                     (with-temp-file path (insert "disk content\n"))
                     (let ((buf (find-file-noselect path)))
                       (unwind-protect
                           (progn
                             (with-current-buffer buf
                               (erase-buffer)
                               (insert "buffer content\n"))
                             (let ((result (ekg-agent--read-file path)))
                               (should (string-match-p "buffer content" result))))
                         (kill-buffer buf))))
                 (delete-file path))))

(ekg-deftest ekg-agent-test-read-file-empty-string-args ()
             "Empty strings for begin/end/range-type are treated as nil."
             (let ((path (make-temp-file "ekg-agent-test")))
               (unwind-protect
                   (progn
                     (with-temp-file path
                       (insert "alpha\nbeta\ngamma\n"))
                     (let ((full (ekg-agent--read-file path))
                           (empty-args (ekg-agent--read-file path "" "" "line_number")))
                       (should (string= full empty-args))
                       (should (string-match-p "alpha" full))
                       (should (string-match-p "gamma" full))))
                 (delete-file path))))

(ekg-deftest ekg-agent-test-write-file-creates-new ()
             "write_file creates a new file and returns content with line ids."
             (let ((path (concat (make-temp-file "ekg-agent-test" t) "/new-file.txt")))
               (unwind-protect
                   (progn
                     (should-not (file-exists-p path))
                     (let ((result (ekg-agent--write-file path "hello\nworld\n")))
                       (should (file-exists-p path))
                       (should (string-match-p "hello" result))
                       (should (string-match-p "world" result))
                       (should (equal "hello\nworld\n"
                                      (with-temp-buffer
                                        (insert-file-contents path)
                                        (buffer-string))))))
                 (when (file-exists-p path)
                   (delete-file path)))))

(ekg-deftest ekg-agent-test-write-file-overwrites-existing ()
             "write_file replaces the content of an existing file."
             (let ((path (make-temp-file "ekg-agent-test")))
               (unwind-protect
                   (progn
                     (with-temp-file path (insert "old content\n"))
                     (ekg-agent--write-file path "new content\n")
                     (should (equal "new content\n"
                                    (with-temp-buffer
                                      (insert-file-contents path)
                                      (buffer-string)))))
                 (delete-file path))))

(ekg-deftest ekg-agent-test-write-file-updates-buffer ()
             "write_file updates an open buffer instead of writing to disk."
             (let ((path (make-temp-file "ekg-agent-test")))
               (unwind-protect
                   (let ((buf (find-file-noselect path)))
                     (unwind-protect
                         (progn
                           (ekg-agent--write-file path "buffer content\n")
                           (should (equal "buffer content\n"
                                          (with-current-buffer buf
                                            (buffer-substring-no-properties
                                             (point-min) (point-max))))))
                       (kill-buffer buf)))
                 (delete-file path))))

(ekg-deftest ekg-agent-test-edit-file-round-trip ()
             "Editing a file replaces the identified region and returns context."
             (let ((path (make-temp-file "ekg-agent-test")))
               (unwind-protect
                   (progn
                     (with-temp-file path
                       (insert "line one\nline two\nline three\n"))
                     (let* ((output (ekg-agent--read-file path))
                            (lines (split-string output "\n"))
                            (id1 (substring (nth 0 lines) 0 3))
                            (id2 (substring (nth 1 lines) 0 3)))
                       (ekg-agent--edit-file path id1 "line one" id2 "line two" "replaced")
                       (with-temp-buffer
                         (insert-file-contents path)
                         (should (string-match-p "replaced" (buffer-string)))
                         (should-not (string-match-p "line one" (buffer-string)))
                         (should-not (string-match-p "line two" (buffer-string)))
                         (should (string-match-p "line three" (buffer-string))))))
                 (delete-file path))))

(ekg-deftest ekg-agent-test-edit-file-adjusts-indentation ()
             "Editing a file corrects over-indented replacement text."
             (let ((path (make-temp-file "ekg-agent-test")))
               (unwind-protect
                   (progn
                     (with-temp-file path
                       (insert "  hello world\n  goodbye world\n"))
                     (let* ((output (ekg-agent--read-file path))
                            (lines (split-string output "\n"))
                            (id1 (substring (nth 0 lines) 0 3)))
                       ;; Replace with over-indented text (8 spaces instead of 2)
                       (ekg-agent--edit-file path id1 "hello world" id1 "hello world"
                                             "        new content")
                       (with-temp-buffer
                         (insert-file-contents path)
                         ;; Should be adjusted to 2-space indent
                         (should (string-match-p "^  new content" (buffer-string))))))
                 (delete-file path))))

(ekg-deftest ekg-agent-test-edit-file-tool-large-output-hidden-buffer ()
             "Large edit_file tool output is truncated into a hidden buffer."
             (let ((path (make-temp-file "ekg-agent-test"))
                   (log-buf (get-buffer-create "*ekg-agent-test-large-edit-log*"))
                   (ekg-agent-tool-result-max-output-chars 80))
               (unwind-protect
                   (let ((ekg-agent--current-log-buffer log-buf))
                     (with-temp-file path
                       (dotimes (i 80)
                         (insert (format "line-%02d with enough text for output\n" i))))
                     (with-current-buffer log-buf
                       (setq ekg-agent--hidden-result-buffers nil))
                     (let* ((truepath (file-truename path))
                            (id1 (ekg-agent--line-id truepath 1))
                            (id60 (ekg-agent--line-id truepath 60))
                            (result (ekg-agent--edit-file-tool
                                     path id1 "line-00" id60 "line-59"
                                     "replacement")))
                       (should (string-match-p "edit_file output truncated at 80"
                                               result))
                       (should (string-match "hidden buffer `\\([^`]+\\)`" result))
                       (let ((buffer-name (match-string 1 result)))
                         (should (get-buffer buffer-name))
                         (ekg-agent--cleanup-hidden-result-buffers log-buf)
                         (should-not (get-buffer buffer-name)))))
                 (when (file-exists-p path)
                   (delete-file path))
                 (when (buffer-live-p log-buf)
                   (kill-buffer log-buf)))))

;; Agent integration tests
;;
;; These simulate the agent loop by mocking llm-chat-async to make
;; predetermined tool calls, then verify that tools execute correctly
;; and the agent loop terminates as expected.

(require 'llm-fake)

(defun ekg-agent-test--extract-id (read-output line-index)
  "Extract the 3-char line identifier from READ-OUTPUT at LINE-INDEX."
  (substring (nth line-index (split-string read-output "\n")) 0 3))

(defun ekg-agent-test--make-tool-response (tool-calls)
  "Create a mock llm-chat-async that executes TOOL-CALLS in sequence.
TOOL-CALLS is a list of lists, each being a sequence of (tool-name . args)
pairs for one iteration.  Each call to the mock pops the next iteration
and executes the tool functions found in the prompt."
  (let ((remaining (copy-sequence tool-calls)))
    (lambda (_provider prompt response-callback _error-callback &optional _multi-output)
      (let* ((calls (pop remaining))
             (tools (llm-chat-prompt-tools prompt))
             (results
              (mapcar
               (lambda (call)
                 (let* ((name (car call))
                        (args (cdr call))
                        (tool (seq-find (lambda (tl)
                                          (equal (llm-tool-name tl) name))
                                        tools)))
                   (unless tool
                     (error "Tool %s not found in prompt" name))
                   (let ((result (apply (llm-tool-function tool) args)))
                     (cons name (if (stringp result) result
                                  (format "%s" result))))))
               calls)))
        (funcall response-callback (list :tool-results results))))))

(defmacro ekg-agent-test--with-mock-agent (tool-call-sequence &rest body)
  "Run BODY with the agent loop mocked to execute TOOL-CALL-SEQUENCE.
Each element of TOOL-CALL-SEQUENCE is one iteration's worth of
tool calls.  `ekg-agent--prompt-id' is stubbed to return a fixed
name.  The provider is set to a fake.  The test should wait on
the `done-flag' variable which is set to the status callback
result when the agent finishes."
  (declare (indent 1) (debug t))
  `(let ((ekg-llm-provider (make-llm-fake))
         (done-flag nil)
         (mock-fn (ekg-agent-test--make-tool-response ,tool-call-sequence)))
     (cl-letf (((symbol-function 'ekg-agent--prompt-id)
                (lambda (_) "test-agent"))
               ((symbol-function 'ekg-agent--prompt-id-async)
                #'ignore)
               ((symbol-function 'llm-chat-async)
                mock-fn)
               ((symbol-function 'ekg-agent--ensure-log-window)
                #'ignore))
       ,@body)
     ;; Clean up log buffer
     (when-let* ((buf (get-buffer (format ekg-agent-log-buffer-name-format
                                          "test-agent"))))
       (kill-buffer buf))))

(defun ekg-agent-test--dummy-tool (name)
  "Return a no-op test tool named NAME."
  (make-llm-tool :function (lambda (&rest _args) "ok")
                 :name name
                 :description "Test-only tool."
                 :args '()))

(ekg-deftest ekg-agent-test-clean-orphaned-tool-interaction ()
             "Trailing assistant tool-use interactions are removed for recovery."
             (let ((prompt (llm-make-chat-prompt "Do work.")))
               (setf (llm-chat-prompt-interactions prompt)
                     (append
                      (llm-chat-prompt-interactions prompt)
                      (list
                       (make-llm-chat-prompt-interaction
                        :role 'assistant
                        :content
                        (list
                         (make-llm-provider-utils-tool-use
                          :id "call-1"
                          :name "add_to_load_path"
                          :args '((directory . "/tmp/pkg"))))))))
               (should (ekg-agent--clean-orphaned-tool-interactions prompt))
               (should (= 1 (length (llm-chat-prompt-interactions prompt))))
               (should-not (ekg-agent--clean-orphaned-tool-interactions prompt))))

(ekg-deftest ekg-agent-test-recovers-from-unknown-tool-error ()
             "Unknown tool provider errors are converted into a continuation."
             (let ((ekg-llm-provider (make-llm-fake))
                   (prompt (llm-make-chat-prompt
                            "Recover from a bad tool call."
                            :tools (list ekg-agent-tool-end
                                         ekg-agent-tool-run-elisp)
                            :tool-options (make-llm-tool-options :tool-choice 'any)))
                   (done-flag nil)
                   (calls 0))
               (cl-letf (((symbol-function 'ekg-agent--prompt-id)
                          (lambda (_) "test-agent"))
                         ((symbol-function 'ekg-agent--prompt-id-async)
                          #'ignore)
                         ((symbol-function 'llm-chat-async)
                          (lambda (_provider active-prompt response-callback
                                             error-callback &optional _multi-output)
                            (cl-incf calls)
                            (if (= calls 1)
                                (progn
                                  (setf (llm-chat-prompt-interactions active-prompt)
                                        (append
                                         (llm-chat-prompt-interactions active-prompt)
                                         (list
                                          (make-llm-chat-prompt-interaction
                                           :role 'assistant
                                           :content
                                           (list
                                            (make-llm-provider-utils-tool-use
                                             :id "call-bad"
                                             :name "add_to_load_path"
                                             :args '((directory . "/tmp/pkg"))))))))
                                  (funcall error-callback
                                           'error
                                           "Unknown tool 'add_to_load_path' called"))
                              (funcall response-callback
                                       (list :tool-results
                                             (list (cons "end" "recovered")))))
                            nil))
                         ((symbol-function 'ekg-agent--ensure-log-window)
                          #'ignore))
                 (ekg-agent--iterate prompt
                                     0
                                     :status-callback
                                     (lambda (status) (setq done-flag status))
                                     :end-tools '("end")))
               (should (equal "recovered" done-flag))
               (should (= 2 calls))
               (let* ((interactions (llm-chat-prompt-interactions prompt))
                      (last-message
                       (llm-chat-prompt-interaction-content (car (last interactions)))))
                 (should (string-match-p "unavailable tool `add_to_load_path'"
                                         last-message))
                 (should (string-match-p "run_elisp" last-message))
                 (should-not
                  (seq-some
                   (lambda (interaction)
                     (and (eq (llm-chat-prompt-interaction-role interaction)
                              'assistant)
                          (not (stringp
                                (llm-chat-prompt-interaction-content interaction)))))
                   interactions))))
             (let ((buf (get-buffer (format ekg-agent-log-buffer-name-format
                                            "test-agent"))))
               (when buf
                 (kill-buffer buf))))

(ekg-deftest ekg-agent-test-run-elisp-description-documents-state-changes ()
             "The run_elisp description advertises key recoverable uses."
             (let ((description (llm-tool-description ekg-agent-tool-run-elisp)))
               (should (string-match-p "test out elisp" description))
               (should (string-match-p "load-path" description))
               (should (string-match-p "requiring libraries" description))
               (should (string-match-p "void-function" description))
               (should (string-match-p "locate-library" description))))

(ekg-deftest ekg-agent-test-run-elisp-does-not-finish-before-end-tool ()
             "A diagnostic tool result should not stop the loop before an end tool."
             (let ((run-elisp-calls 0)
                   status)
               (ekg-agent-test--with-mock-agent
                (list
                 (list (cons "run_elisp" nil))
                 (list (cons "end" nil)))
                (ekg-agent--iterate
                 (llm-make-chat-prompt
                  "Verify with run_elisp."
                  :tools (list
                          (make-llm-tool
                           :function (lambda ()
                                       (cl-incf run-elisp-calls)
                                       "ok")
                           :name "run_elisp"
                           :description "Test-only diagnostic tool."
                           :args '())
                          ekg-agent-tool-end)
                  :tool-options (make-llm-tool-options :tool-choice 'any))
                 0
                 :status-callback (lambda (status) (setq done-flag status))
                 :end-tools '("end"))
                (setq status done-flag))
               (should (= run-elisp-calls 1))
               (should (equal status "done"))))

(ekg-deftest ekg-agent-test-agent-reads-and-edits-file ()
             "The agent loop reads a file, edits it, and ends."
             (let ((path (make-temp-file "ekg-agent-int-test")))
               (unwind-protect
                   (progn
                     (with-temp-file path
                       (insert "def greet():\n    print(\"hello\")\n    return True\n"))
                     ;; Pre-compute the line IDs so we know what the agent
                     ;; would see after calling read_file.
                     (let* ((read-output (ekg-agent--read-file path))
                            (id1 (ekg-agent-test--extract-id read-output 0))
                            (id2 (ekg-agent-test--extract-id read-output 1)))
                       ;; The agent will: 1) read the file, 2) edit line 2, 3) end.
                       (ekg-agent-test--with-mock-agent
                        (list
                         ;; Iteration 1: read the file
                         (list (cons "read_file" (list path)))
                         ;; Iteration 2: edit the greeting
                         (list (cons "edit_file"
                                     (list path id2 "print(\"hello\")"
                                           id2 "print(\"hello\")"
                                           "    print(\"goodbye\")")))
                         ;; Iteration 3: done
                         (list (cons "end" nil)))
                        (ekg-agent--iterate
                         (llm-make-chat-prompt
                          "Test: read and edit a file."
                          :tools (append ekg-agent-base-tools
                                         (list ekg-agent-tool-end))
                          :tool-options (make-llm-tool-options :tool-choice 'any))
                         0
                         :status-callback (lambda (status) (setq done-flag status))
                         :end-tools '("end")))
                       ;; Verify the edit happened
                       (with-temp-buffer
                         (insert-file-contents path)
                         (should (string-match-p "goodbye" (buffer-string)))
                         (should-not (string-match-p "\"hello\"" (buffer-string)))
                         (should (string-match-p "def greet" (buffer-string)))
                         (should (string-match-p "return True" (buffer-string))))))
                 (delete-file path))))

(ekg-deftest-with-db ekg-agent-test-agent-creates-note ()
                     (ekg-agent-test--with-mock-agent
                      (list
                       ;; Iteration 1: create a note
                       (list (cons "create_note"
                                   (list ["test-tag" "agent"] "Test note content" "org-mode")))
                       ;; Iteration 2: done
                       (list (cons "end" nil)))
                      (ekg-agent--iterate
                       (llm-make-chat-prompt
                        "Test: create a note."
                        :tools (append ekg-agent-base-tools
                                       (list ekg-agent-tool-end))
                        :tool-options (make-llm-tool-options :tool-choice 'any))
                       0
                       :status-callback (lambda (status) (setq done-flag status))
                       :end-tools '("end")))
                     (let ((notes (ekg-get-notes-with-tags '("test-tag"))))
                       (should (= 1 (length notes)))
                       (should (string-match-p "Test note content" (ekg-note-text (car notes))))))

(ekg-deftest-with-db ekg-agent-test-append-to-note ()
                     "Appending to a note adds content without log contamination."
                     (let* ((note (ekg-note-create :text "Original content."
                                                   :mode 'org-mode
                                                   :tags '("append-test")))
                            (_ (ekg-save-note note))
                            (note-id (format "%s" (ekg-note-id note))))
                       (ekg-agent-test--with-mock-agent
                        (list
                         ;; Iteration 1: append to the note
                         (list (cons "append_to_note"
                                     (list note-id "Appended paragraph.")))
                         ;; Iteration 2: append more
                         (list (cons "append_to_note"
                                     (list note-id "Second appended paragraph.")))
                         ;; Iteration 3: done
                         (list (cons "end" nil)))
                        (ekg-agent--iterate
                         (llm-make-chat-prompt
                          "Test: append to a note."
                          :tools (append ekg-agent-base-tools
                                         (list ekg-agent-tool-end))
                          :tool-options (make-llm-tool-options :tool-choice 'any))
                         0
                         :status-callback (lambda (status) (setq done-flag status))
                         :end-tools '("end")))
                       (let* ((updated (ekg-get-note-with-id (ekg-note-id note)))
                              (text (ekg-note-text updated)))
                         (should (string-match-p "Original content" text))
                         (should (string-match-p "Appended paragraph" text))
                         (should (string-match-p "Second appended paragraph" text))
                         ;; Agent log artifacts must not leak into the note.
                         (should-not (string-match-p "STARTED" text))
                         (should-not (string-match-p " DONE " text))
                         (should-not (string-match-p "Waiting for LLM" text))
                         (should-not (string-match-p "^[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}" text)))))

(ekg-deftest ekg-agent-test-agent-run-command ()
             "The run_command tool executes a shell command and returns output."
             (let (result)
               (ekg-agent--run-command (lambda (r) (setq result r)) "echo hello-world")
               (while (not result) (accept-process-output nil 0.1))
               (should (string-match-p "Exit code: 0" result))
               (should (string-match-p "hello-world" result))))

(ekg-deftest ekg-agent-test-agent-run-command-failure ()
             "The run_command tool reports non-zero exit codes."
             (let (result)
               (ekg-agent--run-command (lambda (r) (setq result r)) "exit 42")
               (while (not result) (accept-process-output nil 0.1))
               (should (string-match-p "Exit code: 42" result))))

(ekg-deftest ekg-agent-test-agent-run-command-timeout ()
             "The run_command tool times out long-running commands."
             (let ((ekg-agent-run-command-timeout-seconds 0.1)
                   result)
               (ekg-agent--run-command (lambda (r) (setq result r)) "sleep 2")
               (while (not result) (accept-process-output nil 0.1))
               (should (string-match-p "Command timed out" result))))

(ekg-deftest ekg-agent-test-agent-run-command-large-output-hidden-buffer ()
             "Large run_command output is truncated and stored in a hidden buffer."
             (let ((log-buf (get-buffer-create "*ekg-agent-test-hidden-log*"))
                   (ekg-agent-run-command-max-output-chars 50)
                   result)
               (unwind-protect
                   (let ((ekg-agent--current-log-buffer log-buf))
                     (with-current-buffer log-buf
                       (setq ekg-agent--hidden-result-buffers nil))
                     (ekg-agent--run-command
                      (lambda (r) (setq result r))
                      "printf '%0200d' 0")
                     (while (not result) (accept-process-output nil 0.1))
                     (should (string-match-p "output truncated at 50" result))
                     (should (string-match "hidden buffer `\\([^`]+\\)`" result))
                     (let* ((buffer-name (match-string 1 result))
                            (hidden-buf (get-buffer buffer-name)))
                       (should hidden-buf)
                       (with-current-buffer hidden-buf
                         (should (> (buffer-size) 200)))
                       (let ((status (ekg-agent--status-with-hidden-buffer-cleanup
                                      "done")))
                         (should (string-match-p "Deleted hidden result buffers"
                                                 status))
                         (should-not (get-buffer buffer-name)))))
                 (when (buffer-live-p log-buf)
                   (kill-buffer log-buf)))))

;; Buffer line ID generation

(ekg-deftest ekg-agent-test-buffer-line-ids-unique ()
             "Buffer line IDs for different lines of the same buffer are unique."
             (let ((ids (mapcar (lambda (n) (ekg-agent--buffer-line-id "*test-buf*" n))
                                (number-sequence 1 100))))
               (should (= (length ids)
                          (length (delete-dups (copy-sequence ids)))))))

(ekg-deftest ekg-agent-test-buffer-line-ids-three-chars ()
             "Every buffer line ID is exactly 3 characters."
             (let ((ids (mapcar (lambda (n) (ekg-agent--buffer-line-id "*test-buf*" n))
                                (number-sequence 1 50))))
               (should (cl-every (lambda (id) (= 3 (length id))) ids))))

(ekg-deftest ekg-agent-test-buffer-line-ids-deterministic ()
             "The same buffer name and line number always produce the same ID."
             (should (equal (ekg-agent--buffer-line-id "*test*" 42)
                            (ekg-agent--buffer-line-id "*test*" 42))))

(ekg-deftest ekg-agent-test-buffer-line-ids-differ-from-file ()
             "Buffer line IDs differ from file line IDs for the same line number."
             (should-not (equal (ekg-agent--buffer-line-id "/tmp/test.txt" 1)
                                (ekg-agent--line-id "/tmp/test.txt" 1))))

;; List buffers

(ekg-deftest ekg-agent-test-list-buffers ()
             "Listing buffers returns visible buffers with metadata."
             (let ((buf (get-buffer-create "*ekg-agent-test-list*")))
               (unwind-protect
                   (let ((result (ekg-agent--list-buffers)))
                     (should (stringp result))
                     (should (string-match-p "\\*ekg-agent-test-list\\*" result)))
                 (kill-buffer buf))))

(ekg-deftest ekg-agent-test-list-buffers-with-filter ()
             "Listing buffers with a regex filter returns only matching buffers."
             (let ((buf1 (get-buffer-create "*ekg-agent-test-alpha*"))
                   (buf2 (get-buffer-create "*ekg-agent-test-beta*")))
               (unwind-protect
                   (let ((result (ekg-agent--list-buffers "alpha")))
                     (should (string-match-p "alpha" result))
                     (should-not (string-match-p "beta" result)))
                 (kill-buffer buf1)
                 (kill-buffer buf2))))

(ekg-deftest ekg-agent-test-list-buffers-excludes-internal ()
             "Internal buffers (names starting with space) are excluded."
             (let ((buf (get-buffer-create " *ekg-agent-internal*")))
               (unwind-protect
                   (let ((result (ekg-agent--list-buffers "ekg-agent-internal")))
                     (should (equal "No buffers found." result)))
                 (kill-buffer buf))))

;; Read buffer

(ekg-deftest ekg-agent-test-read-buffer-with-line-ids ()
             "Reading a buffer returns content with identifiers and range metadata."
             (let ((buf (get-buffer-create "*ekg-agent-test-read*")))
               (unwind-protect
                   (progn
                     (with-current-buffer buf
                       (erase-buffer)
                       (insert "alpha\nbeta\ngamma\n"))
                     (let ((result (ekg-agent--read-buffer "*ekg-agent-test-read*")))
                       (should (stringp result))
                       (should (string-match-p "^begin_percent: 0.0%" result))
                       (should (string-match-p "end_percent: 100.0%" result))
                       (dolist (line (cdr (split-string result "\n")))
                         (when (not (string-empty-p line))
                           (should (string-match "\\`...: " line))))))
                 (kill-buffer buf))))

(ekg-deftest ekg-agent-test-read-buffer-range-by-line-number ()
             "Reading a buffer with line number range returns only that range."
             (let ((buf (get-buffer-create "*ekg-agent-test-range*")))
               (unwind-protect
                   (progn
                     (with-current-buffer buf
                       (erase-buffer)
                       (insert "line1\nline2\nline3\nline4\n"))
                     (let ((result (ekg-agent--read-buffer "*ekg-agent-test-range*"
                                                           "2" "3" "line_number")))
                       (should (string-match-p "line2" result))
                       (should (string-match-p "line3" result))
                       (should-not (string-match-p "line1" result))
                       (should-not (string-match-p "line4" result))))
                 (kill-buffer buf))))

(ekg-deftest ekg-agent-test-read-buffer-range-by-identifier ()
             "Reading a buffer with identifier range returns the correct range."
             (let ((buf (get-buffer-create "*ekg-agent-test-id-range*")))
               (unwind-protect
                   (progn
                     (with-current-buffer buf
                       (erase-buffer)
                       (insert "aaa\nbbb\nccc\nddd\n"))
                     (let* ((full (ekg-agent--read-buffer "*ekg-agent-test-id-range*"))
                            (content-lines (cdr (split-string full "\n")))
                            (id2 (substring (nth 1 content-lines) 0 3))
                            (id3 (substring (nth 2 content-lines) 0 3))
                            (result (ekg-agent--read-buffer "*ekg-agent-test-id-range*"
                                                            id2 id3 "identifier")))
                       (should (string-match-p "bbb" result))
                       (should (string-match-p "ccc" result))
                       (should-not (string-match-p "aaa" result))
                       (should-not (string-match-p "ddd" result))))
                 (kill-buffer buf))))

(ekg-deftest ekg-agent-test-read-buffer-returns-range-metadata ()
             "The percentages in read_buffer output match the buffer range."
             (let ((buf (get-buffer-create "*ekg-agent-test-pos*")))
               (unwind-protect
                   (progn
                     (with-current-buffer buf
                       (erase-buffer)
                       (insert "hello\nworld\n"))
                     (let ((result (ekg-agent--read-buffer "*ekg-agent-test-pos*"
                                                           "2" "2" "line_number")))
                       (should (string-match-p "begin_percent: 50.0%" result))
                       (should (string-match-p "end_percent: 91.7%" result))
                       (should-not (string-match-p "begin_pos:" result))
                       (should-not (string-match-p "end_pos:" result))))
                 (kill-buffer buf))))

(ekg-deftest ekg-agent-test-read-empty-buffer-returns-percentages ()
             "Reading an empty buffer reports defined percentages."
             (let ((buf (get-buffer-create "*ekg-agent-test-empty-read*")))
               (unwind-protect
                   (progn
                     (with-current-buffer buf
                       (erase-buffer))
                     (let ((result (ekg-agent--read-buffer
                                    "*ekg-agent-test-empty-read*")))
                       (should (string-match-p "begin_percent: 0.0%" result))
                       (should (string-match-p "end_percent: 0.0%" result))))
                 (kill-buffer buf))))

(ekg-deftest ekg-agent-test-search-buffer-finds-targeted-lines ()
             "Searching a buffer returns matching lines without dumping the buffer."
             (let ((buf (get-buffer-create "*ekg-agent-test-search*")))
               (unwind-protect
                   (progn
                     (with-current-buffer buf
                       (erase-buffer)
                       (insert "alpha\nneedle one\nbeta\nneedle two\ngamma\n"))
                     (let ((result (ekg-agent--search-buffer
                                    "*ekg-agent-test-search*" "needle" 10 0)))
                       (should (string-match-p "Found 2 matches" result))
                       (should (string-match-p ">...: needle one" result))
                       (should (string-match-p ">...: needle two" result))
                       (should-not (string-match-p "alpha" result))
                       (should-not (string-match-p "gamma" result))))
                 (kill-buffer buf))))

(ekg-deftest ekg-agent-test-read-buffer-large-output-line-truncation ()
             "Large read_buffer tool output is truncated by line count."
             (let ((buf (get-buffer-create "*ekg-agent-test-large-read*"))
                   (log-buf (get-buffer-create "*ekg-agent-test-large-read-log*"))
                   (ekg-agent-read-buffer-max-lines 3))
               (unwind-protect
                   (let ((ekg-agent--current-log-buffer log-buf))
                     (with-current-buffer buf
                       (erase-buffer)
                       (dotimes (i 30)
                         (insert (format "line-%02d with enough text\n" i))))
                     (with-current-buffer log-buf
                       (setq ekg-agent--hidden-result-buffers nil))
                     (let ((result (ekg-agent--read-buffer-tool
                                    "*ekg-agent-test-large-read*")))
                       (should (string-match-p "read_buffer output truncated: showing lines 1-3"
                                               result))
                       (should (string-match-p "line-00" result))
                       (should (string-match-p "line-02" result))
                       (should-not (string-match-p "line-03" result))
                       (should-not (string-match-p "hidden buffer" result))
                       (should-not ekg-agent--hidden-result-buffers)))
                 (when (buffer-live-p buf)
                   (kill-buffer buf))
                 (when (buffer-live-p log-buf)
                   (kill-buffer log-buf)))))

(ekg-deftest ekg-agent-test-read-buffer-nonexistent ()
             "Reading a nonexistent buffer returns an error string."
             (let ((result (ekg-agent--read-buffer "*no-such-buffer-exists*")))
               (should (string-match-p "Error:" result))))

;; Edit buffer

(ekg-deftest ekg-agent-test-edit-buffer-round-trip ()
             "Editing a buffer replaces the identified region and returns context."
             (let ((buf (get-buffer-create "*ekg-agent-test-edit*")))
               (unwind-protect
                   (progn
                     (with-current-buffer buf
                       (erase-buffer)
                       (insert "line one\nline two\nline three\n"))
                     (let* ((output (ekg-agent--read-buffer "*ekg-agent-test-edit*"))
                            (content-lines (cdr (split-string output "\n")))
                            (id1 (substring (nth 0 content-lines) 0 3))
                            (id2 (substring (nth 1 content-lines) 0 3)))
                       (ekg-agent--edit-buffer "*ekg-agent-test-edit*"
                                               id1 "line one" id2 "line two" "replaced")
                       (with-current-buffer buf
                         (should (string-match-p "replaced" (buffer-string)))
                         (should-not (string-match-p "line one" (buffer-string)))
                         (should-not (string-match-p "line two" (buffer-string)))
                         (should (string-match-p "line three" (buffer-string))))))
                 (kill-buffer buf))))

(ekg-deftest ekg-agent-test-edit-buffer-adjusts-indentation ()
             "Editing a buffer corrects over-indented replacement text."
             (let ((buf (get-buffer-create "*ekg-agent-test-edit-indent*")))
               (unwind-protect
                   (progn
                     (with-current-buffer buf
                       (erase-buffer)
                       (insert "  hello world\n  goodbye world\n"))
                     (let* ((output (ekg-agent--read-buffer "*ekg-agent-test-edit-indent*"))
                            (content-lines (cdr (split-string output "\n")))
                            (id1 (substring (nth 0 content-lines) 0 3)))
                       (ekg-agent--edit-buffer "*ekg-agent-test-edit-indent*"
                                               id1 "hello world" id1 "hello world"
                                               "        new content")
                       (with-current-buffer buf
                         (should (string-match-p "^  new content" (buffer-string))))))
                 (kill-buffer buf))))

(ekg-deftest ekg-agent-test-edit-buffer-nonexistent ()
             "Editing a nonexistent buffer returns an error string."
             (let ((result (ekg-agent--edit-buffer "*no-such-buffer*"
                                                   "abc" "text" "abc" "text" "new")))
               (should (string-match-p "Error:" result))))

(ekg-deftest ekg-agent-test-edit-buffer-error-shows-current-line ()
             "Boundary mismatch errors include the current line text for recovery."
             (let ((buf (get-buffer-create "*ekg-agent-test-edit-error-line*")))
               (unwind-protect
                   (progn
                     (with-current-buffer buf
                       (erase-buffer)
                       (insert "alpha\nactual end line\n"))
                     (let* ((output (ekg-agent--read-buffer
                                     "*ekg-agent-test-edit-error-line*"))
                            (content-lines (cdr (split-string output "\n")))
                            (id1 (substring (nth 0 content-lines) 0 3))
                            (id2 (substring (nth 1 content-lines) 0 3))
                            (result (ekg-agent--edit-buffer
                                     "*ekg-agent-test-edit-error-line*"
                                     id1 "alpha" id2 "missing end text" "new")))
                       (should (string-match-p "End text not found" result))
                       (should (string-match-p "actual end line" result))))
                 (kill-buffer buf))))

;; Run interactive command

(ekg-deftest ekg-agent-test-run-interactive-command-with-point ()
             "Running an interactive command at a point position works."
             (let ((buf (get-buffer-create "*ekg-agent-test-cmd*")))
               (unwind-protect
                   (progn
                     (with-current-buffer buf
                       (erase-buffer)
                       (insert "hello world"))
                     (let ((result (ekg-agent--run-interactive-command
                                    "*ekg-agent-test-cmd*" "upcase-word"
                                    "1" nil nil)))
                       (should (stringp result))
                       (with-current-buffer buf
                         (should (string-match-p "HELLO" (buffer-string))))))
                 (kill-buffer buf))))

(ekg-deftest ekg-agent-test-run-interactive-command-with-line-id ()
             "Running an interactive command via line identifier works."
             (let ((buf (get-buffer-create "*ekg-agent-test-cmd-id*")))
               (unwind-protect
                   (progn
                     (with-current-buffer buf
                       (erase-buffer)
                       (insert "first line\nsecond line\n"))
                     (let* ((output (ekg-agent--read-buffer "*ekg-agent-test-cmd-id*"))
                            (content-lines (cdr (split-string output "\n")))
                            (id2 (substring (nth 1 content-lines) 0 3)))
                       (ekg-agent--run-interactive-command
                        "*ekg-agent-test-cmd-id*" "upcase-word"
                        nil id2 "second")
                       (with-current-buffer buf
                         (should (string-match-p "SECOND" (buffer-string)))
                         (should (string-match-p "first" (buffer-string))))))
                 (kill-buffer buf))))

(ekg-deftest ekg-agent-test-run-interactive-command-returns-context ()
             "The interactive command tool returns buffer content around the point."
             (let ((buf (get-buffer-create "*ekg-agent-test-cmd-ctx*")))
               (unwind-protect
                   (progn
                     (with-current-buffer buf
                       (erase-buffer)
                       (insert "line1\nline2\nline3\n"))
                     (let ((result (ekg-agent--run-interactive-command
                                    "*ekg-agent-test-cmd-ctx*" "forward-char"
                                    "1" nil nil)))
                       (should (string-match-p "begin_percent:" result))
                       (should (string-match-p "end_percent:" result))
                       (should-not (string-match-p "begin_pos:" result))
                       (should-not (string-match-p "end_pos:" result))
                       (should (string-match-p "line1" result))))
                 (kill-buffer buf))))

(ekg-deftest ekg-agent-test-run-interactive-command-post-move-context ()
             "Context is centered on the post-command point, not the original position."
             (let ((buf (get-buffer-create "*ekg-agent-test-cmd-move*")))
               (unwind-protect
                   (progn
                     (with-current-buffer buf
                       (erase-buffer)
                       ;; 20 lines so we can distinguish which lines are returned.
                       (dotimes (i 20)
                         (insert (format "line-%02d\n" (1+ i)))))
                     ;; Start at line 1 (point 1), run forward-line which moves to line 2.
                     ;; With 20 lines, if context is centered on post-command point
                     ;; (line 2), we should NOT see line-15 through line-20.
                     (let ((result (ekg-agent--run-interactive-command
                                    "*ekg-agent-test-cmd-move*" "end-of-buffer"
                                    "1" nil nil)))
                       ;; end-of-buffer moves to the end; context should include
                       ;; the last lines, not the first ones.
                       (should (string-match-p "line-20" result))
                       ;; Line 1 should NOT be in a 10-line window around line 20.
                       (should-not (string-match-p "line-01" result))))
                 (kill-buffer buf))))

(ekg-deftest ekg-agent-test-run-interactive-command-nonexistent-buffer ()
             "Running a command in a nonexistent buffer returns an error string."
             (let ((result (ekg-agent--run-interactive-command
                            "*no-such-buffer*" "forward-char" "1" nil nil)))
               (should (string-match-p "Error:" result))))

(ekg-deftest ekg-agent-test-run-interactive-command-bad-command ()
             "Running a non-interactive function returns an error string."
             (let ((buf (get-buffer-create "*ekg-agent-test-bad-cmd*")))
               (unwind-protect
                   (let ((result (ekg-agent--run-interactive-command
                                  "*ekg-agent-test-bad-cmd*" "not-a-real-command"
                                  "1" nil nil)))
                     (should (string-match-p "Error:" result)))
                 (kill-buffer buf))))

(ekg-deftest ekg-agent-test-resolve-buffer-point-precedence ()
             "When both point and line_id are given, point takes precedence."
             (let ((buf (get-buffer-create "*ekg-agent-test-precedence*")))
               (unwind-protect
                   (progn
                     (with-current-buffer buf
                       (erase-buffer)
                       (insert "abcdef\nghijkl\n"))
                     (let* ((output (ekg-agent--read-buffer "*ekg-agent-test-precedence*"))
                            (content-lines (cdr (split-string output "\n")))
                            (id2 (substring (nth 1 content-lines) 0 3))
                            ;; Point 3 is in "abcdef" (line 1), id2 is line 2.
                            ;; Point should win.
                            (resolved (ekg-agent--resolve-buffer-point
                                       "*ekg-agent-test-precedence*" "3" id2 nil)))
                       (should (= 3 resolved))))
                 (kill-buffer buf))))

;; Agent integration: buffer read + edit

(ekg-deftest ekg-agent-test-agent-reads-and-edits-buffer ()
             "The agent loop reads a buffer, edits it, and ends."
             (let ((buf (get-buffer-create "*ekg-agent-test-buf-int*")))
               (unwind-protect
                   (progn
                     (with-current-buffer buf
                       (erase-buffer)
                       (insert "def greet():\n    print(\"hello\")\n    return True\n"))
                     (let* ((read-output (ekg-agent--read-buffer "*ekg-agent-test-buf-int*"))
                            (content-lines (cdr (split-string read-output "\n")))
                            (id2 (substring (nth 1 content-lines) 0 3)))
                       (ekg-agent-test--with-mock-agent
                        (list
                         (list (cons "read_buffer" (list "*ekg-agent-test-buf-int*")))
                         (list (cons "edit_buffer"
                                     (list "*ekg-agent-test-buf-int*"
                                           id2 "print(\"hello\")"
                                           id2 "print(\"hello\")"
                                           "    print(\"goodbye\")")))
                         (list (cons "end" nil)))
                        (ekg-agent--iterate
                         (llm-make-chat-prompt
                          "Test: read and edit a buffer."
                          :tools (append ekg-agent-base-tools
                                         (list ekg-agent-tool-end))
                          :tool-options (make-llm-tool-options :tool-choice 'any))
                         0
                         :status-callback (lambda (status) (setq done-flag status))
                         :end-tools '("end")))
                       (with-current-buffer buf
                         (should (string-match-p "goodbye" (buffer-string)))
                         (should-not (string-match-p "\"hello\"" (buffer-string)))
                         (should (string-match-p "def greet" (buffer-string))))))
                 (kill-buffer buf))))

(ekg-deftest ekg-agent-test-iterate-uses-bound-log-buffer ()
             "A non-initial iteration logs to the bound log buffer, not current buffer."
             (let ((origin-buf (get-buffer-create "*ekg-agent-test-origin*"))
                   (log-buf (get-buffer-create "*ekg-agent-test-log*"))
                   (done-flag nil)
                   provider-seen)
               (unwind-protect
                   (progn
                     (with-current-buffer origin-buf
                       (erase-buffer)
                       (insert "origin content\n"))
                     (with-current-buffer log-buf
                       (erase-buffer)
                       (setq ekg-agent--running-p t)
                       (setq ekg-agent--cancelled-p nil))
                     (let ((ekg-llm-provider (make-llm-fake))
                           (ekg-agent--current-log-buffer log-buf))
                       (cl-letf (((symbol-function 'llm-chat-async)
                                  (lambda (provider _prompt response-callback
                                                     _error-callback &optional _multi-output)
                                    (setq provider-seen provider)
                                    (funcall response-callback
                                             (list :tool-results
                                                   (list (cons "end" "ok"))))
                                    'mock-request)))
                         (with-current-buffer origin-buf
                           (ekg-agent--iterate
                            (llm-make-chat-prompt
                             "Test: continue from a non-log buffer."
                             :tools (list ekg-agent-tool-end)
                             :tool-options (make-llm-tool-options :tool-choice 'any))
                            1
                            :status-callback (lambda (status) (setq done-flag status))
                            :end-tools '("end")
                            :provider 'explicit-provider))))
                     (should (equal done-flag "ok"))
                     (should (eq provider-seen 'explicit-provider))
                     (with-current-buffer origin-buf
                       (should-not (string-match-p "Waiting for LLM response"
                                                   (buffer-string))))
                     (with-current-buffer log-buf
                       (should (string-match-p "Waiting for LLM response"
                                               (buffer-string)))))
                 (kill-buffer origin-buf)
                 (kill-buffer log-buf))))

;; Web rendering / browsing / search

(ekg-deftest ekg-agent-test-web-render-html-basic ()
             "Rendering simple HTML produces readable text."
             (let ((result (ekg-agent--web-render-html
                            "<html><body><p>Hello world</p></body></html>"
                            "https://example.com")))
               (should (stringp result))
               (should (string-match-p "Hello world" result))))

(ekg-deftest ekg-agent-test-web-render-html-truncation ()
             "Content exceeding `ekg-agent-web-max-chars' is truncated."
             (let* ((ekg-agent-web-max-chars 50)
                    (long-text (make-string 200 ?x))
                    (html (format "<html><body><p>%s</p></body></html>" long-text))
                    (result (ekg-agent--web-render-html html "https://example.com")))
               (should (<= (length result) (+ 50 100)))  ; truncated text + notice
               (should (string-match-p "\\[Content truncated" result))))

(ekg-deftest ekg-agent-test-web-render-html-empty ()
             "Rendering empty HTML returns a non-erroring result."
             (let ((result (ekg-agent--web-render-html
                            "<html><body></body></html>"
                            "https://example.com")))
               (should (stringp result))))

(ekg-deftest ekg-agent-test-web-browse-rejects-non-http ()
             "Non-http(s) URLs are rejected with an error message."
             (let (result)
               (ekg-agent--web-browse (lambda (r) (setq result r)) "ftp://example.com/file")
               (should (string-match-p "Error:.*Only http" result))))

(ekg-deftest ekg-agent-test-web-browse-rejects-file-url ()
             "file:// URLs are rejected."
             (let (result)
               (ekg-agent--web-browse (lambda (r) (setq result r)) "file:///etc/passwd")
               (should (string-match-p "Error:.*Only http" result))))

(ekg-deftest ekg-agent-test-web-browse-success ()
             "A successful fetch renders and returns page content."
             (let (result)
               (cl-letf (((symbol-function 'url-retrieve)
                          (lambda (url callback &optional _cbargs _silent)
                            ;; Simulate a successful HTTP response in a temp buffer.
                            (let ((buf (generate-new-buffer " *test-url-retrieve*")))
                              (with-current-buffer buf
                                (insert "HTTP/1.1 200 OK\nContent-Type: text/html\n\n"
                                        "<html><body><p>Search result</p></body></html>"))
                              (with-current-buffer buf
                                (funcall callback nil))
                              buf))))
                 (ekg-agent--web-browse (lambda (r) (setq result r))
                                        "https://example.com/test"))
               (should (stringp result))
               (should (string-match-p "Search result" result))
               (should (string-match-p "Content from https://example.com/test" result))))

(ekg-deftest ekg-agent-test-web-browse-http-error ()
             "HTTP errors from url-retrieve are reported."
             (let (result)
               (cl-letf (((symbol-function 'url-retrieve)
                          (lambda (_url callback &optional _cbargs _silent)
                            (let ((buf (generate-new-buffer " *test-url-error*")))
                              (with-current-buffer buf
                                (funcall callback (list :error '(error http 404))))
                              buf))))
                 (ekg-agent--web-browse (lambda (r) (setq result r))
                                        "https://example.com/missing"))
               (should (string-match-p "Error fetching URL" result))))

(ekg-deftest ekg-agent-test-web-search-constructs-url ()
             "Web search passes the correctly constructed search URL to web-browse."
             (let (captured-url result)
               (cl-letf (((symbol-function 'ekg-agent--web-browse)
                          (lambda (callback url)
                            (setq captured-url url)
                            (funcall callback (format "Content from %s:\n\nresults" url)))))
                 (ekg-agent--web-search (lambda (r) (setq result r)) "emacs lisp"))
               (should (string-match-p "duckduckgo" captured-url))
               (should (string-match-p "emacs" captured-url))
               (should (string-match-p "lisp" captured-url))
               (should (stringp result))))

(ekg-deftest ekg-agent-test-web-search-hexifies-query ()
             "Web search properly hex-encodes special characters in the query."
             (let (captured-url)
               (cl-letf (((symbol-function 'ekg-agent--web-browse)
                          (lambda (callback url)
                            (setq captured-url url)
                            (funcall callback "ok"))))
                 (ekg-agent--web-search #'ignore "hello world & more"))
               ;; Space should be %20, & should be %26
               (should (string-match-p "%20" captured-url))
               (should (string-match-p "%26" captured-url))
               (should-not (string-match-p " " (replace-regexp-in-string
                                                "https?://[^?]*\\?" ""
                                                captured-url)))))

(ekg-deftest ekg-agent-test-web-search-custom-prefix ()
             "Web search respects a custom `eww-search-prefix'."
             (let ((eww-search-prefix "https://google.com/search?q=")
                   captured-url)
               (cl-letf (((symbol-function 'ekg-agent--web-browse)
                          (lambda (callback url)
                            (setq captured-url url)
                            (funcall callback "ok"))))
                 (ekg-agent--web-search #'ignore "test"))
               (should (string-match-p "^https://google.com/search\\?q=" captured-url))))

;; Emacs help / Info tools

(ekg-deftest ekg-agent-test-emacs-help-symbol-cl-defstruct ()
             "The Emacs help symbol tool returns useful help for `cl-defstruct'."
             (let ((result (ekg-agent--emacs-help-symbol "cl-defstruct")))
               (should (stringp result))
               (should (string-match-p "cl-defstruct" result))
               (should (string-match-p "Define a struct type" result))
               (should (string-match-p ":include" result))))

(ekg-deftest ekg-agent-test-emacs-help-symbol-bad-kind ()
             "The Emacs help symbol tool reports bad help kinds as text."
             (let ((result (ekg-agent--emacs-help-symbol "cl-defstruct" "bogus")))
               (should (string-match-p "Error:" result))
               (should (string-match-p "Unknown help kind" result))))

(ekg-deftest ekg-agent-test-emacs-help-search-finds-defstruct ()
             "The Emacs help search tool can discover `cl-defstruct'."
             (let ((result (ekg-agent--emacs-help-search "cl-defstruct" "no" 5)))
               (should (stringp result))
               (should (string-match-p "cl-defstruct" result))))

(ekg-deftest ekg-agent-test-emacs-info-node-structures ()
             "The Emacs Info node tool can read the CL Structures node."
             (let ((result (ekg-agent--emacs-info-node "(cl)Structures")))
               (should (stringp result))
               (should (string-match-p "Manual: cl" result))
               (should (string-match-p "Node: Structures" result))
               (should (string-match-p ":include" result))))

(ekg-deftest ekg-agent-test-emacs-info-search-finds-include ()
             "The Emacs Info search tool can find struct include information."
             (let ((result (ekg-agent--emacs-info-search ":include" "cl" 3)))
               (should (stringp result))
               (should (string-match-p "Manual: cl" result))
               (should (string-match-p "Node: Structures" result))
               (should (string-match-p ":include" result))))

(ekg-deftest ekg-agent-test-emacs-reference-tools-in-base-tools ()
             "Emacs help and Info tools are part of the base agent tool set."
             (let ((names (mapcar #'llm-tool-name ekg-agent-base-tools)))
               (dolist (name '("emacs_help_symbol"
                               "emacs_help_search"
                               "emacs_info_node"
                               "emacs_info_search"))
                 (should (member name names)))))

;; Complete Org plan import and agent stages.

(defconst ekg-agent-test-plan--json
  (json-serialize
   '(:version 1
     :tasks [(:id "root" :parent :null :title "Plan" :content "Goal"
              :execution "parallel" :depends_on [])
             (:id "a" :parent "root" :title "A" :content "First"
              :execution "sequential" :depends_on [])
             (:id "b" :parent "root" :title "B" :content "Second"
              :execution "parallel" :depends_on ["a"])]))
  "Plan containing an explicit dependency between parallel children.")

(defun ekg-agent-test-plan--tool-response (json)
  "Return a multi-output LLM result carrying plan JSON in finish_plan."
  (list :tool-uses
        (list (list :name "finish_plan"
                    :args (list (cons 'plan json))))))

(defconst ekg-agent-test-plan-with-question--json
  (json-serialize
   '(:version 1
     :tasks [(:id "root" :parent :null :title "Plan" :content "Goal"
              :execution "parallel" :depends_on [] :tags [])
             (:id "question" :parent "root" :title "Choose approach"
              :content "Please respond with a child note"
              :execution "parallel" :depends_on [] :tags ["org/user-task"])
             (:id "revise" :parent "root" :title "Revise plan"
              :content "Update original note"
              :execution "parallel" :depends_on ["question"] :tags [])]))
  "Plan with a task requiring a response before revision.")

(ekg-deftest-with-db ekg-agent-test-plan-import ()
  (let* ((ids (ekg-org-plan-import ekg-agent-test-plan--json
                                    '("project" "org/task")))
         (root (ekg-get-note-with-id (cdr (assoc "root" ids))))
         (a (ekg-get-note-with-id (cdr (assoc "a" ids))))
         (b (ekg-get-note-with-id (cdr (assoc "b" ids)))))
    (should (= (length ids) 3))
    (should (equal (ekg-note-id root) "root"))
    (should (equal (ekg-note-id a) "a"))
    (should (equal (ekg-note-id b) "b"))
    (should (eq (ekg-org-dependency-type root) 'parallel))
    (should (eq (ekg-org-dependency-type a) 'sequential))
    (should (equal (ekg-note-parent-id b) (ekg-note-id root)))
    (should (equal (plist-get (ekg-note-properties b) :org/depends-on)
                   (list (ekg-note-id a))))
    (should (member "project" (ekg-note-tags b)))
    (dolist (note (list root a b))
      (should (member ekg-agent-author-tag (ekg-note-tags note))))
    ;; Importing the same IDs again should fail due to existing note IDs.
    (should-error (ekg-org-plan-import ekg-agent-test-plan--json nil))))

(ekg-deftest-with-db ekg-agent-test-plan-import-under-task ()
  (let* ((parent (ekg-note-create
                  :text "Existing work" :mode 'org-mode
                  :tags '("org/task" "org/state/todo")
                  :properties '(:titled/title ("Parent task"))))
         (parent-id-str (format "%s" (ekg-note-id parent)))
         (subplan-json
          (json-serialize
           `(:version 1
             :tasks [(:id ,(concat parent-id-str "-a")
                      :parent ,parent-id-str
                      :title "A" :content "First"
                      :execution "sequential" :depends_on [] :tags [])
                     (:id ,(concat parent-id-str "-b")
                      :parent ,parent-id-str
                      :title "B" :content "Second"
                      :execution "parallel"
                      :depends_on [,(concat parent-id-str "-a")]
                      :tags [])]))))
    (ekg-save-note parent)
    ;; A plan with a null parent root is rejected when planning under an existing task.
    (should-error
     (ekg-org-plan-import ekg-agent-test-plan--json nil (ekg-note-id parent)))
    ;; Under a sequential parent (the default), a forward dependency from A to B is a cycle.
    (should-error
     (ekg-org-plan-import
      (json-serialize
       `(:version 1
         :tasks [(:id ,(concat parent-id-str "-cycle-a")
                  :parent ,parent-id-str
                  :title "A" :content "First"
                  :execution "sequential"
                  :depends_on [,(concat parent-id-str "-cycle-b")]
                  :tags [])
                 (:id ,(concat parent-id-str "-cycle-b")
                  :parent ,parent-id-str
                  :title "B" :content "Second"
                  :execution "parallel" :depends_on [] :tags [])]))
      nil (ekg-note-id parent)))
    (let* ((ids (ekg-org-plan-import subplan-json nil (ekg-note-id parent)))
           (a (ekg-get-note-with-id (cdr (assoc (concat parent-id-str "-a") ids))))
           (b (ekg-get-note-with-id (cdr (assoc (concat parent-id-str "-b") ids)))))
      (should (equal (ekg-note-id a) (concat parent-id-str "-a")))
      (should (equal (ekg-note-id b) (concat parent-id-str "-b")))
      (should (equal (ekg-note-parent-id a) (ekg-note-id parent)))
      (should (equal (ekg-note-parent-id b) (ekg-note-id parent)))
      (should (= (length (ekg-org-get-child-notes-of-id
                          (ekg-note-id parent))) 2)))))

(ekg-deftest-with-db ekg-agent-test-plan-import-refreshes-views ()
  "A committed plan updates existing task views without moving its parent."
  (ekg-org-add-schema)
  (ekg-agent-org--save-item "Before" "Earlier task" nil nil nil nil nil)
  (let* ((parent (ekg-agent-org--save-item "Parent" "Body" nil
                                          nil nil nil nil))
         (parent-id-str (format "%s" parent))
         (subplan-json
          (json-serialize
           `(:version 1
             :tasks [(:id ,(concat parent-id-str "-a")
                      :parent ,parent-id-str
                      :title "A" :content "First"
                      :execution "sequential" :depends_on [] :tags [])
                     (:id ,(concat parent-id-str "-b")
                      :parent ,parent-id-str
                      :title "B" :content "Second"
                      :execution "parallel"
                      :depends_on [,(concat parent-id-str "-a")]
                      :tags [])]))))
    (save-window-excursion
      (ekg-org-view-task parent)
      (let ((focused (current-buffer)))
        (ekg-org-view)
        (ekg-org-view--goto-note-id parent)
        (set-window-start (selected-window) (point) t)
        (let ((start (window-start))
              (pos (point)))
          (with-temp-buffer
            (ekg-org-plan-import subplan-json nil parent))
          (should (= (window-start) start))
          (should (= (point) pos))
          (should (= (length (ekg-notes-visible-ids)) 4))
          (with-current-buffer focused
            (should (= (length (ekg-notes-visible-ids)) 3))))))))

(ekg-deftest-with-db ekg-agent-test-plan-import-under-task-with-existing-children ()
  (ekg-org-add-schema)
  (let* ((parent (ekg-note-create
                  :text "Existing work" :mode 'org-mode
                  :tags '("org/task" "org/state/todo")
                  :properties '(:titled/title ("Parent task"))))
         (_ (ekg-save-note parent))
         (parent-id-str (format "%s" (ekg-note-id parent)))
         (subplan-json
          (json-serialize
           `(:version 1
             :tasks [(:id ,(concat parent-id-str "-a")
                      :parent ,parent-id-str
                      :title "A" :content "First"
                      :execution "sequential" :depends_on [] :tags [])
                     (:id ,(concat parent-id-str "-b")
                      :parent ,parent-id-str
                      :title "B" :content "Second"
                      :execution "parallel"
                      :depends_on [,(concat parent-id-str "-a")]
                      :tags [])])))
         (child1 (ekg-note-create
                  :text "Child 1" :mode 'org-mode
                  :tags '("org/task" "org/state/todo")
                  :properties (list :titled/title '("Child 1")
                                    :hierarchy/parent (ekg-note-id parent)
                                    :org/sort-order 5))))
    (ekg-save-note child1)
    ;; The plan is added after the existing children, also when given
    ;; the parent ID as a string.
    (let* ((ids (ekg-org-plan-import subplan-json nil parent-id-str))
           (a (ekg-get-note-with-id
               (cdr (assoc (concat parent-id-str "-a") ids))))
           (b (ekg-get-note-with-id
               (cdr (assoc (concat parent-id-str "-b") ids)))))
      (should (equal (ekg-note-parent-id a) (ekg-note-id parent)))
      (should (equal (ekg-note-parent-id b) (ekg-note-id parent)))
      (should (= (plist-get (ekg-note-properties a) :org/sort-order) 6))
      (should (= (plist-get (ekg-note-properties b) :org/sort-order) 7))
      (should (equal (ekg-org-view--sorted-children (ekg-note-id parent))
                     (list child1 a b))))))

(ekg-deftest-with-db ekg-agent-test-plan-question-tag ()
  (let* ((ids (ekg-org-plan-import ekg-agent-test-plan-with-question--json
                                    '("project")))
         (question (ekg-get-note-with-id (cdr (assoc "question" ids))))
         (revision (ekg-get-note-with-id (cdr (assoc "revise" ids)))))
    (should (member "org/user-task" (ekg-note-tags question)))
    (should (member "project" (ekg-note-tags question)))
    (should-not (member "org/user-task" (ekg-note-tags revision)))
    (should (equal (plist-get (ekg-note-properties revision)
                              :org/depends-on)
                   (list (ekg-note-id question))))))

(ekg-deftest-with-db ekg-agent-test-plan-custom-user-task-tag ()
  (let* ((ekg-agent-author-tag "made-by-agent")
         (ekg-agent-org-user-task-tag "org/ask-me")
         (json (string-replace "org/user-task" "org/ask-me"
                               ekg-agent-test-plan-with-question--json))
         (ids (ekg-org-plan-import json nil))
         (question (ekg-get-note-with-id (cdr (assoc "question" ids)))))
    (should (member ekg-agent-org-user-task-tag
                    (ekg-note-tags question)))
    (should (member ekg-agent-author-tag (ekg-note-tags question)))
    (should-not (ekg-agent--response-inheritable-tag-p
                 ekg-agent-org-user-task-tag question))
    (should-error
     (ekg-org-plan-import ekg-agent-test-plan-with-question--json nil))))

(ekg-deftest-with-db ekg-agent-test-org-item-has-author-tag ()
  (ekg-org-add-schema)
  (let* ((ekg-agent-author-tag "made-by-agent")
         (id (ekg-agent-org--save-item "Review" "Check this" nil
                                        nil nil nil nil))
         (note (ekg-get-note-with-id id)))
    (should (member ekg-agent-author-tag (ekg-note-tags note)))))

(ekg-deftest-with-db ekg-agent-test-plan-rejects-reserved-task-tags ()
  (should-error
   (ekg-org-plan-import
    (string-replace "org/user-task" "org/state/done"
                    ekg-agent-test-plan-with-question--json)
    nil))
  (should-not (triples-subjects-of-type ekg-db 'text)))

(ekg-deftest-with-db ekg-agent-test-plan-task-binds-parent ()
  (let ((parent (ekg-note-create
                 :text "Work" :mode 'org-mode
                 :tags '("org/task" "org/state/todo")
                 :properties '(:titled/title ("Parent task"))))
        captured-parent)
    (ekg-save-note parent)
    (with-temp-buffer
      (setq major-mode 'ekg-note-mode)
      (setq-local ekg-note parent)
      (cl-letf (((symbol-function 'ekg-agent-ask-with-note)
                 (lambda (_question _id extra-tools)
                   (let ((tool (seq-find
                                (lambda (item)
                                  (equal (llm-tool-name item)
                                         "create_org_plan"))
                                (ekg-agent--tools extra-tools))))
                     (should-not (member "ask_user"
                                         (mapcar #'llm-tool-name
                                                 (ekg-agent--tools extra-tools))))
                     (funcall (llm-tool-function tool)
                              #'ignore "Plan" ["project"]))))
                ((symbol-function 'ekg-agent-org--create-plan)
                 (lambda (_callback _description _tags parent-id)
                   (setq captured-parent parent-id))))
        (ekg-agent-org-plan-task)))
    (should (equal captured-parent (ekg-note-id parent)))))

(ekg-deftest-with-db ekg-agent-test-plan-invalid-and-rollback ()
  (dolist (replacement '("root" "b" "missing"))
    (should-error
     (ekg-org-plan-import
      (string-replace "[\"a\"]" (format "[\"%s\"]" replacement)
                      ekg-agent-test-plan--json) nil)))
  (should-not (triples-subjects-of-type ekg-db 'text))
  (let* ((save (symbol-function 'ekg-save-note)) (count 0) (notified nil)
        (ekg-note-save-hook (list (lambda (_) (setq notified t)))))
    (cl-letf (((symbol-function 'ekg-save-note)
               (lambda (note)
                 (funcall save note)
                 (when (= (cl-incf count) 2) (error "Injected failure")))))
      (should-error (ekg-org-plan-import ekg-agent-test-plan--json nil)))
    (should-not notified)
    (should-not (triples-subjects-of-type ekg-db 'text))))

(ekg-deftest-with-db ekg-agent-test-plan-stages ()
  (let ((ekg-agent-plan-provider 'plan-provider)
        (ekg-agent--current-log-buffer nil)
        (calls 0) result)
    (cl-letf
        (((symbol-function 'ekg-agent--iterate)
          (lambda (prompt _iteration &rest options)
            (should (eq (plist-get options :provider) 'plan-provider))
            (let ((names (mapcar #'llm-tool-name
                                 (llm-chat-prompt-tools prompt))))
              (should-not (member "ask_user" names))
              (should-not (member "add_org_item" names))
              (should-not (member "run_elisp" names))
              (should-not (member "run_subagent" names))
              (should (member "emacs_help_symbol" names))
              (should (member "emacs_help_search" names))
              (should (member "search_buffer" names))
              (should (string-match-p
                       "unresolved questions"
                       (llm-chat-prompt-context prompt)))
              (should (string-match-p
                       "verification commands"
                       (llm-chat-prompt-context prompt))))
            (funcall (llm-tool-function
                      (car (last (llm-chat-prompt-tools prompt))))
                     "Research complete")
            (funcall (plist-get options :status-callback)
                     "Research complete")))
         ((symbol-function 'llm-chat-async)
          (lambda (provider prompt success _error &rest _)
            (cl-incf calls)
            (should (eq provider 'plan-provider))
            (should (eq (llm-chat-prompt-reasoning prompt) 'maximum))
            (should-not (llm-chat-prompt-response-format prompt))
            (should (equal (mapcar #'llm-tool-name
                                   (llm-chat-prompt-tools prompt))
                           '("finish_plan")))
            (should (equal (llm-tool-options-tool-choice
                            (llm-chat-prompt-tool-options prompt))
                           "finish_plan"))
            (should (string-match-p
                     "org/user-task"
                     (llm-chat-prompt-context prompt)))
            (should (string-match-p
                     "single root task"
                     (llm-chat-prompt-context prompt)))
            (should (string-match-p
                     "Prefix every task `id` with"
                     (llm-chat-prompt-context prompt)))
            (funcall success
                     (ekg-agent-test-plan--tool-response
                      ekg-agent-test-plan--json)))))
      (ekg-agent-org--create-plan (lambda (value) (setq result value))
                                 "Make a plan" ["project"]))
    (should (= calls 1))
    (should (string-match-p "root" result))
    (should (= (length (triples-subjects-of-type ekg-db 'text)) 3))))

(ekg-deftest-with-db ekg-agent-test-plan-retries-validation-error ()
  "Graph validation errors are retried without repeating research."
  (require 'llm-openai)
  (let* ((ekg-llm-provider (make-llm-openai :chat-model "test"))
         (ekg-agent-plan-provider ekg-llm-provider)
         (ekg-agent--current-log-buffer nil)
         (ekg-agent-timeout-seconds -1)
         (ekg-agent-llm-name-log-buffer nil)
         (prompt (llm-make-chat-prompt
                  "Make a plan"
                  :tools (list ekg-agent-org-tool-create-plan
                               ekg-agent-tool-end)))
         (outer-calls 0)
         (research-calls 0)
         (plan-calls 0)
         pending statuses cancelled)
    (cl-labels
        ((execute-tool (active-prompt name args success failure)
           ;; Use the provider's real tool dispatch and prompt updates.
           (apply
            #'llm-provider-utils-execute-tool-uses
            ekg-llm-provider active-prompt
            (list (make-llm-provider-utils-tool-use
                   :id (format "call-%s-%s" name outer-calls)
                   :name name :args args))
            t nil success
            ;; Older llm versions also require an error callback.
            (when (= (car (func-arity
                           #'llm-provider-utils-execute-tool-uses)) 7)
              (list failure)))))
      (cl-letf
          (((symbol-function 'ekg-agent--prompt-id)
            (lambda (active-prompt)
              (if (eq active-prompt prompt) "outer-plan" "research-plan")))
           ((symbol-function 'llm-cancel-request)
            (lambda (request) (push request cancelled)))
           ((symbol-function 'llm-chat-async)
            (lambda (_provider active-prompt success failure &optional _multi)
              ;; Deliver callbacks after the request returns, like a network
              ;; provider, without keeping the caller's dynamic bindings.
              (push
               (lambda ()
                 (cond
                  ((equal (mapcar #'llm-tool-name
                                  (llm-chat-prompt-tools active-prompt))
                          '("finish_plan"))
                   (cl-incf plan-calls)
                   (when (= plan-calls 2)
                     (should (string-match-p
                              "Unknown dependency missing"
                              (ekg-agent--prompt-user-text active-prompt))))
                   (funcall success
                            (ekg-agent-test-plan--tool-response
                             (if (= plan-calls 1)
                                 (string-replace
                                  "[\"a\"]" "[\"missing\"]"
                                  ekg-agent-test-plan--json)
                               ekg-agent-test-plan--json))))
                  ((eq active-prompt prompt)
                   (cl-incf outer-calls)
                   (pcase outer-calls
                     (1
                      (execute-tool
                       active-prompt "create_org_plan"
                       '((description . "Make a plan") (tags . ["project"]))
                       success failure))
                     (2
                      (should (buffer-local-value
                               'ekg-agent--running-p
                               (get-buffer "*ekg agent log: outer-plan*")))
                      (should-not statuses)
                      (execute-tool active-prompt "end" nil success failure))
                     (_ (ert-fail "Unexpected outer iteration"))))
                  (t
                   (cl-incf research-calls)
                   (execute-tool
                    active-prompt "finish_plan_research"
                    '((summary . "Research complete")) success failure))))
               pending)
              'test-request)))
        (ekg-agent--iterate prompt 0 :end-tools '("end")
                            :status-callback
                            (lambda (status) (push status statuses)))
        ;; Bound the pump so a regression cannot hang the test suite.
        (dotimes (_ 10)
          (when pending (funcall (pop pending))))
        (should-not pending)
        (should (= outer-calls 2))
        (should (= research-calls 1))
        (should (= plan-calls 2))
        (should (equal statuses '("done")))
        (should-not cancelled)
        (should (= (length (triples-subjects-of-type ekg-db 'text)) 3))
        (should (equal (plist-get
                        (ekg-note-properties (ekg-get-note-with-id "b"))
                        :org/depends-on)
                       '("a")))
        (with-current-buffer
            (get-buffer (format ekg-agent-log-buffer-name-format "outer-plan"))
          (should-not ekg-agent--running-p)
          (should-not ekg-agent--current-request))
        (should-not (get-buffer
                     (format ekg-agent-log-buffer-name-format "research-plan")))))))

(ekg-deftest ekg-agent-test-plan-root-force-cancel ()
  "Force-cancelling an owner cancels research without a parent task."
  (let* ((owner (generate-new-buffer " *plan-owner*"))
         (ekg-agent--current-log-buffer owner)
         (ekg-agent-plan-provider 'provider)
         (ekg-agent-timeout-seconds -1)
         (ekg-agent-plan-research-timeout-seconds nil)
         cancelled)
    (with-current-buffer owner (setq ekg-agent--running-p t))
    (cl-letf (((symbol-function 'llm-chat-async)
               (lambda (&rest _) 'research-request))
              ((symbol-function 'llm-cancel-request)
               (lambda (request) (push request cancelled)))
              ((symbol-function 'run-at-time) (lambda (&rest _) nil)))
      (ekg-agent-org--create-plan #'ignore "Plan a root task" nil)
      (let ((session (car (buffer-local-value
                          'ekg-agent--tool-processes owner))))
        (should (buffer-live-p session))
        (should (buffer-local-value 'ekg-agent--running-p session))
        (with-current-buffer owner (ekg-agent-force-cancel))
        (should (equal cancelled '(research-request)))
        (should (buffer-local-value 'ekg-agent--cancelled-p session))
        (should-not (buffer-local-value 'ekg-agent--running-p session))
        (should-not (buffer-local-value 'ekg-agent--current-request session))))))

(ekg-deftest-with-db ekg-agent-test-plan-timeout-preserves-research ()
  "A research timeout saves findings even before the first progress tick."
  (ekg-org-add-schema)
  (let ((parent (ekg-note-create :text "Task" :mode 'org-mode
                                 :tags '("org/task" "org/state/todo")))
        (ekg-agent-plan-provider 'provider)
        result)
    (ekg-save-note parent)
    (cl-letf (((symbol-function 'ekg-agent--iterate)
               (lambda (prompt _ &rest options)
                 (setf (llm-chat-prompt-interactions prompt)
                       (append (llm-chat-prompt-interactions prompt)
                               (list (make-llm-chat-prompt-interaction
                                      :role 'tool-results
                                      :tool-results
                                      (list (make-llm-chat-prompt-tool-result
                                             :call-id "read"
                                             :tool-name "read_file"
                                             :result "Research before timeout"))))))
                 (funcall (plist-get options :status-callback)
                          "stopped by timeout"))))
      (ekg-agent-org--create-plan (lambda (value) (setq result value))
                                 "Plan task" nil (ekg-note-id parent)))
    (let* ((checkpoint (ekg-agent-org--planning-note (ekg-note-id parent)))
           (text (ekg-note-text checkpoint)))
      (should (string-prefix-p "Planning deferred" result))
      (should-not (ekg-org-task-done-p checkpoint))
      (should (string-match-p "Research before timeout" text))
      (should (string-match-p "stopped by timeout" text)))))

(ekg-deftest ekg-agent-test-plan-graph-cancel-stops-retries ()
  "Cancellation prevents initial graph requests and transient retries."
  (dolist (failure '((timeout "Timed out")
                     (invalid-response "Missing plan")
                     (error "connection reset")))
    (let ((ekg-agent-plan-graph-timeout-seconds nil)
          (requests 0)
          cancelled on-error result)
      (cl-letf (((symbol-function 'llm-chat-async)
                 (lambda (_provider _prompt _success error &rest _)
                   (cl-incf requests)
                   (setq on-error error))))
        (cl-labels
            ((attempt ()
               (ekg-agent-org--attempt-plan-graph
                'provider "Task" "Research" nil nil "Context" nil nil
                3 1 nil
                (lambda (_) (ert-fail "Cancelled plan was imported"))
                (lambda (reason) (setq result reason)) nil
                (lambda () cancelled))))
          (attempt)
          (should (= requests 1))
          (setq cancelled t)
          (apply on-error failure)
          (should (= requests 1))
          (should (equal result "Plan cancelled"))
          ;; An already cancelled session must not start its first request.
          (setq result nil)
          (attempt)
          (should (= requests 1))
          (should (equal result "Plan cancelled")))))))

(ekg-deftest-with-db ekg-agent-test-plan-checkpoint-saves-research ()
  "Save new research, skip idle writes, and preserve findings on timeout."
  (ekg-org-add-schema)
  (let* ((parent (ekg-note-create :text "Task" :mode 'org-mode
                                  :tags '("org/task" "org/state/todo")))
         (owner (generate-new-buffer " *plan-owner*"))
         (ekg-agent--current-log-buffer owner)
         (ekg-agent-plan-provider 'provider)
         (now 1000)
         (saves 0)
         (ekg-note-save-hook (list (lambda (_) (cl-incf saves))))
         research status tick result)
    (ekg-save-note parent)
    (with-current-buffer owner (setq ekg-agent--running-p t))
    (cl-letf (((symbol-function 'float-time) (lambda (&rest _) now))
              ((symbol-function 'run-at-time)
               (lambda (delay repeat function &rest _)
                 (when (and (equal delay 30) (equal repeat 30))
                   (setq tick function))
                 nil))
              ((symbol-function 'ekg-agent--iterate)
               (lambda (prompt _ &rest options)
                 (with-current-buffer (plist-get options :state-buffer)
                   (setq ekg-agent--running-p t))
                 (setq research prompt
                       status (plist-get options :status-callback)))))
      (ekg-agent-org--create-plan (lambda (value) (setq result value))
                                 "Plan task" nil (ekg-note-id parent))
      (let ((initial-saves saves))
        (setq now 1030)
        (funcall tick)
        (should (= saves initial-saves))
        (setf (llm-chat-prompt-interactions research)
              (append (llm-chat-prompt-interactions research)
                      (list
                       (make-llm-chat-prompt-interaction
                        :role 'assistant :content "Use the existing importer.")
                       (make-llm-chat-prompt-interaction
                        :role 'tool-results
                        :tool-results
                        (list (make-llm-chat-prompt-tool-result
                               :call-id "read" :tool-name "read_file"
                               :result "Importer implementation"))))))
        (setq now 1060)
        (funcall tick)
        (should (= saves (1+ initial-saves)))
        (let ((text (ekg-note-text (ekg-agent-org--planning-note
                                    (ekg-note-id parent)))))
          (should (string-match-p "Use the existing importer" text))
          (should (string-match-p "Importer implementation" text)))
        (setq now 1090)
        (funcall tick)
        (should (= saves (1+ initial-saves)))
        ;; Include findings received since the last checkpoint tick, too.
        (setf (llm-chat-prompt-interactions research)
              (append (llm-chat-prompt-interactions research)
                      (list (make-llm-chat-prompt-interaction
                             :role 'assistant
                             :content "Add a transaction regression test."))))
        (funcall status "stopped by timeout")
        (should (= saves (+ initial-saves 2)))
        (should (string-prefix-p "Planning deferred" result))
        (let* ((checkpoint (ekg-agent-org--planning-note (ekg-note-id parent)))
               (text (ekg-note-text checkpoint)))
          (should-not (ekg-org-task-done-p checkpoint))
          (should (string-match-p "stopped by timeout" text))
          (should (string-match-p "Importer implementation" text))
          (should (string-match-p "transaction regression test" text)))))))

(ekg-deftest-with-db ekg-agent-test-plan-creates-checkpoint ()
  "A parent plan keeps a done planning checkpoint as its first child."
  (ekg-org-add-schema)
  (let* ((parent (ekg-note-create
                  :text "Parent" :mode 'org-mode
                  :tags '("org/task" "org/state/todo")
                  :properties '(:titled/title ("Parent task"))))
         (_ (ekg-save-note parent))
         (parent-id (format "%s" (ekg-note-id parent)))
         (ekg-agent-plan-provider 'provider)
         result)
    (cl-letf (((symbol-function 'ekg-agent--iterate)
               (lambda (prompt _ &rest options)
                 (funcall (llm-tool-function
                           (car (last (llm-chat-prompt-tools prompt))))
                          "Research summary")
                 (funcall (plist-get options :status-callback)
                          "Research summary")))
              ((symbol-function 'llm-chat-async)
               (lambda (_provider _prompt success _error &rest _)
                 (funcall success
                          (ekg-agent-test-plan--tool-response
                           (json-serialize
                            `(:version 1
                              :tasks [(:id ,(concat parent-id "-a")
                                       :parent ,parent-id
                                       :title "A" :content "First"
                                       :execution "parallel" :depends_on []
                                       :tags [])])))))))
      (ekg-agent-org--create-plan (lambda (value) (setq result value))
                                 "Make a plan" ["project"] (ekg-note-id parent)))
    (let* ((checkpoint (ekg-agent-org--planning-note (ekg-note-id parent)))
           (task (ekg-get-note-with-id (format "%s-a" parent-id))))
      (should (string-match-p "a" result))
      (should checkpoint)
      (should (member ekg-agent-planning-tag (ekg-note-tags checkpoint)))
      (should (ekg-org-task-done-p checkpoint))
      (should (= (plist-get (ekg-note-properties checkpoint) :org/sort-order) 0))
      (should (= (plist-get (ekg-note-properties task) :org/sort-order) 1))
      (should (string-match-p "Research summary"
                              (ekg-note-text checkpoint))))))

(ekg-deftest-with-db ekg-agent-test-plan-defer-leaves-checkpoint ()
  "A failed research phase leaves a TODO planning task and is not retried."
  (ekg-org-add-schema)
  (let* ((parent (ekg-note-create
                  :text "Parent" :mode 'org-mode
                  :tags '("org/task" "org/state/todo")
                  :properties '(:titled/title ("Parent task"))))
         (_ (ekg-save-note parent))
         (ekg-agent-plan-provider 'provider)
         (iterations 0)
         result)
    (cl-letf (((symbol-function 'ekg-agent--iterate)
               (lambda (_prompt _ &rest options)
                 (cl-incf iterations)
                 (funcall (plist-get options :status-callback) 'error))))
      (ekg-agent-org--create-plan (lambda (value) (setq result value))
                                 "Make a plan" ["project"] (ekg-note-id parent)))
    (let ((checkpoint (ekg-agent-org--planning-note (ekg-note-id parent))))
      (should (= iterations 1))
      (should (string-prefix-p "Planning deferred" result))
      (should checkpoint)
      (should (member ekg-agent-planning-tag (ekg-note-tags checkpoint)))
      (should-not (ekg-org-task-done-p checkpoint))
      (should (string-match-p "Reason:" (ekg-note-text checkpoint)))
      (should (equal (length (ekg-org-get-child-notes-of-id
                              (ekg-note-id parent)))
                     1))
      ;; A second call does not restart research.
      (ekg-agent-org--create-plan (lambda (value) (setq result value))
                                 "Make a plan" ["project"] (ekg-note-id parent))
      (should (= iterations 1))
      (should (string-prefix-p "Planning is already a separate task" result)))))

(ekg-deftest ekg-agent-test-plan-progress ()
  "The outer log reports research, generation, saving and elapsed time."
  (let* ((owner (generate-new-buffer " *plan-progress-owner*"))
         (ekg-agent--current-log-buffer owner)
         (ekg-agent-plan-provider 'strong-provider)
         (now 1000)
         research research-status success tick result cancelled)
    (with-current-buffer owner (setq ekg-agent--running-p t))
    (cl-letf (((symbol-function 'float-time) (lambda (&rest _) now))
              ((symbol-function 'run-at-time)
               (lambda (delay repeat function &rest _)
                 (when (and (= delay 30) (= repeat 30))
                   (setq tick function))
                 'progress-timer))
              ((symbol-function 'cancel-timer)
               (lambda (timer) (push timer cancelled)))
              ((symbol-function 'ekg-agent--iterate)
               (lambda (prompt _ &rest options)
                 (setq research prompt
                       research-status (plist-get options :status-callback))))
              ((symbol-function 'llm-chat-async)
               (lambda (_provider _prompt callback _error &rest _)
                 (setq success callback)))
              ((symbol-function 'ekg-org-plan-import)
               (lambda (&rest _)
                 '(("root" . "root")))))
      (ekg-agent-org--create-plan (lambda (value) (setq result value))
                                 "Make a plan" [])
      (setf (llm-chat-prompt-interactions research)
            (append (llm-chat-prompt-interactions research)
                    (list (make-llm-chat-prompt-interaction
                           :role 'tool-results
                           :tool-results
                           (list (make-llm-chat-prompt-tool-result
                                  :call-id "read" :tool-name "read_file"
                                  :result "File contents"))))))
      (setq now 1030)
      ;; Timer callbacks must target the owner even from an unrelated buffer.
      (with-temp-buffer
        (funcall tick)
        (should (equal (buffer-string) "")))
      (with-current-buffer owner
        (should (string-match-p
                 "30s elapsed; research tool calls returned: 1" (buffer-string)))
        (should (string-match-p "Researching" ekg-agent--current-activity)))
      (funcall (llm-tool-function
                (car (last (llm-chat-prompt-tools research)))) "Findings")
      (funcall research-status "Findings")
      (setq now 1090)
      (funcall tick)
      (with-current-buffer owner
        (should (string-match-p "generating task graph (60s elapsed)"
                                (buffer-string)))
        (should (string-match-p "generating task graph"
                                ekg-agent--current-activity)))
      (funcall success
               (ekg-agent-test-plan--tool-response
                ekg-agent-test-plan--json))
      (should (string-match-p "root" result))
      (should (member 'progress-timer cancelled))
      (with-current-buffer owner
        (should (string-match-p "Plan saved" (buffer-string)))
        (let ((before (buffer-string)))
          (funcall tick)
          (should (equal before (buffer-string))))))))

(ekg-deftest ekg-agent-test-plan-progress-cleanup ()
  "Progress timers stop on failure, cancellation, stop or buffer death."
  (dolist (termination '(research-error generation-error cancelled stopped killed))
    (let* ((owner (generate-new-buffer " *plan-progress-owner*"))
           (ekg-agent--current-log-buffer owner)
           (ekg-agent-plan-provider 'strong-provider)
           (ekg-agent-plan-graph-retries 0)
           research research-status failure tick cancelled result)
      (with-current-buffer owner (setq ekg-agent--running-p t))
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (delay repeat function &rest _)
                   (when (and (= delay 30) (= repeat 30))
                     (setq tick function))
                   'progress-timer))
                ((symbol-function 'cancel-timer)
                 (lambda (timer) (push timer cancelled)))
                ((symbol-function 'ekg-agent--iterate)
                 (lambda (prompt _ &rest options)
                   (setq research prompt
                         research-status (plist-get options :status-callback))))
                ((symbol-function 'llm-chat-async)
                 (lambda (_provider _prompt _success error &rest _)
                   (setq failure error))))
        (ekg-agent-org--create-plan (lambda (value) (setq result value))
                                   "Make a plan" [])
        (pcase termination
          ('research-error (funcall research-status 'error))
          ('generation-error
           (funcall (llm-tool-function
                     (car (last (llm-chat-prompt-tools research)))) "Findings")
           (funcall research-status "Findings")
           (funcall failure 'error "Model failed"))
          ('cancelled (with-current-buffer owner
                        (setq ekg-agent--cancelled-p t)))
          ('stopped (with-current-buffer owner
                      (setq ekg-agent--running-p nil)))
          ('killed (kill-buffer owner)))
        (let ((before (and (buffer-live-p owner)
                           (with-current-buffer owner (buffer-string)))))
          (funcall tick)
          (should (member 'progress-timer cancelled))
          (when before
            (with-current-buffer owner
              (should (equal before (buffer-string))))))
        (when (memq termination '(research-error generation-error))
          (should (string-prefix-p "Planning deferred" result)))))))

(ekg-deftest ekg-agent-test-plan-progress-does-not-resume-old-timer ()
  "Continuing or replacing a session must not revive old plan updates."
  (dolist (restart '(continue replace))
    (let* ((owner (get-buffer-create
                   (format ekg-agent-log-buffer-name-format "progress-resume")))
           (ekg-agent--current-log-buffer owner)
           (ekg-agent-plan-provider 'strong-provider)
           (ekg-agent-llm-name-log-buffer nil)
           (iterate (symbol-function 'ekg-agent--iterate))
           research-status tick cancelled)
      (with-current-buffer owner
        (setq ekg-agent--running-p t
              ekg-agent--cancelled-p nil
              ekg-agent--status-callback #'ignore
              ekg-agent--prompt (llm-make-chat-prompt "Plan the task")))
      (cl-letf (((symbol-function 'run-at-time)
                 (lambda (_delay _repeat function &rest _)
                   (setq tick function)
                   'progress-timer))
                ((symbol-function 'cancel-timer)
                 (lambda (timer) (push timer cancelled)))
                ((symbol-function 'ekg-agent--ensure-log-window) #'ignore)
                ((symbol-function 'ekg-agent--iterate)
                 (lambda (_prompt iteration &rest options)
                   (when (zerop iteration)
                     (setq research-status
                           (plist-get options :status-callback))))))
        (ekg-agent-org--create-plan #'ignore "Make a plan" [])
        (with-current-buffer owner
          (ekg-agent-force-cancel)
          (if (eq restart 'continue)
              (ekg-agent-continue "Resume")
            ;; A new run may reuse both the log buffer and status callback.
            ;; Run its actual setup, stubbing only the request iteration.
            (cl-letf (((symbol-function 'ekg-agent--prompt-id)
                       (lambda (_) "progress-resume"))
                      ((symbol-function 'ekg-agent--iterate) #'ignore))
              (funcall iterate (llm-make-chat-prompt "Another task") 0
                       :status-callback #'ignore)))
          (let ((before (buffer-string)))
            (funcall tick)
            (funcall research-status 'error)
            (should (equal before (buffer-string))))
          (should cancelled)
          (should (seq-every-p (lambda (timer) (eq timer 'progress-timer))
                               cancelled)))))))

(ekg-deftest-with-db ekg-agent-test-plan-provider-fallback ()
  "Both planning stages use the normal agent provider when none is configured."
  (let ((ekg-agent-plan-provider nil)
        research-provider planning-provider result)
    (cl-letf (((symbol-function 'ekg-agent--provider)
               (lambda () 'ordinary-provider))
              ((symbol-function 'ekg-agent--iterate)
               (lambda (prompt _iteration &rest options)
                 (setq research-provider (plist-get options :provider))
                 (funcall (llm-tool-function
                           (car (last (llm-chat-prompt-tools prompt))))
                          "Research complete")
                 (funcall (plist-get options :status-callback)
                          "Research complete")))
              ((symbol-function 'llm-chat-async)
               (lambda (provider _prompt success _error &rest _)
                 (setq planning-provider provider)
                 (funcall success
                          (ekg-agent-test-plan--tool-response
                           ekg-agent-test-plan--json)))))
      (ekg-agent-org--create-plan
       (lambda (value) (setq result value)) "Plan" []))
    (should (eq research-provider 'ordinary-provider))
    (should (eq planning-provider 'ordinary-provider))
    (should (string-match-p "root" result))))

(ekg-deftest-with-db ekg-agent-test-plan-no-import-after-cancel ()
  (let* ((owner (generate-new-buffer " *plan-test-owner*"))
         (ekg-agent--current-log-buffer owner)
         (ekg-agent-plan-provider 'strong-provider)
         success result)
    (with-current-buffer owner (setq ekg-agent--running-p t))
    (cl-letf
        (((symbol-function 'ekg-agent--iterate)
          (lambda (prompt _ &rest options)
            (funcall (llm-tool-function
                      (car (last (llm-chat-prompt-tools prompt)))) "Done")
            (funcall (plist-get options :status-callback) "Done")))
         ((symbol-function 'llm-chat-async)
          (lambda (_provider _prompt callback _error &rest _)
            (setq success callback))))
      (ekg-agent-org--create-plan (lambda (value) (setq result value))
                                 "Task" nil)
      (with-current-buffer owner (setq ekg-agent--cancelled-p t))
      (funcall success
               (ekg-agent-test-plan--tool-response
                ekg-agent-test-plan--json))
      (should (string-match-p "cancelled" result))
      (should-not (triples-subjects-of-type ekg-db 'text)))))

(ekg-deftest ekg-agent-test-task-directory-tools ()
  "Tools retain the task directory across buffers and nested async calls."
  (let* ((directory (file-name-as-directory
                     (make-temp-file "ekg-agent-dir-" t)))
         (origin (generate-new-buffer " *ekg-cwd-origin*"))
         (log (generate-new-buffer " *ekg-cwd-log*"))
         (original-directory (buffer-local-value 'default-directory origin))
         read-tool command-tool elisp-tool nested-tool result)
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "relative.txt" directory)
            (insert "task directory content"))
          (let ((ekg-agent--task-directory directory))
            (setq read-tool (ekg-agent--wrap-tool-function
                             ekg-agent-tool-read-file log origin)
                  command-tool (ekg-agent--wrap-tool-function
                                ekg-agent-tool-run-command log origin)
                  elisp-tool (ekg-agent--wrap-tool-function
                              ekg-agent-tool-run-elisp log origin)
                  nested-tool
                  (ekg-agent--wrap-tool-function
                   (make-llm-tool
                    :name "nested" :async t
                    :function
                    (lambda (callback)
                      ;; A research agent creates its own wrappers later.
                      (setq read-tool
                            (ekg-agent--wrap-tool-function
                             ekg-agent-tool-read-file log origin))
                      (funcall callback "ready")))
                   log origin)))
          (with-temp-buffer
            (should (string-match-p
                     "task directory content"
                     (funcall (llm-tool-function read-tool) "relative.txt"))))
          (funcall (llm-tool-function nested-tool) #'ignore)
          (should (equal (buffer-local-value 'default-directory origin)
                         original-directory))
          (kill-buffer origin)
          ;; A dead origin must not silently change relative path resolution.
          (with-temp-buffer
            (should (string-match-p
                     "task directory content"
                     (funcall (llm-tool-function read-tool) "relative.txt")))
            (funcall (llm-tool-function command-tool)
                     (lambda (value) (setq result value)) "pwd"))
          (let ((deadline (+ (float-time) 5)))
            (while (and (not result) (< (float-time) deadline))
              (accept-process-output nil 0.05)))
          (should result)
          (should (string-match-p (regexp-quote (directory-file-name directory))
                                  result))
          (setq result nil)
          (funcall (llm-tool-function elisp-tool)
                   (lambda (value) (setq result value))
                   "default-directory" "result")
          (let ((deadline (+ (float-time) 5)))
            (while (and (not result) (< (float-time) deadline))
              (accept-process-output nil 0.05)))
          (should result)
          ;; Emacs can abbreviate the subprocess directory with ~/ when
          ;; CI's temporary-file-directory is beneath the runner's home.
          (should (file-equal-p directory (read result)))
          (should (equal default-directory original-directory)))
      (when (buffer-live-p origin) (kill-buffer origin))
      (kill-buffer log)
      (delete-directory directory t))))

(ekg-deftest-with-db ekg-agent-test-task-directory-entry-points ()
  "Planning and execution build prompts in the inherited task directory."
  (ekg-org-add-schema)
  (let* ((directory (file-name-as-directory
                     (make-temp-file "ekg-agent-dir-" t)))
         (parent (ekg-note-create :text "Parent" :mode 'org-mode))
         (child (ekg-note-create :text "Child" :mode 'org-mode))
         (default-directory temporary-file-directory)
         (original-directory default-directory)
         (ekg-agent-plan-provider 'provider)
         planned (executed 0))
    (unwind-protect
        (progn
          (ekg-org-set-property
           parent "DIR" (file-name-nondirectory (directory-file-name directory)))
          (ekg-save-note parent)
          (ekg-note-set-parent child (ekg-note-id parent))
          (ekg-save-note child)
          (cl-letf
              (((symbol-function 'ekg-current-note-or-error-expanded)
                (lambda () child))
               ((symbol-function 'ekg-agent-ask-with-note)
                (lambda (_question _id tools)
                  (setq planned t)
                  (should (equal default-directory directory))
                  (should (equal ekg-agent--task-directory directory))
                  (funcall (llm-tool-function (car tools)) #'ignore "Plan" [])))
               ((symbol-function 'ekg-agent--iterate)
                (lambda (prompt _ &rest _options)
                  (cl-incf executed)
                  (should (equal default-directory directory))
                  (should (equal ekg-agent--task-directory directory))
                  (should (string-match-p
                           (regexp-quote directory)
                           (llm-chat-prompt-context prompt))))))
            (ekg-agent-org-plan-task)
            (ekg-agent-org-run-task))
          (should planned)
          (should (= executed 2))
          (should (equal default-directory original-directory)))
      (delete-directory directory))))

(ekg-deftest-with-db ekg-agent-test-plan-research-task-directory ()
  "The plan tool uses its parent's DIR even outside the task commands."
  (ekg-org-add-schema)
  (let* ((directory (file-name-as-directory
                     (make-temp-file "ekg-plan-dir-" t)))
         (parent (ekg-note-create :text "Parent" :mode 'org-mode))
         (ekg-agent-plan-provider 'provider)
         researched result)
    (unwind-protect
        (progn
          (ekg-org-set-property parent "DIR" directory)
          (ekg-save-note parent)
          (with-temp-file (expand-file-name "AGENTS.md" directory)
            (insert "Task directory research instructions"))
          (cl-letf (((symbol-function 'ekg-agent--iterate)
                     (lambda (prompt _ &rest options)
                       (setq researched t)
                       (should (equal default-directory directory))
                       (should (equal ekg-agent--task-directory directory))
                       (should (string-match-p
                                "Task directory research instructions"
                                (llm-chat-prompt-context prompt)))
                       (funcall (plist-get options :status-callback) 'error))))
            (ekg-agent-org--create-plan
             (lambda (value) (setq result value))
             "Research the task" [] (ekg-note-id parent)))
          (should researched)
          (should (string-prefix-p "Planning deferred" result)))
      (delete-directory directory t))))

(ekg-deftest-with-db ekg-agent-test-execution-needs-user-response ()
  (let* ((ekg-agent-org-user-task-tag "org/custom-review")
         (task (ekg-note-create :id "review-task"
                :text "Review the result" :mode 'org-mode
                :tags '("org/task" "org/state/todo"))))
    (ekg-save-note task)
    (ekg-agent-org--tool-set-status (ekg-note-id task) "WAITING")
    (should-not (member ekg-agent-org-user-task-tag
                        (ekg-note-tags (ekg-get-note-with-id (ekg-note-id task)))))
    (ekg-agent-org--tool-set-status (ekg-note-id task) "WAITING" t)
    (let ((updated (ekg-get-note-with-id (ekg-note-id task))))
      (should (equal (ekg-org-task-state updated) "WAITING"))
      (should (member ekg-agent-org-user-task-tag (ekg-note-tags updated)))
      (should (member "org/task" (ekg-note-tags updated))))))

(ekg-deftest-with-db ekg-agent-test-execution-backends ()
  "Both backends receive task context; external stdin needs no provider."
  (ekg-org-add-schema)
  (let* ((directory (make-temp-file "ekg-execution-" t))
         (default-directory (file-name-as-directory directory))
         (parent (ekg-note-create
                  :text "Parent requirements" :mode 'org-mode
                  :tags '("org/task" "org/state/todo")
                  :properties '(:titled/title ("Parent"))))
         (task (ekg-note-create
                :text "Implement and verify the requested fix" :mode 'org-mode
                :tags '("project/example" "org/task" "org/state/todo")
                :properties '(:titled/title ("Fix the bug"))))
         (child (ekg-note-create
                 :text "Detailed acceptance criteria" :mode 'org-mode
                 :tags '("org/task" "org/state/todo")
                 :properties '(:titled/title ("Verify"))))
         (prompt (ekg-note-create
                  :text "Use the project formatter before finishing."
                  :mode 'org-mode :tags (list ekg-llm-prompt-tag
                                             "project/example")))
         (ekg-llm-provider nil)
         (ekg-agent-org-user-task-tag "org/custom-review")
         (ekg-agent-org-execution-backend 'ekg-agent)
         (ekg-agent-code-command "cat")
         (ekg-agent-code-command-prompt-method 'stdin)
         context output-buffer)
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "AGENTS.md" directory)
            (insert "Run the project's verification command."))
          (ekg-save-note parent)
          (ekg-note-set-parent task (ekg-note-id parent))
          (ekg-org-set-property task "ORDERED" "t")
          (ekg-save-note task)
          (ekg-note-set-parent child (ekg-note-id task))
          (ekg-save-note child)
          (ekg-save-note prompt)
          (cl-letf (((symbol-function 'ekg-current-note-or-error-expanded)
                     (lambda () task))
                    ((symbol-function 'ekg-agent--provider)
                     (lambda () (ert-fail "Execution requested an API provider")))
                    ((symbol-function 'ekg-agent--iterate)
                     (lambda (chat _ &rest _options)
                       (setq context (llm-chat-prompt-context chat))
                       (should-not
                        (member "ask_user"
                                (mapcar #'llm-tool-name
                                        (llm-chat-prompt-tools chat))))))
                    ((symbol-function 'server-running-p) (lambda (_) t))
                    ((symbol-function 'display-buffer)
                     (lambda (buffer &rest _) (setq output-buffer buffer))))
            (ekg-agent-org-run-task)
            (let ((tools-directory
                   (expand-file-name "agent_tools"
                                     (file-name-directory (locate-library "ekg")))))
              (dolist (script '("ekg-org-edit" "ekg-update-tags" "ekg-read"))
                (should (file-executable-p (expand-file-name script tools-directory)))))
            (let ((ekg-agent-org-execution-backend 'code-command))
              (cl-letf (((symbol-function 'ekg-agent--agents-md-context)
                         (lambda () (ert-fail "External execution read AGENTS.md"))))
                (ekg-agent-org-run-task)))
            ;; Read the actual subprocess input back through cat, rather
            ;; than mocking the command runner or invoking an LLM.
            (let ((deadline (+ (float-time) 5)))
              (while (and (< (float-time) deadline)
                          (with-current-buffer output-buffer
                            (eq ekg-agent--execution-status 'running)))
                (accept-process-output nil 0.05)))
            (let ((output (with-current-buffer output-buffer (buffer-string))))
              (should (eq (buffer-local-value 'ekg-agent--execution-status output-buffer)
                          'finished))
              (should (string-match-p "Run the project's verification command."
                                      context))
              (should-not (string-match-p "Run the project's verification command."
                                          output))
              (should-not (string-match-p "User instructions from AGENTS.md files:"
                                          output))
              (dolist (text '("Parent requirements"
                              "Implement and verify the requested fix"
                              "Detailed acceptance criteria" "ORDERED"
                              "Use the project formatter before finishing."
                              "ekg-org-edit" "--status DONE" "--status WAITING"
                              "Never ask the user questions"
                              "org/custom-review" "user clarification, action, or review"
                              "ekg-update-tags <task-id> --add org/custom-review"
                              "existing task ID"))
                (should (string-match-p (regexp-quote text) output)))
              (should (string-match-p
                       (regexp-quote (format "note id: %s" (ekg-note-id task)))
                       output))
              (should (equal (buffer-local-value 'default-directory output-buffer)
                             default-directory)))))
      (delete-directory directory t))))

(ekg-deftest-with-db ekg-agent-test-execution-concurrent-processes ()
  "Live output, cancellation and buffer cleanup are isolated by task."
  (let* ((script (make-temp-file "ekg-live-" nil ".sh"))
         (ekg-agent-code-command (concat "sh " script))
         (ekg-agent-code-command-prompt-method 'stdin)
         (one (ekg-note-create :id "execution-first" :text "First" :mode 'org-mode
                               :tags '("org/task" "org/state/todo")))
         (two (ekg-note-create :id "execution-second" :text "Second" :mode 'org-mode
                               :tags '("org/task" "org/state/todo")))
         first second)
    (unwind-protect
        (progn
          (with-temp-file script
            (insert "request=$(cat)\nprintf 'stdout %s\\n' \"$request\"\n"
                    "printf 'stderr ready\\n' >&2\nwhile :; do sleep 1; done\n"))
          (ekg-save-note one)
          (ekg-save-note two)
          (cl-letf (((symbol-function 'server-running-p) (lambda (_) t))
                    ((symbol-function 'display-buffer) #'ignore))
            (setq first (ekg-agent-org--run-external
                         "FIRST" (ekg-note-id one) "Same title")
                  second (ekg-agent-org--run-external
                          "SECOND" (ekg-note-id two) "Same title")))
          (let ((deadline (+ (float-time) 5)))
            (while (and (< (float-time) deadline)
                        (not (seq-every-p
                              (lambda (buffer)
                                (with-current-buffer buffer
                                  (string-match-p "stderr ready" (buffer-string))))
                              (list first second))))
              (accept-process-output nil 0.05)))
          (should-not (equal (buffer-name first) (buffer-name second)))
          (with-current-buffer first
            (should (equal ekg-agent-task-id (ekg-note-id one)))
            (should (string-match-p "stdout FIRST" (buffer-string)))
            (should-not (string-match-p "stdout SECOND" (buffer-string)))
            (should (process-live-p ekg-agent--execution-process))
            (ekg-agent-org-execution-cancel)
            (should (eq ekg-agent--execution-status 'cancelled))
            (should-not (process-live-p ekg-agent--execution-process))
            (should-not ekg-agent--execution-timer))
          (let ((updated (ekg-get-note-with-id (ekg-note-id one))))
            (should (equal (ekg-org-task-state updated) "WAITING"))
            (should (string-match-p "Execution interrupted" (ekg-note-text updated))))
          (with-current-buffer second
            (should (equal ekg-agent-task-id (ekg-note-id two)))
            (should (string-match-p "stdout SECOND" (buffer-string)))
            (should (process-live-p ekg-agent--execution-process))
            (should (eq ekg-agent--execution-status 'running)))
          (should (equal (ekg-org-task-state
                          (ekg-get-note-with-id (ekg-note-id two))) "TODO"))
          (let ((process (buffer-local-value 'ekg-agent--execution-process second)))
            (kill-buffer second)
            (should-not (process-live-p process)))
          (should (equal (ekg-org-task-state
                          (ekg-get-note-with-id (ekg-note-id two))) "WAITING")))
      (dolist (buffer (list first second))
        (when (buffer-live-p buffer) (kill-buffer buffer)))
      (delete-file script))))

(ekg-deftest-with-db ekg-agent-test-execution-failure ()
  "A nonzero exit preserves diagnostics without marking the task done."
  (let* ((script (make-temp-file "ekg-fail-" nil ".sh"))
         (ekg-agent-code-command (concat "sh " script))
         (task (ekg-note-create :text "Work" :mode 'org-mode
                                :tags '("org/task" "org/state/todo")))
         buffer)
    (unwind-protect
        (progn
          (ekg-save-note task)
          (with-temp-file script
            (insert "cat >/dev/null\nprintf 'command failed\\n' >&2\nexit 7\n"))
          (cl-letf (((symbol-function 'server-running-p) (lambda (_) t))
                    ((symbol-function 'display-buffer) #'ignore))
            (setq buffer (ekg-agent-org--run-external
                          "Work" (ekg-note-id task) "Failing task")))
          (let ((deadline (+ (float-time) 5)))
            (while (and (< (float-time) deadline)
                        (eq (buffer-local-value 'ekg-agent--execution-status buffer)
                            'running))
              (accept-process-output nil 0.05)))
          (with-current-buffer buffer
            (should (eq ekg-agent--execution-status 'failed))
            (should (string-match-p "command failed" (buffer-string)))
            (should (string-match-p "exit 7" (buffer-string)))
            (should-not ekg-agent--execution-timer))
          (should (equal (ekg-org-task-state
                          (ekg-get-note-with-id (ekg-note-id task))) "TODO")))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (delete-file script))))

(ekg-deftest ekg-agent-test-execution-builtin-buffer-identity ()
  "Built-in sessions with identical prompts get distinct task buffers."
  (let ((iterate (symbol-function 'ekg-agent--iterate))
        (ekg-agent-llm-name-log-buffer nil)
        (prompt (llm-make-chat-prompt "Same task title")))
    (cl-letf (((symbol-function 'ekg-agent--iterate)
               (lambda (chat iteration &rest options)
                 (when (zerop iteration)
                   (apply iterate chat iteration options)))))
      (ekg-agent--iterate prompt 0 :task-id 11)
      (ekg-agent--iterate prompt 0 :task-id 22)
      (ekg-agent--iterate prompt 0 :task-id 11))
    (let ((buffers (seq-filter
                    (lambda (buf)
                      (memq (buffer-local-value 'ekg-agent-task-id buf) '(11 22)))
                    (buffer-list))))
      (should (= (length buffers) 3))
      (dolist (buffer buffers)
        (ekg-agent--rename-log-buffer buffer "same-name")
        (with-current-buffer buffer
          (should (string-match-p (format "task %s:" ekg-agent-task-id)
                                  (buffer-name)))))
      (let (shown)
        (cl-letf (((symbol-function 'ekg-current-note-or-error-expanded)
                   (lambda () (ekg-note-create :id 11)))
                  ((symbol-function 'pop-to-buffer) (lambda (buf) (setq shown buf))))
          (ekg-agent-org-show-execution))
        (should (equal (buffer-local-value 'ekg-agent-task-id shown) 11))
        (should (= (buffer-local-value 'ekg-agent--execution-start shown)
                   (apply #'max (mapcar
                                 (lambda (buf)
                                   (buffer-local-value 'ekg-agent--execution-start buf))
                                 (seq-filter
                                  (lambda (buf)
                                    (equal (buffer-local-value 'ekg-agent-task-id buf) 11))
                                  buffers)))))))))

(ekg-deftest ekg-agent-test-code-command-prompt-methods ()
  "The coding tool still returns output with either prompt transport."
  (dolist (method '(stdin argument))
    (let ((ekg-agent-code-command
           (if (eq method 'stdin) "cat" "printf %s"))
          (ekg-agent-code-command-prompt-method method)
          result)
      (ekg-agent--run-code (lambda (output) (setq result output))
                           "Prompt with spaces, quotes \" and newline\nend")
      (let ((deadline (+ (float-time) 5)))
        (while (and (not result) (< (float-time) deadline))
          (accept-process-output nil 0.05)))
      (should (equal result "Prompt with spaces, quotes \" and newline\nend")))))

(ekg-deftest ekg-agent-test-code-command-prompt-delivery-failure ()
  "A failed stdin write must not leave an untracked command running."
  (let ((ekg-agent-code-command "cat")
        (ekg-agent-code-command-prompt-method 'stdin)
        (make-process (symbol-function 'make-process))
        process result (calls 0))
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest args)
                 (setq process (apply make-process args))))
              ((symbol-function 'process-send-string)
               (lambda (&rest _) (error "Prompt delivery failed"))))
      (ekg-agent--run-code
       (lambda (output) (cl-incf calls) (setq result output)) "Task"))
    (should process)
    (should-not (process-live-p process))
    (should-not (memq process ekg-agent--tool-processes))
    (should (string-match-p "Prompt delivery failed" result))
    (should (= calls 1))))

(ekg-deftest ekg-agent-test-code-command-completion-during-startup ()
  "An error after an early completion must not invoke the callback twice."
  (let ((ekg-agent-code-command "printf %s")
        (ekg-agent-code-command-prompt-method 'argument)
        (start (symbol-function 'ekg-agent--start-code-process))
        result (calls 0))
    (cl-letf (((symbol-function 'ekg-agent--start-code-process)
               (lambda (&rest args)
                 (let ((process (apply start args))
                       (deadline (+ (float-time) 5)))
                   (while (and (process-live-p process) (< (float-time) deadline))
                     (accept-process-output process 0.05))
                   (error "Late prompt delivery failure")))))
      (ekg-agent--run-code
       (lambda (output) (cl-incf calls) (setq result output)) "done"))
    (should (equal result "done"))
    (should (= calls 1))))

(ekg-deftest-with-db ekg-agent-test-inactive-notes-excluded-from-context ()
  "Inactive (trashed, draft, hidden) notes and child IDs never enter context."
  (let* ((ekg-hidden-tags (cons "private" ekg-hidden-tags))
         (parent (ekg-note-create :id "parent-task"
                                  :text "Parent task"
                                  :mode 'org-mode
                                  :tags '("org/task" "org/state/todo" "topic")))
         (live-child (ekg-note-create :id "parent-task-1"
                                      :text "Live child"
                                      :mode 'org-mode
                                      :tags '("org/task" "org/state/todo" "topic")))
         (trashed (ekg-note-create :id "parent-task-trash"
                                   :text "Secret trashed"
                                   :mode 'org-mode
                                   :tags '("org/task" "org/state/todo" "topic")))
         (draft (ekg-note-create :id "parent-task-draft"
                                 :text "Secret draft"
                                 :mode 'org-mode
                                 :tags (list "org/task" "org/state/todo" "topic"
                                             ekg-draft-tag)))
         (private (ekg-note-create :id "parent-task-private"
                                   :text "Secret private"
                                   :mode 'org-mode
                                   :tags '("org/task" "org/state/todo" "topic"
                                           "private"))))
    (ekg-save-note parent)
    (dolist (child (list live-child trashed draft private))
      (ekg-note-set-parent child (ekg-note-id parent))
      (ekg-save-note child))
    (ekg-note-trash trashed)
    (let* ((reloaded-parent (ekg-get-note-with-id "parent-task"))
           (children-prop (plist-get (ekg-note-properties reloaded-parent)
                                     :hierarchy/children))
           (llm-text (ekg-llm-note-to-text reloaded-parent))
           (agent-json (ekg-agent--notes-to-json (list reloaded-parent))))
      (should (equal children-prop '("parent-task-1")))
      (dolist (inactive-id '("parent-task-trash"
                             "parent-task-draft"
                             "parent-task-private"))
        (should-not (string-match-p inactive-id llm-text))
        (should-not (string-match-p inactive-id agent-json))
        (should-not (ekg-agent--get-note-with-id inactive-id))
        (should-error (ekg-agent--get-notes :note-id inactive-id))
        (should (string-prefix-p
                 "Error:"
                 (funcall (llm-tool-function ekg-agent-tool-get-note-by-id)
                          inactive-id))))
      ;; Tag queries never return inactive notes, even if hidden tags are requested.
      (dolist (hidden-tag (list ekg-trash-tag ekg-draft-tag "private"))
        (should-not (ekg-agent--get-notes :tags (list hidden-tag)))
        (should-not (ekg-agent--get-notes :any-tags (list hidden-tag))))
      (let ((topic-ids (mapcar #'ekg-note-id
                               (ekg-agent--get-notes :tags '("topic")))))
        (should-not (member "parent-task-trash" topic-ids))
        (should-not (member "parent-task-draft" topic-ids))
        (should-not (member "parent-task-private" topic-ids)))
      ;; Co-tagged prompt lookup on Org tasks keeps org/task prompts while excluding inactive ones.
      (let ((org-prompt (ekg-note-create :id "org-prompt"
                                         :text "Org task prompt"
                                         :mode 'org-mode
                                         :tags (list "org/task" ekg-llm-prompt-tag)))
            (trashed-prompt (ekg-note-create :id "trashed-prompt"
                                             :text "Trashed prompt"
                                             :mode 'org-mode
                                             :tags (list "topic" ekg-llm-prompt-tag))))
        (ekg-save-note org-prompt)
        (ekg-save-note trashed-prompt)
        (ekg-note-trash trashed-prompt)
        (let ((prompt-ids (mapcar #'ekg-note-id
                                  (ekg-get-notes-cotagged-with-tags
                                   (ekg-note-tags reloaded-parent)
                                   ekg-llm-prompt-tag))))
          (should (member "org-prompt" prompt-ids))
          (should-not (member "trashed-prompt" prompt-ids))))
      ;; Vector search over-fetches when initial hits are inactive.
      (let ((active-note (ekg-note-create :id "active-note"
                                          :text "Active regular note"
                                          :mode 'org-mode
                                          :tags '("topic")))
            (ekg-vecdb-provider '(fake-provider . fake-collection))
            (limits nil))
        (ekg-save-note active-note)
        (cl-letf (((symbol-function 'vecdb-search-by-vector)
                   (lambda (_provider _collection _vector limit)
                     (push limit limits)
                     (seq-take (list (list :payload '(:ekg-id "\"parent-task-trash\""))
                                     (list :payload '(:ekg-id "\"parent-task-draft\""))
                                     (list :payload '(:ekg-id "\"active-note\"")))
                               limit)))
                  ((symbol-function 'vecdb-item-payload)
                   (lambda (item) (plist-get item :payload))))
          (should (equal (ekg-embedding-n-most-similar-notes [1.0] 1)
                         '("active-note")))
          (should (equal (nreverse limits) '(1 2 4)))))
      ;; Trashing the last live child removes :hierarchy/children completely.
      (ekg-note-trash live-child)
      (let ((empty-parent (ekg-get-note-with-id "parent-task")))
        (should-not (plist-member (ekg-note-properties empty-parent)
                                  :hierarchy/children))
        (should-not (string-match-p "hierarchy/children"
                                    (ekg-llm-note-to-text empty-parent)))))))

;; Phase 1: Non-interference, async tools, buffer isolation, and concurrency

(ekg-deftest-with-db ekg-agent-test-search-notes-available-without-embeddings ()
  (let ((ekg-embedding-provider nil)
        (note (ekg-note-create :id "fts-note-1"
                               :text "Quantum widgets specification document"
                               :mode 'org-mode
                               :tags '("widgets")))
        (result nil))
    (ekg-save-note note)
    (should (member "search_notes"
                    (mapcar #'llm-tool-name (ekg-agent--tools nil))))
    (should (llm-tool-async ekg-agent-tool-search-notes))
    (cl-letf (((symbol-function 'llm-embedding-async)
               (lambda (&rest _) (error "Should not call llm-embedding-async"))))
      (ekg-agent--search-notes-async
       (lambda (res) (setq result res))
       "Quantum widgets" 5))
    (should (stringp result))
    (should (string-match-p "Quantum widgets" result))))

(ekg-deftest-with-db ekg-agent-test-search-notes-async-hybrid-rrf ()
  (let ((ekg-embedding-provider 'fake-embed-provider)
        (n1 (ekg-note-create :id "rrf-both"
                             :text "Alpha shared keyword note"
                             :mode 'org-mode
                             :tags '("test")))
        (n2 (ekg-note-create :id "rrf-local"
                             :text "Alpha local only note"
                             :mode 'org-mode
                             :tags '("test")))
        (n3 (ekg-note-create :id "rrf-semantic"
                             :text "Completely different wording"
                             :mode 'org-mode
                             :tags '("test")))
        (session-buf (generate-new-buffer " *test-search-session*"))
        (fake-req (list 'fake-embed-req))
        captured-success captured-error result err-result)
    (unwind-protect
        (progn
          (ekg-save-note n1)
          (ekg-save-note n2)
          (ekg-save-note n3)
          (cl-letf (((symbol-function 'llm-embedding-async)
                     (lambda (_provider _query on-success on-error)
                       (setq captured-success on-success
                             captured-error on-error)
                       fake-req))
                    ((symbol-function 'ekg-embedding-n-most-similar-notes)
                     (lambda (_emb _n)
                       '("rrf-both" "rrf-semantic"))))
            ;; Hybrid RRF success path + process tracking.
            (let ((ekg-agent--current-session-buffer session-buf))
              (ekg-agent--search-notes-async
               (lambda (res) (setq result res))
               "Alpha" 5))
            (should (memq fake-req
                          (buffer-local-value 'ekg-agent--tool-processes
                                              session-buf)))
            (funcall captured-success [0.1 0.2])
            (should-not (memq fake-req
                              (buffer-local-value 'ekg-agent--tool-processes
                                                  session-buf)))
            (should (stringp result))
            (should (string-match-p "Alpha shared keyword" result))
            (should (string-match-p "Completely different wording" result))
            ;; Note present in both local and semantic lists ranks first.
            (should (< (string-match "Alpha shared keyword" result)
                       (string-match "Completely different wording" result)))
            ;; Error path falls back to local FTS/substring results.
            (let ((ekg-agent--current-session-buffer session-buf))
              (ekg-agent--search-notes-async
               (lambda (res) (setq err-result res))
               "Alpha" 5))
            (funcall captured-error 'error "network down")
            (should-not (memq fake-req
                              (buffer-local-value 'ekg-agent--tool-processes
                                                  session-buf)))
            (should (string-match-p "Alpha shared keyword" err-result))))
      (when (buffer-live-p session-buf)
        (kill-buffer session-buf)))))

(ert-deftest ekg-agent-test-ask-user-non-blocking-queue ()
  (let ((ekg-agent--pending-questions nil)
        (ekg-agent-ask-user-function nil)
        (ekg-agent-show-mode-line-status t)
        (ekg-agent-question-hook nil)
        (log-buf (generate-new-buffer "*ekg agent log: ask-test*"))
        (hook-items nil)
        (answer-received nil))
    (unwind-protect
        (progn
          (add-hook 'ekg-agent-question-hook
                    (lambda (q) (push q hook-items)))
          (with-current-buffer log-buf
            (setq ekg-agent--running-p t))
          ;; Calling ask_user must NOT call read-string synchronously.
          (cl-letf (((symbol-function 'read-string)
                     (lambda (&rest _) (error "read-string must not be called"))))
            (let ((ekg-agent--current-log-buffer log-buf)
                  (ekg-agent--current-session-buffer log-buf))
              (ekg-agent--ask-user
               (lambda (ans) (setq answer-received ans))
               "Which branch should I target?")))
          (should-not answer-received)
          (should (= (length ekg-agent--pending-questions) 1))
          (should (= (length hook-items) 1))
          (should (equal (ekg-agent--mode-line-indicator) " [EKG:?1]"))
          (with-current-buffer log-buf
            (should (string-match-p "Answer needed"
                                    (ekg-agent--format-header-line)))
            (should (string-match-p "Which branch should I target"
                                    (buffer-string))))
          ;; Answering via ekg-agent-answer-question resolves the callback.
          (cl-letf (((symbol-function 'read-string)
                     (lambda (&rest _) "main")))
            (with-current-buffer log-buf
              (ekg-agent-answer-question)))
          (should (equal answer-received "main"))
          (should-not ekg-agent--pending-questions)
          (should-not (ekg-agent--mode-line-indicator))
          (with-current-buffer log-buf
            (should (string-match-p "User answered: main" (buffer-string)))))
      (setq ekg-agent--pending-questions nil)
      (when (buffer-live-p log-buf)
        (kill-buffer log-buf)))))

(ert-deftest ekg-agent-test-ask-user-cancel-and-custom-handler ()
  (let ((ekg-agent--pending-questions nil)
        (ekg-agent-ask-user-function nil)
        (log-buf (generate-new-buffer "*ekg agent log: cancel-ask*"))
        (received nil))
    (unwind-protect
        (progn
          ;; Graceful cancel unblocks pending question with an error string.
          (with-current-buffer log-buf
            (setq ekg-agent--running-p t))
          (let ((ekg-agent--current-log-buffer log-buf)
                (ekg-agent--current-session-buffer log-buf))
            (ekg-agent--ask-user
             (lambda (ans) (setq received ans))
             "Proceed?"))
          (should (= (length ekg-agent--pending-questions) 1))
          (with-current-buffer log-buf
            (ekg-agent-cancel))
          (should-not ekg-agent--pending-questions)
          (should (equal received "Error: Cancelled by user"))
          ;; Custom ekg-agent-ask-user-function bypasses queue.
          (let ((ekg-agent-ask-user-function
                 (lambda (q cb) (funcall cb (concat "auto:" q))))
                (custom-ans nil))
            (ekg-agent--ask-user (lambda (ans) (setq custom-ans ans)) "hi")
            (should (equal custom-ans "auto:hi"))
            (should-not ekg-agent--pending-questions)))
      (setq ekg-agent--pending-questions nil)
      (when (buffer-live-p log-buf)
        (kill-buffer log-buf)))))

(ert-deftest ekg-agent-test-popup-result-non-focus-stealing ()
  (let ((log-buf (generate-new-buffer "*ekg agent log: demo-task*"))
        (display-calls nil)
        (pop-calls nil))
    (unwind-protect
        (let ((ekg-agent--current-log-buffer log-buf))
          ;; Default 'display uses display-buffer without pop-to-buffer.
          (cl-letf (((symbol-function 'display-buffer)
                     (lambda (buf &optional action)
                       (push (list (buffer-name buf) action) display-calls)))
                    ((symbol-function 'pop-to-buffer)
                     (lambda (buf &rest _)
                       (push (buffer-name buf) pop-calls))))
            (let ((ekg-agent-display-result-behavior 'display))
              (let ((res (ekg-agent--popup-result-in-buffer "Hello result")))
                (should (string-match-p "\\*ekg agent result: demo-task\\*" res))))
            (should (= (length display-calls) 1))
            (should-not pop-calls)
            (should (equal (caar display-calls) "*ekg agent result: demo-task*"))
            (should (equal (cdr (assq 'inhibit-switch-frame
                                      (cadar display-calls)))
                           t))
            ;; 'notify neither displays nor pops, just logs.
            (setq display-calls nil pop-calls nil)
            (let ((ekg-agent-display-result-behavior 'notify))
              (ekg-agent--popup-result-in-buffer "Quiet result"))
            (should-not display-calls)
            (should-not pop-calls)
            (with-current-buffer log-buf
              (should (string-match-p "Result ready in buffer" (buffer-string))))
            ;; 'pop calls pop-to-buffer.
            (let ((ekg-agent-display-result-behavior 'pop))
              (ekg-agent--popup-result-in-buffer "Popped result"))
            (should (= (length pop-calls) 1))))
      (when (buffer-live-p log-buf) (kill-buffer log-buf))
      (when-let* ((rbuf (get-buffer "*ekg agent result: demo-task*")))
        (kill-buffer rbuf)))))

(ert-deftest ekg-agent-test-log-gentle-scroll-and-summarize-state ()
  (let ((log-buf (generate-new-buffer "*ekg agent log: scroll-test*"))
        (ensure-called nil))
    (unwind-protect
        (let ((ekg-agent--current-log-buffer log-buf)
              (ekg-agent--current-session-buffer log-buf))
          (ekg-agent--log "Line one")
          ;; When point is at point-max, logging follows the end.
          (with-current-buffer log-buf
            (goto-char (point-max)))
          (ekg-agent--log "Line two")
          (with-current-buffer log-buf
            (should (= (point) (point-max)))
            ;; Move point earlier as if user scrolled up to read.
            (goto-char (point-min)))
          (ekg-agent--log "Line three")
          (with-current-buffer log-buf
            (should (= (point) (point-min))))
          ;; summarize_state must not re-open the log side window.
          (cl-letf (((symbol-function 'ekg-agent--ensure-log-window)
                     (lambda () (setq ensure-called t))))
            (should (equal (ekg-agent--summarize-state "Still working") "ok.")))
          (should-not ensure-called))
      (when (buffer-live-p log-buf)
        (kill-buffer log-buf)))))

(ert-deftest ekg-agent-test-help-and-info-buffer-isolation ()
  (let ((help-buf (get-buffer-create "*Help*"))
        (apropos-buf (get-buffer-create "*Apropos*"))
        (info-buf (get-buffer-create "*info*")))
    (unwind-protect
        (progn
          (dolist (pair (list (cons help-buf "USER HELP SENTINEL")
                              (cons apropos-buf "USER APROPOS SENTINEL")
                              (cons info-buf "USER INFO SENTINEL")))
            (with-current-buffer (car pair)
              (let ((inhibit-read-only t))
                (erase-buffer)
                (insert (cdr pair)))))
          ;; Help symbol lookup leaves *Help* untouched.
          (let ((sym-help (ekg-agent--emacs-help-symbol "car" "function")))
            (should (string-match-p "car" sym-help)))
          (with-current-buffer help-buf
            (should (equal (buffer-string) "USER HELP SENTINEL")))
          ;; Apropos doc search leaves *Apropos* and *Help* untouched.
          (let ((doc-hits (ekg-agent--emacs-help-search "substring" "yes" 3)))
            (should (stringp doc-hits))
            (should (> (length doc-hits) 0)))
          (with-current-buffer apropos-buf
            (should (equal (buffer-string) "USER APROPOS SENTINEL")))
          (with-current-buffer help-buf
            (should (equal (buffer-string) "USER HELP SENTINEL")))
          ;; Info lookup & search leave *info* untouched (when emacs/elisp manual exists).
          (ignore-errors
            (ekg-agent--emacs-info-node "Top" "emacs")
            (ekg-agent--emacs-info-search "buffer" "emacs" 1))
          (with-current-buffer info-buf
            (should (equal (buffer-string) "USER INFO SENTINEL"))))
      (dolist (b (list help-buf apropos-buf info-buf))
        (when (buffer-live-p b)
          (kill-buffer b))))))

(ert-deftest ekg-agent-test-edit-tools-preserve-user-point ()
  (let* ((tmpfile (make-temp-file "ekg-agent-point-test-" nil ".txt"))
         (visiting (find-file-noselect tmpfile)))
    (unwind-protect
        (progn
          (with-current-buffer visiting
            (insert "line 1\nline 2\nline 3\nline 4\nline 5\n")
            (save-buffer)
            ;; Place user cursor on line 5.
            (goto-char (point-min))
            (forward-line 4)
            (should (looking-at-p "line 5")))
          ;; edit_file on line 2 keeps user point on line 5.
          (ekg-agent--edit-file tmpfile "2" "2" "line 2" "line 2" "LINE TWO")
          (with-current-buffer visiting
            (should (looking-at-p "line 5")))
          ;; edit_buffer on line 1 keeps user point on line 5.
          (ekg-agent--edit-buffer (buffer-name visiting)
                                  "1" "1" "line 1" "line 1" "LINE ONE")
          (with-current-buffer visiting
            (should (looking-at-p "line 5")))
          ;; write_file using replace-buffer-contents keeps user point on line 5.
          (ekg-agent--write-file tmpfile
                                 "LINE ONE\nLINE TWO\nline 3 updated\nline 4\nline 5\n")
          (with-current-buffer visiting
            (should (looking-at-p "line 5")))
          ;; run_interactive_command preserves user point even if command moves point.
          (ekg-agent--run-interactive-command
           (buffer-name visiting) "end-of-line" "1")
          (with-current-buffer visiting
            (should (looking-at-p "line 5"))))
      (when (buffer-live-p visiting)
        (with-current-buffer visiting (set-buffer-modified-p nil))
        (kill-buffer visiting))
      (when (file-exists-p tmpfile)
        (delete-file tmpfile)))))

(ert-deftest ekg-agent-test-async-tool-registers-process-on-session-buffer ()
  (let ((origin-buf (generate-new-buffer " *test-origin*"))
        (session-buf (generate-new-buffer " *test-session*"))
        (log-buf (generate-new-buffer " *test-log*"))
        (fake-handle (list 'fake-async-req))
        (cancelled-handles nil)
        (seen-session nil)
        (done-val nil))
    (unwind-protect
        (let* ((tool (make-llm-tool
                      :name "fake_async"
                      :description "Fake async tool"
                      :async t
                      :function (lambda (cb)
                                  (setq seen-session ekg-agent--current-session-buffer)
                                  (ekg-agent--register-tool-process fake-handle)
                                  (funcall cb "ok"))))
               (prompt (llm-make-chat-prompt "Test" :tools (list tool)))
               (_ (ekg-agent--wrap-prompt-tools
                   prompt log-buf origin-buf session-buf))
               (wrapped (car (llm-chat-prompt-tools prompt))))
          (funcall (llm-tool-function wrapped)
                   (lambda (v) (setq done-val v)))
          (should (eq seen-session session-buf))
          (should (equal done-val "ok"))
          ;; Process was registered on session-buf, NOT origin-buf.
          (should (memq fake-handle
                        (buffer-local-value 'ekg-agent--tool-processes session-buf)))
          (should-not (buffer-local-value 'ekg-agent--tool-processes origin-buf))
          ;; Cancelling session-buf cancels non-process LLM handles too.
          (cl-letf (((symbol-function 'llm-cancel-request)
                     (lambda (req) (push req cancelled-handles))))
            (with-current-buffer session-buf
              (ekg-agent--cancel-current-work)))
          (should (memq fake-handle cancelled-handles))
          (should-not (buffer-local-value 'ekg-agent--tool-processes session-buf)))
      (dolist (b (list origin-buf session-buf log-buf))
        (when (buffer-live-p b) (kill-buffer b))))))

(ert-deftest ekg-agent-test-timeout-final-grace-deadline ()
  (let ((session-buf (generate-new-buffer "*ekg agent log: grace-test*"))
        (ekg-agent-timeout-grace-seconds 45)
        (prompt (llm-make-chat-prompt "Work"))
        (timer-deadline nil)
        (before (float-time)))
    (unwind-protect
        (progn
          (with-current-buffer session-buf
            (setq ekg-agent--running-p t))
          (cl-letf (((symbol-function 'ekg-agent--make-deadline-timer)
                     (lambda (_buf dl _cb)
                       (setq timer-deadline dl)
                       nil))
                    ((symbol-function 'ekg-agent--llm-chat-async-with-retry)
                     (lambda (&rest _) 'fake-req)))
            (let ((ekg-agent--current-session-buffer session-buf)
                  (ekg-agent--current-log-buffer session-buf))
              (ekg-agent--iterate prompt 1
                                  :deadline (- before 10)
                                  :timeout-final nil)))
          ;; Grace deadline should be ~45s in the future, not expired.
          (should (numberp timer-deadline))
          (should (> timer-deadline (+ before 30))))
      (when (buffer-live-p session-buf)
        (kill-buffer session-buf)))))

(ert-deftest ekg-agent-test-subagent-depth-inheritance-cancel-and-error ()
  (let ((parent-buf (generate-new-buffer "*ekg agent log: parent*"))
        (ekg-agent-max-subagent-depth 2)
        (captured-opts nil)
        (captured-prompt nil)
        (result nil))
    (unwind-protect
        (progn
          ;; Parent omits ask_user and uses a custom provider.
          (with-current-buffer parent-buf
            (setq ekg-agent--running-p t
                  ekg-agent--subagent-depth 1
                  ekg-agent--session-provider 'custom-parent-provider
                  ekg-agent--prompt (llm-make-chat-prompt
                                     "Parent"
                                     :tools (list ekg-agent-tool-end))))
          ;; At parent depth 1 and max depth 2, child depth is 2:
          ;; child gets parent provider/log-buffer, omits ask_user and run_subagent,
          ;; registers child state buffer on parent, and prefixes errors with "Error:".
          (cl-letf (((symbol-function 'ekg-agent--iterate)
                     (lambda (prompt _iter &rest opts)
                       (setq captured-prompt prompt
                             captured-opts opts))))
            (let ((ekg-agent--current-session-buffer parent-buf)
                  (ekg-agent--current-log-buffer parent-buf))
              (ekg-agent--run-subagent (lambda (r) (setq result r))
                                       "Do subtask")))
          (let ((tool-names (mapcar #'llm-tool-name
                                    (llm-chat-prompt-tools captured-prompt)))
                (child-buf (plist-get captured-opts :state-buffer)))
            (should (eq (plist-get captured-opts :provider)
                        'custom-parent-provider))
            (should (eq (plist-get captured-opts :log-buffer) parent-buf))
            (should (buffer-live-p child-buf))
            (should (= (buffer-local-value 'ekg-agent--subagent-depth child-buf) 2))
            (should-not (member "ask_user" tool-names))
            (should-not (member "run_subagent" tool-names))
            (should (member "subagent_end" tool-names))
            (should (memq child-buf
                          (buffer-local-value 'ekg-agent--tool-processes
                                              parent-buf)))
            ;; Failure status propagates with "Error:" prefix and cleans up child.
            (funcall (plist-get captured-opts :status-callback)
                     "stopped by timeout")
            (should-not (buffer-live-p child-buf))
            (should-not (memq child-buf
                              (buffer-local-value 'ekg-agent--tool-processes
                                                  parent-buf)))
            (should (equal result
                           "Error: Subagent failed (stopped by timeout)")))
          ;; Exceeding max depth is immediately rejected.
          (with-current-buffer parent-buf
            (setq ekg-agent--subagent-depth 2))
          (let ((rejected nil))
            (let ((ekg-agent--current-session-buffer parent-buf)
                  (ekg-agent--current-log-buffer parent-buf))
              (ekg-agent--run-subagent (lambda (r) (setq rejected r))
                                       "Too deep"))
            (should (string-match-p "Maximum subagent nesting depth" rejected))))
      (when (buffer-live-p parent-buf)
        (kill-buffer parent-buf)))))

(ert-deftest ekg-agent-test-log-mode-major-mode-and-keybindings ()
  (require 'markdown-mode nil t)
  (with-temp-buffer
    (ekg-agent-log-mode)
    (should (eq major-mode 'ekg-agent-log-mode))
    (should (derived-mode-p 'special-mode))
    (should buffer-read-only)
    (should (eq (key-binding (kbd "C-c C-a")) #'ekg-agent-answer-question))
    (should (eq (key-binding (kbd "C-c C-c")) #'ekg-agent-continue))
    (should (eq (key-binding (kbd "C-c C-k")) #'ekg-agent-cancel))
    (should (eq (key-binding (kbd "C-c C-q")) #'ekg-agent-force-cancel))
    (should (eq (key-binding (kbd "C-c C-d")) #'ekg-agent-export-debug-json))
    (should (eq (key-binding (kbd "C-c C-o")) #'ekg-agent-org-execution-show-task))
    (should (eq (key-binding (kbd "q")) #'quit-window))
    ;; Markdown editing prefixes must not leak into the log buffer.
    (should-not (key-binding (kbd "C-c C-s")))
    (should-not (key-binding (kbd "C-c C-t")))
    (when (featurep 'markdown-mode)
      (let ((inhibit-read-only t))
        (insert "# Heading\n\n`code` and **bold**\n"))
      (font-lock-ensure)
      (should (eq (get-text-property 3 'face) 'markdown-header-face-1)))))

(ert-deftest ekg-agent-test-flight-recorder-failed-tool-and-duration ()
  "Failed tool calls are recorded with :ok nil and duration without affecting ok-only checks."
  (let ((buf (generate-new-buffer "*ekg-agent-test-fr-tools*")))
    (unwind-protect
        (with-current-buffer buf
          (setq ekg-agent--tool-call-history nil)
          (ekg-agent--record-tool-completion buf "read_file" "file text" '("a.el") 0.15)
          (ekg-agent--record-tool-completion buf "edit_file" "Error: bad range" '("a.el") 0.05)
          (should (= (length ekg-agent--tool-call-history) 2))
          ;; Most recent entry is the failed edit_file call.
          (let ((failed (car ekg-agent--tool-call-history))
                (ok (cadr ekg-agent--tool-call-history)))
            (should (equal (plist-get failed :name) "edit_file"))
            (should-not (plist-get failed :ok))
            (should (= (plist-get failed :duration-seconds) 0.05))
            (should (equal (plist-get ok :name) "read_file"))
            (should (eq (plist-get ok :ok) t))
            (should (= (plist-get ok :duration-seconds) 0.15)))
          ;; Ok-only helpers skip failed calls.
          (should (equal (ekg-agent--last-tool-name) "read_file"))
          (should (ekg-agent--tool-called-p "read_file"))
          (should-not (ekg-agent--tool-called-p "edit_file")))
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(ert-deftest ekg-agent-test-flight-recorder-turn-metrics-and-export ()
  "Flight Recorder captures per-turn tokens, latency, context mutations, and exports them."
  (let ((buf (generate-new-buffer "*ekg-agent-test-fr-export*"))
        (file (make-temp-file "ekg-agent-fr-" nil ".json"))
        (turn-num 0))
    (unwind-protect
        (progn
          (let ((prompt (llm-make-chat-prompt
                         "Do work"
                         :context "System context v1"
                         :tools (list ekg-agent-tool-end))))
            (with-current-buffer buf
              (setq ekg-agent--running-p t
                    ekg-agent--execution-start (- (float-time) 1.0)
                    ekg-agent--prompt prompt
                    ekg-agent--turn-metrics nil
                    ekg-agent--tool-call-history nil)
              (ekg-agent--record-tool-completion buf "read_file" "contents" '("x.el") 0.25)
              (ekg-agent--record-tool-completion buf "write_file" "Error: denied" '("x.el") 0.10))
            (let ((ekg-agent-max-iterations 2))
              (cl-letf (((symbol-function 'llm-chat-async)
                         (lambda (_provider p on-success _on-error &optional _multi)
                           (cl-incf turn-num)
                           (if (= turn-num 1)
                               (progn
                                 (setf (llm-chat-prompt-context p) "System context v2")
                                 (funcall on-success
                                          (list :input-tokens 120
                                                :output-tokens 30
                                                :tool-results '(("read_file" . "ok")))))
                             (with-current-buffer buf
                               (setq ekg-agent--running-p nil))
                             (funcall on-success
                                      (list :input-tokens 180
                                            :output-tokens 45
                                            :text "Plain assistant reply")))
                           nil)))
                (let ((ekg-agent--current-log-buffer buf)
                      (ekg-agent--current-session-buffer buf))
                  (ekg-agent--iterate prompt 1
                                      :provider 'mock-provider))))
              (with-current-buffer buf
                (ekg-agent-export-debug-json file))
              (let* ((json-object-type 'hash-table)
                     (json-array-type 'list)
                     (json-key-type 'string)
                     (data (json-read-file file))
                     (metrics (gethash "metrics" data))
                     (turns (gethash "turns" data))
                     (history (gethash "tool_call_history" data)))
                (should (= (gethash "turn_count" metrics) 2))
                (should (= (gethash "total_input_tokens" metrics) 300))
                (should (= (gethash "total_output_tokens" metrics) 75))
                (should (= (gethash "total_tokens" metrics) 375))
                (should (= (gethash "context_mutations" metrics) 1))
                (should (= (gethash "plain_text_turns" metrics) 1))
                (should (= (gethash "total_tool_calls" metrics) 2))
                (should (= (gethash "successful_tool_calls" metrics) 1))
                (should (= (gethash "failed_tool_calls" metrics) 1))
                (should (> (gethash "peak_prompt_chars" metrics) 0))
                (should (= (length turns) 2))
                (should (not (equal (gethash "context_hash" (nth 0 turns))
                                    (gethash "context_hash" (nth 1 turns)))))
                (should (= (length history) 2))
                (should (eq (gethash "ok" (nth 0 history)) t))
                (should (eq (gethash "ok" (nth 1 history)) :json-false))
                (should (= (gethash "duration_seconds" (nth 0 history)) 0.25)))))
      (when (buffer-live-p buf) (kill-buffer buf))
      (when (file-exists-p file) (delete-file file)))))

(ert-deftest ekg-agent-test-max-iterations-stops-session ()
  "Exceeding `ekg-agent-max-iterations' stops the loop before calling the LLM."
  (let ((buf (generate-new-buffer "*ekg-agent-test-max-iter*"))
        (llm-called nil)
        (reported-status nil))
    (unwind-protect
        (let ((ekg-agent-max-iterations 2)
              (prompt (llm-make-chat-prompt "Loop" :tools (list ekg-agent-tool-end))))
          (with-current-buffer buf
            (setq ekg-agent--running-p t))
          (cl-letf (((symbol-function 'llm-chat-async)
                     (lambda (&rest _args) (setq llm-called t) nil)))
            (let ((ekg-agent--current-log-buffer buf)
                  (ekg-agent--current-session-buffer buf))
              (ekg-agent--iterate prompt 3
                                  :provider 'mock-provider
                                  :status-callback (lambda (s) (setq reported-status s)))))
          (should-not llm-called)
          (should (equal reported-status "stopped by max iterations"))
          (with-current-buffer buf
            (should-not ekg-agent--running-p)
            (should (string-match-p "Max iterations (2) reached" (buffer-string)))))
      (when (buffer-live-p buf) (kill-buffer buf)))))

(provide 'ekg-agent-test)
;;; ekg-agent-test.el ends here
