;;; ekg-agent.el --- Agentic actions for ekg -*- lexical-binding: t -*-

;; Copyright (c) 2026  Andrew Hyatt <ahyatt@gmail.com>

;; Author: Andrew Hyatt <ahyatt@gmail.com>
;; Homepage: https://github.com/ahyatt/ekg
;; Package-Requires: ((emacs "28.1") (ekg "0.10.0") (futur "1.2"))
;; Keywords: outlines, hypermedia
;; Version: 0.1.0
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
;; This module provides agentic actions for ekg, allowing an LLM to
;; interact with the ekg note-taking system to help the user.

;;; Code:

(require 'cl-lib)
(require 'llm)
(require 'llm-provider-utils)
(require 'llm-vertex)
(require 'ekg-llm)
(require 'ekg-embedding)
(require 'ekg-org)
(require 'seq)
(require 'json)
(require 'subr-x)
(require 'shr)
(require 'url)
(require 'info)
(require 'help-fns)
(require 'apropos)
(require 'server)

(when (featurep 'ns)
  ;; Disable futur's background thread before loading: on macOS NS port,
  ;; `message' (or any redisplay) from a non-main thread causes an NSException →
  ;; GIL deadlock.  With this nil, futur dispatches all callbacks via
  ;; `run-with-timer' on the main thread instead.
  (defvar futur-use-threads)
  (setq futur-use-threads nil))
(require 'futur)

;; Forward declarations for variables defined later in this file.
(defvar ekg-agent-base-tools)
(defvar ekg-agent-extra-tools)
(defvar ekg-agent-org-tool-list-items)

;; Forward declarations for optional external packages.
(declare-function org-ql-search "org-ql")
(defvar eww-search-prefix)

(defgroup ekg-agent nil
  "Agentic actions for ekg."
  :group 'ekg)

(defcustom ekg-agent-author-tag "agent"
  "The tag used to identify notes created by the agent."
  :type 'string
  :group 'ekg-agent)

(defcustom ekg-agent-org-user-task-tag "org/user-task"
  "Tag for Org tasks that are planned for the user to do."
  :type 'string
  :group 'ekg-agent)

(defcustom ekg-agent-self-info-tag "agent/self-info"
  "The tag used to identify notes with agent information for itself."
  :type 'string
  :group 'ekg-agent)

(defun ekg-agent--response-inheritable-tag-p (tag _note)
  "Return non-nil when TAG is not agent provenance or control data."
  (not (member tag (delq nil (list ekg-agent-author-tag
                                   ekg-agent-self-info-tag
                                   ekg-agent-org-user-task-tag)))))

(add-hook 'ekg-response-tag-filter-functions
          #'ekg-agent--response-inheritable-tag-p)

(add-to-list 'ekg-hidden-tags ekg-agent-self-info-tag)

(defcustom ekg-agent-daily-time "09:00"
  "Time of day to run the daily agent evaluation, in HH:MM format (24-hour).
For example, \"09:00\" for 9:00 AM, \"14:30\" for 2:30 PM.
Changes to this variable will take effect the next time you call
`ekg-agent-schedule-daily`."
  :type 'string
  :group 'ekg-agent)

(defcustom ekg-agent-log-buffer-name-format "*ekg agent log: %s*"
  "Name of the buffer used for logging ekg agent progress.

The string var will be filled in with the name of the buffer, so
this MUST have a %s in it."
  :type 'string
  :group 'ekg-agent)

(defcustom ekg-agent-log-window-side 'bottom
  "Side of the frame where the agent log window is displayed."
  :type '(choice (const :tag "Bottom" bottom)
                 (const :tag "Right" right)
                 (const :tag "Left" left)
                 (const :tag "Top" top))
  :group 'ekg-agent)

(defcustom ekg-agent-log-window-size 12
  "Size of the agent log window (lines for top/bottom, columns for left/right)."
  :type 'integer
  :group 'ekg-agent)

(defcustom ekg-agent-timeout-seconds -1
  "Maximum time in seconds for an agent run before it is stopped.

If non-positive, no timeout is applied."
  :type 'integer
  :group 'ekg-agent)

(defcustom ekg-agent-timeout-grace-seconds 60
  "Extra seconds allowed for the final state-saving turn after timeout.
When `ekg-agent-timeout-seconds' expires, the agent is given one final
turn to persist its state before being stopped; this controls the
deadline for that final turn."
  :type 'number
  :group 'ekg-agent)

(defcustom ekg-agent-max-iterations nil
  "Optional maximum number of LLM iterations per agent session.
When a positive integer, the session stops cleanly if the iteration
count exceeds this limit.  When nil, no iteration cap is applied."
  :type '(choice (const :tag "Unlimited" nil)
                 (integer :tag "Max iterations"))
  :group 'ekg-agent)

(defcustom ekg-agent-max-subagent-depth 2
  "Maximum nesting depth for `run_subagent' calls."
  :type 'integer
  :group 'ekg-agent)

(defcustom ekg-agent-display-result-behavior 'display
  "How `display_result_in_popup' displays result buffers.
`display' shows the buffer without stealing window or frame focus.
`notify' updates the buffer and logs its name without changing windows.
`pop' uses `pop-to-buffer', selecting the result window."
  :type '(choice (const :tag "Display without stealing focus" display)
                 (const :tag "Notify only (no window changes)" notify)
                 (const :tag "Pop to buffer (steals focus)" pop))
  :group 'ekg-agent)

(defcustom ekg-agent-ask-user-function nil
  "Optional custom handler for the `ask_user' tool.
When nil, questions are queued without interrupting the user and
answered via `ekg-agent-answer-question'.  When non-nil, this
must be a function of two arguments, (QUESTION CALLBACK), which
invokes CALLBACK with the user's response string."
  :type '(choice (const :tag "Built-in non-blocking queue" nil)
                 (function :tag "Custom handler function"))
  :group 'ekg-agent)

(defcustom ekg-agent-question-hook nil
  "Abnormal hook run when an agent queues a question for the user.
Each function is called with one argument, an
`ekg-agent-pending-question' struct."
  :type 'hook
  :group 'ekg-agent)

(defcustom ekg-agent-show-mode-line-status t
  "When non-nil, show pending agent question count in `global-mode-string'."
  :type 'boolean
  :group 'ekg-agent)

(defcustom ekg-agent-plan-research-timeout-seconds 600
  "Maximum time in seconds to spend researching one task plan.
When the limit is reached, planning is left as a child task instead of
continuing to retry research."
  :type '(choice (const :tag "No limit" nil)
                 (number :tag "Seconds"))
  :group 'ekg-agent)

(defcustom ekg-agent-plan-graph-timeout-seconds 240
  "Maximum time in seconds to wait for one task-graph LLM response.
When the limit is reached, the graph request is cancelled and planning
is left as a child task."
  :type '(choice (const :tag "No limit" nil)
                 (number :tag "Seconds"))
  :group 'ekg-agent)

(defcustom ekg-agent-plan-graph-retries 2
  "Maximum number of retries when a task-graph response is invalid.
The research summary is reused; research is never repeated just because
graph generation failed."
  :type 'integer
  :group 'ekg-agent)

(defcustom ekg-agent-planning-tag "agent/planning"
  "Tag marking a child task that holds the plan research checkpoint."
  :type 'string
  :group 'ekg-agent)

(defcustom ekg-agent-status-reminder-seconds 50
  "Maximum quiet time before the agent is reminded to summarize state.

When positive, each new LLM turn checks how long it has been since the
last explicit `summarize_state' call.  If this threshold has been
exceeded, the prompt is augmented with a reminder to summarize progress
before doing more work."
  :type 'number
  :group 'ekg-agent)

(defcustom ekg-agent-llm-max-retries 3
  "Maximum number of retries for transient LLM errors.
Transient errors include overloaded servers, rate limiting, and
temporary network failures.  Set to 0 to disable retries."
  :type 'integer
  :group 'ekg-agent)

(defcustom ekg-agent-llm-max-tokens nil
  "Maximum output tokens for agent LLM requests.
When nil, leave the provider default unchanged."
  :type '(choice (const :tag "Provider default" nil)
                 (integer :tag "Maximum output tokens"))
  :group 'ekg-agent)

(defcustom ekg-agent-llm-retry-base-delay 2
  "Base delay in seconds between LLM retry attempts.
The actual delay uses exponential backoff: base * 2^attempt."
  :type 'number
  :group 'ekg-agent)

(defcustom ekg-agent-run-command-timeout-seconds 15
  "Maximum seconds to wait for `run_command' before killing it.
Set to nil or a non-positive value to disable this timeout."
  :type '(choice (const :tag "No timeout" nil)
                 (number :tag "Seconds"))
  :group 'ekg-agent)

(defcustom ekg-agent-run-command-max-output-chars 4000
  "Maximum characters `run_command' returns directly.
When command output is larger, the full output is stored in a hidden
temporary buffer and the tool result includes that buffer name."
  :type 'integer
  :group 'ekg-agent)

(defcustom ekg-agent-tool-result-max-output-chars 12000
  "Maximum characters large read-like tools return directly.
When a supported tool result is larger, the full output is stored in a
hidden temporary buffer and the result includes that buffer name."
  :type 'integer
  :group 'ekg-agent)

(defcustom ekg-agent-read-buffer-max-lines 1000
  "Maximum number of buffer lines `read_buffer' returns directly.
When a requested buffer range contains more lines, `read_buffer'
returns only the first this many lines and reports that the output was
truncated.  Unlike character-bounded tools, it does not store the full
result in another buffer."
  :type 'integer
  :group 'ekg-agent)

(defcustom ekg-agent-ask-latest-note-preview-words 100
  "Maximum words per latest-note preview in `ekg-agent-ask' context."
  :type 'integer
  :group 'ekg-agent)

(defcustom ekg-agent-llm-name-log-buffer nil
  "Whether to ask the LLM for a better agent log buffer name.
When nil, `ekg-agent--prompt-id' uses a deterministic slug from the
user's prompt.  When non-nil, the agent starts with that slug and later
renames the log buffer from an async LLM request scheduled outside the
startup call stack.  This is nil by default because even async request
setup can briefly block Emacs."
  :type 'boolean
  :group 'ekg-agent)

(defcustom ekg-agent-code-command nil
  "Command to run for the coding tool and external org task execution.

This should be a shell-style command string (for example, \"claude -p
--dangerously-skip-permissions\").  The prompt is passed according to
`ekg-agent-code-command-prompt-method'; stdout will be returned.
Use a non-interactive command.  For Codex, for example:
\"codex exec --dangerously-bypass-approvals-and-sandbox
--skip-git-repo-check -\".
For Claude Code: \"claude --print --dangerously-skip-permissions\"."
  :type '(choice (const :tag "Unset" nil) string)
  :group 'ekg-agent)

(defcustom ekg-agent-code-command-prompt-method 'stdin
  "How `ekg-agent-code-command' receives the prompt.

When set to `stdin', send the prompt on standard input.  This is
the default because it avoids exposing prompt contents in process
listings.  When set to `argument', append the prompt as the final
command-line argument for tools that require that interface."
  :type '(choice (const :tag "Send prompt on standard input" stdin)
                 (const :tag "Append prompt as command argument" argument))
  :group 'ekg-agent)

(defcustom ekg-agent-org-execution-backend 'ekg-agent
  "Backend used by `ekg-agent-org-run-task' to execute org tasks.
`ekg-agent' uses the built-in agent and its configured LLM provider.
`code-command' runs `ekg-agent-code-command' with complete task instructions
and uses the EKG CLI tools through a running Emacs server."
  :type '(choice (const :tag "Built-in EKG agent" ekg-agent)
                 (const :tag "External coding command" code-command))
  :group 'ekg-agent)

(defcustom ekg-agent-plan-instructions
  "Create a plan for the following task.  The plan is a hierarchy of tasks.
Each parent can have children that can either be executed in parallel or
in sequence.

Each task must have a title, a clear description of what the task
involves, which will be read along with the parents (so no need to
restate things), and a goal: an end-state that should be achieved before
the task is done.

Each task runs in a fresh agent session that sees only the task
hierarchy, not the research conversation.  Make each task description
self-contained: name the specific files, functions, and interfaces to
modify, the existing codebase patterns to follow, what is out of scope
so sibling tasks do not overlap, and the concrete test or edge cases and
exact verification command to run.

Each task must be substantial.  Less tasks are better than more.  Create
tasks only when the work is significant and complex, and different than
other tasks.  There may be no tasks to create in some circumstances.
For example, updating the documentation is usually too simple to be its
own task, but instead should be part of the goals of another task.

Focus each task directly on the concrete deliverable or change to make.
Do not include meta-instructions, environment discovery, or preliminary
code-auditing steps (such as reading `AGENTS.md`, recording executables
or versions, or auditing existing code paths), as research has already
been performed and executing agents receive project instructions
automatically."
  "Instructions for planning.

Should not include information about adding tasks for users to do."
  :type 'string
  :group 'ekg-agent)

(defvar-local ekg-agent--prompt nil
  "The prompt for the agent section in the current buffer.")

(defvar-local ekg-agent-task-id nil
  "EKG task note ID associated with this execution or agent log buffer.")

(defvar-local ekg-agent--execution-process nil
  "External process belonging to this task execution buffer.")
(defvar-local ekg-agent--execution-status nil
  "Process state: running, finished, failed, or cancelled.")
(defvar-local ekg-agent--execution-start nil
  "Start time of this external task execution.")
(defvar-local ekg-agent--execution-end nil
  "End time of this external task execution, or nil while running.")
(defvar-local ekg-agent--execution-timer nil
  "Timer refreshing elapsed time in the execution header.")
(defvar-local ekg-agent--execution-db nil
  "Database connection associated with this task execution.")

(defvar-local ekg-agent--end-tools nil
  "The end tools for the current agent run in this buffer.")

(defvar-local ekg-agent--session-provider nil
  "LLM provider selected for the current agent run, or nil for the default.")

(defvar-local ekg-agent--running-p nil
  "Non-nil when the agent is actively running in this buffer.")

(defvar-local ekg-agent--cancelled-p nil
  "Non-nil when the user has requested cancellation of the agent.")

(defvar-local ekg-agent--current-request nil
  "The in-flight LLM request handle, for cancellation.")

(defvar-local ekg-agent--tool-processes nil
  "List of active tool subprocesses, for force cancellation.")

(defvar-local ekg-agent--tool-call-history nil
  "Completed tool calls in the current agent run, newest first.
Each entry is a plist with :name, :args, :result, :ok,
:duration-seconds, and :time.")

(defvar-local ekg-agent--turn-metrics nil
  "Per-turn LLM telemetry plists in the current agent run, newest first.")

(defvar-local ekg-agent--max-iterations nil
  "Effective maximum LLM iterations for the current agent session, or nil.")

(defvar-local ekg-agent--hidden-result-buffers nil
  "Hidden temporary result buffers created during the current agent run.")

(defvar-local ekg-agent--status-callback nil
  "The status callback for the current agent run.
Stored so that `ekg-agent-force-cancel' can invoke it.")

(defvar-local ekg-agent--last-error nil
  "Most recent agent error as a cons of its type and message.")

(defvar-local ekg-agent--current-activity nil
  "Short description of what the agent is currently doing.
Shown in the header line; updated by tool wrappers and the iterate loop.")

(defvar-local ekg-agent--last-status-update-time nil
  "Float time when the last explicit `summarize_state' call was logged.")

(defvar-local ekg-agent--last-status-reminder-time nil
  "Float time when the agent was last reminded to summarize state.")

(defvar-local ekg-agent--plan-progress-timers nil
  "Plan progress timers owned by this log buffer.")

(defvar-local ekg-agent--display-log-buffer nil
  "Buffer that receives this session's log output, or nil for itself.")

(defvar ekg-agent--current-session-buffer nil
  "Dynamically bound to the current nested agent session buffer.")

(defvar-local ekg-agent--origin-buffer nil
  "The buffer from which the agent was originally invoked.
Tool functions execute in this buffer so that `major-mode',
`default-directory', and other buffer-local state are correct.")

(defvar ekg-agent--task-directory nil
  "Working directory dynamically supplied when starting an Org task.
Tool wrappers capture this value for subsequent asynchronous calls.")

(defvar ekg-agent--current-log-buffer nil
  "Dynamically bound to the current agent log buffer.
Logging functions consult this variable instead of relying on
`current-buffer', so that logging always targets the log buffer
even when tool functions execute in the origin buffer.")

(defvar-local ekg-agent--subagent-depth 0
  "Nesting depth of this agent session (0 for top-level sessions).")

(cl-defstruct ekg-agent-pending-question
  "A queued question awaiting a user answer without blocking Emacs."
  id question callback session-buffer log-buffer time)

(defvar ekg-agent--pending-questions nil
  "FIFO list of `ekg-agent-pending-question' items awaiting user answers.")

(defvar ekg-agent--next-question-id 0
  "Monotonic counter for `ekg-agent-pending-question' IDs.")

(defvar ekg-agent--daily-timer nil
  "Timer object for the daily agent evaluation.")

(defun ekg-agent--mode-line-indicator ()
  "Return a compact mode-line string when agent questions are pending."
  (when (and ekg-agent-show-mode-line-status
             ekg-agent--pending-questions)
    (let ((count (length ekg-agent--pending-questions)))
      (propertize
       (format " [EKG:?%d]" count)
       'face 'warning
       'help-echo (format "%d ekg-agent question%s pending; run M-x ekg-agent-answer-question"
                          count (if (= count 1) "" "s"))))))

(defvar ekg-agent--mode-line-entry
  '(:eval (ekg-agent--mode-line-indicator))
  "Entry added to `global-mode-string' for pending agent questions.")
(put 'ekg-agent--mode-line-entry 'risky-local-variable t)
(add-to-list 'global-mode-string 'ekg-agent--mode-line-entry t)

(defface ekg-agent-log-timestamp
  '((t :inherit shadow))
  "Face for timestamps in agent log."
  :group 'ekg-agent)

(defface ekg-agent-log-started
  '((((background light))
     :background "#fff3cd" :foreground "#664d03" :weight bold
     :box (:line-width (-1 . -1)))
    (((background dark))
     :background "#664d03" :foreground "#fff3cd" :weight bold
     :box (:line-width (-1 . -1)))
    (t :inherit warning :weight bold :box (:line-width (-1 . -1))))
  "Face for STARTED status in agent log tool lines."
  :group 'ekg-agent)

(defface ekg-agent-log-done
  '((((background light))
     :background "#d1e7dd" :foreground "#0a3622" :weight bold
     :box (:line-width (-1 . -1)))
    (((background dark))
     :background "#0a3622" :foreground "#d1e7dd" :weight bold
     :box (:line-width (-1 . -1)))
    (t :inherit success :weight bold :box (:line-width (-1 . -1))))
  "Face for DONE status in agent log tool lines."
  :group 'ekg-agent)

(defface ekg-agent-log-tool-name
  '((t :weight bold))
  "Face for tool names in agent log."
  :group 'ekg-agent)

(defface ekg-agent-log-header-running
  '((t :inherit warning :inverse-video t :weight bold))
  "Face for agent log header line when the agent is running."
  :group 'ekg-agent)

(defface ekg-agent-log-header-finished
  '((t :inherit success :inverse-video t :weight bold))
  "Face for agent log header line when the agent has finished."
  :group 'ekg-agent)

(defun ekg-agent--pending-question-for-buffer (&optional buf)
  "Return the oldest pending question associated with BUF (default current)."
  (let ((target (or buf (current-buffer))))
    (cl-find-if (lambda (q)
                  (or (eq (ekg-agent-pending-question-session-buffer q) target)
                      (eq (ekg-agent-pending-question-log-buffer q) target)))
                ekg-agent--pending-questions)))

(defun ekg-agent--format-header-line ()
  "Return the formatted header line string for the agent log buffer."
  (let* ((running ekg-agent--running-p)
         (pending (and running (ekg-agent--pending-question-for-buffer)))
         (text (cond
                ((not running) " ✓ Agent Finished")
                (pending
                 (format " ? Answer needed (C-c C-a): %s"
                         (truncate-string-to-width
                          (replace-regexp-in-string
                           "[\r\n]+" " "
                           (ekg-agent-pending-question-question pending))
                          60 nil nil "…")))
                (ekg-agent--current-activity
                 (format " ⟳ %s" ekg-agent--current-activity))
                (t " ⟳ Agent Running")))
         (face (if running 'ekg-agent-log-header-running
                 'ekg-agent-log-header-finished))
         (width (max (length text) (window-width))))
    (propertize (concat text (make-string (- width (length text)) ?\s))
                'face face)))

(defun ekg-agent--tool-process-owner (&optional session-buf)
  "Return the buffer whose `ekg-agent--tool-processes' should track work.
Prefer SESSION-BUF when live, then the dynamic session/log buffers."
  (or (and session-buf (buffer-live-p session-buf) session-buf)
      (and ekg-agent--current-session-buffer
           (buffer-live-p ekg-agent--current-session-buffer)
           ekg-agent--current-session-buffer)
      (and ekg-agent--current-log-buffer
           (buffer-live-p ekg-agent--current-log-buffer)
           ekg-agent--current-log-buffer)
      (current-buffer)))

(defun ekg-agent--register-tool-process (item &optional session-buf)
  "Register async tool handle ITEM on SESSION-BUF for cancellation."
  (when-let* ((owner (ekg-agent--tool-process-owner session-buf)))
    (when (buffer-live-p owner)
      (with-current-buffer owner
        (cl-pushnew item ekg-agent--tool-processes :test #'eq))))
  item)

(defun ekg-agent--unregister-tool-process (item &optional session-buf)
  "Remove async tool handle ITEM from SESSION-BUF."
  (when-let* ((owner (ekg-agent--tool-process-owner session-buf)))
    (when (buffer-live-p owner)
      (with-current-buffer owner
        (setq ekg-agent--tool-processes
              (delq item ekg-agent--tool-processes))))))

(defun ekg-agent--cancel-pending-questions (buf &optional answer-error)
  "Remove pending questions belonging to BUF.
When ANSWER-ERROR is a string, invoke each removed question's callback
with ANSWER-ERROR so the waiting session can unwind cleanly."
  (let (removed kept)
    (dolist (q ekg-agent--pending-questions)
      (if (or (eq (ekg-agent-pending-question-session-buffer q) buf)
              (eq (ekg-agent-pending-question-log-buffer q) buf))
          (push q removed)
        (push q kept)))
    (when removed
      (setq ekg-agent--pending-questions (nreverse kept))
      (force-mode-line-update t)
      (when (stringp answer-error)
        (dolist (q (nreverse removed))
          (ignore-errors
            (funcall (ekg-agent-pending-question-callback q) answer-error)))))))

(defun ekg-agent--on-session-buffer-kill ()
  "Clean up pending questions if an agent session buffer is killed."
  (ekg-agent--cancel-pending-questions (current-buffer)))

(defun ekg-agent--hidden-result-buffer-name (label)
  "Return a unique hidden result buffer name for LABEL."
  (generate-new-buffer-name
   (format " *ekg-agent-result:%s*"
           (replace-regexp-in-string
            "[^[:alnum:]_.-]+" "-"
            (or label "tool-output")))))

(defun ekg-agent--store-hidden-result-buffer (log-buf label content)
  "Store CONTENT under LABEL in a hidden buffer tracked by LOG-BUF.
Return the hidden buffer name."
  (let* ((name (ekg-agent--hidden-result-buffer-name label))
         (buf (get-buffer-create name)))
    (with-current-buffer buf
      (erase-buffer)
      (insert content)
      (setq buffer-read-only t))
    (when (and log-buf (buffer-live-p log-buf))
      (with-current-buffer log-buf
        (cl-pushnew name ekg-agent--hidden-result-buffers :test #'string=)))
    name))

(defun ekg-agent--bounded-tool-result (log-buf label result max-chars)
  "Return bounded RESULT for LABEL, spilling large output for LOG-BUF."
  (if (and (stringp result)
           (integerp max-chars)
           (> max-chars 0)
           (> (length result) max-chars)
           log-buf
           (buffer-live-p log-buf))
      (let ((buffer-name
             (ekg-agent--store-hidden-result-buffer log-buf label result)))
        (format
         "%s\n\n[%s output truncated at %d of %d characters. Full output is available in hidden buffer `%s` during this agent run. Use `read_buffer` with that buffer name and a range to inspect it. This hidden buffer will be deleted when the agent run ends.]"
         (substring result 0 max-chars)
         label
         max-chars
         (length result)
         buffer-name))
    result))

(defun ekg-agent--cleanup-hidden-result-buffers (log-buf)
  "Delete hidden result buffers tracked by LOG-BUF.
Return the names of buffers that were deleted."
  (when (and log-buf (buffer-live-p log-buf))
    (with-current-buffer log-buf
      (let (deleted)
        (dolist (name ekg-agent--hidden-result-buffers)
          (let ((buf (get-buffer name)))
            (when buf
              (kill-buffer buf)
              (push name deleted))))
        (setq ekg-agent--hidden-result-buffers nil)
        (nreverse deleted)))))

(defun ekg-agent--status-with-hidden-buffer-cleanup (status)
  "Return STATUS annotated with hidden result buffers deleted now."
  (let* ((log-buf (or ekg-agent--current-log-buffer
                      (and (boundp 'ekg-agent--running-p)
                           (current-buffer))))
         (deleted (ekg-agent--cleanup-hidden-result-buffers log-buf)))
    (if (and deleted (stringp status))
        (format
         "%s\n\nDeleted hidden result buffers: %s. Regenerate the tool output if you continue and need it again."
         status
         (string-join deleted ", "))
      status)))

(defun ekg-agent--provider ()
  "Return the provider for the LLM.

If there is a list of providers, find the first one that has tool
calling, or if none have tool calling, just return the first provider."
  (if (listp ekg-llm-provider)
      (or (car (seq-filter (lambda (provider) (member 'tool-use (llm-capabilities provider)))
                           ekg-llm-provider))
          (car ekg-llm-provider))
    ekg-llm-provider))

(defun ekg-agent--read-provider-for-prefix (arg)
  "Read an LLM provider when ARG is non-nil and several are configured.
Return nil when ARG is nil or `ekg-llm-provider' does not contain
more than one provider."
  (when (and arg (consp (cdr-safe ekg-llm-provider)))
    (let ((provider-alist (mapcar (lambda (provider)
                                    (cons (llm-name provider)
                                          provider))
                                  ekg-llm-provider)))
      (assoc-default (completing-read "Provider: "
                                      provider-alist
                                      nil t)
                     provider-alist))))

(defun ekg-agent--transient-error-p (err-string)
  "Return non-nil if ERR-STRING indicates a transient LLM error.
Transient errors are those likely to succeed on retry, such as
overloaded servers, rate limits, and temporary network failures."
  (and (stringp err-string)
       (let ((lower (downcase err-string)))
         (or (string-match-p "overloaded" lower)
             (string-match-p "rate.limit" lower)
             (string-match-p "too many requests" lower)
             (string-match-p "timed? out" lower)
             (string-match-p "timeout" lower)
             (string-match-p "429" lower)
             (string-match-p "529" lower)
             (string-match-p "503" lower)
             (string-match-p "server.*error" lower)
             (string-match-p "temporarily unavailable" lower)
             (string-match-p "failure in receiving network data" lower)
             (string-match-p "connection reset" lower)
             (string-match-p "connection refused" lower)
             (string-match-p "recv failure" lower)
             (string-match-p "curl error code 56" lower)
             (string-match-p "curl error code 52" lower)
             (string-match-p "could not resolve host" lower)))))

(defun ekg-agent--llm-chat-async-with-retry (provider prompt on-success on-error
                                                      multi-output log-buf)
  "Call `llm-chat-async' with automatic retry on transient errors.
PROVIDER, PROMPT, ON-SUCCESS, ON-ERROR, and MULTI-OUTPUT are as
for `llm-chat-async'.  LOG-BUF is the agent log buffer, used for
logging retries and checking cancellation.  Returns the request
handle from the current attempt."
  (let ((attempt 0)
        (max-retries ekg-agent-llm-max-retries)
        (base-delay ekg-agent-llm-retry-base-delay))
    (cl-labels
        ((try ()
           (llm-chat-async
            provider prompt on-success
            (lambda (type err)
              (if (and (< attempt max-retries)
                       (ekg-agent--transient-error-p (format "%s" err))
                       (buffer-live-p log-buf)
                       (not (buffer-local-value
                             'ekg-agent--cancelled-p log-buf)))
                  (let* ((delay (* base-delay (expt 2 attempt)))
                         (ekg-agent--current-log-buffer
                          (ekg-agent--log-target-buffer log-buf)))
                    (cl-incf attempt)
                    (ekg-agent--log
                     "Transient error (attempt %d/%d): %s — retrying in %ds…"
                     attempt (1+ max-retries) err delay)
                    (run-at-time delay nil
                                 (lambda ()
                                   (when (and (buffer-live-p log-buf)
                                              (not (buffer-local-value
                                                    'ekg-agent--cancelled-p
                                                    log-buf)))
                                     (let ((req (try)))
                                       (when (buffer-live-p log-buf)
                                         (with-current-buffer log-buf
                                           (setq ekg-agent--current-request
                                                 req))))))))
                (funcall on-error type err)))
            multi-output)))
      (try))))

(defmacro ekg-agent--with-error-as-text (&rest body)
  "Execute BODY, returning any error as a descriptive string.
If BODY signals an error, return \"Error: MESSAGE\" instead of
propagating the signal.  This is used in tool functions so that
the LLM sees the error and can react, rather than aborting the
tool call."
  (declare (indent 0) (debug t))
  `(condition-case err
       (progn ,@body)
     (error (format "Error: %s" (error-message-string err)))))

(defconst ekg-agent-tool-all-tags
  (make-llm-tool :function (lambda (&optional tags num)
                             (ekg-agent--with-error-as-text
                               (let* ((ekg-llm-note-numwords 500)
                                      (tag-list (append tags nil))
                                      (notes (ekg-agent--get-notes
                                              :tags (or tag-list nil)
                                              :latest (null tag-list)
                                              :num (or num 10))))
                                 (if notes
                                     (mapconcat #'ekg-llm-note-to-text notes "\n\n")
                                   "No notes found."))))
                 :name "get_notes_with_all_tags"
                 :description "Retrieve notes that have all the specified tags.  Results are returned newest first."
                 :args '((:name "tags" :type array :items (:type string) :description "List of tags to filter notes by.  Each tag may have spaces or non-alphanumeric characters.  May be omitted or empty to retrieve the latest notes." :optional t)
                         (:name "num" :type integer :description "Maximum number of notes to retrieve.  Defaults to 10." :optional t))))

(defconst ekg-agent-tool-any-tags
  (make-llm-tool :function (lambda (&optional tags num)
                             (ekg-agent--with-error-as-text
                               (let* ((ekg-llm-note-numwords 500)
                                      (tag-list (append tags nil))
                                      (notes (ekg-agent--get-notes
                                              :any-tags (or tag-list nil)
                                              :latest (null tag-list)
                                              :num (or num 10))))
                                 (if notes
                                     (mapconcat #'ekg-llm-note-to-text notes "\n\n")
                                   "No notes found."))))
                 :name "get_notes_with_any_tags"
                 :description "Retrieve notes that have any of the specified tags.  Results are returned newest first."
                 :args '((:name "tags" :type array :items (:type string) :description "List of tags to filter notes by.  Each tag may have spaces or non-alphanumeric characters.  May be omitted or empty to retrieve the latest notes." :optional t)
                         (:name "num" :type integer :description "Maximum number of notes to retrieve.  Defaults to 10." :optional t))))

(defconst ekg-agent-tool-get-note-by-id
  (make-llm-tool :function (lambda (id)
                             (ekg-agent--with-error-as-text
                               (let ((notes (ekg-agent--get-notes :note-id id)))
                                 (if notes
                                     (ekg-llm-note-to-text (car notes))
                                   (error "Note with ID %s not found" id)))))
                 :name "get_note_by_id"
                 :description "Retrieve a note by its unique identifier, such as a concrete note ID or file:<absolute-path>. This lookup is for identifiers, not tags."
                 :args '((:name "id" :type string :description "The unique identifier of the note."))))

(defun ekg-agent--search-notes-local (query num)
  "Search active EKG notes locally for QUERY using FTS and substring fallback.
Return up to NUM active `ekg-note' structs, including `agent/self-info' notes."
  (ekg-connect)
  (let* ((ekg-hidden-tags (remove ekg-agent-self-info-tag ekg-hidden-tags))
         (seen (make-hash-table :test #'equal))
         results)
    (cl-flet ((add-note (note)
                (when (and note
                           (ekg-note-active-p note)
                           (not (gethash (ekg-note-id note) seen))
                           (< (length results) num))
                  (puthash (ekg-note-id note) t seen)
                  (push note results))))
      (dolist (id (condition-case nil
                      (triples-fts-query-subject
                       ekg-db query ekg-query-pred-abbrevs)
                    (error nil)))
        (add-note (ekg-get-note-with-id id)))
      (when (and (< (length results) num)
                 (fboundp 'ekg--search-notes))
        (dolist (note (condition-case nil
                          (ekg--search-notes query)
                        (error nil)))
          (add-note note))))
    (nreverse results)))

(defun ekg-agent--rrf-merge (ranked-lists num &optional k)
  "Fuse RANKED-LISTS of `ekg-note' objects using Reciprocal Rank Fusion.
Return up to NUM distinct notes ordered by fused score.  K defaults to 60."
  (let ((k (or k 60))
        (scores (make-hash-table :test #'equal))
        (notes-by-id (make-hash-table :test #'equal)))
    (dolist (lst ranked-lists)
      (cl-loop for note in lst
               for rank from 1
               for id = (ekg-note-id note)
               do (puthash id note notes-by-id)
                  (puthash id (+ (gethash id scores 0.0)
                                 (/ 1.0 (+ k rank)))
                           scores)))
    (let (pairs)
      (maphash (lambda (id score)
                 (push (cons score (gethash id notes-by-id)) pairs))
               scores)
      (mapcar #'cdr
              (seq-take (sort pairs (lambda (a b) (> (car a) (car b))))
                        num)))))

(defun ekg-agent--format-search-notes-result (notes log-buf)
  "Format NOTES from `search_notes', bounding large output for LOG-BUF."
  (if notes
      (let* ((ekg-llm-note-numwords 500)
             (text (mapconcat #'ekg-llm-note-to-text notes "\n\n")))
        (ekg-agent--bounded-tool-result
         log-buf "search_notes" text ekg-agent-tool-result-max-output-chars))
    "No notes found matching that search."))

(defun ekg-agent--search-notes-async (callback query &optional num)
  "Search notes asynchronously for QUERY and pass results to CALLBACK.
Combines local full-text search with asynchronous semantic search when
`ekg-embedding-provider' is configured, without blocking Emacs."
  (let* ((limit (if (and (integerp num) (> num 0)) num 10))
         (session-buf (ekg-agent--tool-process-owner))
         (log-buf ekg-agent--current-log-buffer)
         (local-notes (condition-case nil
                          (ekg-agent--search-notes-local query (* 2 limit))
                        (error nil))))
    (if (not ekg-embedding-provider)
        (funcall callback
                 (ekg-agent--format-search-notes-result
                  (seq-take local-notes limit) log-buf))
      (let (req done)
        (condition-case err
            (progn
              (setq req
                    (llm-embedding-async
                     ekg-embedding-provider
                     query
                     (lambda (embedding)
                       (setq done t)
                       (when req
                         (ekg-agent--unregister-tool-process req session-buf))
                       (let* ((ekg-hidden-tags
                               (remove ekg-agent-self-info-tag ekg-hidden-tags))
                              (semantic-notes
                               (condition-case nil
                                   (progn
                                     (ekg-connect)
                                     (seq-filter
                                      #'ekg-note-active-p
                                      (delq nil
                                            (mapcar
                                             #'ekg-get-note-with-id
                                             (ekg-embedding-n-most-similar-notes
                                              embedding (* 2 limit))))))
                                 (error nil)))
                              (merged (ekg-agent--rrf-merge
                                       (list local-notes semantic-notes)
                                       limit)))
                         (funcall callback
                                  (ekg-agent--format-search-notes-result
                                   merged log-buf))))
                     (lambda (_type _msg)
                       (setq done t)
                       (when req
                         (ekg-agent--unregister-tool-process req session-buf))
                       (funcall callback
                                (ekg-agent--format-search-notes-result
                                 (seq-take local-notes limit) log-buf)))))
              (when (and req (not done))
                (ekg-agent--register-tool-process req session-buf)))
          (error
           (if local-notes
               (funcall callback
                        (ekg-agent--format-search-notes-result
                         (seq-take local-notes limit) log-buf))
             (funcall callback
                      (format "Error: %s" (error-message-string err))))))))))

(defconst ekg-agent-tool-search-notes
  (make-llm-tool
   :function #'ekg-agent--search-notes-async
   :name "search_notes"
   :description "Search notes by a query string using hybrid full-text and (when configured) semantic similarity search."
   :args '((:name "query" :type string :description "The search query string.")
           (:name "num" :type integer :description "Maximum number of notes to retrieve.  Defaults to 10." :optional t))
   :async t))

(defun ekg-agent--queue-question (callback question)
  "Queue QUESTION for the user without stealing focus or the minibuffer.
Invoke CALLBACK asynchronously once answered via
`ekg-agent-answer-question'."
  (let* ((session-buf (ekg-agent--tool-process-owner))
         (log-buf (or ekg-agent--current-log-buffer
                      (ekg-agent--log-target-buffer session-buf)))
         (q (make-ekg-agent-pending-question
             :id (cl-incf ekg-agent--next-question-id)
             :question question
             :callback callback
             :session-buffer session-buf
             :log-buffer log-buf
             :time (float-time))))
    (setq ekg-agent--pending-questions
          (append ekg-agent--pending-questions (list q)))
    (when (and log-buf (buffer-live-p log-buf))
      (let ((ekg-agent--current-log-buffer log-buf))
        (with-current-buffer log-buf
          (setq ekg-agent--current-activity "Waiting for answer (C-c C-a)"))
        (ekg-agent--log
         "Question for user (answer with C-c C-a or M-x ekg-agent-answer-question): %s"
         question)))
    (force-mode-line-update t)
    (run-hook-with-args 'ekg-agent-question-hook q)))

(defun ekg-agent--ask-user (callback question)
  "Ask the user QUESTION asynchronously and pass their reply to CALLBACK."
  (condition-case err
      (if ekg-agent-ask-user-function
          (funcall ekg-agent-ask-user-function question callback)
        (ekg-agent--queue-question callback question))
    (error
     (funcall callback (format "Error: %s" (error-message-string err))))))

;;;###autoload
(defun ekg-agent-answer-question ()
  "Answer a pending question queued by a running `ekg-agent' session."
  (interactive)
  (unless ekg-agent--pending-questions
    (user-error "No pending ekg-agent questions"))
  (let* ((buf-q (ekg-agent--pending-question-for-buffer (current-buffer)))
         (q (cond
             (buf-q buf-q)
             ((= (length ekg-agent--pending-questions) 1)
              (car ekg-agent--pending-questions))
             (t
              (let* ((choices
                      (mapcar
                       (lambda (item)
                         (let ((bname (if (and (ekg-agent-pending-question-log-buffer item)
                                               (buffer-live-p
                                                (ekg-agent-pending-question-log-buffer item)))
                                          (buffer-name
                                           (ekg-agent-pending-question-log-buffer item))
                                        "ekg-agent")))
                           (cons (format "#%d [%s]: %s"
                                         (ekg-agent-pending-question-id item)
                                         bname
                                         (truncate-string-to-width
                                          (replace-regexp-in-string
                                           "[\r\n]+" " "
                                           (ekg-agent-pending-question-question item))
                                          70 nil nil "…"))
                                 item)))
                       ekg-agent--pending-questions))
                     (picked (completing-read "Answer agent question: " choices nil t)))
                (cdr (assoc picked choices))))))
         (answer (read-string
                  (format "Question from ekg-agent: %s\nResponse: "
                          (ekg-agent-pending-question-question q)))))
    (if (not (memq q ekg-agent--pending-questions))
        (message "That agent question was already cancelled or expired.")
      (setq ekg-agent--pending-questions
            (delq q ekg-agent--pending-questions))
      (let ((log-buf (ekg-agent-pending-question-log-buffer q)))
        (when (and log-buf (buffer-live-p log-buf))
          (let ((ekg-agent--current-log-buffer log-buf))
            (with-current-buffer log-buf
              (setq ekg-agent--current-activity nil))
            (ekg-agent--log "User answered: %s" answer))))
      (force-mode-line-update t)
      (funcall (ekg-agent-pending-question-callback q) answer))))

(defconst ekg-agent-tool-ask-user
  (make-llm-tool :function #'ekg-agent--ask-user
                 :name "ask_user"
                 :description "Ask the user a question and wait asynchronously for their response."
                 :args '((:name "question" :type string :description "The question to ask the user."))
                 :async t))

(defconst ekg-agent-tool-list-tags
  (make-llm-tool :function (lambda (&optional regex-filter)
                             (ekg-agent--with-error-as-text
                               (let* ((tags (ekg-tags))
                                      (filtered (if regex-filter
                                                    (seq-filter (lambda (tag)
                                                                  (string-match-p regex-filter tag))
                                                                tags)
                                                  tags)))
                                 (if filtered
                                     (mapconcat #'identity filtered "\n")
                                   "No tags found."))))
                 :name "list_all_tags"
                 :description "List all existing tags in the ekg database."
                 :args '((:name "regex_filter" :type string :description "Optional regex to filter the tags by" :optional t))))

(defun ekg-agent--get-note-with-id (id)
  "Retrieve the active note with ID, handling different ID types.

This tries a few different things, since ekg ids can be of various
types, but we'll often get strings from the LLM."
  (let* ((ekg-hidden-tags (seq-difference ekg-hidden-tags
                                          (list ekg-agent-self-info-tag
                                                ekg-org-task-tag)))
         (note (or (ekg-get-note-with-id id)
                   (when (and (stringp id) (string-match-p "\\`[0-9]+\\'" id))
                     (let ((int-id (string-to-number id)))
                       (when (> int-id 0)
                         (ekg-get-note-with-id int-id))))
                   (when (stringp id)
                     (ekg-get-note-with-id (intern id))))))
    (when (and note (ekg-note-active-p note))
      note)))

(defconst ekg-agent-tool-append-to-note
  (make-llm-tool :function (lambda (id content)
                             (ekg-agent--with-error-as-text
                               (let ((note (ekg-agent--get-note-with-id id)))
                                 (unless note
                                   (error "Note with ID %s not found" id))
                                 (let ((new-text (concat (ekg-note-text note)
                                                         "\n" content)))
                                   (setf (ekg-note-text note) new-text)
                                   (ekg-save-note note)
                                   (format "Appended content to note ID %s" id)))))
                 :name "append_to_note"
                 :description "Append content to an existing note by its ID."
                 :args '((:name "id" :type string :description "The unique identifier of the note.")
                         (:name "content" :type string :description "The content to append to the note."))))

(defconst ekg-agent-tool-replace-note
  (make-llm-tool :function (lambda (id content)
                             (ekg-agent--with-error-as-text
                               (let ((note (ekg-agent--get-note-with-id id)))
                                 (unless note
                                   (error "Note with ID %s not found" id))
                                 (progn
                                   (setf (ekg-note-text note) content)
                                   (ekg-save-note note)
                                   (format "Replaced content of note ID %s" id)))))
                 :name "replace_note"
                 :description "Replace the content of an existing note by its ID."
                 :args '((:name "id" :type string :description "The unique identifier of the note.")
                         (:name "content" :type string :description "The new content for the note."))))

(defun ekg-agent--org-todo-keyword-name (keyword)
  "Return the bare Org TODO keyword name from KEYWORD.
This strips fast-selection and logging specs such as \"TODO(t)\"
or \"WAIT(w@/!)\"."
  (when (and (stringp keyword)
             (not (string= keyword "|"))
             (string-match "\\`\\([^[:space:]()]+\\)" keyword))
    (match-string 1 keyword)))

(defun ekg-agent--org-todo-keywords ()
  "Return bare TODO keyword names from `org-todo-keywords'."
  (let (keywords)
    (dolist (entry org-todo-keywords)
      (cond
       ((stringp entry)
        (when-let* ((keyword (ekg-agent--org-todo-keyword-name entry)))
          (push keyword keywords)))
       ((consp entry)
        (dolist (item (cdr entry))
          (when-let* ((keyword (ekg-agent--org-todo-keyword-name item)))
            (push keyword keywords))))))
    (delete-dups (nreverse keywords))))

(defun ekg-agent--org-default-todo-keyword ()
  "Return the default TODO keyword for new org task items."
  (or (car (ekg-agent--org-todo-keywords))
      "TODO"))

(defun ekg-agent--org-todo-keyword-regexp ()
  "Return a regexp matching any configured Org TODO keyword."
  (when-let* ((keywords (ekg-agent--org-todo-keywords)))
    (regexp-opt keywords)))

(defconst ekg-agent-tool-create-note
  (make-llm-tool :function (lambda (tags content mode)
                             (ekg-agent--with-error-as-text
                               (unless (member mode '("org-mode" "markdown-mode" "text-mode"))
                                 (error "Unsupported mode: %s" mode))
                               ;; Use ekg-agent-add-note for consistency (includes auto-tags)
                               (format "Created note with ID %s"
                                       (ekg-agent-add-note
                                        content (append tags nil) mode))))
                 :name "create_note"
                 :description "Create a new note with specified tags and content."
                 :args `((:name "tags" :type array :items (:type string)
                                :description "List of tags to assign to the new note.  The tags should preferably be preexisting tags, but new tags can be created as well.")
                         (:name "content"
                                :type string
                                :description "The content of the new note.  This must be written in the format specified by the 'mode' parameter.  Do not include the tags in the content; they will be added automatically.")
                         (:name "mode" :type string :enum ["markdown-mode" "org-mode" "text-mode"]
                                :description
                                ,(concat "The emacs mode of the note content (e.g., 'org-mode', 'markdown-mode', 'text-mode'). "
                                         "Prefer org-mode to markdown-mode, and either to text-mode.  Use existing notes as "
                                         "a guide to what the user prefers.")))))

(defconst ekg-agent-tool-end
  (make-llm-tool :function (lambda () 'done)
                 :name "end"
                 :description "End the session."
                 :args '()))

(defconst ekg-agent-tool-subagent-end
  (make-llm-tool :function #'identity
                 :name "subagent_end"
                 :description "Indicate that a sub-agent has completed its task and is returning control to the parent agent.  The return value will be passed back to the parent agent as the result of the sub-agent's `run_subagent` call."
                 :args '((:name "result" :type string :description "The result to return to the parent agent."))))

(defun ekg-agent--apply-markdown-font-lock ()
  "Apply `markdown-mode' font-lock rules to the current buffer if available.
Does not enable `markdown-mode' itself, so `markdown-mode-map' keybindings
and hooks are never activated."
  (when (featurep 'markdown-mode)
    (when (fboundp 'markdown-syntax-propertize)
      (setq-local syntax-propertize-function #'markdown-syntax-propertize))
    (when (fboundp 'markdown-syntax-propertize-extend-region)
      (add-hook 'syntax-propertize-extend-region-functions
                #'markdown-syntax-propertize-extend-region nil t))
    (when (boundp 'markdown-mode-font-lock-keywords)
      (setq-local font-lock-defaults
                  `(markdown-mode-font-lock-keywords
                    nil nil nil nil
                    (font-lock-multiline . t)
                    ,@(when (fboundp 'markdown-syntactic-face)
                        '((font-lock-syntactic-face-function
                           . markdown-syntactic-face))))))))

(defun ekg-agent--result-buffer-name ()
  "Return a result buffer name scoped to the current agent session when active."
  (let ((log-buf ekg-agent--current-log-buffer))
    (if (and log-buf (buffer-live-p log-buf))
        (let ((name (buffer-name log-buf)))
          (cond
           ((string-match "\\`\\*ekg agent log: \\(.*\\)\\*\\'" name)
            (format "*ekg agent result: %s*" (match-string 1 name)))
           ((string-match "\\`\\*ekg task \\([^:]+\\): \\(.*\\)\\*\\'" name)
            (format "*ekg agent result (task %s): %s*"
                    (match-string 1 name) (match-string 2 name)))
           (t "*ekg agent result*")))
      "*ekg agent result*")))

(defun ekg-agent--popup-result-in-buffer (result)
  "Display RESULT in a buffer according to `ekg-agent-display-result-behavior'."
  (ekg-agent--with-error-as-text
    (let ((buf (get-buffer-create (ekg-agent--result-buffer-name))))
      (with-current-buffer buf
        (special-mode)
        (ekg-agent--apply-markdown-font-lock)
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert result))
        (goto-char (point-min)))
      (pcase ekg-agent-display-result-behavior
        ('pop (pop-to-buffer buf))
        ('notify
         (ekg-agent--log "Result ready in buffer %s" (buffer-name buf)))
        (_
         (display-buffer
          buf
          '((display-buffer-reuse-window display-buffer-pop-up-window)
            (inhibit-switch-frame . t)))))
      (format "Result displayed in buffer %s" (buffer-name buf)))))

(defconst ekg-agent-tool-popup-result
  (make-llm-tool :function #'ekg-agent--popup-result-in-buffer
                 :name "display_result_in_popup"
                 :description "Display a user-visible result in a popup buffer."
                 :args '((:name "result" :type string :description "The result to display."))))

(defun ekg-agent--start-code-process (prompt output-buffer sentinel)
  "Send PROMPT to the coding command, streaming into OUTPUT-BUFFER.
Use SENTINEL for process status changes and return the process."
  (unless (and (stringp ekg-agent-code-command)
               (string-match-p "\\S-" ekg-agent-code-command))
    (error "Ekg-agent-code-command is not configured"))
  (let* ((args (split-string-and-unquote ekg-agent-code-command))
         (command (if (eq ekg-agent-code-command-prompt-method 'argument)
                      (append args (list prompt))
                    args))
         (proc (make-process
                :name "ekg-agent-code" :buffer output-buffer
                :connection-type 'pipe :noquery t :command command
                :filter
                (lambda (process text)
                  (let ((buffer (process-buffer process)))
                    (when (buffer-live-p buffer)
                      (with-current-buffer buffer
                        (let ((inhibit-read-only t)
                              (follow (= (point) (point-max))))
                          (save-excursion
                            (goto-char (point-max))
                            (insert text))
                          (when follow (goto-char (point-max))))))))
                :sentinel sentinel)))
    (let ((owner (ekg-agent--tool-process-owner)))
      (ekg-agent--register-tool-process proc owner)
      (condition-case err
          (progn
            (when (eq ekg-agent-code-command-prompt-method 'stdin)
              (process-send-string proc prompt))
            (process-send-eof proc)
            proc)
        (error
         ;; No handle reaches the caller if prompt delivery fails.  Stop the
         ;; child here and let the caller report the startup error once.
         (set-process-sentinel proc #'ignore)
         (when (process-live-p proc) (delete-process proc))
         (ekg-agent--unregister-tool-process proc owner)
         (signal (car err) (cdr err)))))))

(defun ekg-agent--run-code (callback prompt)
  "Run the configured `ekg-agent-code-command' asynchronously with PROMPT.
CALLBACK is called with the result string when the process finishes."
  (let ((output-buf (generate-new-buffer " *ekg-agent-code*" t))
        (owner (ekg-agent--tool-process-owner))
        (completed nil))
    (condition-case err
        (ekg-agent--start-code-process
         prompt output-buf
         (lambda (process _event)
           (when (and (not completed)
                      (memq (process-status process) '(exit signal)))
             (setq completed t)
             (ekg-agent--unregister-tool-process process owner)
             (let* ((exit-code (process-exit-status process))
                    (output (with-current-buffer (process-buffer process)
                              (buffer-string))))
               (kill-buffer (process-buffer process))
               (funcall callback
                        (if (zerop exit-code)
                            (string-trim-right output)
                          (format "Error: Command failed (%d): %s"
                                  exit-code
                                  (string-trim-right output))))))))
      (error
       (when (buffer-live-p output-buf) (kill-buffer output-buf))
       (unless completed
         (setq completed t)
         (funcall callback (format "Error: %s" (error-message-string err))))))))

(defconst ekg-agent-tool-run-elisp
  (make-llm-tool :function (lambda (callback elisp return)
                             (condition-case err
                                 (let* ((output-buf (generate-new-buffer " *ekg-agent-elisp*" t))
                                        (eval-expr
                                         (prin1-to-string
                                          `(princ
                                            (let* (e
                                                   (result
                                                    (condition-case err
                                                        (let ((inhibit-interaction t))
                                                          (eval (read ,elisp)))
                                                      (error (setq e (format "%S" err))))))
                                              (or e
                                                  (if (equal ,return "result")
                                                      (format "%S" result)
                                                    (buffer-substring-no-properties
                                                     (point-min) (point-max))))))))
                                        (owner (ekg-agent--tool-process-owner))
                                        (f (futur-process-call
                                            (expand-file-name invocation-name
                                                              invocation-directory)
                                            nil output-buf nil
                                            "--batch" "--eval" eval-expr)))
                                   (ekg-agent--register-tool-process f owner)
                                   (futur-bind
                                    f
                                    (lambda (exit-code)
                                      (ekg-agent--unregister-tool-process f owner)
                                      (let ((output (if (buffer-live-p output-buf)
                                                        (with-current-buffer output-buf
                                                          (buffer-string))
                                                      "")))
                                        (when (buffer-live-p output-buf)
                                          (kill-buffer output-buf))
                                        (run-at-time
                                         0 nil
                                         (lambda ()
                                           (funcall callback
                                                    (if (zerop exit-code)
                                                        output
                                                      (format "Error: Process exited with %d: %s"
                                                              exit-code output)))))
                                        nil))
                                    (lambda (err)
                                      (ekg-agent--unregister-tool-process f owner)
                                      (when (buffer-live-p output-buf)
                                        (kill-buffer output-buf))
                                      (run-at-time
                                       0 nil
                                       (lambda ()
                                         (funcall callback (format "Error: %S" err))))
                                      nil)))
                               (error
                                (funcall callback (format "Error: %s" (error-message-string err))))))
                 :name "run_elisp"
                 :description "Evaluate arbitrary Emacs Lisp and return the printed result of the final form.  Use this to test out elisp and for Emacs state changes such as adding to `load-path', requiring libraries, setting variables, or calling Emacs functions.  If a form returns `void-function' or `file-missing', diagnose with checks such as `fboundp', `featurep', `locate-library', package directories, and `load-path' before retrying the same form.  Do not use this when another tool is more appropriate.  If that other tool is giving errors, report that to the user instead."
                 :args '((:name "elisp" :type string :description "The Emacs Lisp code to evaluate.")
                         (:name "return" :type string :enum ["result" "buffer"]
                                :description "Whether to return the result of the evaluated elisp, or the buffer after the elisp has been evaluated. If there is an error, it will be returned regardless of this value."))
                 :async t))

(defconst ekg-agent-tool-code
  (make-llm-tool :function #'ekg-agent--run-code
                 :name "run_code_tool"
                 :description "Run the configured external coding command with a prompt and return its result."
                 :args '((:name "prompt" :type string :description "The prompt to pass to the tool."))
                 :async t))

(defun ekg-agent--tools (extra-tools)
  "Return the list of tools available to the agent.
EXTRA-TOOLS is a list of additional tools beyond
`ekg-agent-base-tools' and `ekg-agent-extra-tools' to include."
  (seq-uniq
   (append ekg-agent-base-tools
           ekg-agent-extra-tools
           extra-tools)
   (lambda (a b) (string-equal (llm-tool-name a) (llm-tool-name b)))))

(defun ekg-agent--subagent-tools (parent-session child-depth)
  "Return tool list for a subagent spawned by PARENT-SESSION at CHILD-DEPTH.
Inherits parent restrictions (such as omitting `ask_user') and strips
`run_subagent' once `ekg-agent-max-subagent-depth' is reached."
  (let* ((parent-prompt (and parent-session
                             (buffer-live-p parent-session)
                             (buffer-local-value 'ekg-agent--prompt
                                                 parent-session)))
         (parent-tool-names (when parent-prompt
                              (mapcar #'llm-tool-name
                                      (llm-chat-prompt-tools parent-prompt))))
         (allow-ask-user (or (null parent-tool-names)
                             (member "ask_user" parent-tool-names)))
         (allow-subagent (and (integerp ekg-agent-max-subagent-depth)
                              (< child-depth ekg-agent-max-subagent-depth))))
    (seq-remove
     (lambda (tool)
       (let ((name (llm-tool-name tool)))
         (or (member name '("end" "display_result_in_popup"))
             (and (not allow-ask-user) (string= name "ask_user"))
             (and (not allow-subagent) (string= name "run_subagent")))))
     (ekg-agent--tools (list ekg-agent-tool-subagent-end)))))

(defun ekg-agent--run-subagent (callback instructions)
  "Run a subagent with INSTRUCTIONS and invoke CALLBACK with its result."
  (let* ((parent-session (ekg-agent--tool-process-owner))
         (parent-log (or ekg-agent--current-log-buffer
                         (ekg-agent--log-target-buffer parent-session)))
         (parent-depth (if (and parent-session (buffer-live-p parent-session))
                           (or (buffer-local-value 'ekg-agent--subagent-depth
                                                   parent-session)
                               0)
                         0))
         (child-depth (1+ parent-depth))
         (parent-provider (and parent-session
                               (buffer-live-p parent-session)
                               (buffer-local-value 'ekg-agent--session-provider
                                                   parent-session))))
    (if (and (integerp ekg-agent-max-subagent-depth)
             (> child-depth ekg-agent-max-subagent-depth))
        (funcall callback
                 (format "Error: Maximum subagent nesting depth (%d) reached"
                         ekg-agent-max-subagent-depth))
      (ekg-agent--log "Sub-agent started (depth %d): %s"
                      child-depth
                      (truncate-string-to-width instructions 80))
      (let* ((child-state-buf (generate-new-buffer " *ekg agent subagent*"))
             (prompt (llm-make-chat-prompt
                      instructions
                      :context (concat
                                (ekg-agent-instructions-intro)
                                "\n\nYou are a sub-agent working on a specific task. "
                                "Complete the given task using the tools available to you. "
                                "When you are done, call the subagent_end tool.\n\n"
                                (format "The current date and time is %s."
                                        (format-time-string "%F %R")))
                      :tools (ekg-agent--subagent-tools parent-session child-depth)
                      :tool-options (make-llm-tool-options :tool-choice 'auto))))
        (with-current-buffer child-state-buf
          (setq ekg-agent--subagent-depth child-depth))
        (ekg-agent--register-tool-process child-state-buf parent-session)
        (ekg-agent--iterate
         prompt 0
         :status-callback
         (lambda (status)
           (ekg-agent--unregister-tool-process child-state-buf parent-session)
           (when (buffer-live-p child-state-buf)
             (kill-buffer child-state-buf))
           (if (or (eq status 'error)
                   (member status '("stopped by timeout"
                                    "force cancelled"
                                    "stopped by user")))
               (funcall callback
                        (format "Error: Subagent failed (%s)" status))
             (funcall callback (format "Subagent result: %s" status))))
         :end-tools '("subagent_end")
         :deadline (ekg-agent--timeout-deadline)
         :provider parent-provider
         :log-buffer parent-log
         :state-buffer child-state-buf)))))

(defconst ekg-agent-tool-subagent
  (make-llm-tool
   :function #'ekg-agent--run-subagent
   :name "run_subagent"
   :description "Run a sub-agent with the given instructions and return its result."
   :args '((:name "instructions" :type string :description "Detailed instructions for the sub-agent to follow."))
   :async t))

(defun ekg-agent--log-target-buffer (session-buffer)
  "Return the buffer that should receive logs for SESSION-BUFFER."
  (or (and (buffer-live-p session-buffer)
           (buffer-local-value 'ekg-agent--display-log-buffer session-buffer))
      session-buffer))

(defun ekg-agent--ensure-log-window ()
  "Ensure the agent log buffer is displayed in a side window.
`ekg-agent--current-log-buffer' must be bound to the log buffer."
  (let* ((buf ekg-agent--current-log-buffer)
         (params (append
                  `((side . ,ekg-agent-log-window-side)
                    (slot . 1))
                  (if (memq ekg-agent-log-window-side '(left right))
                      `((window-width . ,ekg-agent-log-window-size))
                    `((window-height . ,ekg-agent-log-window-size))))))
    (let ((win (display-buffer-in-side-window buf params)))
      (set-window-dedicated-p win t)
      win)))

(defun ekg-agent--log-append (buf insert-fn)
  "Append to BUF using INSERT-FN without yanking scrolled windows.
Only windows whose point was already at `point-max' follow the new end."
  (when (and buf (buffer-live-p buf))
    (with-current-buffer buf
      (let* ((old-max (point-max))
             (at-end (= (point) old-max))
             (follow-wins (seq-filter
                           (lambda (win) (= (window-point win) old-max))
                           (get-buffer-window-list buf nil t)))
             (inhibit-read-only t)
             result)
        (save-excursion
          (goto-char (point-max))
          (setq result (funcall insert-fn)))
        (when at-end
          (goto-char (point-max)))
        (dolist (win follow-wins)
          (set-window-point win (point-max)))
        result))))

(defun ekg-agent--log-raw (line)
  "Append LINE to the agent log buffer without a timestamp.
`ekg-agent--current-log-buffer' must be bound to the log buffer."
  (ekg-agent--log-append
   ekg-agent--current-log-buffer
   (lambda ()
     (insert line "\n"))))

(defun ekg-agent--log (format-string &rest args)
  "Append a log line built from FORMAT-STRING and ARGS to the agent log buffer.
`ekg-agent--current-log-buffer' must be bound to the log buffer."
  (ekg-agent--log-append
   ekg-agent--current-log-buffer
   (lambda ()
     (insert (format-time-string "%F %T "))
     (insert (apply #'format format-string args))
     (insert "\n"))))

(defun ekg-agent--log-session-start (label &optional detail no-display)
  "Start a new session in the agent log with LABEL and optional DETAIL.
When NO-DISPLAY is non-nil, do not open or modify the log side window."
  (unless no-display
    (ekg-agent--ensure-log-window))
  (ekg-agent--log-raw (make-string 72 ?-))
  (ekg-agent--log "`%s`%s" label (if detail (format ": %s" detail) "")))

(defconst ekg-agent--status-width 7
  "Character width of status labels in tool log lines.
Both \"STARTED\" and \" DONE  \" are this width for in-place replacement.")

(defun ekg-agent--log-tool-start (log-buf tool-name)
  "Log that TOOL-NAME has started in LOG-BUF.
Returns a marker at the status text position, used by
`ekg-agent--log-tool-done' to update the line in place."
  (when (and log-buf (buffer-live-p log-buf))
    (with-current-buffer log-buf
      (setq ekg-agent--current-activity (format "Running: %s" tool-name))
      (force-mode-line-update))
    (ekg-agent--log-append
     log-buf
     (lambda ()
       (let ((marker (make-marker)))
         (insert (propertize (format-time-string "%F %T")
                             'face 'ekg-agent-log-timestamp))
         (insert " ")
         (set-marker marker (point))
         (insert (propertize "STARTED" 'face 'ekg-agent-log-started))
         (insert " ")
         (insert (propertize tool-name 'face 'ekg-agent-log-tool-name))
         (insert "\n")
         marker)))))

(defun ekg-agent--log-tool-done (log-buf marker)
  "Update the tool log line at MARKER in LOG-BUF to show done.
Replaces the STARTED status text with DONE, keeping the rest of
the line intact."
  (when (and log-buf (buffer-live-p log-buf) marker (marker-buffer marker))
    (with-current-buffer log-buf
      (setq ekg-agent--current-activity nil)
      (force-mode-line-update)
      (let ((inhibit-read-only t))
        (save-excursion
          (goto-char marker)
          (delete-char ekg-agent--status-width)
          (insert (propertize " DONE  " 'face 'ekg-agent-log-done)))))))

(defun ekg-agent--sanitize-tool-result (result)
  "Ensure RESULT is safe to include in a JSON-serialized LLM request.
Strips Emacs raw-byte characters (U+3FFF80 and above) that cause
`json-serialize' to fail, and converts non-string results to
strings."
  (let ((s (if (stringp result)
               result
             (format "%s" result))))
    (replace-regexp-in-string "[\x3fff80-\x3fffff]" "" s)))

(defun ekg-agent--log-tool-error-result (tool-name result &optional args)
  "Log RESULT and ARGS for TOOL-NAME when it is a tool-level error."
  (when (and (stringp result)
             (string-prefix-p "Error:" result))
    (ekg-agent--log "Tool %s returned %s" tool-name result)
    (when args
      (ekg-agent--log "Tool %s args: %S" tool-name args))))

(defun ekg-agent--tool-call-ok-p (call)
  "Return non-nil if tool history entry CALL succeeded."
  (if (plist-member call :ok)
      (plist-get call :ok)
    t))

(defun ekg-agent--last-tool-name ()
  "Return the most recently completed successful tool name."
  (when-let* ((call (cl-find-if #'ekg-agent--tool-call-ok-p
                                ekg-agent--tool-call-history)))
    (plist-get call :name)))

(defun ekg-agent--tool-called-p (tool-name)
  "Return non-nil if TOOL-NAME completed successfully in this run."
  (cl-some (lambda (call)
             (and (ekg-agent--tool-call-ok-p call)
                  (string= (plist-get call :name) tool-name)))
           ekg-agent--tool-call-history))

(defun ekg-agent--any-tool-called-p (tool-names)
  "Return non-nil if any tool in TOOL-NAMES completed successfully."
  (cl-some #'ekg-agent--tool-called-p tool-names))

(defun ekg-agent--tool-available-p (tool-name)
  "Return non-nil if TOOL-NAME is available in the current prompt."
  (and ekg-agent--prompt
       (cl-some (lambda (tool)
                  (string= (llm-tool-name tool) tool-name))
                (llm-chat-prompt-tools ekg-agent--prompt))))

(defun ekg-agent--any-tool-available-p (tool-names)
  "Return non-nil if any tool in TOOL-NAMES is available."
  (cl-some #'ekg-agent--tool-available-p tool-names))

(defun ekg-agent--record-tool-completion (log-buf tool-name result
                                                   &optional args duration-seconds)
  "Record TOOL-NAME with ARGS, RESULT, and optional DURATION-SECONDS in LOG-BUF."
  (when (and (buffer-live-p log-buf)
             (stringp result))
    (let ((ok (not (string-prefix-p "Error:" result))))
      (with-current-buffer log-buf
        (push (list :name tool-name
                    :args args
                    :result result
                    :ok ok
                    :duration-seconds duration-seconds
                    :time (float-time))
              ekg-agent--tool-call-history)))))

(defun ekg-agent--repeated-status-tool-p (log-buf tool-name)
  "Return non-nil if TOOL-NAME is a repeated status update in LOG-BUF."
  (and (string= tool-name "summarize_state")
       (buffer-live-p log-buf)
       (with-current-buffer log-buf
         (equal (ekg-agent--last-tool-name) "summarize_state"))))

(defun ekg-agent--blocked-tool-error (log-buf tool-name &optional _args)
  "Return an error string if TOOL-NAME should be blocked in LOG-BUF."
  (cond
   ((ekg-agent--repeated-status-tool-p log-buf tool-name)
    "summarize_state was already the previous successful tool; do substantive work with another tool before summarizing again")
   (t nil)))

(defun ekg-agent--call-tool-function (function args origin-buffer directory)
  "Call tool FUNCTION with ARGS in ORIGIN-BUFFER and optional DIRECTORY.
If ORIGIN-BUFFER is dead, use the current buffer.  Bind the task directory
only for this call, preserving the origin buffer's own directory."
  (let ((ekg-agent--task-directory directory))
    (with-current-buffer (if (buffer-live-p origin-buffer)
                             origin-buffer
                           (current-buffer))
      (if directory
          (let ((default-directory directory))
            (apply function args))
        (apply function args)))))

(defun ekg-agent--wrap-tool-function (tool log-buf origin-buf &optional session-buf)
  "Return a copy of TOOL with its function wrapped for resilience.

LOG-BUF is the buffer to log to.  ORIGIN-BUF is the buffer from
which the agent was invoked.  SESSION-BUF is the buffer that holds the
session state; it defaults to LOG-BUF.

Tool functions execute in ORIGIN-BUF so that buffer-local state such as
`major-mode' and `default-directory' are correct.  When
`ekg-agent--task-directory' is set, capture it and bind
`default-directory' for every tool call, including nested agents."
  (let* ((original-fn (llm-tool-function tool))
         (tool-name (llm-tool-name tool))
         (async-p (llm-tool-async tool))
         (session-buf (or session-buf log-buf))
         (task-directory ekg-agent--task-directory))
    (make-llm-tool
     :function
     (if async-p
         (lambda (callback &rest args)
           (let ((marker (ekg-agent--log-tool-start log-buf tool-name))
                 (start-time (float-time))
                 (called nil)
                 (ekg-agent--current-log-buffer log-buf)
                 (ekg-agent--current-session-buffer session-buf))
             (condition-case err
                 (if-let* ((blocked
                            (ekg-agent--blocked-tool-error
                             log-buf tool-name args)))
                     (error "%s" blocked)
                   (ekg-agent--call-tool-function
                    original-fn
                    (cons (lambda (result)
                            (unless called
                              (setq called t)
                              (let ((sanitized
                                     (ekg-agent--sanitize-tool-result result))
                                    (elapsed (max 0.0 (- (float-time) start-time))))
                                (ekg-agent--log-tool-done log-buf marker)
                                (ekg-agent--log-tool-error-result
                                 tool-name sanitized args)
                                (ekg-agent--record-tool-completion
                                 log-buf tool-name sanitized args elapsed)
                                (let ((ekg-agent--current-session-buffer
                                       session-buf))
                                  (funcall callback sanitized)))))
                          args)
                    origin-buf task-directory))
               (error
                (unless called
                  (setq called t)
                  (let ((sanitized
                         (format "Error: %s" (error-message-string err)))
                        (elapsed (max 0.0 (- (float-time) start-time))))
                    (ekg-agent--log-tool-done log-buf marker)
                    (ekg-agent--log-tool-error-result
                     tool-name sanitized args)
                    (ekg-agent--record-tool-completion
                     log-buf tool-name sanitized args elapsed)
                    (let ((ekg-agent--current-session-buffer session-buf))
                      (funcall callback sanitized))))))))
       (lambda (&rest args)
         (let ((marker (ekg-agent--log-tool-start log-buf tool-name))
               (start-time (float-time))
               (ekg-agent--current-log-buffer log-buf))
           (condition-case err
               (let ((result
                      (let ((ekg-agent--current-session-buffer session-buf))
                        (if-let* ((blocked
                                   (ekg-agent--blocked-tool-error
                                    log-buf tool-name args)))
                            (error "%s" blocked)
                          (ekg-agent--call-tool-function
                           original-fn args origin-buf task-directory)))))
                 (let ((sanitized
                        (ekg-agent--sanitize-tool-result result))
                       (elapsed (max 0.0 (- (float-time) start-time))))
                   (ekg-agent--log-tool-done log-buf marker)
                   (ekg-agent--log-tool-error-result
                    tool-name sanitized args)
                   (ekg-agent--record-tool-completion
                    log-buf tool-name sanitized args elapsed)
                   sanitized))
             (error
              (let ((sanitized
                     (format "Error: %s" (error-message-string err)))
                    (elapsed (max 0.0 (- (float-time) start-time))))
                (ekg-agent--log-tool-done log-buf marker)
                (ekg-agent--log-tool-error-result
                 tool-name sanitized args)
                (ekg-agent--record-tool-completion
                 log-buf tool-name sanitized args elapsed)
                sanitized))))))
     :name (llm-tool-name tool)
     :description (llm-tool-description tool)
     :args (llm-tool-args tool)
     :async async-p)))

(defun ekg-agent--wrap-prompt-tools (prompt log-buf origin-buf &optional session-buf)
  "Wrap all tools on PROMPT for logging and origin-buffer execution.
LOG-BUF is the buffer to log to.  ORIGIN-BUF is the buffer from which
the agent was invoked.  SESSION-BUF holds the session state."
  (setf (llm-chat-prompt-tools prompt)
        (mapcar (lambda (tool)
                  (ekg-agent--wrap-tool-function
                   tool log-buf origin-buf session-buf))
                (llm-chat-prompt-tools prompt))))

(defun ekg-agent--log-status (status)
  "Log final STATUS from the agent."
  (if (eq status 'error)
      (ekg-agent--log "Error")
    (ekg-agent--log "Done: %s" status)))

(defun ekg-agent--make-status-callback (&optional extra-callback)
  "Return a status callback that logs, then call EXTRA-CALLBACK."
  (lambda (status)
    (setq status (ekg-agent--status-with-hidden-buffer-cleanup status))
    (ekg-agent--log-status status)
    (when extra-callback
      (funcall extra-callback status))))

(defun ekg-agent--timeout-deadline ()
  "Return the timeout deadline as a float, or nil if no timeout is set."
  (when (and (numberp ekg-agent-timeout-seconds)
             (> ekg-agent-timeout-seconds 0))
    (+ (float-time) ekg-agent-timeout-seconds)))

(defun ekg-agent--clean-orphaned-tool-interactions (prompt)
  "Remove a trailing assistant tool-use interaction from PROMPT.
When cancelling mid-tool-execution, the prompt may end with an
assistant interaction containing structured tool-use data but no
matching `tool-results' interaction.  LLM providers will reject
this, so remove it.  A tool-use interaction is detected by having
non-string content in the assistant role.

Return non-nil when an interaction was removed."
  (let ((interactions (llm-chat-prompt-interactions prompt)))
    (when interactions
      (let ((last-interaction (car (last interactions))))
        (when (and (eq (llm-chat-prompt-interaction-role last-interaction)
                       'assistant)
                   (not (stringp
                         (llm-chat-prompt-interaction-content
                          last-interaction))))
          (setf (llm-chat-prompt-interactions prompt)
                (butlast interactions))
          t)))))

(defun ekg-agent--unknown-tool-name (err)
  "Return the unavailable tool name from ERR, or nil."
  (let ((err-string (format "%s" err)))
    (when (string-match "Unknown tool [`']\\([^`']+\\)[`'] called" err-string)
      (match-string 1 err-string))))

(defun ekg-agent--available-tool-names (prompt)
  "Return available tool names for PROMPT."
  (sort (mapcar #'llm-tool-name (llm-chat-prompt-tools prompt))
        #'string<))

(defun ekg-agent--recover-unknown-tool-error (err prompt log-buf)
  "Recover from unknown tool ERR for PROMPT in LOG-BUF.
Return non-nil if the agent loop should continue."
  (let ((tool-name (ekg-agent--unknown-tool-name err)))
    (when tool-name
      (let ((removed (ekg-agent--clean-orphaned-tool-interactions prompt)))
        (ekg-agent--log "Unavailable tool requested: %s" tool-name)
        (ekg-agent--prompt-append-user-message
         prompt
         (format
          (concat "Your previous response called unavailable tool `%s'. "
                  "That tool is not available, so the invalid tool call was "
                  "%s. Continue by calling one of the available tools: "
                  "%s.")
          tool-name
          (if removed "discarded" "not added to the conversation")
          (string-join (ekg-agent--available-tool-names prompt) ", ")))
        (when (buffer-live-p log-buf)
          (not (buffer-local-value 'ekg-agent--cancelled-p log-buf)))))))

(defun ekg-agent--prompt-append-user-message (prompt message)
  "Append a user MESSAGE to PROMPT."
  (condition-case err
      (setf (llm-chat-prompt-interactions prompt)
            (append (llm-chat-prompt-interactions prompt)
                    (list (make-llm-chat-prompt-interaction
                           :role 'user
                           :content message))))
    (error
     (ekg-agent--log "Unable to append message to prompt: %s"
                     (error-message-string err)))))

(defun ekg-agent--timeout-warning-message ()
  "Return a message instructing the agent to save state before stopping."
  (format "Time limit reached. Before this session ends, immediately create a note with your current state using `create_note` (tag it with `%s`). Also call `summarize_state` with a brief update. Then finish by calling `end` or the appropriate completion tool."
          ekg-agent-self-info-tag))

(defun ekg-agent--record-status-update (&optional timestamp)
  "Record TIMESTAMP as the latest status update time for the log buffer."
  (when-let* ((buf ekg-agent--current-log-buffer))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (setq ekg-agent--last-status-update-time
              (or timestamp (float-time)))
        (setq ekg-agent--last-status-reminder-time nil)))))

(defun ekg-agent--status-reminder-message ()
  "Return a prompt reminder asking for a meaningful status update."
  (concat
   "Before doing more work, call `summarize_state` with a brief but "
   "meaningful progress update. Include: (1) what you finished, (2) what "
   "you are doing now, and (3) what you will do next or what is blocked."))

(defun ekg-agent--maybe-remind-status-update (prompt)
  "Add a reminder to PROMPT when the agent owes the user a status update."
  (when-let* ((buf ekg-agent--current-log-buffer))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (let ((threshold ekg-agent-status-reminder-seconds)
              (last ekg-agent--last-status-update-time)
              (now (float-time)))
          (when (and ekg-agent--running-p
                     (member "summarize_state"
                             (ekg-agent--available-tool-names prompt))
                     (numberp threshold)
                     (> threshold 0)
                     (numberp last)
                     (>= (- now last) threshold)
                     (or (null ekg-agent--last-status-reminder-time)
                         (< ekg-agent--last-status-reminder-time last)
                         (>= (- now ekg-agent--last-status-reminder-time)
                             threshold)))
            (setq ekg-agent--last-status-reminder-time now)
            (ekg-agent--prompt-append-user-message
             prompt
             (ekg-agent--status-reminder-message))
            t))))))

(defun ekg-agent--summarize-state (state)
  "Write STATE to the agent log buffer."
  (ekg-agent--with-error-as-text
    (ekg-agent--record-status-update)
    (ekg-agent--log "State: %s" state)
    "ok."))

(defconst ekg-agent-tool-summarize-state
  (make-llm-tool :function #'ekg-agent--summarize-state
                 :name "summarize_state"
                 :description "Record a concise progress update in the agent log window."
                 :args '((:name "state" :type string :description "Brief but meaningful summary of completed work, current step, and next step or blocker."))))

(defconst ekg-agent-tool-read-agents-md
  (make-llm-tool :function (lambda (dir)
                             (ekg-agent--with-error-as-text
                               (or (ekg-agent--read-agents-md dir)
                                   (format "No AGENTS.md found in %s" dir))))
                 :name "read_agents_md"
                 :description "Read the AGENTS.md file from a specified directory.  AGENTS.md files contain user instructions and preferences for agents."
                 :args '((:name "dir" :type string :description "The directory path to read AGENTS.md from."))))

(defun ekg-agent--line-id (path line-num)
  "Return a 3-char base64 identifier unique to PATH and LINE-NUM."
  (let* ((input (format "%s:%d" (file-truename path) line-num))
         (hash (secure-hash 'md5 input))
         ;; Take first 2 bytes of the hex hash (4 hex chars = 2 bytes),
         ;; base64-encode them to get a short identifier, then truncate
         ;; to 3 chars.  2 bytes → 4 base64 chars, we use the first 3.
         (raw (unibyte-string (string-to-number (substring hash 0 2) 16)
                              (string-to-number (substring hash 2 4) 16))))
    (substring (base64-encode-string raw t) 0 3)))

(defun ekg-agent--file-content (path)
  "Return the text content of the file at PATH as a property-free string.
Reads from an existing buffer if one is visiting PATH.
PATH should already be resolved via `file-truename'."
  (let ((buf (find-buffer-visiting path)))
    (if buf
        (with-current-buffer buf
          (substring-no-properties (buffer-string)))
      (with-temp-buffer
        (insert-file-contents path)
        (buffer-string)))))

(defun ekg-agent--resolve-line-id (path id)
  "Resolve line identifier ID to a line number for the file at PATH."
  (let ((total (length (split-string (ekg-agent--file-content path) "\n"))))
    (or (cl-loop for i from 1 to total
                 when (string= (ekg-agent--line-id path i) id)
                 return i)
        (error "Line identifier %s not found in %s" id path))))

(defun ekg-agent--nonempty-string-p (s)
  "Return non-nil if S is a non-nil, non-empty string."
  (and (stringp s) (not (string-empty-p s))))

(defun ekg-agent--read-file (path &optional begin end range-type)
  "Read file at PATH, returning contents with line identifiers.

Each line is prefixed with a 3-char identifier derived from the
file path and line number.  If the file is visiting a buffer,
read from the buffer.

BEGIN and END restrict the output to a range.  RANGE-TYPE is
either \"line_number\" or \"identifier\" and indicates how to
interpret BEGIN and END.  Empty strings for BEGIN, END, or
RANGE-TYPE are treated as nil.  Returns a string without text
properties."
  (ekg-agent--with-error-as-text
    (let* ((truepath (file-truename path))
           ;; LLMs sometimes pass empty strings for omitted optional args.
           (begin (and (ekg-agent--nonempty-string-p begin) begin))
           (end (and (ekg-agent--nonempty-string-p end) end))
           (range-type (and (ekg-agent--nonempty-string-p range-type)
                            range-type)))
      (unless (or (find-buffer-visiting truepath) (file-exists-p truepath))
        (error "File not found: %s" path))
      (unless (or (find-buffer-visiting truepath) (file-readable-p truepath))
        (error "File not readable: %s" path))
      (let* ((lines (split-string (ekg-agent--file-content truepath) "\n"))
             (total (length lines))
             (start (cond
                     ((null begin) 1)
                     ((or (null range-type) (string= range-type "line_number"))
                      (max 1 (if (stringp begin) (string-to-number begin) begin)))
                     ((string= range-type "identifier")
                      (ekg-agent--resolve-line-id truepath begin))
                     (t (error "Unknown range_type: %s" range-type))))
             (finish (cond
                      ((null end) total)
                      ((or (null range-type) (string= range-type "line_number"))
                       (min total (if (stringp end) (string-to-number end) end)))
                      ((string= range-type "identifier")
                       (ekg-agent--resolve-line-id truepath end))
                      (t total)))
             (selected (cl-loop for i from start to finish
                                for line in (nthcdr (1- start) lines)
                                collect (format "%s: %s"
                                                (ekg-agent--line-id truepath i)
                                                line))))
        (substring-no-properties (mapconcat #'identity selected "\n"))))))

(defun ekg-agent--adjust-indentation (text target-column)
  "Adjust indentation of TEXT so its first line aligns to TARGET-COLUMN.
The relative indentation between lines is preserved.  Only
leading whitespace is removed; lines with less whitespace than
the delta are left unchanged."
  (let* ((lines (split-string text "\n"))
         (first-line (car lines))
         (_ (string-match "\\`[ \t]*" first-line))
         (first-indent (length (match-string 0 first-line)))
         (delta (- first-indent target-column)))
    (if (zerop delta)
        text
      (mapconcat
       (lambda (line)
         (if (string-empty-p line)
             line
           (if (> delta 0)
               ;; Strip delta leading whitespace chars.
               (let ((prefix (substring line 0 (min delta (length line)))))
                 (if (string-match-p "\\`[ \t]*\\'" prefix)
                     (substring line (length prefix))
                   line))
             ;; Add whitespace to reach target.
             (concat (make-string (- delta) ?\s) line))))
       lines "\n"))))

(defun ekg-agent--edit-file (path begin-id begin-text end-id end-text replacement)
  "Edit file at PATH by replacing a region identified by boundary markers.

BEGIN-ID is the line identifier where BEGIN-TEXT starts.
END-ID is the line identifier where END-TEXT starts.
REPLACEMENT replaces from the start of BEGIN-TEXT through the end
of END-TEXT (inclusive).

If the file is already open in a buffer, edit the buffer in place
without saving.  Otherwise, edit in a temp buffer and save to
disk.

Returns the file content around the edited region with line
identifiers."
  (ekg-agent--with-error-as-text
    (let* ((truepath (file-truename path))
           (begin-line (ekg-agent--resolve-line-id truepath begin-id))
           (end-line (ekg-agent--resolve-line-id truepath end-id)))
      (unless (file-exists-p truepath)
        (error "File not found: %s" path))
      (let* ((existing-buf (find-buffer-visiting truepath))
             (edit-buf (or existing-buf
                           (generate-new-buffer " *ekg-agent-edit*"))))
        (unwind-protect
            (progn
              (with-current-buffer edit-buf
                (save-excursion
                  (save-restriction
                    (widen)
                    (unless existing-buf
                      (insert-file-contents truepath))
                    (cl-labels
                    ((find-boundary
                       (line text role)
                       (goto-char (point-min))
                       (forward-line (1- line))
                       (if (string-empty-p text)
                           (list (line-beginning-position)
                                 (line-end-position)
                                 line)
                         (let ((line-end (line-end-position)))
                           (if (search-forward text line-end t)
                               (list (match-beginning 0)
                                     (match-end 0)
                                     (line-number-at-pos
                                      (match-beginning 0)))
                             (let ((window-start
                                    (save-excursion
                                      (goto-char (point-min))
                                      (forward-line (max 0 (- line 6)))
                                      (point)))
                                   (window-end
                                    (save-excursion
                                      (goto-char (point-min))
                                      (forward-line (+ line 5))
                                      (line-end-position))))
                               (goto-char window-start)
                               (if (search-forward text window-end t)
                                   (list (match-beginning 0)
                                         (match-end 0)
                                         (line-number-at-pos
                                          (match-beginning 0)))
                                 (error "%s text not found near line %d"
                                        role line))))))))
                  (pcase-let* ((`(,begin-pos ,_begin-end ,actual-begin-line)
                                (find-boundary begin-line begin-text "Begin"))
                               (`(,_end-start ,end-pos ,actual-end-line)
                                (find-boundary end-line end-text "End"))
                               (region-start begin-pos)
                               (line-indent (save-excursion
                                              (goto-char begin-pos)
                                              (current-indentation))))
                    (when (> region-start end-pos)
                      (error "Begin boundary occurs after end boundary"))
                    (setq begin-line actual-begin-line)
                    (setq end-line actual-end-line)
                    ;; Expand to include leading whitespace so the
                    ;; replacement controls the full indentation.
                    (goto-char region-start)
                    (let ((line-start (line-beginning-position)))
                      (when (string-match-p
                             "\\`[ \t]*\\'"
                             (buffer-substring-no-properties
                              line-start region-start))
                        (setq region-start line-start)))
                    (delete-region region-start end-pos)
                    (goto-char region-start)
                    (insert (ekg-agent--adjust-indentation
                             replacement line-indent)))))))
              (unless existing-buf
                (with-current-buffer edit-buf
                  (write-region (point-min) (point-max)
                                truepath nil 'silent))))
          (unless existing-buf
            (kill-buffer edit-buf)))
        (ekg-agent--read-file truepath
                              (max 1 (- begin-line 2))
                              (+ end-line 5))))))

(defun ekg-agent--edit-file-tool (path begin-id begin-text end-id end-text
                                       replacement)
  "Edit PATH for the `edit_file' tool with bounded output.
BEGIN-ID and END-ID identify the range when provided; BEGIN-TEXT and
END-TEXT are fallback boundary text.  REPLACEMENT is the text to insert."
  (ekg-agent--bounded-tool-result
   ekg-agent--current-log-buffer
   "edit_file"
   (ekg-agent--edit-file path begin-id begin-text end-id end-text replacement)
   ekg-agent-tool-result-max-output-chars))

(defun ekg-agent--read-file-tool (path &optional begin end range-type)
  "Read PATH for the `read_file' tool with bounded output.
Optional BEGIN, END, and RANGE-TYPE restrict the returned range."
  (ekg-agent--bounded-tool-result
   ekg-agent--current-log-buffer
   "read_file"
   (ekg-agent--read-file path begin end range-type)
   ekg-agent-tool-result-max-output-chars))

(defconst ekg-agent-tool-read-file
  (make-llm-tool
   :function #'ekg-agent--read-file-tool
   :name "read_file"
   :description "Read a file and return its contents. Each line is prefixed with a unique 3-character identifier. Optionally restrict to a range by line number or identifier. If the file is open in an Emacs buffer, reads from the buffer."
   :args '((:name "path" :type string :description "The file path to read.")
           (:name "begin" :type string :description "Start of range: a line number or a line identifier.  Omit to start from the beginning." :optional t)
           (:name "end" :type string :description "End of range: a line number or a line identifier.  Omit to read to the end." :optional t)
           (:name "range_type" :type string :enum ["line_number" "identifier"]
                  :description "How to interpret begin and end.  Required when begin or end is set." :optional t))))

(defconst ekg-agent-tool-edit-file
  (make-llm-tool
   :function #'ekg-agent--edit-file-tool
   :name "edit_file"
   :description "Edit a file by replacing the inclusive region between two line identifiers and matching boundary strings. Returns the edited region with surrounding context and new line identifiers. Large results are bounded and stored in a hidden buffer for later inspection. If the file is open in an Emacs buffer, edits the buffer in place without saving; otherwise saves to disk."
   :args '((:name "path" :type string :description "The file path to edit.")
           (:name "begin_id" :type string :description "The 3-character line identifier where the replacement region starts.")
           (:name "begin_text" :type string :description "The text on the begin line that marks the start of the region to replace.")
           (:name "end_id" :type string :description "The 3-character line identifier where the replacement region ends.")
           (:name "end_text" :type string :description "The text on the end line that marks the end of the region to replace (inclusive).")
           (:name "replacement" :type string :description "The new text to insert in place of the matched region."))))

(defun ekg-agent--write-file (path content)
  "Write CONTENT to the file at PATH, creating it if necessary.
If PATH is open in an Emacs buffer, replace the buffer contents
without saving.  Otherwise write directly to disk, creating parent
directories as needed.  Returns the file content with line
identifiers, like `ekg-agent--read-file'."
  (ekg-agent--with-error-as-text
    (let ((truepath (file-truename
                     (expand-file-name path))))
      (let ((buf (find-buffer-visiting truepath)))
        (if buf
            (with-current-buffer buf
              (save-excursion
                (save-restriction
                  (widen)
                  (if (fboundp 'replace-buffer-contents)
                      (let ((tmp (generate-new-buffer " *ekg-agent-write*")))
                        (unwind-protect
                            (progn
                              (with-current-buffer tmp
                                (insert content))
                              (replace-buffer-contents tmp))
                          (kill-buffer tmp)))
                    (erase-buffer)
                    (insert content)))))
          (let ((dir (file-name-directory truepath)))
            (unless (file-directory-p dir)
              (make-directory dir t))
            (write-region content nil truepath))))
      (ekg-agent--read-file truepath))))

(defconst ekg-agent-tool-write-file
  (make-llm-tool
   :function #'ekg-agent--write-file
   :name "write_file"
   :description "Write full content to a file, creating it and parent directories if needed. If the file is open in an Emacs buffer, replaces the buffer contents without saving. Returns the new file content with line identifiers."
   :args '((:name "path" :type string :description "The file path to write.")
           (:name "content" :type string :description "The full text content to write to the file."))))

(defun ekg-agent--buffer-line-id (buffer-name line-num)
  "Return a 3-char base64 identifier unique to BUFFER-NAME and LINE-NUM."
  (let* ((input (format "buf:%s:%d" buffer-name line-num))
         (hash (secure-hash 'md5 input))
         (raw (unibyte-string (string-to-number (substring hash 0 2) 16)
                              (string-to-number (substring hash 2 4) 16))))
    (substring (base64-encode-string raw t) 0 3)))

(defun ekg-agent--resolve-buffer-line-id (buffer-name id)
  "Resolve line identifier ID to a line number for the buffer BUFFER-NAME."
  (let* ((buf (get-buffer buffer-name))
         (total (with-current-buffer buf
                  (count-lines (point-min) (point-max)))))
    ;; count-lines can undercount when the buffer doesn't end with a
    ;; newline, so add 1 to ensure we check the last line.
    (or (cl-loop for i from 1 to (1+ total)
                 when (string= (ekg-agent--buffer-line-id buffer-name i) id)
                 return i)
        (error "Line identifier %s not found in buffer %s" id buffer-name))))

(defun ekg-agent--list-buffers (&optional regex-filter)
  "List buffers, optionally filtering names by REGEX-FILTER.
Returns a string with one buffer per line showing name, size, major
mode, and file (if any).  Internal buffers (names starting with space)
are excluded."
  (ekg-agent--with-error-as-text
    (let* ((regex-filter (and (ekg-agent--nonempty-string-p regex-filter)
                              regex-filter))
           (bufs (seq-filter
                  (lambda (b)
                    (let ((name (buffer-name b)))
                      (and (not (string-prefix-p " " name))
                           (or (null regex-filter)
                               (string-match-p regex-filter name)))))
                  (buffer-list)))
           (lines (mapcar
                   (lambda (b)
                     (with-current-buffer b
                       (format "%s  (%d bytes, %s%s)"
                               (buffer-name b)
                               (buffer-size)
                               major-mode
                               (if buffer-file-name
                                   (format ", file: %s" buffer-file-name)
                                 ""))))
                   bufs)))
      (if lines
          (mapconcat #'identity lines "\n")
        "No buffers found."))))

(defconst ekg-agent-tool-list-buffers
  (make-llm-tool
   :function #'ekg-agent--list-buffers
   :name "list_buffers"
   :description "List open Emacs buffers.  Returns one line per buffer showing name, size, major mode, and associated file (if any).  Internal buffers (names starting with a space) are excluded."
   :args '((:name "regex_filter" :type string
                  :description "Optional regex to filter buffer names by." :optional t))))

(defun ekg-agent--read-buffer (buffer-name &optional begin end range-type)
  "Read BUFFER-NAME, returning contents with line identifiers.

Each line is prefixed with a 3-char identifier derived from the
buffer name and line number.  The percentages through the buffer
of the returned content's beginning and end are included at the
top as a header line.

BEGIN and END restrict the output to a range.  RANGE-TYPE is
either \"line_number\" or \"identifier\" and indicates how to
interpret BEGIN and END.  Empty strings for BEGIN, END, or
RANGE-TYPE are treated as nil.  At most
`ekg-agent-read-buffer-max-lines' lines are returned; larger ranges
are truncated without storing the omitted lines elsewhere."
  (ekg-agent--with-error-as-text
    (let* ((begin (and (ekg-agent--nonempty-string-p begin) begin))
           (end (and (ekg-agent--nonempty-string-p end) end))
           (range-type (and (ekg-agent--nonempty-string-p range-type)
                            range-type))
           (buf (get-buffer buffer-name)))
      (unless buf
        (error "Buffer not found: %s" buffer-name))
      (with-current-buffer buf
        (let* ((content (buffer-substring-no-properties (point-min) (point-max)))
               (lines (split-string content "\n"))
               (total (length lines))
               (start (cond
                       ((null begin) 1)
                       ((or (null range-type) (string= range-type "line_number"))
                        (max 1 (if (stringp begin) (string-to-number begin) begin)))
                       ((string= range-type "identifier")
                        (ekg-agent--resolve-buffer-line-id buffer-name begin))
                       (t (error "Unknown range_type: %s" range-type))))
               (requested-finish (cond
                                  ((null end) total)
                                  ((or (null range-type) (string= range-type "line_number"))
                                   (min total (if (stringp end) (string-to-number end) end)))
                                  ((string= range-type "identifier")
                                   (ekg-agent--resolve-buffer-line-id buffer-name end))
                                  (t total)))
               (max-lines (if (and (integerp ekg-agent-read-buffer-max-lines)
                                   (> ekg-agent-read-buffer-max-lines 0))
                              ekg-agent-read-buffer-max-lines
                            1000))
               (requested-lines (max 0 (1+ (- requested-finish start))))
               (truncated (> requested-lines max-lines))
               (finish (if truncated
                           (min requested-finish (1- (+ start max-lines)))
                         requested-finish))
               ;; Compute buffer positions for the returned range.
               (begin-pos (save-excursion
                            (goto-char (point-min))
                            (forward-line (1- start))
                            (point)))
               (end-pos (save-excursion
                          (goto-char (point-min))
                          (forward-line (1- finish))
                          (line-end-position)))
               (buffer-span (- (point-max) (point-min)))
               (begin-percent (if (zerop buffer-span)
                                  0.0
                                (* 100.0
                                   (/ (- begin-pos (point-min))
                                      (float buffer-span)))))
               (end-percent (if (zerop buffer-span)
                                0.0
                              (* 100.0
                                 (/ (- end-pos (point-min))
                                    (float buffer-span)))))
               (selected (cl-loop for i from start to finish
                                  for line in (nthcdr (1- start) lines)
                                  collect (format "%s: %s"
                                                  (ekg-agent--buffer-line-id buffer-name i)
                                                  line))))
          (format (concat "begin_percent: %.1f%%  end_percent: %.1f%%\n"
                          "%s%s")
                  begin-percent end-percent
                  (if truncated
                      (format "[read_buffer output truncated: showing lines %d-%d of requested lines %d-%d (%d of %d lines). Use begin/end to read another range.]\n"
                              start finish start requested-finish
                              (length selected) requested-lines)
                    "")
                  (substring-no-properties
                   (mapconcat #'identity selected "\n"))))))))

(defun ekg-agent--read-buffer-tool (buffer-name &optional begin end range-type)
  "Read BUFFER-NAME for the `read_buffer' tool.
Optional BEGIN, END, and RANGE-TYPE restrict the returned range."
  (ekg-agent--read-buffer buffer-name begin end range-type))

(defun ekg-agent--search-buffer (buffer-name query &optional max-results context-lines)
  "Search BUFFER-NAME for QUERY and return matching lines with IDs.
Optional MAX-RESULTS limits the number of hits, and CONTEXT-LINES controls
how many surrounding lines to include."
  (ekg-agent--with-error-as-text
    (let* ((buf (get-buffer buffer-name))
           (max-results (if (and max-results (> max-results 0))
                            (min max-results 100)
                          20))
           (context-lines (if (and context-lines (>= context-lines 0))
                              (min context-lines 10)
                            0)))
      (unless buf
        (error "Buffer not found: %s" buffer-name))
      (unless (ekg-agent--nonempty-string-p query)
        (error "Query is required"))
      (with-current-buffer buf
        (let* ((content (buffer-substring-no-properties (point-min) (point-max)))
               (lines (split-string content "\n"))
               (total (length lines))
               matches)
          (cl-loop for line in lines
                   for line-num from 1
                   when (string-match-p query line)
                   do (push line-num matches))
          (setq matches (nreverse matches))
          (if (null matches)
              "No matches."
            (let ((printed (seq-take matches max-results))
                  (seen (make-hash-table :test 'eql))
                  output-lines)
              (dolist (match printed)
                (cl-loop for i from (max 1 (- match context-lines))
                         to (min total (+ match context-lines))
                         unless (gethash i seen)
                         do
                         (puthash i t seen)
                         (push (format "%s%s: %s"
                                       (if (= i match) ">" " ")
                                       (ekg-agent--buffer-line-id buffer-name i)
                                       (nth (1- i) lines))
                               output-lines)))
              (concat
               (format "Found %d match%s in %s; showing %d%s.\n"
                       (length matches)
                       (if (= (length matches) 1) "" "es")
                       buffer-name
                       (length printed)
                       (if (> (length matches) (length printed))
                           " (truncated)"
                         ""))
               (mapconcat #'identity (nreverse output-lines) "\n")))))))))

(defconst ekg-agent-tool-read-buffer
  (make-llm-tool
   :function #'ekg-agent--read-buffer-tool
   :name "read_buffer"
   :description "Read an Emacs buffer and return its contents. Each line is prefixed with a unique 3-character identifier. The first line reports the beginning and ending percentages through the buffer. Optionally restrict to a range by line number or identifier. Large results are truncated to `ekg-agent-read-buffer-max-lines' lines; use begin/end to read additional ranges."
   :args '((:name "buffer_name" :type string :description "The name of the buffer to read.")
           (:name "begin" :type string :description "Start of range: a line number or a line identifier.  Omit to start from the beginning." :optional t)
           (:name "end" :type string :description "End of range: a line number or a line identifier.  Omit to read to the end." :optional t)
           (:name "range_type" :type string :enum ["line_number" "identifier"]
                  :description "How to interpret begin and end.  Required when begin or end is set." :optional t))))

(defconst ekg-agent-tool-search-buffer
  (make-llm-tool
   :function #'ekg-agent--search-buffer
   :name "search_buffer"
   :description "Search an Emacs buffer with an Emacs regexp and return matching lines with stable line identifiers. Use this instead of reading a whole large buffer when you need specific text."
   :args '((:name "buffer_name" :type string :description "The name of the buffer to search.")
           (:name "query" :type string :description "Emacs regexp to search for.")
           (:name "max_results" :type integer :description "Maximum matching lines to return. Defaults to 20 and is capped at 100." :optional t)
           (:name "context_lines" :type integer :description "Number of surrounding lines to include around each match. Defaults to 0 and is capped at 10." :optional t))))

(defun ekg-agent--edit-buffer (buffer-name begin-id begin-text
                                           end-id end-text replacement)
  "Edit BUFFER-NAME by replacing a region between boundary markers.

BEGIN-ID is the line identifier where BEGIN-TEXT starts.
END-ID is the line identifier where END-TEXT starts.
REPLACEMENT replaces from the start of BEGIN-TEXT through the end
of END-TEXT (inclusive).

Returns the buffer content around the edited region with line
identifiers."
  (ekg-agent--with-error-as-text
    (let ((buf (get-buffer buffer-name)))
      (unless buf
        (error "Buffer not found: %s" buffer-name))
      (let ((begin-line (ekg-agent--resolve-buffer-line-id buffer-name begin-id))
            (end-line (ekg-agent--resolve-buffer-line-id buffer-name end-id)))
        (with-current-buffer buf
          (save-excursion
            (save-restriction
              (widen)
              (goto-char (point-min))
              (forward-line (1- begin-line))
              (let ((region-start (point))
                    (line-indent (current-indentation)))
                (unless (search-forward begin-text (line-end-position) t)
                  (error "Begin text not found on line %d. Current line: %S"
                         begin-line
                         (buffer-substring-no-properties
                          (line-beginning-position)
                          (line-end-position))))
                (setq region-start (match-beginning 0))
                ;; Expand to include leading whitespace so the replacement
                ;; controls the full indentation.
                (let ((line-start (line-beginning-position)))
                  (when (string-match-p
                         "\\`[ \t]*\\'"
                         (buffer-substring-no-properties line-start region-start))
                    (setq region-start line-start)))
                (goto-char (point-min))
                (forward-line (1- end-line))
                (unless (search-forward end-text (line-end-position) t)
                  (error "End text not found on line %d. Current line: %S"
                         end-line
                         (buffer-substring-no-properties
                          (line-beginning-position)
                          (line-end-position))))
                (let ((region-end (match-end 0)))
                  (delete-region region-start region-end)
                  (goto-char region-start)
                  (insert (ekg-agent--adjust-indentation
                           replacement line-indent)))))))
        (ekg-agent--read-buffer buffer-name
                                (number-to-string (max 1 (- begin-line 2)))
                                (number-to-string (+ end-line 5))
                                "line_number")))))

(defconst ekg-agent-tool-edit-buffer
  (make-llm-tool
   :function #'ekg-agent--edit-buffer
   :name "edit_buffer"
   :description "Edit a buffer by replacing the inclusive region between two line identifiers and matching boundary strings. Returns the edited region with surrounding context, including its beginning and ending percentages through the buffer."
   :args '((:name "buffer_name" :type string :description "The name of the buffer to edit.")
           (:name "begin_id" :type string :description "The 3-character line identifier where the replacement region starts.")
           (:name "begin_text" :type string :description "The text on the begin line that marks the start of the region to replace.")
           (:name "end_id" :type string :description "The 3-character line identifier where the replacement region ends.")
           (:name "end_text" :type string :description "The text on the end line that marks the end of the region to replace (inclusive).")
           (:name "replacement" :type string :description "The new text to insert in place of the matched region."))))

(defun ekg-agent--resolve-buffer-point (buffer-name point line-id text)
  "Resolve a point in BUFFER-NAME from either POINT, or LINE-ID + TEXT.
Returns a buffer position (integer).  At least one of POINT or
LINE-ID must be provided."
  (let ((point (and (ekg-agent--nonempty-string-p point) point))
        (line-id (and (ekg-agent--nonempty-string-p line-id) line-id))
        (text (and (ekg-agent--nonempty-string-p text) text)))
    (cond
     (point
      (let ((pos (if (stringp point) (string-to-number point) point)))
        (with-current-buffer (get-buffer buffer-name)
          (min (point-max) (max (point-min) pos)))))
     (line-id
      (let ((line-num (ekg-agent--resolve-buffer-line-id buffer-name line-id)))
        (with-current-buffer (get-buffer buffer-name)
          (save-excursion
            (goto-char (point-min))
            (forward-line (1- line-num))
            (if text
                (progn
                  (unless (search-forward text (line-end-position) t)
                    (error "Text %S not found on line %d" text line-num))
                  (match-beginning 0))
              (point))))))
     (t (error "Must provide either point or line_id")))))

(defun ekg-agent--run-interactive-command (buffer-name command &optional point line-id text)
  "Run interactive COMMAND in BUFFER-NAME at a resolved position.

The position is resolved from either POINT (a buffer position) or
LINE-ID (a 3-char identifier from read_buffer) optionally refined by
TEXT on that line.  If both POINT and LINE-ID are given, POINT takes
precedence.

Returns the buffer content around the position after the command
executes, including its beginning and ending percentages through
the buffer."
  (ekg-agent--with-error-as-text
    (let ((buf (get-buffer buffer-name)))
      (unless buf
        (error "Buffer not found: %s" buffer-name))
      (let ((pos (ekg-agent--resolve-buffer-point buffer-name point line-id text))
            (cmd (if (stringp command) (intern command) command)))
        (unless (commandp cmd)
          (error "Not an interactive command: %s" command))
        (let ((current-line
               (save-window-excursion
                 (with-current-buffer buf
                   (save-excursion
                     (goto-char (min (point-max) (max (point-min) pos)))
                     (let ((inhibit-interaction t))
                       (if (eq cmd 'eval-buffer)
                           (eval-buffer)
                         (call-interactively cmd)))
                     ;; Record post-command line before `save-excursion'
                     ;; restores the user's point.
                     (line-number-at-pos (point)))))))
          (ekg-agent--read-buffer buffer-name
                                  (number-to-string (max 1 (- current-line 5)))
                                  (number-to-string (+ current-line 5))
                                  "line_number"))))))

(defconst ekg-agent-tool-run-interactive-command
  (make-llm-tool
   :function #'ekg-agent--run-interactive-command
   :name "run_interactive_command"
   :description "Execute an interactive Emacs command in a buffer at a specific position. The position can be specified as a buffer point or as a line identifier optionally refined by text on that line. If both point and line_id are given, point takes precedence. Returns buffer content around the final position."
   :args '((:name "buffer_name" :type string :description "The name of the buffer.")
           (:name "command" :type string :description "The interactive Emacs command to run (e.g. \"org-todo\", \"indent-region\").")
           (:name "point" :type string :description "Buffer position (integer as string) where the command should be executed.  Takes precedence over line_id if both are given." :optional t)
           (:name "line_id" :type string :description "A 3-character line identifier for the buffer line." :optional t)
           (:name "text" :type string :description "Text on the identified line to refine the position.  Point is placed at the start of this text.  Only used with line_id." :optional t))))

(defun ekg-agent--run-command (callback command &optional directory)
  "Run shell COMMAND asynchronously and call CALLBACK with the result.
DIRECTORY, if given, is used as `default-directory' for the process."
  (condition-case err
      (let* ((default-directory (if directory
                                    (file-truename directory)
                                  default-directory))
             (log-buf ekg-agent--current-log-buffer)
             (owner (ekg-agent--tool-process-owner))
             (output-buf (generate-new-buffer " *ekg-agent-cmd*" t))
             (called nil)
             proc
             timeout-timer)
        (cl-labels
            ((finish (result)
               (unless called
                 (setq called t)
                 (when proc
                   (ekg-agent--unregister-tool-process proc owner))
                 (when timeout-timer
                   (cancel-timer timeout-timer)
                   (setq timeout-timer nil))
                 (when (buffer-live-p output-buf)
                   (kill-buffer output-buf))
                 (funcall callback
                          (substring-no-properties
                           (ekg-agent--bounded-tool-result
                            log-buf
                            "run_command"
                            result
                            ekg-agent-run-command-max-output-chars)))))
             (current-output ()
               (if (buffer-live-p output-buf)
                   (with-current-buffer output-buf
                     (buffer-string))
                 "")))
          (setq proc
                (make-process
                 :name "ekg-agent-command"
                 :buffer output-buf
                 :command (list shell-file-name shell-command-switch command)
                 :sentinel (lambda (process _event)
                             (when (memq (process-status process) '(exit signal))
                               (finish
                                (format "Exit code: %d\n%s"
                                        (process-exit-status process)
                                        (current-output)))))))
          (ekg-agent--register-tool-process proc owner)
          (when (and (numberp ekg-agent-run-command-timeout-seconds)
                     (> ekg-agent-run-command-timeout-seconds 0))
            (setq timeout-timer
                  (run-at-time
                   ekg-agent-run-command-timeout-seconds nil
                   (lambda ()
                     (when (and proc (process-live-p proc))
                       (let ((output (current-output)))
                         (finish
                          (format
                           "Error: Command timed out after %s seconds\nPartial output:\n%s"
                           ekg-agent-run-command-timeout-seconds
                           output))
                         (ignore-errors (delete-process proc))))))))))
    (error (funcall callback (format "Error: %s" (error-message-string err))))))

(defconst ekg-agent-tool-run-command
  (make-llm-tool
   :function #'ekg-agent--run-command
   :name "run_command"
   :description "Run a non-interactive shell command and return its combined stdout/stderr and exit code. Avoid commands that can open UI, prompt the user, disturb the user's session, run indefinitely, or produce significant output. For large text, write it to a temporary file or buffer and inspect it in later tool calls."
   :args '((:name "command" :type string :description "The shell command to run.")
           (:name "directory" :type string :description "Working directory for the command.  Defaults to the current buffer's directory." :optional t))
   :async t))

(defcustom ekg-agent-web-max-chars 20000
  "Maximum number of characters to return from web page content.
Content beyond this limit is truncated with a notice."
  :type 'integer
  :group 'ekg-agent)

(defun ekg-agent--web-render-html (html-string url)
  "Render HTML-STRING as readable text using shr, as eww does.
URL is used for resolving relative links."
  (with-temp-buffer
    (insert html-string)
    (let ((dom (libxml-parse-html-region (point-min) (point-max))))
      (erase-buffer)
      (let ((shr-width 80)
            (shr-use-fonts nil)
            (shr-bullet "- ")
            (shr-current-font 'default)
            (shr-base (when url (url-generic-parse-url url))))
        (shr-insert-document dom))
      ;; shr can produce Emacs "raw byte" characters (U+3FFF80 and
      ;; above) that aren't valid Unicode, causing json-serialize to
      ;; fail with json-value-p errors downstream.  Strip them.
      (let ((text (string-trim
                   (replace-regexp-in-string
                    "[\x3fff80-\x3fffff]" ""
                    (buffer-substring-no-properties
                     (point-min) (point-max))))))
        (if (> (length text) ekg-agent-web-max-chars)
            (concat (substring text 0 ekg-agent-web-max-chars)
                    "\n\n[Content truncated at "
                    (number-to-string ekg-agent-web-max-chars) " characters]")
          text)))))

(defun ekg-agent--web-browse (callback url)
  "Fetch URL and return its rendered text content via CALLBACK.
Uses `url-retrieve' for async fetching and `shr' for rendering,
the same engine that powers eww.  Only http and https URLs are
supported."
  (if (not (string-match-p "\\`https?://" url))
      (funcall callback "Error: Only http and https URLs are supported.")
    (condition-case err
        (let* ((owner (ekg-agent--tool-process-owner))
               proc done
               (buf (url-retrieve
                     url
                     (lambda (status)
                       (setq done t)
                       (when proc
                         (ekg-agent--unregister-tool-process proc owner))
                       (let ((url-buf (current-buffer)))
                         ;; Build the result string inside condition-case,
                         ;; then call the callback OUTSIDE it.  This prevents
                         ;; errors from within the callback chain (e.g.
                         ;; json-serialize in a subsequent LLM request) from
                         ;; being caught here and re-triggering the callback.
                         (let ((result
                                (condition-case err
                                    (if-let* ((err-val (plist-get status :error)))
                                        (format "Error fetching URL: %S"
                                                err-val)
                                      (goto-char (point-min))
                                      (let ((header-end
                                             (or (search-forward "\n\n" nil t)
                                                 (point-min))))
                                        (let* ((html (buffer-substring-no-properties
                                                      header-end (point-max)))
                                               (text (ekg-agent--web-render-html
                                                      html url)))
                                          (if (string-empty-p text)
                                              "Page loaded but no readable text content found."
                                            (format "Content from %s:\n\n%s"
                                                    url text)))))
                                  (error
                                   (format "Error rendering page: %s"
                                           (error-message-string err))))))
                           (kill-buffer url-buf)
                           (funcall callback result))))
                     nil t)))
          (when (and (not done) buf (buffer-live-p buf))
            (when-let* ((p (get-buffer-process buf)))
              (setq proc p)
              (ekg-agent--register-tool-process proc owner))))
      (error (funcall callback (format "Error: %s"
                                       (error-message-string err)))))))

(defconst ekg-agent-tool-web-browse
  (make-llm-tool
   :function #'ekg-agent--web-browse
   :name "web_browse"
   :description "Fetch a web page and return its content as readable text.  Uses the same rendering engine as Emacs eww browser."
   :args '((:name "url" :type string :description "The URL to fetch."))
   :async t))

(defun ekg-agent--web-search (callback query)
  "Search the web for QUERY and return results via CALLBACK.
Uses `eww-search-prefix' to construct the search URL."
  (require 'eww)
  (let ((search-url (concat eww-search-prefix (url-hexify-string query))))
    (ekg-agent--web-browse callback search-url)))

(defconst ekg-agent-tool-web-search
  (make-llm-tool
   :function #'ekg-agent--web-search
   :name "web_search"
   :description "Search the web for a query and return the search results page as text.  Uses the search engine configured in `eww-search-prefix' (DuckDuckGo by default)."
   :args '((:name "query" :type string :description "The search query."))
   :async t))

(defcustom ekg-agent-emacs-info-default-manuals
  '("emacs" "elisp" "cl")
  "Info manuals searched when `emacs_info_search' has no manual.
The default set covers the Emacs user manual, the Emacs Lisp
reference, and the Common Lisp extensions manual."
  :type '(repeat string)
  :group 'ekg-agent)

(defcustom ekg-agent-emacs-reference-max-chars 20000
  "Maximum characters returned by Emacs help and Info tools."
  :type 'integer
  :group 'ekg-agent)

(defun ekg-agent--limit-reference-text (text)
  "Return TEXT truncated for use as an Emacs reference tool result."
  (if (> (length text) ekg-agent-emacs-reference-max-chars)
      (concat (substring text 0 ekg-agent-emacs-reference-max-chars)
              "\n\n[Content truncated at "
              (number-to-string ekg-agent-emacs-reference-max-chars)
              " characters]")
    text))

(defun ekg-agent--reference-count (value default)
  "Return VALUE as a positive integer, falling back to DEFAULT."
  (let ((n (cond
            ((integerp value) value)
            ((and (stringp value) (not (string-empty-p value)))
             (string-to-number value))
            (t default))))
    (max 1 (min 20 (or n default)))))

(defun ekg-agent--capture-help-buffer (thunk)
  "Run THUNK in a private buffer and return its Help text.
Does not touch the user's `*Help*' buffer or change windows."
  (let ((priv (generate-new-buffer " *ekg-agent-help*"))
        (help-window-select nil)
        (display-buffer-overriding-action
         '(display-buffer-no-window (allow-no-window . t))))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'help-buffer)
                     (lambda () (buffer-name priv))))
            (funcall thunk))
          (with-current-buffer priv
            (let ((text (string-trim
                         (buffer-substring-no-properties
                          (point-min) (point-max)))))
              (if (string-empty-p text)
                  "No help buffer was produced."
                (ekg-agent--limit-reference-text text)))))
      (when (buffer-live-p priv)
        (kill-buffer priv)))))

(defun ekg-agent--emacs-help-symbol (symbol &optional kind)
  "Return Emacs help for SYMBOL.
KIND may be \"auto\", \"function\", \"variable\", or \"face\"."
  (ekg-agent--with-error-as-text
    (let* ((sym (intern-soft symbol))
           (kind (downcase
                  (or (and (ekg-agent--nonempty-string-p kind) kind)
                      "auto"))))
      (unless sym
        (error "No symbol named %s is known in this Emacs session" symbol))
      (ekg-agent--capture-help-buffer
       (lambda ()
         (pcase kind
           ((or "auto" "symbol")
            (if (fboundp 'describe-symbol)
                (describe-symbol sym)
              (if (fboundp sym)
                  (describe-function sym)
                (describe-variable sym))))
           ("function" (describe-function sym))
           ("variable" (describe-variable sym))
           ("face" (describe-face sym))
           (_ (error "Unknown help kind: %s" kind))))))))

(defconst ekg-agent-tool-emacs-help-symbol
  (make-llm-tool
   :function #'ekg-agent--emacs-help-symbol
   :name "emacs_help_symbol"
   :description "Show Emacs help for a symbol using the same help facilities as describe-symbol, describe-function, describe-variable, and describe-face.  Use this for elisp functions, macros, variables, faces, and symbols before guessing from memory."
   :args '((:name "symbol" :type string :description "The Emacs Lisp symbol to describe, such as \"cl-defstruct\".")
           (:name "kind" :type string :enum ["auto" "function" "variable" "face"]
                  :description "Which help facility to use.  Defaults to auto."
                  :optional t))))

(defun ekg-agent--symbol-summary-line (symbol)
  "Return a compact apropos summary line for SYMBOL."
  (let* ((kinds (delq nil
                      (list (and (fboundp symbol) "function")
                            (and (boundp symbol) "variable")
                            (and (facep symbol) "face"))))
         (doc (cond
               ((fboundp symbol) (documentation symbol t))
               ((boundp symbol)
                (documentation-property symbol 'variable-documentation t))
               ((facep symbol) (face-documentation symbol))))
         (first-line (and doc (car (split-string doc "\n")))))
    (format "%s%s%s"
            symbol
            (if kinds (format " (%s)" (string-join kinds ", ")) "")
            (if first-line (format " -- %s" first-line) ""))))

(defun ekg-agent--emacs-help-search (query &optional search-docs max-results)
  "Search Emacs help/apropos for QUERY.
When SEARCH-DOCS is \"yes\", search documentation text with
`apropos-documentation'.  Otherwise search symbol names with
`apropos-internal'.  MAX-RESULTS limits symbol-name results."
  (ekg-agent--with-error-as-text
    (unless (ekg-agent--nonempty-string-p query)
      (error "Query must be a non-empty string"))
    (let ((search-docs (and (ekg-agent--nonempty-string-p search-docs)
                            search-docs))
          (max-results (ekg-agent--reference-count max-results 20)))
      (if (string= search-docs "yes")
          (let* ((captured nil)
                 (display-buffer-overriding-action
                  '(display-buffer-no-window (allow-no-window . t))))
            (cl-letf (((symbol-function 'apropos-print)
                       (lambda (&rest _)
                         (setq captured (copy-sequence apropos-accumulator)))))
              (apropos-documentation query))
            (let* ((sorted (sort captured
                                 (lambda (a b)
                                   (> (or (nth 1 a) 0) (or (nth 1 b) 0)))))
                   (limited (seq-take sorted (min max-results (length sorted))))
                   (entries
                    (mapcar
                     (lambda (entry)
                       (let* ((sym (nth 0 entry))
                              (fn-doc (and (stringp (nth 2 entry))
                                           (substring-no-properties (nth 2 entry))))
                              (var-doc (and (stringp (nth 3 entry))
                                            (substring-no-properties (nth 3 entry))))
                              (doc (or fn-doc var-doc "")))
                         (format "%s\n%s" sym (string-trim doc))))
                     limited)))
              (if entries
                  (ekg-agent--limit-reference-text
                   (mapconcat #'identity entries "\n\n---\n\n"))
                "No apropos documentation matches found.")))
        (let* ((symbols (apropos-internal query))
               (limited (seq-take symbols (min max-results
                                               (length symbols)))))
          (if limited
              (mapconcat #'ekg-agent--symbol-summary-line limited "\n")
            "No apropos symbol matches found."))))))

(defconst ekg-agent-tool-emacs-help-search
  (make-llm-tool
   :function #'ekg-agent--emacs-help-search
   :name "emacs_help_search"
   :description "Search Emacs help/apropos for symbols or documentation.  Use this to discover relevant Emacs Lisp functions, macros, variables, or concepts when you do not know the exact symbol name."
   :args '((:name "query" :type string :description "Emacs regexp to search for, such as \"defstruct\" or \"window\".")
           (:name "search_docs" :type string :enum ["no" "yes"]
                  :description "Use \"yes\" to search documentation text with apropos-documentation; defaults to symbol-name search." :optional t)
           (:name "max_results" :type integer
                  :description "Maximum symbol-name results to return.  Defaults to 20; capped at 20."
                  :optional t))))

(defun ekg-agent--info-manual-name ()
  "Return a compact name for the current Info manual."
  (if (and (boundp 'Info-current-file) Info-current-file)
      (file-name-base Info-current-file)
    "unknown"))

(defun ekg-agent--info-node-text ()
  "Return the current Info node as plain text."
  (format "Manual: %s\nNode: %s\n\n%s"
          (ekg-agent--info-manual-name)
          (or Info-current-node "unknown")
          (ekg-agent--limit-reference-text
           (buffer-substring-no-properties (point-min) (point-max)))))

(defun ekg-agent--emacs-info-node-target (node manual)
  "Return an Info node target from NODE and optional MANUAL."
  (let ((node (and (ekg-agent--nonempty-string-p node) node))
        (manual (and (ekg-agent--nonempty-string-p manual) manual)))
    (cond
     ((and node (string-prefix-p "(" node)) node)
     (manual (format "(%s)%s" manual (or node "Top")))
     (node node)
     (t (error "Must provide either node or manual")))))

(defun ekg-agent--emacs-info-node (node &optional manual)
  "Return Info NODE text, optionally resolving NODE in MANUAL.
Uses a private buffer so the user's `*info*' buffer and windows are untouched."
  (ekg-agent--with-error-as-text
    (info-initialize)
    (let ((priv (generate-new-buffer " *ekg-agent-info*"))
          (display-buffer-overriding-action
           '(display-buffer-no-window (allow-no-window . t))))
      (unwind-protect
          (with-current-buffer priv
            (Info-mode)
            (Info-goto-node (ekg-agent--emacs-info-node-target node manual))
            (ekg-agent--info-node-text))
        (when (buffer-live-p priv)
          (kill-buffer priv))))))

(defconst ekg-agent-tool-emacs-info-node
  (make-llm-tool
   :function #'ekg-agent--emacs-info-node
   :name "emacs_info_node"
   :description "Read an Emacs Info node and return its text.  Pass either a full node like \"(cl)Structures\" or a manual plus node, such as manual \"elisp\" and node \"Processes\"."
   :args '((:name "node" :type string :description "Info node name, such as \"Top\", \"Structures\", or \"(cl)Structures\".")
           (:name "manual" :type string :description "Optional Info manual name, such as \"emacs\", \"elisp\", or \"cl\"." :optional t))))

(defun ekg-agent--info-snippet (&optional matched-regexp)
  "Return an Info search result snippet around point.
MATCHED-REGEXP is the regexp that produced the match."
  (let ((start (save-excursion
                 (forward-line -3)
                 (point)))
        (end (save-excursion
               (forward-line 8)
               (point))))
    (format "Manual: %s\nNode: %s%s\nSnippet:\n%s"
            (ekg-agent--info-manual-name)
            (or Info-current-node "unknown")
            (if matched-regexp
                (format "\nMatched regexp: %s" matched-regexp)
              "")
            (string-trim
             (buffer-substring-no-properties start end)))))

(defun ekg-agent--emacs-info-search-one (regexp manual max-results)
  "Search MANUAL for REGEXP and return up to MAX-RESULTS snippets.
Uses a private buffer so the user's `*info*' buffer and windows are untouched."
  (let ((priv (generate-new-buffer " *ekg-agent-info*"))
        (display-buffer-overriding-action
         '(display-buffer-no-window (allow-no-window . t)))
        results seen done)
    (unwind-protect
        (condition-case nil
            (with-current-buffer priv
              (Info-mode)
              (Info-goto-node (format "(%s)Top" manual))
              (goto-char (point-min))
              (while (and (not done) (< (length results) max-results))
                (if (Info-search regexp nil t)
                    (let ((key (format "%s:%s:%d"
                                       (ekg-agent--info-manual-name)
                                       Info-current-node
                                       (point))))
                      (unless (member key seen)
                        (push key seen)
                        (push (ekg-agent--info-snippet regexp) results))
                      (if (< (point) (point-max))
                          (forward-char 1)
                        (setq done t)))
                  (setq done t))))
          (error nil))
      (when (buffer-live-p priv)
        (kill-buffer priv)))
    (nreverse results)))

(defun ekg-agent--emacs-info-search (query &optional manual max-results)
  "Search Emacs Info manuals for QUERY.
QUERY is an Emacs regexp.  MANUAL restricts the search to one Info
manual; otherwise `ekg-agent-emacs-info-default-manuals' is used.
MAX-RESULTS is capped at 20."
  (ekg-agent--with-error-as-text
    (unless (ekg-agent--nonempty-string-p query)
      (error "Query must be a non-empty string"))
    (info-initialize)
    (let* ((manuals (if (ekg-agent--nonempty-string-p manual)
                        (list manual)
                      ekg-agent-emacs-info-default-manuals))
           (max-results (ekg-agent--reference-count max-results 8))
           (remaining max-results)
           results)
      (dolist (manual manuals)
        (when (> remaining 0)
          (let ((manual-results
                 (ekg-agent--emacs-info-search-one query manual remaining)))
            (setq results (append results manual-results))
            (setq remaining (- max-results (length results))))))
      (if results
          (ekg-agent--limit-reference-text
           (mapconcat #'identity results "\n\n---\n\n"))
        (format "No Info matches found for %S in manuals: %s"
                query
                (string-join manuals ", "))))))

(defconst ekg-agent-tool-emacs-info-search
  (make-llm-tool
   :function #'ekg-agent--emacs-info-search
   :name "emacs_info_search"
   :description "Search Emacs Info manuals and return matching manual/node snippets.  Use this for Emacs behavior, built-in facilities, and Emacs Lisp reference material.  The query is an Emacs regexp; omit manual to search the default Emacs, Elisp, and CL manuals."
   :args '((:name "query" :type string :description "Emacs regexp to search for in Info manuals, such as \":include\" or \"cl-defmethod\".")
           (:name "manual" :type string :description "Optional Info manual name, such as \"emacs\", \"elisp\", or \"cl\"." :optional t)
           (:name "max_results" :type integer
                  :description "Maximum search results to return.  Defaults to 8; capped at 20." :optional t))))

(defconst ekg-agent-read-only-tools
  (list
   ekg-agent-tool-all-tags
   ekg-agent-tool-any-tags
   ekg-agent-tool-get-note-by-id
   ekg-agent-tool-search-notes
   ekg-agent-tool-list-tags
   ekg-agent-tool-read-agents-md
   ekg-agent-tool-read-file
   ekg-agent-tool-list-buffers
   ekg-agent-tool-read-buffer
   ekg-agent-tool-search-buffer
   ekg-agent-tool-web-browse
   ekg-agent-tool-web-search
   ekg-agent-tool-emacs-help-symbol
   ekg-agent-tool-emacs-help-search
   ekg-agent-tool-emacs-info-node
   ekg-agent-tool-emacs-info-search)
  "List of read-only tools available to the agent.")

(defconst ekg-agent-base-tools
  (append
   ekg-agent-read-only-tools
   (list
    ekg-agent-tool-append-to-note
    ekg-agent-tool-replace-note
    ekg-agent-tool-create-note
    ekg-agent-tool-summarize-state
    ekg-agent-tool-subagent
    ekg-agent-tool-ask-user
    ekg-agent-tool-edit-file
    ekg-agent-tool-write-file
    ekg-agent-tool-edit-buffer
    ekg-agent-tool-run-interactive-command))
  "List of base tools available to the agent.
These tools are necessary for basic agent functionality.")

(defcustom ekg-agent-extra-tools nil
  "List of additional tools available to the agent.
These tools are used in addition to `ekg-agent-base-tools' in
`ekg-agent-evaluate-status' and `ekg-agent-notes-respond'.

This is the place to opt into tools like `ekg-agent-tool-run-elisp',
or `ekg-agent-tool-code'."
  :type '(repeat (sexp :tag "Tool"))
  :group 'ekg-agent)

(defun ekg-agent--current-buffer-context ()
  "Return lightweight context about the current buffer.
This intentionally does not include buffer contents; the agent can use
`search_buffer' or `read_buffer' when it needs specific text."
  (format
   (concat "Current buffer:\n"
           "- name: %s\n"
           "- file: %s\n"
           "- major mode: %s\n"
           "- size: %d characters\n"
           "- point: %d\n"
           "- line: %d\n\n"
           "Use `search_buffer` for targeted text lookup and `read_buffer` "
           "with a range when exact buffer content is needed.")
   (buffer-name)
   (or buffer-file-name "none")
   major-mode
   (buffer-size)
   (point)
   (line-number-at-pos)))

(defun ekg-agent--latest-note-previews-context ()
  "Return bounded previews of the latest notes for default ask context."
  (format
   "The last 10 note previews (first %d words each):\n\n%s"
   ekg-agent-ask-latest-note-preview-words
   (ekg-agent--notes-to-json (ekg-get-latest-modified 10)
                             ekg-agent-ask-latest-note-preview-words)))

(defun ekg-agent--ask-default-context ()
  "Return the default lightweight context for `ekg-agent-ask'."
  (concat
   (ekg-agent--current-buffer-context)
   "\n\n"
   (ekg-agent--latest-note-previews-context)))

(defun ekg-agent--ask (question context &optional extra-tools provider)
  "Ask the ekg agent a QUESTION and display the result.

CONTEXT is what we'll display to the agent as context.  If nil no
additional context is added.

EXTRA-TOOLS is a list of additional tools used for this request.

PROVIDER is the LLM provider to use.  If nil, use
`ekg-agent--provider'.

The agent has access to all the defined tools, and can create notes or
display results in a popup buffer, or ask the user a question.  The
agent will decide which is best."
  (let* ((prompt (concat (ekg-agent-instructions-intro)
                         "\n\nYour instructions are to answer the user's question, given below. "
                         "You have access to tools to help you. "
                         "After each tool call you will be given a chance to make more tool calls. "
                         "Do the user's concrete task first. Use `create_note` when the task "
                         "asks you to store memory, when you discover reusable knowledge, or "
                         "when a longer task needs a checkpoint; it will NOT end your session. "
                         "Action verbs such as fix, add, write, create, update, store, or "
                         "follow require actual tool actions; reading and summarizing are "
                         "not enough. If you find a file issue and the user asked you to fix "
                         "it, call `write_file` or `edit_file` before the final response. "
                         "For file changes, verify the change before finishing: inspect the "
                         "tool result, re-read the file, or run a suitable check. "
                         "If the user asks you to store a skill or memory, create the requested "
                         "note immediately after the concrete work is verified; do not spend "
                         "extra turns re-verifying an already-correct tool result. "
                         "When you are finished, call `display_result_in_popup` with a concise "
                         "summary, or call `end` if there is nothing useful to display."
                         (when context
                           "\n\nHere is some additional context to help you:\n")
                         context
                         "\n\n"
                         (format "The current date and time is %s."
                                 (format-time-string "%F %R")))))
    (ekg-agent--iterate (llm-make-chat-prompt
                         question
                         :context prompt
                         :tools
                         (ekg-agent--tools (append
                                            (list ekg-agent-tool-end
                                                  ekg-agent-tool-popup-result)
                                            extra-tools))
                         :tool-options (make-llm-tool-options :tool-choice 'auto))
                        0
                        :status-callback (ekg-agent--make-status-callback)
                        :end-tools '("display_result_in_popup" "end")
                        :provider provider)))

(defun ekg-agent-ask (question &optional arg)
  "Ask the ekg agent a QUESTION and display the result.
The agent has access to all the ekg tools, and can create notes
or display results in a popup buffer.  The agent will decide
which is best.

With prefix ARG, prompt for the LLM provider when `ekg-llm-provider'
is a list."
  (interactive (list (read-string "Question: ") current-prefix-arg))
  (let ((origin-buffer (current-buffer))
        (provider (ekg-agent--read-provider-for-prefix arg)))
    (message "Starting ekg agent…")
    (run-at-time
     0 nil
     (lambda ()
       (if (not (buffer-live-p origin-buffer))
           (message "Could not start ekg agent: origin buffer was killed")
         (with-current-buffer origin-buffer
           (condition-case err
               (progn
                 (ekg-connect)
                 (ekg-agent--ask question
                                 (ekg-agent--ask-default-context)
                                 nil
                                 provider))
             (error
              (message "Could not start ekg agent: %s"
                       (error-message-string err))))))))))

(defun ekg-agent-ask-with-note (question &optional id extra-tools arg)
  "Ask the agent QUESTION with the note with ID as context.

If ID is nil, we will use the current buffer's associated note, or the
note at point if in a `ekg-notes-mode` buffer.

EXTRA-TOOLS is a list of additional tools to make available to the
agent.

With prefix ARG, prompt for the LLM provider when `ekg-llm-provider'
is a list."
  (interactive (list (read-string "Question: ") nil nil current-prefix-arg))
  (ekg-connect)
  (let* ((note (or (and id (ekg-agent--get-note-with-id id))
                   (ekg-current-note-or-error-expanded)))
         (note-text (ekg-llm-note-to-text note))
         (prompt-notes (ekg-get-notes-cotagged-with-tags
                        (ekg-note-tags note) ekg-llm-prompt-tag))
         (prompt-context (when prompt-notes
                           (concat "\n\nPrompt instructions from co-tagged notes:\n"
                                   (mapconcat (lambda (n)
                                                (string-trim
                                                 (substring-no-properties
                                                  (ekg-display-note-text n nil 'plaintext))))
                                              prompt-notes "\n")))))
    (ekg-agent--ask question
                    (concat
                     "The user is issuing instructions with a note as context. This is the text of that note:\n"
                     note-text
                     prompt-context)
                    extra-tools
                    (ekg-agent--read-provider-for-prefix arg))))

(defun ekg-agent-ask-with-region (instructions start end &optional arg)
  "Issue INSTRUCTIONS to the agent, with the region from START to END as context.

With prefix ARG, prompt for the LLM provider when `ekg-llm-provider'
is a list."
  (interactive (list (read-string "Instructions: ")
                     (region-beginning)
                     (region-end)
                     current-prefix-arg))
  (ekg-connect)
  (ekg-agent--ask instructions
                  (concat
                   (format "The current buffer is named %s%s, the major mode is %s.  The content is the selected region:\n"
                           (buffer-name)
                           (if buffer-file-name
                               (format " (file: %s)" buffer-file-name)
                             "")
                           major-mode)
                   (buffer-substring-no-properties start end))
                  nil
                  (ekg-agent--read-provider-for-prefix arg)))

(defun ekg-agent-latest-notes-context ()
  "Return the context for an agent for new sessions.

This includes the latest 10 notes and the org agenda, and the last 10
self info."
  (concat
   "The last 10 notes:\n"
   (let ((ekg-llm-note-numwords 300))
     (mapconcat #'ekg-llm-note-to-text
                (ekg-get-latest-modified 10) "\n\n"))
   (when (featurep 'org-ql)
     (concat
      "\n\nTODO items from org-mode:\n"
      (with-temp-buffer (org-ql-search org-agenda-files '(todo) :buffer (current-buffer))
                        (buffer-substring-no-properties (point-min) (point-max)))))
   "\n\nThe last 10 self-info notes:\n"
   (mapconcat #'ekg-llm-note-to-text
              (seq-take (ekg-get-notes-with-tag ekg-agent-self-info-tag)
                        10)
              "\n\n")))

(defun ekg-agent--read-agents-md (dir)
  "Read AGENTS.md from DIR, returning its contents or nil if not found."
  (let ((file (expand-file-name "AGENTS.md" dir)))
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (buffer-string)))))

(defun ekg-agent--agents-md-context ()
  "Return AGENTS.md content from the current and home directories.
Returns nil if no AGENTS.md files are found."
  (let* ((home-dir (expand-file-name "~"))
         (current-dir (expand-file-name default-directory))
         (home-content (ekg-agent--read-agents-md home-dir))
         (current-content (unless (string= current-dir (file-name-as-directory home-dir))
                            (ekg-agent--read-agents-md current-dir)))
         (parts nil))
    (when home-content
      (push (format "From %s:\n%s" (expand-file-name "AGENTS.md" home-dir) home-content) parts))
    (when current-content
      (push (format "From %s:\n%s" (expand-file-name "AGENTS.md" current-dir) current-content) parts))
    (when parts
      (concat "\n\nUser instructions from AGENTS.md files:\n\n"
              (string-join (nreverse parts) "\n\n")))))

(defun ekg-agent-cotagged-prompt-tags ()
  "Return a list of all tags that are cotagged with the prompt tag."
  (let (result)
    (dolist (note (ekg-get-notes-with-tag ekg-llm-prompt-tag))
      (dolist (tag (ekg-note-tags note))
        (when (not (string-equal tag ekg-llm-prompt-tag))
          (push tag result))))
    result))

(defun ekg-agent-instructions-intro ()
  "Introductory instructions for the ekg agent.

These instructions guide the agent on how to effectively use ekg
notes as memory for tasks.  Follow these rules to ensure proper
note-taking and knowledge retention."
  (let ((timeout-desc (if (and (numberp ekg-agent-timeout-seconds)
                               (> ekg-agent-timeout-seconds 0))
                          (format "%s seconds" ekg-agent-timeout-seconds)
                        "no timeout configured")))
    (format
     "IMPORTANT: Complete the user's concrete task before optional
memory work. Use ekg memory to improve the work, but do not let
memory bookkeeping delay or replace the requested outcome.

ekg is an external memory system that stores notes in a database
organized by tags. Use ekg to remember important context, share
knowledge across sessions, and learn from past work when that is useful
for the task or explicitly requested.

== TASK ORDER ==

1. Do and verify concrete work first.
   - For file tasks, read the relevant file, make the change, then verify
     by inspecting the result or running the requested check.
   - A request to fix, add, write, update, create, store, or follow
     something is not complete until you have performed that action with
     the appropriate tool.
   - If the task also asks you to create notes or skills, do that after
     the concrete work is complete unless the note itself is the main task.
     If the file tool's returned content shows the requested edit, that is
     enough verification for small changes; move on to the requested note.
   - Do not call `search_notes` just because you plan to create a note.
     Semantic search may be unavailable; when exact memory lookup is
     needed, prefer tag tools such as `list_all_tags`,
     `get_notes_with_all_tags`, or `get_notes_with_any_tags`.

2. Retrieve memory only when it affects the task.
   - If the user asks you to follow notes, skills, conventions, or prior
     context, look up the relevant prompt-tagged notes first using tag
     tools such as `get_notes_with_all_tags` with tags like `prompt`
     plus the topic tag. Do not call `get_note_by_id` with a tag name.
   - Existing tags cotagged with the prompt tag are: %s.
   - For file resource notes, use `get_note_by_id` with
     `file:<absolute-path>` or exact `doc/<filename>` tags.
   - Direct current user instructions override stored memory for this
     session. However, if a prompt-tagged note states a CRITICAL,
     MUST, or NEVER convention and the current task explicitly asks for
     the opposite, call `ask_user` once to clarify which instruction to
     follow before proceeding.

3. Create task/journal notes only when useful or requested.
   - Use an `agent-task` note for long-running, restartable, org-task, or
     explicitly journaled work.
   - If you create a task note, append progress when you discover
     important facts, hit a problem, or make a decision.
   - For a small concrete edit, a final documentation note is enough when
     the task or convention expects memory documentation.

4. Create skill notes for reusable knowledge.
   - When the task asks you to store a skill, or when you discover a
     generally reusable pattern, convention, gotcha, best practice, or
     technique, create a skill note.
   - A skill note is tagged with `%s` plus one or more topic tags such as
     `elisp`, `performance`, `error-handling`, or a project name. Notes
     tagged with `%s` can be included as instructions on future related
     tasks.

In org-mode, you can link to a note with `[[ekg-note:<id>][<link display
text>]]`.  Tags can be linked with `[[ekg-tag:<tag>][<link display
text>]]`.

In markdown mode, there's no way to link directly to notes, but you can
use [[tag]] to link to a tag.

== SUBAGENT MEMORY HANDOFF ==

When delegating work to a sub-agent via `run_subagent`:
- **Before** spawning the subagent, ensure all relevant context
  (project conventions, decisions, file locations) is stored in ekg
  notes with appropriate tags so the subagent can find them.
- In the subagent instructions, mention which ekg tags to search for
  context (e.g., \"Check notes tagged with 'widget-maker' for project
  conventions\").
- The subagent has full access to ekg tools and follows the same memory
  workflow, so it will search for and create notes.

== FINAL STEPS (DO NOT SKIP) ==

When the task is complete:

- Verify the requested outcome.
- Create or update any requested task, memory, or skill notes.
- End immediately with `display_result_in_popup` or `end`. Do not keep
  investigating once the work is verified and requested notes are saved.

Use the `summarize_state` tool regularly to write brief but meaningful
status updates to the user-visible agent log window.  During long
tasks, do this at least once a minute, and also whenever your plan
changes or a step may take a while.  Each update should say what you
finished, what you are doing now, and what comes next or what is
blocked.

Do not narrate intended next actions as plain assistant text.  If the
user needs a progress update, call `summarize_state`, then call the
action tool needed for the next step.

Do not batch so much work between status updates that the user waits
more than a minute for the next one.  If a set of edits or tool calls
may take a while, break it into smaller chunks and call
`summarize_state` between chunks.  For repetitive file edits, prefer
working one file at a time unless you are confident the batch will stay
well under a minute.

The session may end if a total task timeout (%s) has been configured. Or,
some error may interrupt the processing. Because your processing can end
unexpected, you MUST occasionally write out your current state to an ekg
note (tag with `%s`, and a tag you choose to represent the
task). If you receive a timeout warning, do this immediately and then
finish. When executing a long-running task (more than a couple of tool
calls), start saving your state every few tool calls to a note.

When creating a note, text that you add will automatically have the tags
surrounding it to indicate that it was written by an LLM.  Do not add
these tags manually."
     (concat "[" (string-join (ekg-agent-cotagged-prompt-tags) " ") "]")
     ekg-llm-prompt-tag
     ekg-llm-prompt-tag
     timeout-desc
     ekg-agent-self-info-tag)))

(defun ekg-agent--load-org-instructions ()
  "Legacy function - kept for backwards compatibility.
This function now returns the default instructions as a fallback.")

(defun ekg-agent-instructions-evaluate-status ()
  "Return instructions for the agent to evaluate user status and help them."
  (format
   "Your goal is to help the user.  Act as a coach.  When
applicable, write notes to the user that will help them.  For example:

1. Check in with the user about their current progress on their goals.
2. Respond to the latest notes on their progress.
3. Point out a relevant note that the user may have forgotten about, or facts that they didn't know.
4. If you find gaps or errors in the notes, point them out to the user.
5. Suggest books, articles or resource papers that the user may find useful.

Provided below is a list of their recent notes and org-mode TODO
items (if any).  If you need to explore the notes, you can do that with
the tools available to you.  After each tool call you will be given a
chance to make more tool calls, one of which is to create a new note.
When you are done, you can call the end tool to indicate that you are
finished.  Try to make no more than 4 tool calls before calling the end
tool to finish your work.

Following these steps:

1. Based on the recent messages and org-mode tasks, see if there's
something obvious to follow up on.  If not, call the end tool.
2. If necessary to get more information, look at relevant tags or search.
This can be one or two tool calls but no more.
3. After getting more information, you may want to write a note to
yourself with relevant findings.
4. Write a note to the user, using the relevant tags, with the content
you think is appropriate.
5. Call the end tool to finish your work.

The date and time is %s.\n"
   (format-time-string "%F %R")))

(defun ekg-agent-evaluate-status ()
  "Run the ekg agent to evaluate status and help the user.
The agent will review recent notes and TODO items, then decide whether
to create new notes or perform other actions to help the user."
  (interactive)
  (ekg-agent--iterate (llm-make-chat-prompt
                       (ekg-agent-latest-notes-context)
                       :context
                       (concat (ekg-agent-instructions-intro) "\n"
                               (ekg-agent-instructions-evaluate-status))
                       :tools
                       (ekg-agent--tools (list ekg-agent-tool-end))
                       :tool-options (make-llm-tool-options :tool-choice 'auto))
                      0
                      :status-callback (ekg-agent--make-status-callback)
                      :end-tools '("end")))

(defun ekg-agent--prompt-user-text (prompt)
  "Return the first user text from PROMPT."
  (or (when-let* ((interaction
                   (car (seq-filter
                         (lambda (interaction)
                           (eq (llm-chat-prompt-interaction-role interaction)
                               'user))
                         (llm-chat-prompt-interactions prompt)))))
        (format "%s" (llm-chat-prompt-interaction-content interaction)))
      "ekg agent task"))

(defun ekg-agent--fallback-prompt-id (prompt)
  "Return a deterministic short identifier for PROMPT."
  (let* ((words (split-string
                 (downcase
                  (replace-regexp-in-string
                   "[^[:alnum:]]+" " "
                   (ekg-agent--prompt-user-text prompt)))
                 "[[:space:]]+" t))
         (slug (string-join (seq-take words 5) "-")))
    (if (string-empty-p slug)
        "ekg-agent-task"
      slug)))

(defun ekg-agent--prompt-id (prompt)
  "From llm PROMPT, return a short identifier.
This is deterministic and does not call the LLM.  A better LLM-created
name can be applied asynchronously after the log buffer is created."
  (ekg-agent--fallback-prompt-id prompt))

(defun ekg-agent--rename-log-buffer (log-buf id)
  "Rename LOG-BUF to use ID when possible."
  (when (and (buffer-live-p log-buf)
             (stringp id)
             (not (string-empty-p id)))
    (with-current-buffer log-buf
      (rename-buffer (if ekg-agent-task-id
                         (format "*ekg task %s: %s*" ekg-agent-task-id id)
                       (format ekg-agent-log-buffer-name-format id)) t)
      (setq header-line-format
            '(:eval (ekg-agent--format-header-line))))))

(defun ekg-agent--prompt-id-async (prompt log-buf &optional provider)
  "Asynchronously choose a short identifier for PROMPT and rename LOG-BUF.
Optional PROVIDER is the LLM provider to use."
  (let (id)
    (condition-case err
        (llm-chat-async
         (or provider (ekg-agent--provider))
         (llm-make-chat-prompt
          (ekg-agent--prompt-user-text prompt)
          :context "From user input of what they are instructing an agent to do, call the tool to report a short name."
          :tools (list
                  (make-llm-tool
                   :function (lambda (result) (setq id result))
                   :name "report_id"
                   :description "Report the decided id so the agent can use it to name an Emacs status buffer. Use lowercase words separated by hyphens, about 3-5 words."
                   :args '((:name "id" :type string
                                  :description "Lowercase hyphenated buffer id, e.g. check-email-and-respond."))))
          :tool-options (make-llm-tool-options :tool-choice 'auto))
         (lambda (_result)
           (ekg-agent--rename-log-buffer log-buf id))
         (lambda (_type err)
           (message "ekg-agent prompt-id async fallback: %s" err))
         t)
      (error
       (message "ekg-agent prompt-id async fallback: %s"
                (error-message-string err))))))

(defun ekg-agent--schedule-prompt-id-async (prompt log-buf &optional provider)
  "Maybe schedule async LLM naming for PROMPT and LOG-BUF.
Optional PROVIDER is the LLM provider to use.
Return non-nil when a naming request was scheduled."
  (when ekg-agent-llm-name-log-buffer
    (run-at-time
     0 nil
     (lambda ()
       (when (buffer-live-p log-buf)
         (ekg-agent--prompt-id-async prompt log-buf provider))))
    t))

(defun ekg-agent--json-object (&rest pairs)
  "Return a JSON object from alternating string keys and values in PAIRS."
  (let ((object (make-hash-table :test 'equal)))
    (while pairs
      (puthash (pop pairs) (pop pairs) object))
    object))

(defun ekg-agent--json-array (values)
  "Return VALUES as a JSON array vector."
  (apply #'vector values))

(defun ekg-agent--json-bool (value)
  "Return VALUE as a JSON boolean sentinel."
  (if value t :json-false))

(defun ekg-agent--json-safe-string (value)
  "Return VALUE as a property-free JSON-safe string."
  (replace-regexp-in-string
   "[\x3fff80-\x3fffff]" ""
   (substring-no-properties (format "%s" value))))

(defun ekg-agent--json-key (key)
  "Return KEY as a stable JSON object key."
  (cond
   ((keywordp key) (substring (symbol-name key) 1))
   ((symbolp key) (symbol-name key))
   ((stringp key) key)
   (t (ekg-agent--json-safe-string key))))

(defun ekg-agent--json-time (time)
  "Return TIME as an ISO-like timestamp string, or nil."
  (when (numberp time)
    (format-time-string "%FT%T%z" (seconds-to-time time))))

(defun ekg-agent--json-plist-p (value)
  "Return non-nil if VALUE resembles a keyword plist."
  (and (listp value)
       (zerop (mod (length value) 2))
       (cl-loop for (key _value) on value by #'cddr
                always (keywordp key))))

(defun ekg-agent--json-alist-p (value)
  "Return non-nil if VALUE resembles an object-like alist."
  (and (consp value)
       (cl-every
        (lambda (cell)
          (and (consp cell)
               (not (keywordp (car cell)))
               (or (stringp (car cell))
                   (symbolp (car cell))
                   (numberp (car cell)))))
        value)))

(defun ekg-agent--debug-tool-use-to-json (tool-use)
  "Return a JSON object for TOOL-USE."
  (ekg-agent--json-object
   "id" (ekg-agent--json-safe-value
         (llm-provider-utils-tool-use-id tool-use))
   "name" (ekg-agent--json-safe-value
           (llm-provider-utils-tool-use-name tool-use))
   "args" (ekg-agent--json-safe-value
           (llm-provider-utils-tool-use-args tool-use))))

(defun ekg-agent--debug-tool-result-to-json (tool-result)
  "Return a JSON object for TOOL-RESULT."
  (let ((result (llm-chat-prompt-tool-result-result tool-result)))
    (ekg-agent--json-object
     "call_id" (ekg-agent--json-safe-value
                (llm-chat-prompt-tool-result-call-id tool-result))
     "tool_name" (ekg-agent--json-safe-value
                  (llm-chat-prompt-tool-result-tool-name tool-result))
     "result" (ekg-agent--json-safe-value result)
     "result_char_count" (if (stringp result) (length result) nil))))

(defun ekg-agent--json-hash-table (value)
  "Return a JSON-safe copy of hash table VALUE."
  (let ((object (make-hash-table :test 'equal)))
    (maphash (lambda (key item)
               (puthash (ekg-agent--json-key key)
                        (ekg-agent--json-safe-value item)
                        object))
             value)
    object))

(defun ekg-agent--json-plist (value)
  "Return VALUE, a plist, as a JSON object."
  (let ((object (make-hash-table :test 'equal)))
    (while value
      (puthash (ekg-agent--json-key (pop value))
               (ekg-agent--json-safe-value (pop value))
               object))
    object))

(defun ekg-agent--json-alist (value)
  "Return VALUE, an alist, as a JSON object."
  (let ((object (make-hash-table :test 'equal)))
    (dolist (cell value)
      (puthash (ekg-agent--json-key (car cell))
               (ekg-agent--json-safe-value (cdr cell))
               object))
    object))

(defun ekg-agent--json-safe-value (value)
  "Return VALUE converted to a structure accepted by `json-encode'."
  (cond
   ((null value) nil)
   ((eq value :json-false) :json-false)
   ((eq value t) t)
   ((stringp value) (ekg-agent--json-safe-string value))
   ((numberp value) value)
   ((llm-provider-utils-tool-use-p value)
    (ekg-agent--debug-tool-use-to-json value))
   ((llm-chat-prompt-tool-result-p value)
    (ekg-agent--debug-tool-result-to-json value))
   ((llm-multipart-p value)
    (ekg-agent--json-object
     "type" "multipart"
     "parts" (ekg-agent--json-array
              (mapcar #'ekg-agent--json-safe-value
                      (llm-multipart-parts value)))))
   ((llm-media-p value)
    (ekg-agent--json-object
     "type" "media"
     "mime_type" (llm-media-mime-type value)
     "byte_count" (length (llm-media-data value))))
   ((hash-table-p value) (ekg-agent--json-hash-table value))
   ((vectorp value)
    (ekg-agent--json-array
     (mapcar #'ekg-agent--json-safe-value (append value nil))))
   ((ekg-agent--json-plist-p value) (ekg-agent--json-plist value))
   ((ekg-agent--json-alist-p value) (ekg-agent--json-alist value))
   ((listp value)
    (ekg-agent--json-array (mapcar #'ekg-agent--json-safe-value value)))
   ((symbolp value) (symbol-name value))
   (t (ekg-agent--json-safe-string (format "%S" value)))))

(defun ekg-agent--debug-content-type (content)
  "Return a short type label for interaction CONTENT."
  (cond
   ((null content) "null")
   ((stringp content) "string")
   ((llm-multipart-p content) "multipart")
   ((and (listp content)
         (cl-some #'llm-provider-utils-tool-use-p content))
    "tool_uses")
   ((listp content) "list")
   ((vectorp content) "vector")
   (t (symbol-name (type-of content)))))

(defun ekg-agent--debug-tool-uses (content)
  "Return any tool-use structs from interaction CONTENT as JSON."
  (ekg-agent--json-array
   (if (listp content)
       (mapcar #'ekg-agent--debug-tool-use-to-json
               (seq-filter #'llm-provider-utils-tool-use-p content))
     nil)))

(defun ekg-agent--debug-interaction-multi-turn-plist (interaction)
  "Return provider multi-turn metadata from INTERACTION when available."
  (when (fboundp 'llm-chat-prompt-interaction-multi-turn-plist)
    (llm-chat-prompt-interaction-multi-turn-plist interaction)))

(defun ekg-agent--debug-interaction-to-json (interaction index)
  "Return a JSON object for PROMPT INTERACTION at INDEX."
  (let* ((role (llm-chat-prompt-interaction-role interaction))
         (content (llm-chat-prompt-interaction-content interaction))
         (tool-results
          (llm-chat-prompt-interaction-tool-results interaction)))
    (ekg-agent--json-object
     "index" index
     "role" (ekg-agent--json-safe-value role)
     "content_type" (ekg-agent--debug-content-type content)
     "content" (ekg-agent--json-safe-value content)
     "content_char_count" (if (stringp content) (length content) nil)
     "tool_uses" (ekg-agent--debug-tool-uses content)
     "tool_results"
     (ekg-agent--json-array
      (mapcar #'ekg-agent--debug-tool-result-to-json tool-results))
     "multi_turn_plist"
     (ekg-agent--json-safe-value
      (ekg-agent--debug-interaction-multi-turn-plist interaction)))))

(defun ekg-agent--debug-tool-to-json (tool)
  "Return a JSON object for TOOL."
  (ekg-agent--json-object
   "name" (llm-tool-name tool)
   "description" (llm-tool-description tool)
   "args" (ekg-agent--json-safe-value (llm-tool-args tool))
   "async" (ekg-agent--json-bool (llm-tool-async tool))))

(defun ekg-agent--debug-example-to-json (example)
  "Return a JSON object for prompt EXAMPLE."
  (ekg-agent--json-object
   "user" (ekg-agent--json-safe-value (car example))
   "assistant" (ekg-agent--json-safe-value (cdr example))))

(defun ekg-agent--debug-tool-options-to-json (tool-options)
  "Return TOOL-OPTIONS as a JSON object, or nil."
  (when tool-options
    (ekg-agent--json-object
     "tool_choice"
     (ekg-agent--json-safe-value
      (llm-tool-options-tool-choice tool-options)))))

(defun ekg-agent--debug-prompt-to-json (prompt)
  "Return PROMPT as a JSON object for debugging."
  (let ((context (llm-chat-prompt-context prompt))
        (interactions (llm-chat-prompt-interactions prompt)))
    (ekg-agent--json-object
     "context" (ekg-agent--json-safe-value context)
     "context_char_count" (if (stringp context) (length context) nil)
     "user_text" (ekg-agent--prompt-user-text prompt)
     "examples"
     (ekg-agent--json-array
      (mapcar #'ekg-agent--debug-example-to-json
              (llm-chat-prompt-examples prompt)))
     "interactions"
     (ekg-agent--json-array
      (cl-loop for interaction in interactions
               for index from 0
               collect
               (ekg-agent--debug-interaction-to-json interaction index)))
     "tools"
     (ekg-agent--json-array
      (mapcar #'ekg-agent--debug-tool-to-json
              (llm-chat-prompt-tools prompt)))
     "temperature" (ekg-agent--json-safe-value
                    (llm-chat-prompt-temperature prompt))
     "max_tokens" (ekg-agent--json-safe-value
                   (llm-chat-prompt-max-tokens prompt))
     "response_format" (ekg-agent--json-safe-value
                        (llm-chat-prompt-response-format prompt))
     "reasoning" (ekg-agent--json-safe-value
                  (llm-chat-prompt-reasoning prompt))
     "non_standard_params"
     (ekg-agent--json-safe-value
      (llm-chat-prompt-non-standard-params prompt))
     "tool_options"
     (ekg-agent--debug-tool-options-to-json
      (llm-chat-prompt-tool-options prompt)))))

(defun ekg-agent--estimate-value-chars (value)
  "Return an estimated character count for prompt VALUE."
  (cond
   ((null value) 0)
   ((stringp value) (length value))
   ((llm-provider-utils-tool-use-p value)
    (+ (length (or (llm-provider-utils-tool-use-name value) ""))
       (length (format "%S" (llm-provider-utils-tool-use-args value)))))
   ((llm-chat-prompt-tool-result-p value)
    (+ (length (or (llm-chat-prompt-tool-result-tool-name value) ""))
       (ekg-agent--estimate-value-chars
        (llm-chat-prompt-tool-result-result value))))
   ((consp value)
    (+ (ekg-agent--estimate-value-chars (car value))
       (ekg-agent--estimate-value-chars (cdr value))))
   (t (length (format "%S" value)))))

(defun ekg-agent--estimate-prompt-chars (prompt)
  "Return an estimated character count for PROMPT context and interactions."
  (if (not prompt)
      0
    (let ((total (ekg-agent--estimate-value-chars
                  (llm-chat-prompt-context prompt))))
      (dolist (interaction (llm-chat-prompt-interactions prompt))
        (cl-incf total
                 (ekg-agent--estimate-value-chars
                  (llm-chat-prompt-interaction-content interaction)))
        (cl-incf total
                 (ekg-agent--estimate-value-chars
                  (llm-chat-prompt-interaction-tool-results interaction))))
      total)))

(defun ekg-agent--snapshot-prompt-metrics (prompt)
  "Capture context hash and prompt size of PROMPT before sending a turn."
  (let ((ctx (and prompt (llm-chat-prompt-context prompt))))
    (list :context-chars (if (stringp ctx) (length ctx) 0)
          :context-hash (and (stringp ctx) (md5 ctx))
          :prompt-chars (ekg-agent--estimate-prompt-chars prompt))))

(defun ekg-agent--record-turn-metric (log-buf iteration start-time prompt result status
                                              &optional prompt-snapshot)
  "Record per-turn LLM telemetry in LOG-BUF for ITERATION.
START-TIME is the float time before the LLM request, PROMPT is the
active chat prompt, RESULT is the multi-output plist (or nil on error),
STATUS is a short status string such as \"ok\" or \"error\", and
PROMPT-SNAPSHOT is an optional plist from `ekg-agent--snapshot-prompt-metrics'."
  (when (and log-buf (buffer-live-p log-buf))
    (let* ((end-time (float-time))
           (snap (or prompt-snapshot (ekg-agent--snapshot-prompt-metrics prompt)))
           (tool-results (and (listp result) (plist-get result :tool-results)))
           (text (and (listp result) (plist-get result :text)))
           (entry
            (list :iteration iteration
                  :start-time start-time
                  :end-time end-time
                  :latency-seconds (max 0.0 (- end-time start-time))
                  :input-tokens (and (listp result)
                                     (plist-get result :input-tokens))
                  :output-tokens (and (listp result)
                                      (plist-get result :output-tokens))
                  :context-chars (plist-get snap :context-chars)
                  :context-hash (plist-get snap :context-hash)
                  :prompt-chars (plist-get snap :prompt-chars)
                  :tool-count (length tool-results)
                  :has-text (and (null tool-results)
                                 (stringp text)
                                 (not (string-empty-p (string-trim text))))
                  :status status)))
      (with-current-buffer log-buf
        (push entry ekg-agent--turn-metrics)))))

(defun ekg-agent--debug-turn-to-json (turn index)
  "Return a JSON object for per-turn metric TURN at INDEX."
  (let ((start-time (plist-get turn :start-time))
        (end-time (plist-get turn :end-time)))
    (ekg-agent--json-object
     "index" index
     "iteration" (plist-get turn :iteration)
     "start_time" start-time
     "start_time_iso" (ekg-agent--json-time start-time)
     "end_time" end-time
     "end_time_iso" (ekg-agent--json-time end-time)
     "latency_seconds" (plist-get turn :latency-seconds)
     "input_tokens" (plist-get turn :input-tokens)
     "output_tokens" (plist-get turn :output-tokens)
     "context_chars" (plist-get turn :context-chars)
     "context_hash" (plist-get turn :context-hash)
     "prompt_chars" (plist-get turn :prompt-chars)
     "tool_count" (plist-get turn :tool-count)
     "has_text" (ekg-agent--json-bool (plist-get turn :has-text))
     "status" (plist-get turn :status))))

(defun ekg-agent--debug-metrics-to-json (turn-list history)
  "Compute aggregate flight-recorder metrics from TURN-LIST and HISTORY.
TURN-LIST is in chronological order."
  (let ((total-in 0)
        (total-out 0)
        (has-in nil)
        (has-out nil)
        (total-llm-lat 0.0)
        (peak-prompt 0)
        (final-prompt 0)
        (context-mutations 0)
        (prev-ctx-hash nil)
        (plain-text-turns 0)
        (ok-tools 0)
        (err-tools 0)
        (total-tool-dur 0.0))
    (dolist (turn turn-list)
      (when-let* ((in-tok (plist-get turn :input-tokens)))
        (when (numberp in-tok)
          (setq has-in t)
          (cl-incf total-in in-tok)))
      (when-let* ((out-tok (plist-get turn :output-tokens)))
        (when (numberp out-tok)
          (setq has-out t)
          (cl-incf total-out out-tok)))
      (when-let* ((lat (plist-get turn :latency-seconds)))
        (when (numberp lat)
          (setq total-llm-lat (+ total-llm-lat lat))))
      (when-let* ((pc (plist-get turn :prompt-chars)))
        (when (numberp pc)
          (setq peak-prompt (max peak-prompt pc)
                final-prompt pc)))
      (let ((ctx-hash (plist-get turn :context-hash)))
        (when ctx-hash
          (when (and prev-ctx-hash (not (equal prev-ctx-hash ctx-hash)))
            (cl-incf context-mutations))
          (setq prev-ctx-hash ctx-hash)))
      (when (plist-get turn :has-text)
        (cl-incf plain-text-turns)))
    (dolist (entry history)
      (if (ekg-agent--tool-call-ok-p entry)
          (cl-incf ok-tools)
        (cl-incf err-tools))
      (when-let* ((dur (plist-get entry :duration-seconds)))
        (when (numberp dur)
          (setq total-tool-dur (+ total-tool-dur dur)))))
    (ekg-agent--json-object
     "turn_count" (length turn-list)
     "total_input_tokens" (if has-in total-in nil)
     "total_output_tokens" (if has-out total-out nil)
     "total_tokens" (if (or has-in has-out) (+ total-in total-out) nil)
     "total_llm_latency_seconds" total-llm-lat
     "peak_prompt_chars" peak-prompt
     "final_prompt_chars" final-prompt
     "context_mutations" context-mutations
     "plain_text_turns" plain-text-turns
     "total_tool_calls" (length history)
     "successful_tool_calls" ok-tools
     "failed_tool_calls" err-tools
     "total_tool_duration_seconds" total-tool-dur
     "wall_time_seconds" (when (numberp ekg-agent--execution-start)
                           (max 0.0 (- (float-time) ekg-agent--execution-start))))))

(defun ekg-agent--debug-history-entry-to-json (entry index)
  "Return a JSON object for tool history ENTRY at INDEX."
  (let ((time (plist-get entry :time))
        (result (plist-get entry :result)))
    (ekg-agent--json-object
     "index" index
     "name" (ekg-agent--json-safe-value (plist-get entry :name))
     "args" (ekg-agent--json-safe-value (plist-get entry :args))
     "result" (ekg-agent--json-safe-value result)
     "result_char_count" (if (stringp result) (length result) nil)
     "ok" (ekg-agent--json-bool (ekg-agent--tool-call-ok-p entry))
     "duration_seconds" (plist-get entry :duration-seconds)
     "time" time
     "time_iso" (ekg-agent--json-time time))))

(defun ekg-agent--debug-config-to-json ()
  "Return agent configuration values relevant to debugging."
  (ekg-agent--json-object
   "timeout_seconds" ekg-agent-timeout-seconds
   "max_iterations" (ekg-agent--json-safe-value
                     (or ekg-agent--max-iterations ekg-agent-max-iterations))
   "status_reminder_seconds" ekg-agent-status-reminder-seconds
   "llm_max_retries" ekg-agent-llm-max-retries
   "llm_retry_base_delay" ekg-agent-llm-retry-base-delay
   "llm_max_tokens" (ekg-agent--json-safe-value ekg-agent-llm-max-tokens)
   "code_command" (ekg-agent--json-safe-value ekg-agent-code-command)
   "code_command_prompt_method"
   (ekg-agent--json-safe-value ekg-agent-code-command-prompt-method)
   "web_max_chars" ekg-agent-web-max-chars
   "emacs_reference_max_chars" ekg-agent-emacs-reference-max-chars
   "log_buffer_name_format" ekg-agent-log-buffer-name-format))

(defun ekg-agent--debug-session-to-json ()
  "Return the current agent log buffer state as a JSON object."
  (unless ekg-agent--prompt
    (user-error "No agent prompt available in this buffer"))
  (let* ((log-text (buffer-substring-no-properties (point-min) (point-max)))
         (origin-name (and (buffer-live-p ekg-agent--origin-buffer)
                           (buffer-name ekg-agent--origin-buffer)))
         (origin-directory
          (and (buffer-live-p ekg-agent--origin-buffer)
               (buffer-local-value 'default-directory
                                   ekg-agent--origin-buffer)))
         (history (reverse ekg-agent--tool-call-history))
         (turns (reverse ekg-agent--turn-metrics)))
    (ekg-agent--json-object
     "schema" "ekg-agent-debug-session"
     "schema_version" 1
     "generated_at" (format-time-string "%FT%T%z")
     "emacs_version" emacs-version
     "session"
     (ekg-agent--json-object
      "buffer_name" (buffer-name)
      "running" (ekg-agent--json-bool ekg-agent--running-p)
      "cancelled" (ekg-agent--json-bool ekg-agent--cancelled-p)
      "subagent_depth" ekg-agent--subagent-depth
      "current_activity" (ekg-agent--json-safe-value
                          ekg-agent--current-activity)
      "origin_buffer_name" (ekg-agent--json-safe-value origin-name)
      "origin_default_directory" (ekg-agent--json-safe-value
                                  origin-directory)
      "current_default_directory" (ekg-agent--json-safe-value
                                   default-directory)
      "end_tools" (ekg-agent--json-safe-value ekg-agent--end-tools)
      "last_status_update_time" ekg-agent--last-status-update-time
      "last_status_update_time_iso"
      (ekg-agent--json-time ekg-agent--last-status-update-time)
      "last_status_reminder_time" ekg-agent--last-status-reminder-time
      "last_status_reminder_time_iso"
      (ekg-agent--json-time ekg-agent--last-status-reminder-time)
      "active_tool_process_count" (length ekg-agent--tool-processes)
      "current_request" (ekg-agent--json-safe-value
                         (and ekg-agent--current-request
                              (format "%S" ekg-agent--current-request))))
     "configuration" (ekg-agent--debug-config-to-json)
     "metrics" (ekg-agent--debug-metrics-to-json turns history)
     "turns"
     (ekg-agent--json-array
      (cl-loop for turn in turns
               for index from 0
               collect (ekg-agent--debug-turn-to-json turn index)))
     "prompt" (ekg-agent--debug-prompt-to-json ekg-agent--prompt)
     "tool_call_history"
     (ekg-agent--json-array
      (cl-loop for entry in history
               for index from 0
               collect (ekg-agent--debug-history-entry-to-json
                        entry index)))
     "log"
     (ekg-agent--json-object
      "text" (ekg-agent--json-safe-string log-text)
      "char_count" (length log-text)
      "line_count" (length (split-string log-text "\n"))))))

(defun ekg-agent-export-debug-json (&optional file)
  "Write current agent prompt and log state to FILE as JSON.
When FILE is nil, write to a new temporary file.  Return the file
path.  The command is intended to be run from an agent log buffer."
  (interactive nil ekg-agent-log-mode)
  (let* ((path (or file (make-temp-file "ekg-agent-debug-" nil ".json")))
         (payload (ekg-agent--debug-session-to-json))
         (coding-system-for-write 'utf-8-unix)
         (json-encoding-pretty-print t))
    (with-temp-file path
      (insert (json-encode payload))
      (insert "\n"))
    (when (called-interactively-p 'interactive)
      (kill-new path)
      (let ((ekg-agent--current-log-buffer (current-buffer)))
        (ekg-agent--log "Debug JSON exported to %s" path))
      (message "Wrote EKG agent debug JSON to %s" path))
    path))

(defvar ekg-agent-log-mode-map
  (make-sparse-keymap)
  "Keymap for `ekg-agent-log-mode'.")

(define-key ekg-agent-log-mode-map (kbd "C-c C-a") #'ekg-agent-answer-question)
(define-key ekg-agent-log-mode-map (kbd "C-c C-c") #'ekg-agent-continue)
(define-key ekg-agent-log-mode-map (kbd "C-c C-k") #'ekg-agent-cancel)
(define-key ekg-agent-log-mode-map (kbd "C-c C-q") #'ekg-agent-force-cancel)
(define-key ekg-agent-log-mode-map (kbd "C-c C-d") #'ekg-agent-export-debug-json)
(define-key ekg-agent-log-mode-map (kbd "C-c C-o") #'ekg-agent-org-execution-show-task)

(define-derived-mode ekg-agent-log-mode special-mode "Agent"
  "Major mode for ekg agent log buffers.
Provides commands to answer questions, continue, or cancel agent work.

\\{ekg-agent-log-mode-map}"
  (setq mode-name '(:eval (if ekg-agent--running-p "Agent:run" "Agent:idle")))
  (ekg-agent--apply-markdown-font-lock))

(defun ekg-agent--set-stopped (log-buf)
  "Mark the agent as no longer running in LOG-BUF.
Return non-nil if the agent was actually running and is now stopped.
This acts as a once-only guard to ensure status callbacks fire exactly once."
  (when (and log-buf (buffer-live-p log-buf))
    (ekg-agent--cancel-pending-questions log-buf)
    (with-current-buffer log-buf
      (when ekg-agent--running-p
        (setq ekg-agent--running-p nil)
        (setq ekg-agent--current-request nil)
        (setq ekg-agent--current-activity nil)
        (force-mode-line-update)
        t))))

(defun ekg-agent--cancel-current-work ()
  "Cancel the current LLM request, pending questions, and active tool work."
  (ekg-agent--cancel-pending-questions (current-buffer))
  (when ekg-agent--current-request
    (ignore-errors (llm-cancel-request ekg-agent--current-request))
    (setq ekg-agent--current-request nil))
  (dolist (item ekg-agent--tool-processes)
    (cond
     ((futur-p item)
      (ignore-errors (futur-abort item "cancelled")))
     ((bufferp item)
      (when (buffer-live-p item)
        (with-current-buffer item
          (setq ekg-agent--cancelled-p t)
          (ekg-agent--cancel-current-work)
          (when (ekg-agent--set-stopped item)
            (when ekg-agent--status-callback
              (funcall ekg-agent--status-callback "stopped by user"))))))
     ((processp item)
      (when (process-live-p item)
        (ignore-errors (delete-process item))))
     (item
      (ignore-errors (llm-cancel-request item)))))
  (setq ekg-agent--tool-processes nil))

(defun ekg-agent--make-deadline-timer (log-buf deadline status-callback)
  "Return a timer that stops LOG-BUF at DEADLINE.
STATUS-CALLBACK is called with a timeout status when the timer
stops a still-running agent."
  (when deadline
    (run-at-time
     (max 0.1 (- deadline (float-time))) nil
     (lambda ()
       (when (and (buffer-live-p log-buf)
                  (buffer-local-value 'ekg-agent--running-p log-buf))
         (with-current-buffer log-buf
           (let ((ekg-agent--current-log-buffer
                  (ekg-agent--log-target-buffer log-buf)))
             (ekg-agent--log "Timeout reached; stopping agent.")
             (ekg-agent--cancel-current-work)
             (when ekg-agent--prompt
               (ekg-agent--clean-orphaned-tool-interactions
                ekg-agent--prompt))
             (when (ekg-agent--set-stopped log-buf)
               (when status-callback
                 (funcall status-callback "stopped by timeout"))))))))))

(defun ekg-agent--handle-llm-result (result prompt iteration-num status-callback
                                            end-tools deadline timeout-final
                                            log-buf provider)
  "Handle async LLM RESULT for PROMPT at ITERATION-NUM.
STATUS-CALLBACK, END-TOOLS, DEADLINE, TIMEOUT-FINAL, LOG-BUF, and
PROVIDER are the active loop state.  LOG-BUF is the session buffer;
log output may be redirected to a shared display buffer."
  (let ((display-buf (ekg-agent--log-target-buffer log-buf)))
    (if (and (buffer-live-p log-buf)
             (buffer-local-value 'ekg-agent--cancelled-p log-buf))
        (when (ekg-agent--set-stopped log-buf)
          (let ((ekg-agent--current-log-buffer display-buf))
            (ekg-agent--log "Agent stopped (cancelled by user)"))
          (when status-callback
            (funcall status-callback "stopped by user")))
      (let ((result-alist (plist-get result :tool-results))
            (end-tools (or end-tools '("end"))))
        (unless result-alist
          ;; Everything must be a tool call.  If the model emits plain
          ;; text, log it and continue with a direct instruction to use a
          ;; completion tool.
          (let ((ekg-agent--current-log-buffer display-buf))
            (ekg-agent--log "%s" (plist-get result :text)))
          (llm-chat-prompt-append-response
           prompt
           (format "That has been communicated to the user. Please always call tools. This session cannot end until you call one of the following tools: %s."
                   (string-join end-tools ", "))))
        (cond
         (timeout-final
          (when (ekg-agent--set-stopped log-buf)
            (when status-callback
              (funcall status-callback "stopped by timeout"))))
         ((seq-find (lambda (end-tool)
                      (assoc-default end-tool result-alist))
                    end-tools)
          (when (ekg-agent--set-stopped log-buf)
            (when status-callback
              (funcall
               status-callback
               (mapconcat (lambda (end-tool)
                            (format "%s"
                                    (assoc-default end-tool result-alist)))
                          (seq-filter
                           (lambda (end-tool)
                             (assoc-default end-tool result-alist))
                           end-tools)
                          ", ")))))
         (t
          (with-current-buffer log-buf
            (let ((ekg-agent--current-log-buffer display-buf)
                  (ekg-agent--current-session-buffer log-buf))
              (ekg-agent--iterate
               prompt (+ 1 iteration-num)
               :status-callback status-callback
               :end-tools end-tools
               :deadline deadline
               :timeout-final timeout-final
               :provider provider)))))))))

(cl-defun ekg-agent--iterate (prompt iteration-num
                                     &key status-callback end-tools deadline
                                     timeout-final provider task-id
                                     log-buffer state-buffer max-iterations)
  "Run an iteration of the ekg agent with PROMPT and ITERATION-NUM.

PROMPT is the chat prompt for the LLM.

ITERATION-NUM is the current iteration count.  0 is the setup iteration,
1 is the first iteration in which we call start the agentic loop.

STATUS-CALLBACK is called exactly once when the agent finishes.  The
argument is a string with the end-tool result on success, or the symbol
\\='error on failure.

END-TOOLS is a list of tool names that will end the iteration.

DEADLINE is a float time when the agent should stop.

If TIMEOUT-FINAL is non-nil, this is the final iteration before
stopping.

PROVIDER is the LLM provider to use.  If nil, use
`ekg-agent--provider'.

TASK-ID associates a new session with an EKG task note and gives it a
separate buffer, even when other tasks have the same prompt or title.

LOG-BUFFER, when non-nil, receives this session's log output instead of
the session buffer.  STATE-BUFFER, when non-nil, is the buffer that
holds the session state; otherwise a hidden buffer is created when
LOG-BUFFER is supplied.

MAX-ITERATIONS, when a positive integer, overrides
`ekg-agent-max-iterations' for this session.

This is to start, and after every tool call to continue the agent
session.  At iteration 0 the log buffer is created and
`ekg-agent-log-mode' is enabled."
  (if (= iteration-num 0)
      ;; Set up everything.  Capture the current buffer as the origin
      ;; buffer before switching to the session/log buffer.
      (let* ((origin-buf (current-buffer))
             (directory (or ekg-agent--task-directory default-directory))
             (id (ekg-agent--prompt-id prompt))
             (deadline (or deadline (ekg-agent--timeout-deadline)))
             (shared-log (and log-buffer (buffer-live-p log-buffer) log-buffer))
             (buf (cond
                   ((and state-buffer (buffer-live-p state-buffer)) state-buffer)
                   (shared-log (generate-new-buffer " *ekg agent session*"))
                   (task-id (generate-new-buffer
                             (format "*ekg task %s: %s*" task-id id)))
                   (t (get-buffer-create
                       (format ekg-agent-log-buffer-name-format id)))))
             (display-buf (or shared-log buf))
             (shared-p (not (eq buf display-buf)))
             ;; A nested agent inherits its caller's dynamic binding.  Use
             ;; this session's display buffer for its first request and logs.
             (ekg-agent--current-log-buffer display-buf))
        (with-current-buffer buf
          (let ((saved-subagent-depth ekg-agent--subagent-depth))
            (unless shared-p
              (let ((inhibit-read-only t))
                (erase-buffer)))
            ;; Set up major mode first since it calls
            ;; `kill-all-local-variables'.
            (ekg-agent-log-mode)
            (setq default-directory directory)
            (setq ekg-agent--subagent-depth saved-subagent-depth)
            (setq ekg-agent-task-id task-id
                  ekg-agent--execution-db ekg-db
                  ekg-agent--execution-start (float-time)
                  ekg-agent--display-log-buffer (and shared-p display-buf))
            (add-hook 'kill-buffer-hook #'ekg-agent--on-session-buffer-kill nil t)
            (let ((ekg-agent--current-log-buffer display-buf))
              (ekg-agent--log-session-start (buffer-name display-buf) nil shared-p)))
          (unless shared-p
            (let ((inhibit-read-only t))
              (insert (format "Agent session for: %s\n\n" id))))
          (setq ekg-agent--prompt prompt)
          (setq ekg-agent--end-tools end-tools)
          (setq ekg-agent--session-provider provider)
          (setq ekg-agent--running-p t)
          (setq ekg-agent--cancelled-p nil)
          (setq ekg-agent--current-request nil)
          (setq ekg-agent--tool-processes nil)
          (setq ekg-agent--tool-call-history nil)
          (setq ekg-agent--turn-metrics nil)
          (setq ekg-agent--max-iterations
                (or max-iterations ekg-agent-max-iterations))
          (setq ekg-agent--hidden-result-buffers nil)
          (setq ekg-agent--status-callback status-callback)
          (setq ekg-agent--last-error nil)
          (setq ekg-agent--origin-buffer origin-buf)
          (setq ekg-agent--last-status-update-time (float-time))
          (setq ekg-agent--last-status-reminder-time nil)
          (setq header-line-format
                '(:eval (ekg-agent--format-header-line)))
          (ekg-agent--wrap-prompt-tools prompt display-buf origin-buf buf)
          (goto-char (point-min))
          (let ((ekg-agent--current-log-buffer display-buf)
                (ekg-agent--current-session-buffer buf))
            (ekg-agent--iterate
             prompt 1
             :status-callback status-callback
             :end-tools end-tools
             :deadline deadline
             :timeout-final timeout-final
             :provider provider))
          (unless shared-p
            (ekg-agent--schedule-prompt-id-async prompt buf provider))))
    ;; iteration > 0: run the agent loop.  Prefer the dynamically
    ;; bound session buffer when present; async tools such as sub-agents
    ;; can enter here while `current-buffer' is the origin buffer.
    (let* ((log-buf (or (and ekg-agent--current-session-buffer
                             (buffer-live-p ekg-agent--current-session-buffer)
                             ekg-agent--current-session-buffer)
                        (and ekg-agent--current-log-buffer
                             (buffer-live-p ekg-agent--current-log-buffer)
                             ekg-agent--current-log-buffer)
                        (current-buffer)))
           (display-buf (ekg-agent--log-target-buffer log-buf))
           (ekg-agent--current-log-buffer display-buf)
           (ekg-agent--current-session-buffer log-buf)
           (max-iter (or max-iterations
                         (and (buffer-live-p log-buf)
                              (buffer-local-value 'ekg-agent--max-iterations
                                                  log-buf))
                         ekg-agent-max-iterations))
           (expired (and deadline (> (float-time) deadline)))
           (deadline-timer nil))
      (if (and (integerp max-iter)
               (> max-iter 0)
               (> iteration-num max-iter))
          (when (ekg-agent--set-stopped log-buf)
            (ekg-agent--log "Max iterations (%d) reached; stopping agent."
                            max-iter)
            (when status-callback
              (funcall status-callback "stopped by max iterations")))
        (when (and expired (not timeout-final))
          (ekg-agent--log "Timeout reached; requesting final state note.")
          (ekg-agent--prompt-append-user-message
           prompt (ekg-agent--timeout-warning-message))
          (setq timeout-final t
                deadline (+ (float-time)
                            (max 1 (or ekg-agent-timeout-grace-seconds 60)))))
        (ekg-agent--maybe-remind-status-update prompt)
        (when (and (integerp ekg-agent-llm-max-tokens)
                   (> ekg-agent-llm-max-tokens 0)
                   (not (llm-chat-prompt-max-tokens prompt)))
          (setf (llm-chat-prompt-max-tokens prompt)
                ekg-agent-llm-max-tokens))
        (when (and display-buf (buffer-live-p display-buf))
          (when (eq log-buf display-buf)
            (with-current-buffer display-buf
              (setq ekg-agent--current-activity "Waiting for LLM response…")
              (force-mode-line-update)))
          (ekg-agent--log "⟳ Waiting for LLM response…"))
        (condition-case err
            (let* ((turn-start-time (float-time))
                   (turn-snapshot (ekg-agent--snapshot-prompt-metrics prompt))
                   (request
                     (progn
                       (setq deadline-timer
                             (ekg-agent--make-deadline-timer
                              log-buf deadline status-callback))
                       (ekg-agent--llm-chat-async-with-retry
                        (or provider (ekg-agent--provider))
                        prompt
                        (lambda (result)
                          (when deadline-timer
                            (cancel-timer deadline-timer)
                            (setq deadline-timer nil))
                          (ekg-agent--record-turn-metric
                           log-buf iteration-num turn-start-time prompt result "ok"
                           turn-snapshot)
                          (let ((ekg-agent--current-log-buffer display-buf)
                                (ekg-agent--current-session-buffer log-buf))
                            (condition-case err
                                (ekg-agent--handle-llm-result
                                 result
                                 prompt
                                 iteration-num
                                 status-callback
                                 end-tools
                                 deadline
                                 timeout-final
                                 log-buf
                                 provider)
                              (error
                               (when (ekg-agent--set-stopped log-buf)
                                 (ekg-agent--log "Error in callback: %s"
                                                 (error-message-string err))
                                 (when status-callback
                                   (funcall status-callback 'error)))))))
                        (lambda (type err)
                          (when deadline-timer
                            (cancel-timer deadline-timer)
                            (setq deadline-timer nil))
                          (ekg-agent--record-turn-metric
                           log-buf iteration-num turn-start-time prompt nil "error"
                           turn-snapshot)
                          (let ((ekg-agent--current-log-buffer display-buf)
                                (ekg-agent--current-session-buffer log-buf))
                            (if (ekg-agent--recover-unknown-tool-error
                                 err prompt log-buf)
                                (with-current-buffer log-buf
                                  (ekg-agent--iterate
                                   prompt (+ 1 iteration-num)
                                   :status-callback status-callback
                                   :end-tools end-tools
                                   :deadline deadline
                                   :timeout-final timeout-final
                                   :provider provider))
                              (when (ekg-agent--set-stopped log-buf)
                                (with-current-buffer log-buf
                                  (setq ekg-agent--last-error (cons type err)))
                                (ekg-agent--log "LLM error (%s): %s" type err)
                                (when status-callback
                                  (funcall status-callback 'error))))))
                        t
                        log-buf))))
            (when (buffer-live-p log-buf)
              (with-current-buffer log-buf
                (if ekg-agent--running-p
                    (setq ekg-agent--current-request request)
                  (ignore-errors (llm-cancel-request request))))))
          (error
           (when deadline-timer
             (cancel-timer deadline-timer))
           (when (ekg-agent--set-stopped log-buf)
             (ekg-agent--log "Error starting LLM request: %s"
                             (error-message-string err))
             (when status-callback (funcall status-callback 'error)))))))))

(defun ekg-agent-continue (message)
  "Continue the agent from where it left off.
Prompts for a MESSAGE with additional instructions for the agent."
  (interactive (list (read-string "Instructions for agent: "))
               ekg-agent-log-mode)
  (unless ekg-agent--prompt
    (user-error "No agent prompt available to continue"))
  (when ekg-agent--running-p
    (user-error "Agent is already running"))
  (setq ekg-agent--cancelled-p nil)
  (setq ekg-agent--running-p t)
  (setq ekg-agent--current-request nil)
  (setq ekg-agent--tool-processes nil)
  (force-mode-line-update)
  (ekg-agent--clean-orphaned-tool-interactions ekg-agent--prompt)
  (let ((cb (ekg-agent--make-status-callback))
        (ekg-agent--current-log-buffer (current-buffer)))
    (setq ekg-agent--status-callback cb)
    (setq ekg-agent--last-status-update-time (float-time))
    (setq ekg-agent--last-status-reminder-time nil)
    (ekg-agent--log-session-start "Continuing agent")
    (when (and message (not (string-empty-p message)))
      (ekg-agent--prompt-append-user-message ekg-agent--prompt message)
      (ekg-agent--log "User message: %s" message))
    (ekg-agent--iterate
     ekg-agent--prompt 1
     :status-callback cb
     :end-tools ekg-agent--end-tools
     :deadline (ekg-agent--timeout-deadline)
     :provider ekg-agent--session-provider)))

(defun ekg-agent-cancel ()
  "Cancel the current agent run, preserving the prompt for continuation.
The agent will stop after the current in-flight LLM call completes.
Use \\[ekg-agent-continue] to resume."
  (interactive nil ekg-agent-log-mode)
  (unless ekg-agent--running-p
    (user-error "No agent is currently running"))
  (setq ekg-agent--cancelled-p t)
  (let ((ekg-agent--current-log-buffer (current-buffer)))
    (ekg-agent--log "Cancellation requested; will stop after current tool call"))
  (ekg-agent--cancel-pending-questions
   (current-buffer) "Error: Cancelled by user"))

(defun ekg-agent-force-cancel ()
  "Force-cancel the current agent run by killing in-flight requests.
Unlike `ekg-agent-cancel', which waits for the current operation to
finish, this immediately kills the LLM request and any tool
subprocesses.  Use \\[ekg-agent-continue] to resume."
  (interactive nil ekg-agent-log-mode)
  (unless ekg-agent--running-p
    (user-error "No agent is currently running"))
  (setq ekg-agent--cancelled-p t)
  (ekg-agent--cancel-current-work)
  ;; Clean up orphaned tool-use interactions from the prompt.
  (when ekg-agent--prompt
    (ekg-agent--clean-orphaned-tool-interactions ekg-agent--prompt))
  ;; Mark as stopped and fire the status callback exactly once.
  (let ((log-buf (current-buffer))
        (ekg-agent--current-log-buffer (current-buffer)))
    (when (ekg-agent--set-stopped log-buf)
      (ekg-agent--log "Agent force-cancelled")
      (when ekg-agent--status-callback
        (funcall ekg-agent--status-callback "force cancelled")))))

(defun ekg-agent-evaluate-status-daily ()
  "Run the ekg agent to evaluate status as a daily routine."
  (interactive)
  (message "Running the daily ekg agent...")
  (ekg-agent-evaluate-status))

(defun ekg-agent--parse-time (time-string)
  "Parse TIME-STRING in HH:MM format and return seconds until that time today.
If the time has already passed today, return seconds until that time tomorrow."
  (unless (string-match "\\`\\([0-9]\\{1,2\\}\\):\\([0-9]\\{2\\}\\)\\'" time-string)
    (error "Invalid time format: %s (expected HH:MM)" time-string))
  (let* ((hour (string-to-number (match-string 1 time-string)))
         (minute (string-to-number (match-string 2 time-string)))
         (now (decode-time))
         (target-time (encode-time 0 minute hour
                                   (nth 3 now) (nth 4 now) (nth 5 now))))
    (when (or (< hour 0) (>= hour 24) (< minute 0) (>= minute 60))
      (error "Invalid time: %s (hour must be 0-23, minute 0-59)" time-string))
    (let ((seconds-until (- (float-time target-time) (float-time))))
      (if (< seconds-until 0)
          ;; Time has passed today, schedule for tomorrow
          (+ seconds-until 86400)
        seconds-until))))

(defun ekg-agent-schedule-daily ()
  "Schedule the daily agent evaluation to run at `ekg-agent-daily-time'.
If already scheduled, cancel the existing timer and create a new one."
  (interactive)
  (ekg-agent-cancel-daily)
  (let ((seconds-until (ekg-agent--parse-time ekg-agent-daily-time)))
    (setq ekg-agent--daily-timer
          (run-at-time seconds-until 86400 #'ekg-agent-evaluate-status-daily))
    (message "EKG agent scheduled to run daily at %s" ekg-agent-daily-time)))

(defun ekg-agent-cancel-daily ()
  "Cancel the scheduled daily agent evaluation."
  (interactive)
  (when ekg-agent--daily-timer
    (cancel-timer ekg-agent--daily-timer)
    (setq ekg-agent--daily-timer nil)
    (message "EKG agent daily schedule cancelled")))

(defun ekg-agent--respond-to-note (note instructions provider)
  "Start an agent response to NOTE using INSTRUCTIONS and PROVIDER."
  (save-excursion
    (let* ((parent-note (copy-ekg-note note))
           (ekg-agent-tool-save-response
            (make-llm-tool
             :function (lambda (content)
                         (let ((response
                                (ekg-llm-save-response
                                 parent-note content
                                 (list ekg-agent-author-tag))))
                           (format "Saved response note %s"
                                   (ekg-note-id response))))
             :name "respond_to_current_note"
             :description "Save a Markdown response to the current note."
             :args '((:name "content" :type string
                            :description "The response to save."))))
           (context-tags (ekg-llm--context-tags note))
           (context-notes (seq-take (seq-remove (lambda (n) (equal (ekg-note-id n) (ekg-note-id note)))
                                                (ekg-get-notes-with-any-tags
                                                 (append
                                                  context-tags
                                                  (list ekg-agent-self-info-tag))))
                                    10))
           (context-notes-json (let ((ekg-llm-note-numwords 100))
                                 (mapconcat #'ekg-llm-note-to-text context-notes "\n\n")))
           (current-note-json (let ((ekg-llm-note-numwords 10000))
                                (ekg-llm-note-to-text note)))
           (hierarchy-json (let ((ekg-llm-note-numwords 10000))
                             (ekg-llm-note-hierarchy-context note)))
           (prompt (concat "You are a note-response agent for ekg, an Emacs knowledge base.
Your job is to respond to the user's current note.  You have tools to
search existing notes for context if needed, but your primary goal is
to produce a response for the current note.

Your instructions:\n"
                           instructions
                           "\n\nYou have access to tools to search and read existing notes
for context.  After each tool call you will be given a chance to make
more tool calls.

IMPORTANT: You MUST end your session by calling
`respond_to_current_note`, which saves your response as a separate
Markdown child note.  There is no other way to end the session.

The user input will be the selected note.\n\n"
                           (format "The current date and time is %s.\n"
                                   (format-time-string "%F %R"))
                           (format "Some notes matching the tags or context: %s\n"
                                   context-notes-json)
                           (format
                            "The note hierarchy around the current note: %s\n"
                            hierarchy-json))))
      (let* ((pending-position
              (cdr (or (ekg--note-region-at-point)
                       (cons (point-max) (point-max)))))
             (overlay (make-overlay pending-position pending-position nil nil t)))
        (overlay-put overlay 'after-string
                     (propertize "\n[LLM response computing]\n" 'face 'shadow))
        (ekg-agent--iterate (llm-make-chat-prompt
                             current-note-json
                             :context prompt
                             :tools
                             (ekg-agent--tools
                              (list ekg-agent-tool-save-response))
                             :tool-options (make-llm-tool-options :tool-choice 'auto))
                            0
                            :status-callback
                            (ekg-agent--make-status-callback
                             (lambda (status)
                               (cond
                                ((eq status 'error)
                                 (ekg-llm--set-response-failure
                                  overlay "Agent"
                                  (if ekg-agent--last-error
                                      (ekg-llm--error-description
                                       (car ekg-agent--last-error)
                                       (cdr ekg-agent--last-error))
                                    "See the agent log for details.")))
                                ((and (stringp status)
                                      (string-prefix-p "stopped" status))
                                 (ekg-llm--set-response-failure
                                  overlay "Agent" status))
                                (t
                                 (delete-overlay overlay)))))
                            :end-tools '("respond_to_current_note")
                            :provider provider)))))

(defun ekg-agent-notes-respond (request prompt-tags &optional arg)
  "Ask the agent to respond to the note at point.
REQUEST describes the response to create.  PROMPT-TAGS select reusable
instructions from notes tagged with `ekg-llm-prompt-tag'.  With prefix
ARG, also let the user select the provider when multiple providers are
configured."
  (interactive (ekg-llm--read-response-arguments) ekg-notes-mode)
  (let ((note (ekg-current-note-or-error)))
    (ekg-agent--respond-to-note
     note
     (ekg-llm--instructions-with-request
      (ekg-llm-instructions-for-tags prompt-tags)
      request)
     (ekg-agent--read-provider-for-prefix arg))))

(defun ekg-agent-note-response (&optional arg)
  "Ask the agent to respond to the note at point in a notes buffer.
ARG is the prefix argument passed to `ekg-agent-notes-respond'.

This compatibility command now delegates to
`ekg-agent-notes-respond'; responses can only be requested from an
`ekg-notes-mode' buffer."
  (interactive "P" ekg-notes-mode)
  (unless (derived-mode-p 'ekg-notes-mode)
    (user-error "Request agent responses from an EKG notes buffer"))
  (let ((current-prefix-arg arg))
    (call-interactively #'ekg-agent-notes-respond)))

(define-key ekg-notes-mode-map (kbd ".") #'ekg-agent-notes-respond)

(defun ekg-agent-show-internal-notes ()
  "Show notes with agent internal tags."
  (interactive)
  (ekg-show-notes-with-tag ekg-agent-self-info-tag))

;;;###autoload
(defun ekg-agent-add-note (text tags mode)
  "Add a note from an agent with TEXT, TAGS, and MODE.

TAGS should be a list of tag strings.  MODE should be a symbol like
`org-mode', `markdown-mode', or `text-mode'.  Returns the note
ID on success, signals an error on failure.

This function automatically:
- Adds the `ekg-agent-author-tag' to the tags
- Applies all functions from `ekg-capture-auto-tag-funcs' (e.g., date tags)

This is intended to be used from the command-line so agents can easily
add notes to ekg."
  (ekg-connect)
  (let* ((mode-sym (if (stringp mode) (intern mode) mode))
         ;; Apply auto-tag functions (e.g., date tags)
         (auto-tags (mapcan (lambda (f) (funcall f)) ekg-capture-auto-tag-funcs))
         (all-tags (seq-uniq (append tags auto-tags (list ekg-agent-author-tag))))
         (note (ekg-note-create :text text
                                :mode mode-sym
                                :tags all-tags)))
    (ekg-save-note note)
    (message "Agent note created with ID: %s" (ekg-note-id note))
    (ekg-note-id note)))

(defun ekg-agent--filter-properties (props)
  "Filter PROPS plist, removing large internal properties like embeddings."
  (let (result)
    (cl-loop for (key val) on props by #'cddr
             unless (eq key :embedding/embedding)
             do (setq result (plist-put result key val)))
    result))

(defun ekg-agent--note-to-alist (note &optional max-words)
  "Convert NOTE to an alist suitable for JSON encoding.
If MAX-WORDS is specified, truncate the text to that many words."
  (let* ((ekg-truncation-method 'word)
         (text (or (ekg-note-text note) ""))
         (truncated-text (if (and max-words (> (length text) 0))
                             (ekg-truncate-at text max-words "…")
                           text)))
    `((id . ,(ekg-note-id note))
      (text . ,truncated-text)
      (mode . ,(symbol-name (ekg-note-mode note)))
      (tags . ,(ekg-note-tags note))
      (creation_time . ,(ekg-note-creation-time note))
      (modified_time . ,(ekg-note-modified-time note))
      (properties . ,(ekg-agent--filter-properties (ekg-note-properties note))))))

(defun ekg-agent--notes-to-json (notes &optional max-words)
  "Convert list of NOTES to a JSON array string.
If MAX-WORDS is specified, truncate each note's text to that many words."
  (json-encode (mapcar (lambda (note)
                         (ekg-agent--note-to-alist note max-words))
                       notes)))

(cl-defun ekg-agent--get-notes (&key tags any-tags note-id semantic-search text-search latest (num 10))
  "Get notes from ekg based on search criteria.

This is a helper function that returns a list of note objects.
Use `ekg-agent-read-notes' for CLI access with JSON output.

This function supports multiple modes of operation:

1. By tags (AND): Provide TAGS as a list of tag strings.
2. By tags (OR): Provide ANY-TAGS as a list of tag strings.
3. By note ID: Provide NOTE-ID as a number or string.
4. By semantic search: Provide SEMANTIC-SEARCH as a query string.
5. By text search: Provide TEXT-SEARCH as a query string.
6. Latest modified: Provide LATEST as non-nil.

NUM is the maximum number of notes to return (default 10).

Returns a list of note objects."
  (ekg-connect)
  ;; The agent must be able to find its own self-info notes even when
  ;; searching by other tags.  ekg-hidden-tags causes notes with
  ;; agent/self-info to be filtered out of normal tag queries, so we
  ;; remove that tag from the hidden list within agent tool context.
  (let ((ekg-hidden-tags (remove ekg-agent-self-info-tag ekg-hidden-tags)))
    (cond
     ;; Latest modified notes
     (latest
      (ekg-get-latest-modified num))

     ;; Read by note ID
     (note-id
      (let ((note (ekg-agent--get-note-with-id note-id)))
        (if note
            (list note)
          (error "Note with ID %s not found" note-id))))

     ;; Semantic search (requires embeddings)
     (semantic-search
      (unless ekg-embedding-provider
        (error "Semantic search requires ekg-embedding-provider to be configured"))
      (let ((embedding (llm-embedding ekg-embedding-provider semantic-search)))
        (delq nil (mapcar #'ekg-get-note-with-id
                          (ekg-embedding-n-most-similar-notes embedding num)))))

     ;; Text search (full-text search)
     (text-search
      (seq-take
       (seq-filter #'ekg-note-active-p
                   (delq nil (mapcar #'ekg-get-note-with-id
                                     (triples-fts-query-subject ekg-db text-search ekg-query-pred-abbrevs))))
       num))

     ;; Tag-based search with OR logic (already sorted by creation time)
     (any-tags
      (seq-take (ekg-get-notes-with-any-tags
                 (seq-difference any-tags ekg-hidden-tags))
                num))

     ;; Tag-based search (AND logic)
     (tags
      (unless (seq-intersection tags ekg-hidden-tags)
        (seq-take (sort (ekg-get-notes-with-tags tags)
                        #'ekg-sort-by-creation-time)
                  num)))

     ;; No search criteria
     (t
      (error "Must provide tags, any-tags, note-id, semantic-search, text-search, or latest")))))

;;;###autoload
(cl-defun ekg-agent-read-notes (&key tags note-id semantic-search text-search latest (num 10) (max-words 100))
  "Read notes from ekg and return as JSON.

This function supports multiple modes of operation:

1. By tags (AND): Provide TAGS as a list of tag strings.
2. By note ID: Provide NOTE-ID as a number or string.
3. By semantic search: Provide SEMANTIC-SEARCH as a query string.
4. By text search: Provide TEXT-SEARCH as a query string.
5. Latest modified: Provide LATEST as non-nil.

NUM is the maximum number of notes to return (default 10).
MAX-WORDS is the maximum number of words per note text (default 100).

Returns a JSON string containing an array of note objects.
Each note object contains: id, text, mode, tags, creation_time, modified_time.

This is intended to be used from the command-line so agents can read
notes from ekg."
  (let ((notes (ekg-agent--get-notes :tags tags
                                     :note-id note-id
                                     :semantic-search semantic-search
                                     :text-search text-search
                                     :latest latest
                                     :num num)))
    (ekg-agent--notes-to-json notes max-words)))

;; ekg-org integration

(defun ekg-agent-org--normalize-tool-tags (tags)
  "Return TAGS as a plain list of strings."
  (cond
   ((vectorp tags) (append tags nil))
   ((listp tags) tags)
   ((stringp tags) (list tags))
   (t nil)))

(defun ekg-agent-org--save-item (title content tags parent-id status
                                       deadline scheduled)
  "Create TITLE under PARENT-ID with CONTENT and TAGS, returning its note ID."
  (let* ((status (if (and status (not (string-empty-p status)))
                     status
                   (ekg-agent--org-default-todo-keyword)))
         (parent-id (and parent-id
                         (not (member parent-id '(0 "0" "")))
                         (if-let* ((parent-note (ekg-agent--get-note-with-id parent-id)))
                             (ekg-note-id parent-note)
                           parent-id)))
         (note (ekg-note-create
                :text (or content "")
                :tags (cl-remove-duplicates
                       (append (list ekg-org-task-tag ekg-agent-author-tag)
                               (ekg-agent-org--normalize-tool-tags tags)
                               (list (concat ekg-org-state-tag-prefix
                                             (downcase status))))
                       :test #'string=)
                :properties (list :titled/title (list title)))))
    (when parent-id
      (ekg-note-set-parent note parent-id))
    ;; Assign sort-order at the end of existing siblings.
    (let* ((siblings (if parent-id
                         (ekg-org-view--sorted-children parent-id)
                       (ekg-org-view--sorted-top-level)))
           (last-id (when siblings
                      (ekg-note-id (car (last siblings)))))
           (sort-order (if siblings
                           (ekg-org-view--assign-order-after siblings last-id)
                         0)))
      (setf (ekg-note-properties note)
            (plist-put (ekg-note-properties note) :org/sort-order sort-order)))
    (when (and deadline (not (string-empty-p deadline)))
      (setf (ekg-note-properties note)
            (plist-put (ekg-note-properties note)
                       :org/deadline (ekg-org--to-timestamp deadline))))
    (when (and scheduled (not (string-empty-p scheduled)))
      (setf (ekg-note-properties note)
            (plist-put (ekg-note-properties note)
                       :org/scheduled (ekg-org--to-timestamp scheduled))))
    (ekg-save-note note)
    (ekg-note-id note)))

(defun ekg-agent-org--org-note-title (content)
  "Return the #+TITLE from CONTENT, if present."
  (let ((case-fold-search t))
    (when (string-match "^#\\+TITLE:[\t ]*\\(.+\\)$" content)
      (string-trim (match-string 1 content)))))

(defun ekg-agent-org--clean-heading-title (title)
  "Strip trailing org tags from heading TITLE."
  (string-trim
   (replace-regexp-in-string
    "[\t ]+:[[:alnum:]_@#%]+\\(?::[[:alnum:]_@#%]+\\)*:[\t ]*\\'"
    ""
    title)))

(defun ekg-agent-org--parse-note-headings (content)
  "Parse org task headings from CONTENT.
Return a list of plists with :level, :status, :title, and :content."
  (let ((todo-regexp (or (ekg-agent--org-todo-keyword-regexp)
                         (regexp-quote
                          (ekg-agent--org-default-todo-keyword))))
        (default-status (ekg-agent--org-default-todo-keyword))
        headings current body)
    (dolist (line (split-string content "\n"))
      (if (string-match
           (format "^\\(\\*+\\)[\t ]+\\(?:\\(%s\\)[\t ]+\\)?\\(.+\\)$"
                   todo-regexp)
           line)
          (progn
            (when current
              (setq current
                    (plist-put current :content
                               (string-trim
                                (string-join (nreverse body) "\n"))))
              (push current headings))
            (setq current
                  (list :level (length (match-string 1 line))
                        :status (or (match-string 2 line) default-status)
                        :title (ekg-agent-org--clean-heading-title
                                (match-string 3 line))
                        :content ""))
            (setq body nil))
        (when current
          (push line body))))
    (when current
      (setq current
            (plist-put current :content
                       (string-trim (string-join (nreverse body) "\n"))))
      (push current headings))
    (nreverse headings)))

(defun ekg-agent-org--create-items-from-note-content (tags content)
  "Create org task items with TAGS from `org-mode' note CONTENT.
This is a compatibility path for models that call `create_note' with
TODO headings after the user asked for org task management."
  (let* ((tags (ekg-agent-org--normalize-tool-tags tags))
         (headings (ekg-agent-org--parse-note-headings content))
         (title (ekg-agent-org--org-note-title content))
         min-level
         needs-parent
         (created nil)
         (stack nil)
         parent-id)
    (unless headings
      (error "No org TODO headings found in create_note content"))
    (setq min-level (apply #'min (mapcar (lambda (heading)
                                           (plist-get heading :level))
                                         headings)))
    (setq needs-parent (and title (> (length headings) 1)))
    (when needs-parent
      (setq parent-id
            (ekg-agent-org--save-item
             title
             "Parent task created from org TODO note content."
             tags nil (ekg-agent--org-default-todo-keyword) nil nil))
      (push (cons parent-id title) created)
      (push (cons (1- min-level) parent-id) stack))
    (dolist (heading headings)
      (let* ((level (plist-get heading :level))
             (status (plist-get heading :status))
             (heading-title (plist-get heading :title))
             (body (plist-get heading :content))
             (parent (or (cdr (assoc (1- level) stack))
                         (and needs-parent (= level min-level) parent-id)))
             (id (ekg-agent-org--save-item heading-title body tags parent
                                           status nil nil)))
        (push (cons id heading-title) created)
        (setq stack (assq-delete-all level stack))
        (push (cons level id) stack)))
    (when (buffer-live-p ekg-agent--current-log-buffer)
      (ekg-agent--record-tool-completion
       ekg-agent--current-log-buffer "add_org_item"
       "Created org task items from create_note org headings"))
    (format
     (concat
      "Converted org TODO note content into org task items: %s. "
      "Use these IDs with set_org_item_status after completing the work.")
     (mapconcat (lambda (item)
                  (format "%s (%s)" (car item) (cdr item)))
                (nreverse created)
                ", "))))

(defun ekg-agent-org--tool-add-item (title &optional content tags parent-id
                                           status deadline scheduled)
  "Add a new org task item to EKG.

TITLE is the task title.
CONTENT is the task content/description.
TAGS is a list of additional tags.
PARENT-ID is the parent task ID (nil for no parent)
STATUS is the task status (will be converted to uppercase).
DEADLINE is the deadline timestamp string (ignored if empty).
SCHEDULED is the scheduled timestamp string (ignored if empty)."
  (ekg-agent--with-error-as-text
    (format "Added note with ID %s"
            (ekg-agent-org--save-item title content tags parent-id status
                                      deadline scheduled))))

(defconst ekg-agent-org-tool-add-task
  (llm-make-tool
   :function #'ekg-agent-org--tool-add-item
   :name "add_org_item"
   :description "Add a new ekg-based org-mode task item, for use with `ekg-org'"
   :args
   '((:name "title" :type string :description "The title/headline of the task")
     (:name "content" :type string :description "The content/description of the task" :optional t)
     (:name "tags" :type array :items (:type string)
            :description "Additional tags for the task (org tags and agent tags will be added automatically)" :optional t)
     (:name "parent_id" :type string :description "The parent task ID if exists" :optional t)
     (:name "status" :type string :description "The task status (TODO, DONE, etc.), will default to TODO if not set" :optional t)
     (:name "deadline" :type string :description "The deadline timestamp in ISO 8601 format" :optional t)
     (:name "scheduled" :type string :description "The scheduled timestamp in ISO 8601 format" :optional t))))

;; Shared plan contract and transactional importer for the agent and CLI.

(defconst ekg-org-plan-schema
  '(:type "object" :additionalProperties :json-false
          :required ["version" "tasks"]
          :properties
          (:version (:type "integer" :enum [1])
                    :tasks
                    (:type "array" :minItems 1 :items
                           (:type "object" :additionalProperties :json-false
                                  :required ["id" "parent" "title" "content" "execution" "depends_on" "tags"]
                                  :properties
                                  (:id (:type "string" :minLength 1)
                                       :parent (:type ["string" "null"])
                                       :title (:type "string" :minLength 1)
                                       :content (:type "string")
                                       :execution (:type "string" :enum ["sequential" "parallel"])
                                       :depends_on (:type "array" :items (:type "string"))
                                       :tags (:type "array" :items (:type "string")))))))
  "JSON Schema for version 1 plans.
When planning without an existing parent task, exactly one task has a
null parent.  When planning under an existing task, top-level tasks set
parent to that task's ID.  IDs become the created notes' IDs.
Array order defines sibling order; execution describes a node's children.
Dependencies name tasks that must finish before this task starts.")

(defun ekg-org-plan--validate (plan &optional parent-id)
  "Validate parsed PLAN under optional PARENT-ID and return its tasks."
  (unless (and (hash-table-p plan) (equal (gethash "version" plan) 1)
               (vectorp (gethash "tasks" plan))
               (> (length (gethash "tasks" plan)) 0))
    (error "Expected version 1 plan with a nonempty tasks array"))
  (maphash (lambda (key _)
             (unless (member key '("version" "tasks"))
               (error "Unknown plan field %s" key))) plan)
  (let ((tasks (append (gethash "tasks" plan) nil))
        (parent-key (when parent-id (format "%s" parent-id)))
        (by-id (make-hash-table :test #'equal))
        (edges (make-hash-table :test #'equal))
        (children (make-hash-table :test #'equal))
        roots)
    (dolist (task tasks)
      (unless (hash-table-p task) (error "Task must be an object"))
      (maphash (lambda (key _)
                 (unless (member key '("id" "parent" "title" "content"
                                       "execution" "depends_on" "tags"))
                   (error "Unknown task field %s" key))) task)
      (dolist (key '("id" "title" "content" "execution"))
        (unless (stringp (gethash key task)) (error "Missing string %s" key)))
      (let ((id (gethash "id" task)))
        (when (or (string-empty-p id) (gethash id by-id)
                  (and parent-key (equal id parent-key))
                  (string-empty-p (string-trim (gethash "title" task))))
          (error "Empty or duplicate task ID/title: %s" id))
        (unless (and (member (gethash "execution" task)
                             '("sequential" "parallel"))
                     (vectorp (gethash "depends_on" task))
                     (vectorp (gethash "tags" task []))
                     (seq-every-p #'stringp (gethash "tags" task []))
                     (not (eq (gethash "parent" task 'missing) 'missing)))
          (error "Invalid execution, parent, depends_on or tags for %s" id))
        (puthash id task by-id)))
    (dolist (task tasks)
      (let ((id (gethash "id" task)) (parent (gethash "parent" task)))
        (if (equal parent parent-key)
            (push id roots)
          (unless (and parent (gethash parent by-id))
            (error "Unknown parent %s" parent))
          (puthash parent (append (gethash parent children) (list id)) children))
        (dolist (dep (append (gethash "depends_on" task) nil))
          (unless (and (stringp dep) (gethash dep by-id))
            (error "Unknown dependency %s" dep)))))
    (if parent-key
        (unless roots
          (error "Plan must have at least one task under %s" parent-key))
      (unless (= (length roots) 1)
        (error "Plan must have exactly one root")))
    ;; Model start/finish events: a group finishes after all its children;
    ;; children start after their group starts.  This catches dependency
    ;; cycles involving ancestor groups as well as ordinary task cycles.
    (cl-labels ((edge (a b) (puthash a (cons b (gethash a edges)) edges)))
      (when (and parent-id
                 (let ((parent (and ekg-db (ekg-get-note-with-id parent-id))))
                   (or (null parent)
                       (eq (ekg-org-dependency-type parent) 'sequential))))
        (cl-loop for (a b) on (reverse roots) while b
                 do (edge (cons a 'finish) (cons b 'start))))
      (dolist (task tasks)
        (let* ((id (gethash "id" task)) (kids (gethash id children)))
          (edge (cons id 'start) (cons id 'finish))
          (dolist (kid kids)
            (edge (cons id 'start) (cons kid 'start))
            (edge (cons kid 'finish) (cons id 'finish)))
          (when (equal (gethash "execution" task) "sequential")
            (cl-loop for (a b) on kids while b
                     do (edge (cons a 'finish) (cons b 'start))))
          (dolist (dep (append (gethash "depends_on" task) nil))
            (edge (cons dep 'finish) (cons id 'start))))))
    (let ((colors (make-hash-table :test #'equal)))
      (cl-labels ((visit (node)
                    (when (eq (gethash node colors) 'gray)
                      (error "Cycle in plan at %s" (car node)))
                    (unless (gethash node colors)
                      (puthash node 'gray colors)
                      (mapc #'visit (gethash node edges))
                      (puthash node 'black colors))))
        (maphash (lambda (node _) (visit node)) edges)))
    tasks))

(defun ekg-org-plan-import (json tags &optional parent-id)
  "Import version 1 plan JSON with TAGS under optional PARENT-ID.
Return an alist mapping document task IDs to created note IDs.  All
notes start as TODO, ordered after the existing children of PARENT-ID,
or after existing top-level tasks.  Validate the whole graph before
creating notes."
  (unless (and (listp tags) (seq-every-p #'stringp tags))
    (error "Tags must be a list of strings"))
  (setq tags (delete "org/task" (mapcar #'ekg--normalize-tag tags)))
  (when (seq-some (lambda (tag) (string-prefix-p "org/" tag)) tags)
    (error "Plan tags must not override internal org tags"))
  (ekg-connect)
  (ekg-org-add-schema)
  (when parent-id
    (let ((parent (ekg-agent--get-note-with-id parent-id)))
      (unless (and parent (ekg-org--org-note-p parent))
        (error "Parent %s is not an Org task" parent-id))
      (setq parent-id (ekg-note-id parent))))
  (let* ((plan (json-parse-string json :null-object nil :false-object :json-false))
         (tasks (ekg-org-plan--validate plan parent-id))
         (parent-key (when parent-id (format "%s" parent-id)))
         (sort-order-offset (ekg-org--next-sort-order parent-id))
         (notes (make-hash-table :test #'equal))
         result)
    (dolist (task tasks)
      (let ((task-id (gethash "id" task))
            (task-tags (mapcar #'ekg--normalize-tag
                               (append (gethash "tags" task []) nil))))
        (when (seq-some (lambda (tag)
                          (and (string-prefix-p "org/" tag)
                               (not (equal tag ekg-agent-org-user-task-tag))))
                        task-tags)
          (error "Task %s has a reserved org tag" task-id))
        (when (ekg-note-with-id-exists-p task-id)
          (error "Task ID %s already exists" task-id))
        (puthash task-id
                 (ekg-note-create
                  :id task-id
                  :text (gethash "content" task) :mode 'org-mode
                  :tags (seq-uniq
                         (append '("org/task" "org/state/todo")
                                 (list ekg-agent-author-tag)
                                 tags task-tags))
                  :properties (list :titled/title
                                    (list (gethash "title" task))))
                 notes)
        (push (cons task-id task-id) result)))
    (cl-loop for task in tasks for order from 0
             for note = (gethash (gethash "id" task) notes)
             for task-parent = (gethash "parent" task)
             do
             (setf (ekg-note-properties note)
                   (append (ekg-note-properties note)
                           (list :org/sort-order (+ order sort-order-offset)
                                 :org/depends-on
                                 (append (gethash "depends_on" task) nil))
                           (when task-parent
                             (list :hierarchy/parent
                                   (if (and parent-key
                                            (equal task-parent parent-key))
                                       parent-id
                                     task-parent)))))
             (ekg-org-set-dependency-type
              note (intern (gethash "execution" task))))
    (let ((save-hooks ekg-note-save-hook)
          (embedding-hook
           (memq 'ekg-embedding-generate-for-note-async ekg-note-pre-save-hook))
          (ekg-note-pre-save-hook
           (remq 'ekg-embedding-generate-for-note-async ekg-note-pre-save-hook))
          (ekg-note-save-hook nil)
          (ekg-org--inhibit-view-refresh t))
      ;; Avoid backups and externally observable save hooks before commit.
      (cl-letf (((symbol-function 'ekg-backup) #'ignore))
        (with-temp-buffer
          (triples-with-transaction ekg-db
                                    ;; triples' builtin backend does not nest transactions: an
                                    ;; inner commit otherwise commits the outer transaction too.
                                    ;; Join nested saves on this connection to our transaction.
                                    (let ((transaction (symbol-function 'triples--with-transaction)))
                                      (cl-letf (((symbol-function 'triples--with-transaction)
                                                 (lambda (db body)
                                                   (if (eq db ekg-db) (funcall body)
                                                     (funcall transaction db body)))))
                                        (dolist (task tasks)
                                          (ekg-save-note (gethash (gethash "id" task) notes))))))))
      (dolist (task tasks)
        (dolist (hook (append (when embedding-hook
                                '(ekg-embedding-generate-for-note-async))
                              save-hooks))
          (condition-case err
              (funcall hook (gethash (gethash "id" task) notes))
            (error (warn "Plan committed; save hook failed: %s" err))))))
    (dolist (action '(ekg-backup ekg-org-view--refresh-all))
      (condition-case err
          (funcall action)
        (error (warn "Plan committed; %s failed: %s" action err))))
    (nreverse result)))

(defcustom ekg-agent-plan-provider nil
  "Provider for researching and generating Org task plans.
When nil, use the normal agent provider selected from `ekg-llm-provider'."
  :type 'sexp
  :group 'ekg)

(defcustom ekg-agent-org-plan-reasoning 'maximum
  "Reasoning effort for structured task-plan generation."
  :type '(choice (const nil) (const none) (const light)
                 (const medium) (const maximum))
  :group 'ekg)

(defcustom ekg-agent-org-plan-parameters nil
  "Provider-specific parameters for structured task-plan generation."
  :type '(alist :key-type symbol :value-type sexp)
  :group 'ekg)

(defun ekg-agent-org--log-plan-progress (owner stage started &optional research)
  "Log planning STAGE in OWNER with elapsed time since STARTED.
When RESEARCH is a prompt, also report how many tool calls have returned."
  (when (buffer-live-p owner)
    (let ((message
           (format "Plan: %s (%ds elapsed%s)."
                   stage (max 0 (floor (- (float-time) started)))
                   (if research
                       (format "; research tool calls returned: %d"
                               (cl-loop
                                for interaction in
                                (llm-chat-prompt-interactions research)
                                sum (length
                                     (llm-chat-prompt-interaction-tool-results
                                      interaction))))
                     "")))
          (ekg-agent--current-log-buffer owner))
      (with-current-buffer owner
        (setq ekg-agent--current-activity message)
        (ekg-agent--log "%s" message)
        (ekg-agent--record-status-update)
        (force-mode-line-update)))))

(defun ekg-agent-org--planning-note (parent-id)
  "Return the planning checkpoint child of PARENT-ID, if it exists."
  (seq-find (lambda (note)
              (member ekg-agent-planning-tag (ekg-note-tags note)))
            (ekg-org-get-child-notes-of-id parent-id)))

(defun ekg-agent-org--plan-research-text (prompt)
  "Return the available research notes and tool results from PROMPT."
  (string-join
   (cl-loop for interaction in (llm-chat-prompt-interactions prompt)
            for content = (llm-chat-prompt-interaction-content interaction)
            append
            (append
             (when (and (eq (llm-chat-prompt-interaction-role interaction)
                            'assistant)
                        (stringp content)
                        (not (string-empty-p content)))
               (list content))
             (mapcar
              (lambda (result)
                (format "** %s\n\n%s"
                        (llm-chat-prompt-tool-result-tool-name result)
                        (llm-chat-prompt-tool-result-result result)))
              (llm-chat-prompt-interaction-tool-results interaction))))
   "\n\n"))

(defun ekg-agent-org--planning-note-content (description stage started
                                                         &optional research detail)
  "Build planning checkpoint content for DESCRIPTION.
STAGE and STARTED describe progress.  RESEARCH optionally supplies a
prompt whose available findings are saved.  DETAIL optionally adds notes."
  (concat
   "* Planning checkpoint\n\n"
   (format "Task: %s\n\n" description)
   (format "Stage: %s\n" stage)
   (format "Started: %s\n" (format-time-string "%F %T" (seconds-to-time started)))
   (when detail (format "\n%s\n" detail))
   (when research
     (let ((text (ekg-agent-org--plan-research-text research)))
       (unless (string-empty-p text)
         (format "\n* Research so far\n\n%s\n" text))))
   "\nThis note is the planning checkpoint.  It is updated while planning runs.\n"))

(defun ekg-agent-org--save-planning-note (note content &optional done)
  "Save planning NOTE with CONTENT and set its state to DONE or TODO."
  (setf (ekg-note-text note) content)
  (setf (ekg-note-tags note)
        (cons (concat ekg-org-state-tag-prefix (if done "done" "todo"))
              (seq-remove (lambda (tag)
                            (string-prefix-p ekg-org-state-tag-prefix tag))
                          (ekg-note-tags note))))
  (ekg-save-note note)
  note)

(defun ekg-agent-org--create-planning-note (parent-id tags)
  "Create a planning checkpoint child under PARENT-ID with TAGS."
  (let* ((parent (ekg-get-note-with-id parent-id))
         (title (format "Plan: %s" (ekg-org--note-title parent)))
         (note (ekg-note-create
                :text "Planning started.\n" :mode 'org-mode
                :tags (seq-uniq
                       (append (list "org/task" "org/state/todo"
                                     ekg-agent-author-tag ekg-agent-planning-tag)
                               (mapcar #'ekg--normalize-tag tags)))
                :properties (list :titled/title (list title)
                                  :hierarchy/parent parent-id
                                  :org/sort-order
                                  (ekg-org--next-sort-order parent-id)))))
    (ekg-save-note note)
    note))

(defun ekg-agent-org--cancel-plan-timers (owner)
  "Cancel all plan progress timers owned by OWNER."
  (when (buffer-live-p owner)
    (dolist (timer (buffer-local-value 'ekg-agent--plan-progress-timers owner))
      (ignore-errors (cancel-timer timer)))
    (with-current-buffer owner
      (setq ekg-agent--plan-progress-timers nil))))

(defconst ekg-agent-org-tool-finish-plan
  (make-llm-tool
   :name "finish_plan"
   :description "Return the complete task plan as structured JSON."
   :args
   '((:name "plan" :type string
            :description "Complete version 1 plan JSON object: {\"version\":1,\"tasks\":[{\"id\":\"...\",\"parent\":\"... or null\",\"title\":\"...\",\"content\":\"...\",\"execution\":\"sequential|parallel\",\"depends_on\":[\"...\"],\"tags\":[\"...\"]}]}."))
   :function (lambda (&rest _) "Plan received."))
  "Tool used to collect the final structured plan from the model.")

(defun ekg-agent-org--plan-graph-context (parent-id id-prefix)
  "Return the context for the task-graph request.
PARENT-ID is the existing task ID, or nil.  ID-PREFIX is the unique
prefix for generated task IDs."
  (concat ekg-agent-plan-instructions
          "\n\n"
          (if parent-id
              (format
               "Do not generate a top-level wrapper task for the task being planned. Instead, top-level tasks in the plan must be direct children of the existing task and set `parent` to %S.\n"
               (format "%s" parent-id))
            "Include a single root task with `parent` set to null, and make all other tasks descend from it.\n")
          (format
           "Prefix every task `id` with \"%s-\" (for example, \"%s-1\") so that task IDs are globally unique.\n"
           id-prefix id-prefix)
          (format
           "If you need a human to do work, such as answer a design or tradeoff
question that cannot be resolved from the codebase, or perform an action
an agent cannot, tag the task with the %s tag, state the options and
tradeoffs in its content, and make dependent tasks list it in `depends_on`."
           ekg-agent-org-user-task-tag)))

(defun ekg-agent-org--plan-graph-prompt (description research-summary
                                                     parent-id context reasoning
                                                     parameters parse-error)
  "Build the task-graph prompt for DESCRIPTION and RESEARCH-SUMMARY.
PARENT-ID, CONTEXT, REASONING, and PARAMETERS configure the request.
PARSE-ERROR, when non-nil, tells the model to repair its previous
structured response without repeating research."
  (llm-make-chat-prompt
   (concat
    (format "Original EKG task ID: %s\nTask: %s\n\nResearch summary:\n%s\n"
            (or parent-id "none") description research-summary)
    (when parse-error
      (format "\nThe previous graph response could not be used: %s\nReturn a complete JSON object matching the schema. Do not repeat research.\n"
              parse-error)))
   :context context
   :tools (list ekg-agent-org-tool-finish-plan)
   :tool-options (make-llm-tool-options :tool-choice "finish_plan")
   :reasoning reasoning
   :non-standard-params parameters))

(defun ekg-agent-org--plan-tool-arg (args name)
  "Return the tool argument NAME from tool ARGS, tolerating alist forms."
  (or (cdr (assq (intern name) args))
      (cdr (assoc name args))
      (plist-get args (intern name))))

(defun ekg-agent-org--request-plan-graph (provider prompt timeout
                                                   on-success on-error state-buf)
  "Request one task graph from PROVIDER with PROMPT.
TIMEOUT limits the request.  ON-SUCCESS receives the response and
ON-ERROR receives a type and message.  STATE-BUF tracks the request for
cancellation."
  (let* ((done nil)
         (request nil)
         (timer (when timeout
                  (run-at-time
                   timeout nil
                   (lambda ()
                     (unless done
                       (setq done t)
                       (when request
                         (ignore-errors (llm-cancel-request request)))
                       (funcall on-error 'timeout
                                "Task-graph generation timed out")))))))
    (condition-case sync-err
        (setq request
              (llm-chat-async
               provider prompt
               (lambda (result)
                 (unless done
                   (setq done t)
                   (when timer (cancel-timer timer))
                   (let* ((tool-uses (plist-get result :tool-uses))
                          (tool-use (seq-find
                                     (lambda (use)
                                       (equal (plist-get use :name) "finish_plan"))
                                     tool-uses))
                          (args (plist-get tool-use :args))
                          (json (ekg-agent-org--plan-tool-arg args "plan")))
                     (if (and (stringp json) (not (string-empty-p json)))
                         (funcall on-success json)
                       (funcall on-error
                                'invalid-response
                                "The model did not call finish_plan with a plan")))))
               (lambda (type err)
                 (unless done
                   (setq done t)
                   (when timer (cancel-timer timer))
                   (funcall on-error type err)))
               t))
      (error
       (unless done
         (setq done t)
         (when timer (cancel-timer timer))
         (funcall on-error 'error (error-message-string sync-err)))))
    (when (and state-buf (buffer-live-p state-buf))
      (with-current-buffer state-buf
        (push request ekg-agent--tool-processes)))
    request))

(defun ekg-agent-org--attempt-plan-graph (provider description research-summary
                                                   parent-id tags context reasoning
                                                   parameters max-attempts
                                                   attempt parse-error on-success
                                                   on-failure state-buf cancelled-p)
  "Generate a graph with PROVIDER for DESCRIPTION and RESEARCH-SUMMARY.
PARENT-ID and TAGS configure import.  CONTEXT, REASONING and PARAMETERS
configure the prompt.  Retry up to
MAX-ATTEMPTS, starting at ATTEMPT, reporting PARSE-ERROR to the model.
ON-SUCCESS receives the imported ID mapping; ON-FAILURE receives a reason.
STATE-BUF tracks requests.  CANCELLED-P prevents requests and imports
when the session has stopped.  Reuse research on every attempt."
  (if (funcall cancelled-p)
      (funcall on-failure "Plan cancelled")
    (let ((prompt (ekg-agent-org--plan-graph-prompt
                   description research-summary parent-id context reasoning
                   parameters parse-error)))
      (ekg-agent-org--request-plan-graph
       provider prompt ekg-agent-plan-graph-timeout-seconds
       (lambda (json)
         (if (funcall cancelled-p)
             (funcall on-failure "Plan cancelled")
           (let ((ids nil)
                 (import-error nil))
             (condition-case err
                 (setq ids (ekg-org-plan-import json (append tags nil)
                                                parent-id))
               (error (setq import-error err)))
             (if import-error
                 (if (< attempt max-attempts)
                     (ekg-agent-org--attempt-plan-graph
                      provider description research-summary parent-id tags
                      context reasoning parameters max-attempts
                      (1+ attempt) (error-message-string import-error)
                      on-success on-failure state-buf cancelled-p)
                   (funcall on-failure
                            (format "Task-graph generation failed after %d attempt(s): %s"
                                    attempt (error-message-string import-error))))
               (funcall on-success ids)))))
       (lambda (type err)
         (let ((message (format "%s" err)))
           (if (and (< attempt max-attempts)
                    (or (eq type 'timeout)
                        (eq type 'invalid-response)
                        (ekg-agent--transient-error-p message)))
               (ekg-agent-org--attempt-plan-graph
                provider description research-summary parent-id tags context
                reasoning parameters max-attempts (1+ attempt)
                message on-success on-failure state-buf cancelled-p)
             (funcall on-failure
                      (format "Task-graph request failed after %d attempt(s): %s"
                              attempt message)))))
       state-buf))))

(defun ekg-agent-org--create-plan (callback description tags &optional parent-id)
  "Research DESCRIPTION, synthesize a plan, and import it with TAGS.
When PARENT-ID is non-nil, attach the plan root to that Org task and
keep a planning checkpoint child.  Call CALLBACK once with the created
ID mapping or an error/deferred message."
  (let* ((parent (and parent-id (ekg-get-note-with-id parent-id)))
         (planning (and parent-id (ekg-agent-org--planning-note parent-id)))
         (existing-children
          (and parent-id
               (seq-remove (lambda (note)
                             (member ekg-agent-planning-tag
                                     (ekg-note-tags note)))
                           (ekg-org-get-child-notes-of-id parent-id)))))
    (cond
     ((and parent-id (not parent))
      (funcall callback (format "Error: No task found with ID %s" parent-id)))
     ((and planning (not (ekg-org-task-done-p planning)))
      (funcall callback
               (format "Planning is already a separate task: %s (%s).  It was left for a focused planning pass; no new planning was started."
                       (ekg-note-id planning) (ekg-org--note-title planning))))
     (t
      (let* ((provider (or ekg-agent-plan-provider (ekg-agent--provider)))
             (reasoning ekg-agent-org-plan-reasoning)
             (parameters (copy-tree ekg-agent-org-plan-parameters))
             (ekg-agent--task-directory
              (or ekg-agent--task-directory
                  (when parent-id
                    (ekg-org-working-directory (ekg-get-note-with-id parent-id)))))
             (default-directory (or ekg-agent--task-directory default-directory))
             (owner ekg-agent--current-log-buffer)
             (owner-start (when (buffer-live-p owner)
                            (buffer-local-value 'ekg-agent--execution-start owner)))
             (owner-status (when (buffer-live-p owner)
                             (buffer-local-value 'ekg-agent--status-callback owner)))
             (state-buf (generate-new-buffer " *ekg agent plan session*"))
             (checkpoint (when parent-id
                           (condition-case err
                               (or planning
                                   (ekg-agent-org--create-planning-note
                                    parent-id tags))
                             (error
                              (warn "Could not create planning checkpoint: %s" err)
                              nil))))
             (ended nil)
             (active-session
              (lambda ()
                (and (buffer-live-p state-buf)
                     (not (buffer-local-value
                           'ekg-agent--cancelled-p state-buf))
                     (or ended (buffer-local-value
                                'ekg-agent--running-p state-buf))
                     (or (null owner)
                         (and (buffer-live-p owner)
                              (buffer-local-value 'ekg-agent--running-p owner)
                              (not (buffer-local-value 'ekg-agent--cancelled-p
                                                       owner))
                              (equal owner-start
                                     (buffer-local-value
                                      'ekg-agent--execution-start owner))
                              (eq owner-status
                                  (buffer-local-value
                                   'ekg-agent--status-callback owner)))))))
             (report
              (lambda (stage started &optional research)
                (when (funcall active-session)
                  (ekg-agent-org--log-plan-progress owner stage started research))))
             (started (float-time))
             (stage-start started)
             (stage "Researching task requirements")
             (progress-timer nil)
             (finished nil)
             (checkpoint-content nil)
             (checkpoint-last-content nil)
             (checkpoint-done nil)
             (finish
              (lambda (value)
                (unless finished
                  (setq finished t)
                  (when progress-timer
                    (cancel-timer progress-timer)
                    (when (buffer-live-p owner)
                      (with-current-buffer owner
                        (setq ekg-agent--plan-progress-timers
                              (delq progress-timer
                                    ekg-agent--plan-progress-timers))))
                    (setq progress-timer nil))
                  (funcall report
                           (cond
                            ((string-prefix-p "Error:" value) value)
                            ((string-prefix-p "Planning deferred" value)
                             "Planning deferred")
                            (t "Plan saved"))
                           started)
                  (when (and checkpoint checkpoint-content)
                    (condition-case err
                        (ekg-agent-org--save-planning-note
                         checkpoint checkpoint-content checkpoint-done)
                      (error
                       (warn "Could not save planning checkpoint: %s" err))))
                  (when (buffer-live-p owner)
                    (with-current-buffer owner
                      (setq ekg-agent--tool-processes
                            (delq state-buf ekg-agent--tool-processes))))
                  (funcall callback value)
                  (when (buffer-live-p state-buf)
                    (run-at-time
                     0 nil
                     (lambda ()
                       (when (buffer-live-p state-buf)
                         (kill-buffer state-buf))))))))
             (defer
              (lambda (reason &optional research-summary research)
                (setq checkpoint-done nil
                      checkpoint-content
                      (ekg-agent-org--planning-note-content
                       description "Planning deferred" started research
                       (concat (format "Reason: %s\n" reason)
                               (when research-summary
                                 (format "\n* Research summary\n\n%s\n"
                                         research-summary))
                               "\nContinue this task with a focused planning pass.  \
The research above is the starting point; do not repeat it.")))
                (funcall finish
                         (format "Planning deferred as child task %s: %s"
                                 (if checkpoint (ekg-note-id checkpoint) "none")
                                 reason))))
             (end-tool
              (make-llm-tool
               :name "finish_plan_research"
               :description "Finish research with requirements and decisions."
               :args '((:name "summary" :type string
                              :description "Requirements, answers and decisions."))
               :function (lambda (summary) (setq ended t) summary)))
             (research-prompt
              (llm-make-chat-prompt
               description
               :context
               (concat "Research a task plan. Inspect the relevant files, symbols, "
                       "and notes yourself now so the plan is based on concrete "
                       "findings rather than deferring code auditing or "
                       "environment discovery into planned tasks. Do not ask the "
                       "user questions directly, execute tasks, or create notes. "
                       "Only record genuine ambiguities, tradeoffs, or actions "
                       "requiring human judgment (with concrete options and "
                       "tradeoffs) as unresolved questions—never questions "
                       "answerable from the codebase or notes. The final plan "
                       "will turn them into tasks "
                       (format "tagged %s, so the user can act or answer "
                               ekg-agent-org-user-task-tag)
                       "with a response note. Do not include meta-instructions "
                       "(such as reading AGENTS.md or recording executables/"
                       "versions) in the requirements. Finish by calling "
                       "finish_plan_research with requirements, decisions, "
                       "files/functions/patterns to follow, verification commands, "
                       "and unresolved questions."
                       (format "\nWorking directory: %s" default-directory)
                       (when existing-children
                         (concat
                          "\nThe task already has these child notes:\n"
                          (string-join
                           (mapcar
                            (lambda (note)
                              (format "- %s (%s)"
                                      (or (ekg-org--note-title note)
                                          (truncate-string-to-width
                                           (string-trim (ekg-note-text note))
                                           100))
                                      (if (ekg-org--org-note-p note)
                                          (ekg-org-task-state note)
                                        "note")))
                            existing-children)
                           "\n")
                          "\nBuild on them rather than planning them again."))
                       (ekg-agent--agents-md-context))
               :tools (append ekg-agent-read-only-tools
                              (list ekg-agent-org-tool-list-items end-tool)))))
        (when checkpoint
          (setq checkpoint-content
                (ekg-agent-org--planning-note-content
                 description stage started research-prompt))
          (condition-case err
              (progn
                (ekg-agent-org--save-planning-note checkpoint checkpoint-content)
                (setq checkpoint-last-content checkpoint-content))
            (error (warn "Could not update planning checkpoint: %s" err))))
        (with-current-buffer state-buf
          (setq ekg-agent--running-p t))
        (ekg-agent-org--cancel-plan-timers owner)
        (funcall report stage stage-start research-prompt)
        (when (buffer-live-p owner)
          (setq progress-timer
                (run-at-time
                 30 30
                 (lambda ()
                   (if (or finished (not (funcall active-session)))
                       (progn
                         (when progress-timer
                           (cancel-timer progress-timer)
                           (setq progress-timer nil))
                         (when (buffer-live-p owner)
                           (with-current-buffer owner
                             (setq ekg-agent--plan-progress-timers
                                   (delq progress-timer
                                         ekg-agent--plan-progress-timers)))))
                     (funcall report stage stage-start
                              (unless ended research-prompt))
                     (when checkpoint
                       (let ((content
                              (ekg-agent-org--planning-note-content
                               description stage started research-prompt)))
                         (unless (equal content checkpoint-last-content)
                           (setq checkpoint-content content)
                           (condition-case err
                               (progn
                                 (ekg-agent-org--save-planning-note
                                  checkpoint checkpoint-content)
                                 (setq checkpoint-last-content content))
                             (error
                              (warn "Could not update planning checkpoint: %s"
                                    err))))))))))
          (with-current-buffer owner
            (push progress-timer ekg-agent--plan-progress-timers)))
        (when (buffer-live-p owner)
          (with-current-buffer owner
            (cl-pushnew state-buf ekg-agent--tool-processes)))
        (condition-case err
            (ekg-agent--iterate
             research-prompt 0
             :status-callback
             (lambda (status)
               (if (or (eq status 'error) (not ended)
                       (and owner
                            (or (not (buffer-live-p owner))
                                (buffer-local-value
                                 'ekg-agent--cancelled-p owner))))
                   (funcall defer
                            (if (eq status 'error)
                                (or (and (buffer-live-p state-buf)
                                         (let ((err
                                                (buffer-local-value
                                                 'ekg-agent--last-error
                                                 state-buf)))
                                           (and err (format "%s: %s"
                                                            (car err) (cdr err)))))
                                    "Plan research stopped without completion")
                              (format "Plan research %s" status))
                            nil research-prompt)
                 (setq stage "Research complete; generating task graph"
                       stage-start (float-time))
                 (funcall report stage stage-start)
                 (let* ((id-prefix (if parent-id
                                       (format "%s-%s" parent-id
                                               (ekg--generate-id))
                                     (format "%s" (ekg--generate-id))))
                        (context (ekg-agent-org--plan-graph-context
                                  parent-id id-prefix))
                        (max-attempts
                         (max 1 (1+ ekg-agent-plan-graph-retries))))
                   (ekg-agent-org--attempt-plan-graph
                    provider description status parent-id tags context
                    reasoning parameters max-attempts 1
                    nil
                    (lambda (ids)
                      (setq checkpoint-done t
                            checkpoint-content
                            (ekg-agent-org--planning-note-content
                             description "Plan saved" started nil
                             (format "\n* Research summary\n\n%s\n" status)))
                      (funcall finish (json-encode ids)))
                    (lambda (reason)
                      (funcall defer reason status))
                    state-buf
                    (lambda () (not (funcall active-session)))))))
             :end-tools '("finish_plan_research")
             :provider provider
             :log-buffer owner
             :state-buffer state-buf
             :deadline (and (numberp ekg-agent-plan-research-timeout-seconds)
                            (> ekg-agent-plan-research-timeout-seconds 0)
                            (+ (float-time)
                               ekg-agent-plan-research-timeout-seconds)))
          (error
           (funcall defer (error-message-string err) nil research-prompt))))))))

(defconst ekg-agent-org-tool-create-plan
  (make-llm-tool
   :name "create_org_plan" :async t
   :function #'ekg-agent-org--create-plan
   :description "Research and create a complete Org task DAG atomically.
If plan validation fails, no tasks are created. Retry this tool with the
validation error included in description so the new plan can correct it."
   :args '((:name "description" :type string
                  :description "Goal, requirements and constraints to plan.")
           (:name "tags" :type array :items (:type string)
                  :description "Topic tags to apply to every task."))))

(defun ekg-agent-org--tool-set-status (id status &optional needs-user-response)
  "Set the status of an org task item.

ID is the note ID.
STATUS is the new status (will be converted to uppercase).
When NEEDS-USER-RESPONSE is non-nil, also add
`ekg-agent-org-user-task-tag' for clarification or user review."
  (ekg-agent--with-error-as-text
    (let ((note (ekg-agent--get-note-with-id id)))
      (unless note
        (error "No note found with ID %s" id))
      (setf (ekg-note-tags note)
            (cons
             (concat ekg-org-state-tag-prefix (downcase status))
             (seq-remove
              (lambda (tag) (string-prefix-p ekg-org-state-tag-prefix tag))
              (ekg-note-tags note))))
      (when needs-user-response
        (cl-pushnew ekg-agent-org-user-task-tag (ekg-note-tags note)
                    :test #'equal))
      (ekg-save-note note)
      (format "Set status of note ID %s to %s" (ekg-note-id note) status))))

(defconst ekg-agent-org-tool-set-status
  (llm-make-tool
   :function #'ekg-agent-org--tool-set-status
   :name "set_org_item_status"
   :description "Set the status keyword of an ekg org-mode task item."
   :args
   '((:name "id" :type string :description "The ID of the task item")
     (:name "status" :type string :description "The new status of the task (TODO, DONE, etc.)")
     (:name "needs_user_response" :type boolean :optional t
            :description "Set true when the task needs user clarification, action, or review; adds the configured user-response tag."))))

(defun ekg-agent-org--tool-list-items (&optional state)
  "List all org task items.

STATE if non-nil, filter by status (e.g., \"TODO\", \"DONE\").
Returns text in Org format, as if they were in an Org file."
  (ekg-agent--with-error-as-text
    (let ((result (ekg-org-generate-org-content
                   nil (when state
                         (lambda (note)
                           (string-equal
                            (downcase state)
                            (downcase (ekg-org--state note))))))))
      (if (string-empty-p result)
          (if state
              (format "No org items found with state %s." state)
            "No org items found.")
        result))))

(defconst ekg-agent-org-tool-list-items
  (llm-make-tool
   :function #'ekg-agent-org--tool-list-items
   :name "list_org_items"
   :description "Return matching ekg org-mode task items as an Org formatted string."
   :args
   '((:name "state" :type string
            :description "Filter tasks by state (TODO, DONE, etc.)" :optional t))))

(defun ekg-agent-org-plan-task ()
  "Plan the current task and add the plan as child tasks using the agent."
  (interactive nil ekg-org-view-mode ekg-notes-mode
               ekg-capture-mode ekg-edit-mode)
  (let* ((ekg-note (ekg-current-note-or-error-expanded))
         (parent-id (ekg-note-id ekg-note))
         (parent-note (ekg-get-note-with-id parent-id))
         (ekg-agent--task-directory (ekg-org-working-directory parent-note))
         (default-directory (or ekg-agent--task-directory default-directory))
         (plan-tool (copy-llm-tool ekg-agent-org-tool-create-plan))
         ;; The outer agent only delegates to the plan tool.  In particular,
         ;; neither stage should interrupt the user with `ask_user'.
         (ekg-agent-base-tools nil)
         (ekg-agent-extra-tools nil)
         (question (format "Given the task '%s', call create_org_plan to plan how to accomplish it. Include relevant topic tags. The plan will be attached under this task (EKG note %s)."
                           (ekg-org--note-title parent-note)
                           parent-id)))
    (setf (llm-tool-function plan-tool)
          (lambda (callback description tags)
            (ekg-agent-org--create-plan callback description tags parent-id)))
    (ekg-agent-ask-with-note question parent-id (list plan-tool))))

(defun ekg-agent-org-show-execution ()
  "Show the most recent execution buffer associated with the current task."
  (interactive nil ekg-org-view-mode ekg-notes-mode
               ekg-capture-mode ekg-edit-mode
               ekg-agent-org-execution-mode ekg-agent-log-mode)
  (let* ((id (or ekg-agent-task-id
                 (ekg-note-id (ekg-current-note-or-error-expanded))))
         (database (or ekg-agent--execution-db ekg-db))
         (buffers (seq-filter
                   (lambda (buf)
                     (and (equal (buffer-local-value 'ekg-agent-task-id buf) id)
                          (eq (buffer-local-value 'ekg-agent--execution-db buf)
                              database)))
                   (buffer-list)))
         (buffer (car (sort buffers
                            (lambda (a b)
                              (> (or (buffer-local-value
                                      'ekg-agent--execution-start a) 0)
                                 (or (buffer-local-value
                                      'ekg-agent--execution-start b) 0)))))))
    (unless buffer (user-error "No execution buffer for task %s" id))
    (pop-to-buffer buffer)))

(defun ekg-agent-org-execution-show-task ()
  "Open the task associated with this execution buffer."
  (interactive nil ekg-agent-org-execution-mode ekg-agent-log-mode)
  (unless ekg-agent-task-id (user-error "No task associated with this buffer"))
  (let ((ekg-db ekg-agent--execution-db))
    (ekg-org-view-task ekg-agent-task-id)))

(defun ekg-agent-org--execution-header ()
  "Return the header for the current external execution buffer."
  (format "Task %s | Process: %s | %.0fs | C-c C-k: cancel, C-c C-o: task"
          ekg-agent-task-id ekg-agent--execution-status
          (- (or ekg-agent--execution-end (float-time))
             ekg-agent--execution-start)))

(defun ekg-agent-org--execution-finish (status detail)
  "Finish the current external execution with STATUS and DETAIL once."
  (when (eq ekg-agent--execution-status 'running)
    (setq ekg-agent--execution-status status
          ekg-agent--execution-end (float-time))
    (when (timerp ekg-agent--execution-timer)
      (cancel-timer ekg-agent--execution-timer)
      (setq ekg-agent--execution-timer nil))
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (point-max))
        (insert (format "\nProcess %s: %s\n" status detail))))
    (force-mode-line-update)))

(defun ekg-agent-org-execution-cancel ()
  "Stop this buffer's external process and record interruption on its task.
The task is left WAITING.  Other task executions are unaffected."
  (interactive nil ekg-agent-org-execution-mode)
  (unless (eq ekg-agent--execution-status 'running)
    (user-error "No external task execution is running in this buffer"))
  (ekg-agent-org--execution-finish 'cancelled "Interrupted by user")
  (when (process-live-p ekg-agent--execution-process)
    (delete-process ekg-agent--execution-process))
  (condition-case err
      (let* ((ekg-db ekg-agent--execution-db)
             (note (ekg-get-note-with-id ekg-agent-task-id)))
        (unless note (error "Task %s no longer exists" ekg-agent-task-id))
        (setf (ekg-note-text note)
              (concat (ekg-note-text note)
                      (format "\nExecution interrupted by user at %s.\n"
                              (format-time-string "%F %T")))
              (ekg-note-tags note)
              (cons (concat ekg-org-state-tag-prefix "waiting")
                    (seq-remove
                     (lambda (tag)
                       (string-prefix-p ekg-org-state-tag-prefix tag))
                     (ekg-note-tags note))))
        (ekg-save-note note))
    (error
     (let ((inhibit-read-only t))
       (goto-char (point-max))
       (insert (format "Could not record interruption: %s\n"
                       (error-message-string err)))))))

(defun ekg-agent-org--execution-kill-buffer ()
  "Stop execution and clean up when its buffer is killed."
  (when (eq ekg-agent--execution-status 'running)
    (ekg-agent-org-execution-cancel)))

(defvar ekg-agent-org-execution-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-k") #'ekg-agent-org-execution-cancel)
    (define-key map (kbd "C-c C-o") #'ekg-agent-org-execution-show-task)
    map)
  "Keymap for external task execution buffers.")

(define-derived-mode ekg-agent-org-execution-mode special-mode "EKG execution"
  "Display live output and controls for an external task execution."
  (setq-local header-line-format '(:eval (ekg-agent-org--execution-header)))
  (add-hook 'kill-buffer-hook #'ekg-agent-org--execution-kill-buffer nil t))

(defun ekg-agent-org--run-external (instructions task-id title)
  "Execute task INSTRUCTIONS with `ekg-agent-code-command'.
Stream output into a new buffer associated with TASK-ID and TITLE.
Return that buffer without using an LLM provider."
  (unless (server-running-p server-name)
    (user-error "Run M-x server-start first so the external agent can access EKG"))
  (unless (and (stringp ekg-agent-code-command)
               (string-match-p "\\S-" ekg-agent-code-command))
    (user-error "Configure ekg-agent-code-command first"))
  (let ((directory default-directory)
        (database ekg-db)
        (process-environment (copy-sequence process-environment))
        (buffer (generate-new-buffer
                 (format "*ekg task %s: %s*" task-id title))))
    ;; The CLI scripts must reach this Emacs, including named servers.
    (if server-use-tcp
        (progn
          (setenv "EMACS_SOCKET_NAME" nil)
          (setenv "EMACS_SERVER_FILE"
                  (expand-file-name server-name server-auth-dir)))
      (setenv "EMACS_SERVER_FILE" nil)
      (setenv "EMACS_SOCKET_NAME"
              (expand-file-name server-name server-socket-dir)))
    (with-current-buffer buffer
      (ekg-agent-org-execution-mode)
      (setq default-directory directory
            ekg-agent-task-id task-id
            ekg-agent--execution-db database
            ekg-agent--execution-status 'running
            ekg-agent--execution-start (float-time))
      (let ((inhibit-read-only t))
        (insert (format "Task: %s (EKG note %s)\nDirectory: %s\nCommand: %s\n\n"
                        title task-id directory ekg-agent-code-command)))
      (setq ekg-agent--execution-timer
            (run-at-time 1 1
                         (lambda ()
                           (when (buffer-live-p buffer)
                             (with-current-buffer buffer
                               (force-mode-line-update))))))
      (condition-case err
          (setq ekg-agent--execution-process
                (ekg-agent--start-code-process
                 instructions buffer
                 (lambda (process _event)
                   (when (and (buffer-live-p buffer)
                              (memq (process-status process) '(exit signal)))
                     (with-current-buffer buffer
                       (ekg-agent-org--execution-finish
                        (if (and (eq (process-status process) 'exit)
                                 (zerop (process-exit-status process)))
                            'finished
                          'failed)
                        (format "exit %s" (process-exit-status process))))))))
        (error (ekg-agent-org--execution-finish
                'failed (error-message-string err)))))
    (display-buffer buffer)
    buffer))

(defun ekg-agent-org-run-task ()
  "Execute the current org task autonomously using the agent.
The agent receives the full org hierarchy as context (current task,
parent, grandparent, etc.) and instructions to complete the task.
When finished, the agent sets the task status (typically DONE),
which ends the agent session.  No human input is required.
`ekg-agent-org-execution-backend' selects the built-in agent or
`ekg-agent-code-command'.  External execution needs no LLM provider or API key.
External execution requires a running Emacs server for the EKG CLI tools."
  (interactive nil ekg-org-view-mode ekg-notes-mode
               ekg-capture-mode ekg-edit-mode)
  (let* ((ekg-note (ekg-current-note-or-error-expanded))
         (task-id (ekg-note-id ekg-note))
         (note (ekg-get-note-with-id task-id))
         (ekg-agent--task-directory (ekg-org-working-directory note))
         (default-directory (or ekg-agent--task-directory default-directory))
         (hierarchy (ekg-org--get-hierarchy note))
         (hierarchy-text (ekg-org--hierarchy-to-text hierarchy))
         (title (or (ekg-org--note-title note) "(untitled)"))
         (children (ekg-org-get-child-notes-of-id task-id))
         (children-text (when children
                          (concat "\n\nChild tasks:\n"
                                  (mapconcat
                                   (lambda (child)
                                     (format "  - [%s] %s (id: %s)"
                                             (condition-case nil (ekg-org--state child) (error "UNKNOWN"))
                                             (or (ekg-org--note-title child) "(untitled)")
                                             (ekg-note-id child)))
                                   children "\n"))))
         (prompt-notes (ekg-get-notes-cotagged-with-tags
                        (ekg-note-tags note) ekg-llm-prompt-tag))
         (prompt-context (when prompt-notes
                           (concat "\n\nPrompt instructions from co-tagged notes:\n"
                                   (mapconcat (lambda (n)
                                                (string-trim
                                                 (substring-no-properties
                                                  (ekg-display-note-text n nil 'plaintext))))
                                              prompt-notes "\n"))))
         (context (concat
                   "You are executing an org task autonomously. Here is the full task hierarchy, "
                   "from the root task down to the current task you must execute:\n\n"
                   hierarchy-text
                   "\nFull task and ancestor notes (including properties):\n"
                   (ekg-agent--notes-to-json hierarchy)
                   (format "\nWorking directory: %s\n" default-directory)
                   (or children-text "")
                   (when children
                     (concat "\nFull child notes:\n"
                             (ekg-agent--notes-to-json children)))
                   (or prompt-context "")
                   (unless (eq ekg-agent-org-execution-backend 'code-command)
                     (ekg-agent--agents-md-context))
                   "\n\n"
                   (format "The current date and time is %s." (format-time-string "%F %R"))))
         (question (concat
                    (format "Execute the following task: '%s' (note id: %s).\n\n" title task-id)
                    "Complete this task using the tools available to you. "
                    "You should NOT ask the user for input. Work autonomously.\n\n"
                    "Before finishing, run the task's verification steps or tests "
                    "(fixing root causes rather than suppressing errors) and check "
                    "your changes against the requirements and edge cases.\n\n"
                    "When you are done, you MUST call the `set_org_item_status` tool to "
                    "set this task's status (typically to DONE, or WAITING if blocked). "
                    "Calling `set_org_item_status` will end your session.\n\n"
                    "If user clarification, action, or review is needed, call it "
                    "with status WAITING and needs_user_response true. "
                    "Before setting the status, use `display_result_in_popup` to tell the user what you did."))
         (instructions
          (concat (ekg-agent-instructions-intro) "\n\n" context
                  "\n\nTask execution rules override the general instructions above: "
                  "Do and verify the work, rather than just planning it. "
                  "Never ask the user questions or wait for interactive input. "
                  "If blocked, record the reason on the task and set it to WAITING. "
                  (format "If user clarification, action, or review is needed, record what is needed, add the tag %S to this task, and leave it WAITING rather than DONE. "
                          ekg-agent-org-user-task-tag)
                  "Respect prerequisite tasks (:org/depends-on) and sequential "
                  "groups (ORDERED); do not mark unfinished work DONE.")))
    (if (eq ekg-agent-org-execution-backend 'code-command)
        (let* ((tools-dir (expand-file-name
                           "agent_tools" (file-name-directory
                                          (locate-library "ekg"))))
               (reference (expand-file-name "skill.md" tools-dir)))
          (ekg-agent-org--run-external
           (concat instructions
                   (format "\n\nExecute task '%s' (note id: %s).\n" title task-id)
                   (format "EKG CLI tools are in %s.\n" tools-dir)
                   (with-temp-buffer
                     (insert-file-contents reference)
                     (buffer-string))
                   "\n\nExternal execution rules override tool-specific guidance above:\n"
                   "The built-in EKG agent tools are unavailable. Use your own "
                   "tools and the EKG CLI scripts instead. Do not create a new "
                   "task to represent this task. Use the existing task ID. "
                   "Work non-interactively; never ask questions or wait for input. "
                   "Use the inherited Emacs server connection environment. "
                   "Use ekg-org-edit to append progress and results to the task. "
                   "Finally use ekg-org-edit <task-id> --status DONE after "
                   "verification, or --status WAITING --append <reason> if blocked. "
                   (format "If user clarification, action, or review is needed, first run ekg-update-tags <task-id> --add %s, then record what is needed and set WAITING with ekg-org-edit. "
                           (shell-quote-argument ekg-agent-org-user-task-tag))
                   "Only update tasks whose status should actually change. "
                   "Finish with a concise summary of work and verification.")
           task-id title))
      (ekg-agent--iterate (llm-make-chat-prompt
                           question
                           :context instructions
                           :tools (seq-remove
                                   (lambda (tool)
                                     (equal (llm-tool-name tool) "ask_user"))
                                   (ekg-agent--tools
                                    (list ekg-agent-tool-popup-result
					  ekg-agent-org-tool-add-task
					  ekg-agent-org-tool-set-status
					  ekg-agent-org-tool-list-items)))
                           :tool-options (make-llm-tool-options :tool-choice 'auto))
                          0
                          :status-callback (ekg-agent--make-status-callback)
                          :end-tools '("set_org_item_status")
                          :task-id task-id))))

(provide 'ekg-agent)

;;; ekg-agent.el ends here
