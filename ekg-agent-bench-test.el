;;; ekg-agent-bench-test.el --- Tests for ekg-agent-bench -*- lexical-binding: t -*-

;; Copyright (C) 2026  Andrew Hyatt

;;; Commentary:
;; Deterministic unit tests for the ekg-agent-bench harness: .eld parsing,
;; split filtering, timeout/max-iterations config, non-interference analysis,
;; debug metric reading, summary.json generation, parallel worker pool, and
;; results display.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'futur)
(require 'ekg-agent-bench)

(defconst ekg-agent-bench-test--dir
  (file-name-directory (or load-file-name buffer-file-name default-directory))
  "Directory containing ekg-agent-bench-test.el.")

(ert-deftest ekg-agent-bench-test-parse-eld-fields ()
  "Parsing an .eld file preserves split, tags, non-interference, and limits."
  (let ((tmp (make-temp-file "ekg-bench-parse-" nil ".eld")))
    (unwind-protect
        (progn
          (with-temp-file tmp
            (insert "(\n"
                    " :group \"sample\"\n"
                    " :setup (progn (setq a 1))\n"
                    " :tasks\n"
                    " (\n"
                    "  (:name \"t-default\"\n"
                    "   :trigger (progn (ekg-agent-ask \"hi\"))\n"
                    "   :verify-task (progn t)\n"
                    "   :max-iterations 12\n"
                    "   :timeout 90)\n"
                    "  (:name \"t-held-out\"\n"
                    "   :split held-out\n"
                    "   :tags (memory phase2)\n"
                    "   :check-non-interference t\n"
                    "   :trigger (progn (ekg-agent-ask \"hi 2\"))\n"
                    "   :verify-task (progn t))\n"
                    " ))\n"))
          (let* ((group (ekg-agent-bench--parse-eld-file tmp))
                 (tasks (ekg-agent-bench-group-tasks group))
                 (t1 (nth 0 tasks))
                 (t2 (nth 1 tasks)))
            (should (equal (ekg-agent-bench-group-name group) "sample"))
            (should (= (length tasks) 2))
            (should (equal (ekg-agent-bench-task-name t1) "t-default"))
            (should (eq (ekg-agent-bench-task-split t1) 'held-in))
            (should (null (ekg-agent-bench-task-check-non-interference t1)))
            (should (= (ekg-agent-bench-task-max-iterations t1) 12))
            (should (= (ekg-agent-bench-task-timeout t1) 90))
            (should (equal (ekg-agent-bench-task-name t2) "t-held-out"))
            (should (eq (ekg-agent-bench-task-split t2) 'held-out))
            (should (equal (ekg-agent-bench-task-tags t2) '(memory phase2)))
            (should (eq (ekg-agent-bench-task-check-non-interference t2) t))))
      (when (file-exists-p tmp) (delete-file tmp)))))

(ert-deftest ekg-agent-bench-test-all-repo-benchmarks-parse ()
  "Every .eld file in benchmarks/ parses cleanly and includes both splits."
  (let* ((bench-dir (expand-file-name "benchmarks" ekg-agent-bench-test--dir))
         (files (directory-files bench-dir t "\\.eld\\'"))
         (held-in 0)
         (held-out 0)
         (ni-tasks 0))
    (should (> (length files) 0))
    (dolist (file files)
      (let ((group (ekg-agent-bench--parse-eld-file file)))
        (should (ekg-agent-bench-group-p group))
        (should (> (length (ekg-agent-bench-group-tasks group)) 0))
        (dolist (task (ekg-agent-bench-group-tasks group))
          (should (stringp (ekg-agent-bench-task-name task)))
          (should (memq (ekg-agent-bench-task-split task) '(held-in held-out)))
          (if (eq (ekg-agent-bench-task-split task) 'held-out)
              (cl-incf held-out)
            (cl-incf held-in))
          (when (ekg-agent-bench-task-check-non-interference task)
            (cl-incf ni-tasks)))))
    (should (> held-in 0))
    (should (>= held-out 5))
    (should (>= ni-tasks 1))))

(ert-deftest ekg-agent-bench-test-filter-task-specs ()
  "Split filtering selects held-in, held-out, or all tasks accurately."
  (let* ((t-in (make-ekg-agent-bench-task :name "a" :split 'held-in))
         (t-out (make-ekg-agent-bench-task :name "b" :split 'held-out))
         (t-nil (make-ekg-agent-bench-task :name "c" :split nil))
         (groups (list (make-ekg-agent-bench-group
                        :name "g1"
                        :tasks (list t-in t-out t-nil)))))
    (should (= (length (ekg-agent-bench--filter-task-specs groups nil)) 3))
    (should (= (length (ekg-agent-bench--filter-task-specs groups 'all)) 3))
    (should (equal (mapcar (lambda (s) (ekg-agent-bench-task-name (cdr s)))
                           (ekg-agent-bench--filter-task-specs groups 'held-in))
                   '("a" "c")))
    (should (equal (mapcar (lambda (s) (ekg-agent-bench-task-name (cdr s)))
                           (ekg-agent-bench--filter-task-specs groups 'held-out))
                   '("b")))))

(ert-deftest ekg-agent-bench-test-timeout-setup-form ()
  "Timeout setup form sets `ekg-agent-max-iterations' only for positive ints."
  (let ((with-cap (ekg-agent-bench--timeout-setup-form 180 nil 25))
        (no-cap (ekg-agent-bench--timeout-setup-form 180 nil nil))
        (zero-cap (ekg-agent-bench--timeout-setup-form 180 nil 0)))
    (should (string-match-p "(setq ekg-agent-max-iterations 25)" with-cap))
    (should (string-match-p "(setq ekg-agent-max-iterations nil)" no-cap))
    (should (string-match-p "(setq ekg-agent-max-iterations nil)" zero-cap))))

(ert-deftest ekg-agent-bench-test-interference-issues ()
  "Non-interference checker reports UI, buffer, orphan, and stall violations."
  (let ((ekg-agent-bench-max-stall-ms 250))
    ;; Clean report produces no issues.
    (should (null (ekg-agent-bench--interference-issues
                   (list :pop-calls nil
                         :read-string-calls 0
                         :clobbered-buffers nil
                         :orphan-processes 0
                         :pending-questions 0
                         :max-stall-ms 80))))
    ;; Dirty report flags every violation.
    (let ((issues (ekg-agent-bench--interference-issues
                   (list :pop-calls '("*Popup*")
                         :read-string-calls 2
                         :clobbered-buffers '("*Help*")
                         :orphan-processes 1
                         :pending-questions 1
                         :max-stall-ms 420))))
      (should (= (length issues) 6))
      (should (cl-some (lambda (s) (string-match-p "pop-to-buffer" s)) issues))
      (should (cl-some (lambda (s) (string-match-p "read-string" s)) issues))
      (should (cl-some (lambda (s) (string-match-p "\\*Help\\*" s)) issues))
      (should (cl-some (lambda (s) (string-match-p "orphan" s)) issues))
      (should (cl-some (lambda (s) (string-match-p "pending question" s)) issues))
      (should (cl-some (lambda (s) (string-match-p "420ms" s)) issues)))))

(ert-deftest ekg-agent-bench-test-read-debug-metrics ()
  "Reading an exported debug JSON file extracts aggregate telemetry metrics."
  (let ((tmp (make-temp-file "ekg-bench-debug-" nil ".json")))
    (unwind-protect
        (progn
          (with-temp-file tmp
            (insert
             (json-encode
              '(("schema" . "ekg-agent-debug-session")
                ("schema_version" . 1)
                ("metrics" . (("turn_count" . 4)
                              ("total_input_tokens" . 1200)
                              ("total_output_tokens" . 350)
                              ("total_llm_latency_seconds" . 2.5)
                              ("peak_prompt_chars" . 18400)
                              ("context_mutations" . 1)
                              ("failed_tool_calls" . 2)))))))
          (let ((m (ekg-agent-bench--read-debug-metrics tmp)))
            (should (= (plist-get m :turn-count) 4))
            (should (= (plist-get m :input-tokens) 1200))
            (should (= (plist-get m :output-tokens) 350))
            (should (= (plist-get m :llm-latency) 2.5))
            (should (= (plist-get m :peak-prompt-chars) 18400))
            (should (= (plist-get m :context-mutations) 1))
            (should (= (plist-get m :tool-error-count) 2))))
      (when (file-exists-p tmp) (delete-file tmp)))))

(ert-deftest ekg-agent-bench-test-write-summary-and-display ()
  "Summary JSON encodes split aggregates and per-task telemetry cleanly."
  (let* ((run-dir (make-temp-file "ekg-bench-run-" t))
         (dbg1 (expand-file-name "task-in.json" run-dir))
         (r1 (make-ekg-agent-bench-result
              :name "task-in"
              :split 'held-in
              :status 'done
              :task-passed t
              :skill-passed t
              :memory-passed 'skip
              :iterations 5
              :turn-count 4
              :wall-time 12.5
              :llm-latency 6.2
              :input-tokens 1000
              :output-tokens 250
              :peak-prompt-chars 9000
              :context-mutations 0
              :tool-error-count 1
              :max-stall-ms 45
              :interference-issues nil
              :tools-used '("read_file" "write_file")
              :debug-json-file dbg1))
         (r2 (make-ekg-agent-bench-result
              :name "task-out"
              :split 'held-out
              :status 'done
              :task-passed nil
              :skill-passed 'skip
              :memory-passed t
              :iterations 9
              :turn-count 7
              :wall-time 20.0
              :llm-latency 10.0
              :input-tokens 2000
              :output-tokens 500
              :peak-prompt-chars 15000
              :context-mutations 2
              :tool-error-count 3
              :max-stall-ms 310
              :interference-issues '("pop-to-buffer called (1): *Help*")
              :tools-used '("search_notes"))))
    (unwind-protect
        (progn
          (let* ((summary-path (ekg-agent-bench--write-summary
                                run-dir (list r1 r2) "test-provider" 'all))
                 (json-object-type 'hash-table)
                 (json-array-type 'list)
                 (json-key-type 'string)
                 (data (json-read-file summary-path))
                 (totals (gethash "totals" data))
                 (overall (gethash "overall" totals))
                 (held-in (gethash "held_in" totals))
                 (held-out (gethash "held_out" totals))
                 (tasks (gethash "tasks" data)))
            (should (equal (gethash "schema" data) "ekg-agent-bench-summary"))
            (should (= (gethash "schema_version" data) 1))
            (should (= (gethash "count" overall) 2))
            (should (= (gethash "task_pass" overall) 1))
            (should (= (gethash "task_total" overall) 2))
            (should (= (gethash "total_tokens" overall) 3750))
            (should (= (gethash "total_tool_errors" overall) 4))
            (should (= (gethash "total_context_mutations" overall) 2))
            (should (= (gethash "interference_task_count" overall) 1))
            (should (= (gethash "max_stall_ms" overall) 310))
            (should (= (gethash "task_pass" held-in) 1))
            (should (= (gethash "task_pass" held-out) 0))
            (should (= (length tasks) 2))
            (should (equal (gethash "debug_json" (car tasks)) "task-in.json")))
          ;; Verify results buffer renders without error.
          (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
            (ekg-agent-bench--display-results (list r1 r2) "test-provider" run-dir))
          (with-current-buffer "*ekg-agent-bench*"
            (let ((text (buffer-string)))
              (should (string-match-p "task-in" text))
              (should (string-match-p "task-out" text))
              (should (string-match-p "Artifacts:" text))
              (should (string-match-p "Tokens: 3750" text))
              (should (string-match-p "analyze_debug_json.py" text)))))
      (when (get-buffer "*ekg-agent-bench*")
        (kill-buffer "*ekg-agent-bench*"))
      (when (file-directory-p run-dir)
        (delete-directory run-dir t)))))

(ert-deftest ekg-agent-bench-test-run-tasks-pool-concurrency-and-order ()
  "Parallel worker pool caps concurrency and preserves input task ordering."
  (let* ((specs (list (cons nil (make-ekg-agent-bench-task :name "t0"))
                      (cons nil (make-ekg-agent-bench-task :name "t1"))
                      (cons nil (make-ekg-agent-bench-task :name "t2"))
                      (cons nil (make-ekg-agent-bench-task :name "t3"))))
         (active 0)
         (max-active 0)
         (stopped 0)
         (delays '(0.12 0.02 0.08 0.01))
         (idx 0)
         (done-results nil))
    (cl-letf (((symbol-function 'ekg-agent-bench--start-emacs-async)
               (lambda ()
                 (ekg-agent-bench--resolved (list :mock t))))
              ((symbol-function 'ekg-agent-bench--stop-emacs)
               (lambda (_info) (cl-incf stopped)))
              ((symbol-function 'ekg-agent-bench--run-task-async)
               (lambda (_info _setup task &optional _run-dir)
                 (let ((delay (nth idx delays))
                       (name (ekg-agent-bench-task-name task)))
                   (cl-incf idx)
                   (cl-incf active)
                   (setq max-active (max max-active active))
                   (futur-let* ((_ <- (futur-timeout delay)))
                     (cl-decf active)
                     (ekg-agent-bench--resolved
                      (make-ekg-agent-bench-result
                       :name name :status 'done :task-passed t)))))))
      (ekg-agent-bench--run-tasks-pool
       specs 2
       (lambda (res) (setq done-results res)))
      (let ((deadline (+ (float-time) 5.0)))
        (while (and (null done-results) (< (float-time) deadline))
          (accept-process-output nil 0.02)))
      (should done-results)
      (should (= max-active 2))
      (should (= stopped 4))
      (should (equal (mapcar #'ekg-agent-bench-result-name done-results)
                     '("t0" "t1" "t2" "t3"))))))

(provide 'ekg-agent-bench-test)
;;; ekg-agent-bench-test.el ends here
