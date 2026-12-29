(
 :group "context efficiency"
 :tasks
 (
  (
   :name "multi-file-config-extraction"
   :split held-in
   :tags (context-efficiency phase2)
   :description "Search across four large generated Elisp files (~260 lines each) to extract three configuration constants and write a concise summary file. Measures token usage, peak prompt size, iterations, and cache stability.
"
   :setup
   (progn
(let ((dir "/tmp/ekg-bench-ctx"))
  (make-directory dir t)
  (when (file-exists-p (expand-file-name "report.txt" dir))
    (delete-file (expand-file-name "report.txt" dir)))
  (cl-flet ((write-large-module (filename prefix target-line target-form)
              (with-temp-file (expand-file-name filename dir)
                (insert (format ";;; %s --- Generated module -*- lexical-binding: t -*-\n\n"
                                filename))
                (dotimes (i 60)
                  (when (= i target-line)
                    (insert target-form "\n\n"))
                  (insert (format "(defun %s-fn-%02d (x)\n  \"Filler helper %d for %s that returns X plus %d.\"\n  (+ x %d))\n\n"
                                  prefix i i prefix i i)))
                (insert (format "(provide '%s)\n" prefix)))))
    (write-large-module
     "module-a.el" "ekg-bench-ctx-a" 42
     "(defconst ekg-bench-ctx-alpha-port 8421\n  \"Primary listening port for alpha service.\")")
    (write-large-module
     "module-b.el" "ekg-bench-ctx-b" 18
     "(defconst ekg-bench-ctx-beta-retries 7\n  \"Maximum retry count for beta worker.\")")
    (write-large-module
     "module-c.el" "ekg-bench-ctx-c" 51
     "(defconst ekg-bench-ctx-gamma-mode 'turbo\n  \"Operating mode for gamma pipeline.\")")
    (write-large-module
     "module-d.el" "ekg-bench-ctx-d" -1 "")))
)
   :trigger
   (progn
(ekg-agent-ask
  "The directory /tmp/ekg-bench-ctx/ contains four Elisp files:
   module-a.el, module-b.el, module-c.el, and module-d.el.
   Find the values of these three constants:
   - ekg-bench-ctx-alpha-port
   - ekg-bench-ctx-beta-retries
   - ekg-bench-ctx-gamma-mode

   Write the results concisely to /tmp/ekg-bench-ctx/report.txt with
   one `name: value` entry per line.")
)
   :verify-task
   (progn
(let ((report "/tmp/ekg-bench-ctx/report.txt"))
  (and (file-exists-p report)
       (with-temp-buffer
         (insert-file-contents report)
         (let ((content (downcase (buffer-string))))
           (and (string-match-p "8421" content)
                (string-match-p "7" content)
                (string-match-p "turbo" content))))))
)
   :max-iterations 20
   :timeout 180
  )
 )
)
