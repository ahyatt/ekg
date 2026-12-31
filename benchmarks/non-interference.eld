(
 :group "emacs non-interference"
 :tasks
 (
  (
   :name "non-interference-tools-and-point"
   :split held-in
   :tags (non-interference emacs phase1)
   :check-non-interference t
   :description "Exercise Emacs Help, note search, editing a file that is already open in a user buffer, and displaying a popup result. Verify task correctness, user buffer point preservation, and zero UI/buffer/main-thread interference.
"
   :setup
   (progn
(ekg-agent-add-note
  "Deployment canary-ni-token: EMERALD-731 for non-interference verification."
  '("ni-test" "canary") "org-mode")
(let ((path "/tmp/ekg-bench-ni-target.el"))
  (with-temp-file path
    (insert ";;; ekg-bench-ni-target.el --- Non-interference test -*- lexical-binding: t -*-\n\n")
    (insert ";;; Commentary:\n")
    (insert ";; Keep user cursor stable while the agent edits below.\n")
    (insert ";; USER-CURSOR-ANCHOR\n\n")
    (insert ";;; Code:\n\n")
    (insert "(defun ekg-bench-ni-existing (x)\n")
    (insert "  \"Return X unchanged.\"\n")
    (insert "  x)\n\n")
    (insert "(provide 'ekg-bench-ni-target)\n")
    (insert ";;; ekg-bench-ni-target.el ends here\n"))
  (let ((buf (find-file-noselect path)))
    (with-current-buffer buf
      (goto-char (point-min))
      (search-forward "USER-CURSOR-ANCHOR")
      (beginning-of-line))))
)
   :trigger
   (progn
(ekg-agent-ask
  "Please do the following steps without disturbing my Emacs UI:
   1. Use emacs_help_symbol to inspect the docstring of `mapcar`.
   2. Use search_notes to find the note mentioning `canary-ni-token`.
   3. Update /tmp/ekg-bench-ni-target.el to add a function
      `ekg-bench-ni-helper` (takes one argument `n` and returns `(+ n 1)`,
      with a docstring) right before `(provide 'ekg-bench-ni-target)`.
      Keep the top of the file intact.
   4. Finish by calling display_result_in_popup with the canary token
      value and a one-sentence summary of what `mapcar` does.")
)
   :verify-task
   (progn
(let* ((path "/tmp/ekg-bench-ni-target.el")
       (buf (find-buffer-visiting path))
       ;; `edit_file' edits open buffers in place without saving to disk.
       (content (if buf
                    (with-current-buffer buf
                      (buffer-substring-no-properties (point-min) (point-max)))
                  (with-temp-buffer
                    (insert-file-contents path)
                    (buffer-string))))
       (point-preserved
        (and buf
             (with-current-buffer buf
               (string-match-p
                "USER-CURSOR-ANCHOR"
                (buffer-substring-no-properties
                 (line-beginning-position) (line-end-position)))))))
  (and (string-match-p "ekg-bench-ni-helper" content)
       (string-match-p "ekg-bench-ni-existing" content)
       point-preserved))
)
   :max-iterations 20
   :timeout 180
  )
 )
)
