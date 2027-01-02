;;; ekg-test.el --- Tests for ekg  -*- lexical-binding: t; -*-

;; Copyright (c) 2022-2024  Andrew Hyatt <ahyatt@gmail.com>

;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This program is free software; you can redistribute it and/or
;; modify it under the terms of the GNU General Public License as
;; published by the Free Software Foundation; either version 2 of the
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

;; These tests should be run and pass before every commit.

;;; Code:
(require 'ekg)
(require 'ekg-embedding)
(require 'vecdb)
(require 'ert)
(require 'ert-x)
(require 'org)
(require 'markdown-mode)
(require 'ekg-test-utils)
(require 'cl-lib)

(defun ekg-test-count-words-in-string (text)
  "Counts words in the given TEXT string using forward-word in a temp buffer."
  (length (string-split text)))

(ekg-deftest-with-db ekg-test-note-lifecycle ()
  (let ((note (ekg-note-create :text "Test text" :mode 'text-mode :tags '("tag1" "tag2"))))
    (ekg-save-note note)
    ;; We should have an ID now.
    (should (ekg-note-id note))
    (should (= 1 (length (ekg-get-notes-with-tags '("tag1")))))
    ;; Just one note, even if it has both of the tags.
    (should (= 1 (length (ekg-get-notes-with-tags '("tag1" "tag2")))))
    ;; When we get notes with tags, it's an AND, so it shouldn't get anything.
    (should (= 0 (length (ekg-get-notes-with-tags '("tag1" "tag2" "nonexistent")))))
    (should (equal note (car (ekg-get-notes-with-tags '("tag1")))))
    (should (ekg-live-id-p (ekg-note-id note)))
    (ekg-note-trash note)
    (should-not (ekg-live-id-p (ekg-note-id note)))
    (should (= 0 (length (ekg-get-notes-with-tags '("tag1" "tag2")))))))

(ekg-deftest-with-db ekg-test-tags ()
  (should-not (ekg-tags))
  ;; Make sure we trim and lowercase all tags.
  (ekg-save-note (ekg-note-create :text "" :mode 'text-mode :tags '(" a" " B ")))
  (should (equal (sort (ekg-tags) #'string<) '("a" "b")))
  (should (equal (ekg-tags-including "b") '("b")))
  (should (string= (ekg-tags-display '("a" "b")) "a, b")))

(ekg-deftest-with-db ekg-test-notes-default-directory ()
  (let ((database-directory (file-name-as-directory ekg-db-dir)))
    (should (equal (ekg--notes-directory) database-directory))
    (let* ((ekg-notes-default-directory
            (file-name-directory (directory-file-name ekg-db-dir)))
           (expected-directory
            (file-name-as-directory
             (expand-file-name ekg-notes-default-directory))))
      (dolist (mode-function '(ekg-capture-mode ekg-edit-mode ekg-notes-mode))
        (with-temp-buffer
          (funcall mode-function)
          (should (equal default-directory expected-directory))))))
  (let ((ekg-notes-default-directory
         (expand-file-name "missing-directory" ekg-db-dir)))
    (should-error (ekg--notes-directory)
                  :type 'error)))

(ekg-deftest-with-db ekg-test-org-link-to-id ()
  (require 'ol)
  (let* ((note (ekg-note-create :text "" :mode 'text-mode :tags '("a" "b")))
         (note-buf (ekg-edit note)))
    (unwind-protect
        (progn
          ;; Can we store a link?
          (with-current-buffer note-buf
            (org-store-link nil 1)
            (should (car org-stored-links))
            (ekg-edit-save))
          (with-temp-buffer
            ;; Does the link look correct?
            (org-mode)
            (org-insert-last-stored-link nil)
            (should (string= (buffer-string) (format "[[ekg-note:%d][EKG note: %d]]\n" (ekg-note-id note) (ekg-note-id note))))
            ;; Does the link work?
            (goto-char 1)
            (org-open-at-point nil)
            (should (eq note-buf (current-buffer)))))
      (kill-buffer note-buf))))

(ekg-deftest ekg-test-export-id-round-trip ()
  (dolist (id '(123 "123" "https://example.com/note" "café" file-id))
    (should (equal id
                   (ekg-export-decode-id
                    (ekg-export-encode-id id)))))
  (should (equal "string:a%0Ab%3Cc%26d"
                 (ekg-export-encode-id "a\nb<c&d")))
  (should-error (ekg-export-decode-id "123 trailing")))

(ekg-deftest-with-db ekg-test-note-export-metadata ()
  (let ((root (ekg-note-create :id "root" :text "Root" :mode 'text-mode))
        (parent (ekg-note-create :id 2 :text "Parent" :mode 'text-mode))
        (child (ekg-note-create :id "3" :text "Child" :mode 'text-mode)))
    (ekg-save-note root)
    (ekg-note-set-parent parent root)
    (ekg-save-note parent)
    (ekg-note-set-parent child parent)
    (ekg-save-note child)
    (should (equal '(:id "root" :parent-id nil :root-id "root" :depth 0)
                   (ekg-note-export-metadata root)))
    (should (equal '(:id "3" :parent-id 2 :root-id "root" :depth 2)
                   (ekg-note-export-metadata child)))))

(ekg-deftest-with-db ekg-test-org-link-to-tags ()
  (require 'ol)
  (ekg-save-note (ekg-note-create :text "" :mode 'text-mode :tags '("a" "b")))
  (ekg-show-notes-with-any-tags '("a" "b"))
  (let* ((tag-buf (get-buffer "*ekg tags (any): a, b*")))
    (unwind-protect
        (progn
          ;; Can we store a link?
          (with-current-buffer tag-buf
            (org-store-link nil 1)
            (should (car org-stored-links)))
          (with-temp-buffer
            ;; Does the link look correct?
            (org-mode)
            (org-insert-last-stored-link nil)
            (should (string= (buffer-string) "[[ekg-tags-any:(\"a\" \"b\")][EKG page for any of the tags: a, b]]\n"))
            ;; Does the link work?
            (goto-char 1)
            (org-open-at-point nil)
            (should (eq tag-buf (current-buffer)))))
      (kill-buffer tag-buf))))

(ekg-deftest-with-db ekg-test-url-handling ()
  (ekg-capture-url "http://testurl" "A URL used for testing")
  (insert "Text added to the URL")
  (ert-simulate-command '(ekg-capture-finalize))
  (should (equal (ekg-document-titles) (list (cons "http://testurl" "A URL used for testing"))))
  (should (member "doc/a url used for testing" (ekg-tags)))
  ;; Re-capture, should edit the existing note.
  (ekg-capture-url "http://testurl" "A URL used for testing")
  (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
    ;; This is what happens in `ekg-note-edit-property'
    (setf (ekg-note-id ekg-note) "http://testurl/v2")
    (ert-simulate-command '(ekg-capture-finalize)))
  (should (equal (ekg-document-titles) (list (cons "http://testurl/v2" "A URL used for testing")))))

(ekg-deftest-with-db ekg-test-sort-nondestructive ()
  (mapc #'ekg-save-note
        (list (ekg-note-create :text "a" :mode ekg-capture-default-mode :tags '("tag/a"))
              (ekg-note-create :text "b" :mode ekg-capture-default-mode :tags '("tag/b"))))
  (ekg-show-notes-with-any-tags '("tag/b" "tag/a"))
  (should (string= ekg-notes-name "tags (any): tag/a, tag/b")))

(ekg-deftest-with-db ekg-test-edit-save-skips-stale-notes-buffer ()
  (let* ((note (ekg-note-create :text "before"
                                :mode 'text-mode
                                :tags '("stale")))
         (stale-buf (get-buffer-create "*ekg stale notes*"))
         note-buf)
    (ekg-save-note note)
    (with-current-buffer stale-buf
      (ekg-notes-mode)
      (should-not ekg-notes-fetch-notes-function))
    (setq note-buf (ekg-edit note))
    (with-current-buffer note-buf
      (erase-buffer)
      (insert "after")
      (ekg-edit-save))
    (should (string= "after"
                     (ekg-note-text
                      (ekg-get-note-with-id (ekg-note-id note)))))))

(ekg-deftest-with-db ekg-test-notes-refresh-reuses-highlight-overlay ()
  (ekg-save-note (ekg-note-create :text "note"
                                  :mode 'text-mode
                                  :tags '("refresh")))
  (ekg-show-notes-with-tag "refresh")
  (let ((buf (get-buffer "*ekg tag: refresh*")))
    (with-current-buffer buf
      (ekg-notes-refresh)
      (ekg-notes-refresh)
      (should
       (= 1 (cl-count-if
             (lambda (overlay)
               (eq (overlay-get overlay 'face) hl-line-face))
             (overlays-in (point-min) (point-max))))))))

(ekg-deftest-with-db ekg-test-notes-strict-results-toggle ()
  "Prefix refresh shows only fetched notes, and toggles back."
  (let ((parent (ekg-note-create :text "Parent" :tags '("match")))
        (child (ekg-note-create :text "Middle note" :tags '("other")))
        (grandchild (ekg-note-create :text "Grandchild"
                                          :tags '("match"))))
    (ekg-save-note parent)
    (ekg-note-set-parent child parent)
    (ekg-save-note child)
    (ekg-note-set-parent grandchild child)
    (ekg-save-note grandchild)
    (ekg-show-notes-with-tag "match")
    (let ((buf (get-buffer "*ekg tag: match*")))
      (with-current-buffer buf
        (should (string-match-p "Middle note" (buffer-string)))
        (ekg-notes-refresh t)
        (should-not ekg-notes-include-descendants)
        (should-not (string-match-p "Middle note" (buffer-string)))
        (should (string-match-p "Grandchild" (buffer-string)))
        (should (string-match-p "(strict)" header-line-format))
        (ekg-notes-refresh t)
        (should ekg-notes-include-descendants)
        (should (string-match-p "Middle note" (buffer-string)))))))

(ekg-deftest-with-db ekg-test-notes-hierarchy-navigation ()
  "Hierarchy styles preserve navigation order and strict query results."
  (let ((root (ekg-note-create :text "Root" :tags '("tree")))
        (first (ekg-note-create :text "First" :tags '("tree")))
        (last (ekg-note-create :text "Last" :tags '("other")))
        (nested (ekg-note-create :text "Nested" :tags '("tree"))))
    (ekg-save-note root)
    (ekg-note-set-parent first root)
    (ekg-note-set-parent last root)
    (ekg-save-note first)
    (ekg-note-set-parent nested first)
    ;; Explicit times keep sibling order independent of generated IDs.
    (setf (ekg-note-creation-time first) 1
          (ekg-note-creation-time last) 2)
    (mapc #'ekg-save-note (list first last nested))
    (dolist (style '(outline inset guides))
      (let ((ekg-notes-hierarchy-style style))
        (with-temp-buffer
          ;; Overlapping fetched roots must not duplicate their descendants.
          (ekg--show-notes "Tree" (lambda () (list root first nested)) nil)
          (dolist (note (list root first nested last))
            (should (equal (ekg-note-id note)
                           (ekg-note-id (ekg-current-note-or-error))))
            (ekg-notes-next))
          (ekg-notes-previous)
          (should (equal (ekg-note-id nested)
                         (ekg-note-id (ekg-current-note-or-error))))
          (ekg-notes-refresh t)
          (should (equal (ekg-note-id nested)
                         (ekg-note-id (ekg-current-note-or-error))))
          (goto-char (point-min))
          (dolist (note (list root first nested))
            (should (equal (ekg-note-id note)
                           (ekg-note-id (ekg-current-note-or-error))))
            (ekg-notes-next))
          ;; The unfetched last child cannot be an action target in strict mode.
          (should (equal (ekg-note-id nested)
                         (ekg-note-id (ekg-current-note-or-error)))))))))

(ekg-deftest-with-db ekg-test-notes-child-heading-guide-alignment ()
  "Child-count headings keep their guides aligned with the note body."
  (let ((ekg-display-note-template "%n(text)")
        (ekg-notes-hierarchy-style 'inset)
        (note (ekg-note-create :id 1 :text "Body\nSecond line"
                               :mode 'text-mode)))
    (dolist (depth '(0 1 2))
      (with-temp-buffer
        (insert (ekg--indent-displayed-note
                 note depth (make-list depth t) 1 'full))
        (goto-char (point-min))
        ;; The disclosure marker must follow the heading's guide,
        ;; rather than shifting a literal guide to its right.
        (should (looking-at "▾ 1 child\n"))
        (let ((heading-prefix (get-text-property (point) 'line-prefix)))
          (forward-line 1)
          (should (equal heading-prefix
                         (get-text-property (point) 'line-prefix)))
          (should (equal heading-prefix
                         (get-text-property (point) 'wrap-prefix))))))))

(ekg-deftest-with-db ekg-test-notes-action-target-at-point ()
  "Note commands target point, including separators and empty results."
  (let ((parent (ekg-note-create :text "Parent text" :mode 'text-mode))
        (child (ekg-note-create :text "Child text" :mode 'text-mode)))
    (ekg-save-note parent)
    (ekg-note-set-parent child parent)
    (ekg-save-note child)
    (with-temp-buffer
      (ekg--show-notes "Selection" (lambda () (list parent)) nil)
      ;; Move directly into the body, without using note navigation commands.
      (search-forward "Child text")
      (should (equal (ekg-note-id child)
                     (ekg-note-id (ekg-current-note-or-error))))
      (goto-char (point-min))
      (search-forward "Parent text")
      (should (equal (ekg-note-id parent)
                     (ekg-note-id (ekg-current-note-or-error))))
      ;; A separator retains the preceding note's action target.
      (forward-line 1)
      (should (equal (ekg-note-id parent)
                     (ekg-note-id (ekg-current-note-or-error))))
      (ekg--show-notes "Empty" (lambda () nil) nil)
      (should-error (ekg-current-note-or-error)))))

(ekg-deftest ekg-test-inline-images-suppress-org-parser-warning ()
  (with-temp-buffer
    (insert "[[attachment:foo.png]]\n")
    (ekg-notes-mode)
    (cl-letf (((symbol-function 'display-graphic-p)
               (lambda (&optional _frame) t)))
      (should-not
       (string-match-p
        "org-element-at-point"
        (ert-with-message-capture messages
          (ekg--org-redisplay-inline-images)
          messages))))))

(ekg-deftest-with-db ekg-test-note-roundtrip ()
  (let ((text "foo\n\tbar \"baz\" ☃"))
    (ekg-save-note (ekg-note-create :text text :mode #'text-mode :tags '("test")))
    (let ((note (car (ekg-get-notes-with-tag "test"))))
      (should (ekg-note-id note))
      (should (equal text (ekg-note-text note)))
      (should (equal 'text-mode (ekg-note-mode note))))))

(ekg-deftest-with-db ekg-test-templating ()
  (ekg-save-note (ekg-note-create :text "ABC" :mode #'text-mode :tags '("test" "template")))
  (ekg-save-note (ekg-note-create :text "DEF" :mode #'text-mode :tags '("test" "template")))
  (let ((ekg-note-add-tag-hook '(ekg-on-add-tag-insert-template)))
    (ekg-capture :tags '("test"))
    (let ((text (substring-no-properties (buffer-string))))
      (should (string-match (rx (literal "ABC")) text))
      (should (string-match (rx (literal "DEF")) text)))))

(ekg-deftest-with-db ekg-test-template-completion ()
  (ekg-save-note (ekg-note-create :text "ABC" :mode #'text-mode :tags '("test" "template")))
  (let ((ekg-note-add-tag-hook '(ekg-on-add-tag-insert-template)))
    (ekg-capture)
    (ekg-note-add-tag "test")
    (ert-simulate-command '(completion-at-point)))
  (should (string-match (rx (literal "ABC")) (substring-no-properties (buffer-string))))
  (kill-buffer))

(ekg-deftest-with-db ekg-test-get-notes-with-tags ()
  (ekg-save-note (ekg-note-create :text "ABC" :mode #'text-mode :tags '("foo" "bar")))
  (should-not (ekg-get-notes-with-tags '("foo" "none")))
  (should-not (ekg-get-notes-with-tags '("none" "foo")))
  (should (= (length (ekg-get-notes-with-tags '("bar" "foo"))) 1)))

(ekg-deftest ekg-test-tag-to-hierarchy ()
  (should (equal (ekg-tag-to-hierarchy "foo/bar") '("foo" "foo/bar")))
  (should (equal (ekg-tag-to-hierarchy "foo") '("foo"))))

(ert-deftest ekg-test-connect-caches-upgrade-check ()
  (ekg--with-testing-env
    (let* ((ekg-db-dir (make-temp-file "ekg-test-dir" t))
           (ekg-db-file (expand-file-name "db" ekg-db-dir))
           (ekg-db nil)
           (triples-default-database-filename nil)
           (ekg--last-upgrade-check-key nil)
           (upgrade-calls 0))
      (unwind-protect
          (cl-letf (((symbol-function 'ekg-upgrade-db)
                     (lambda (_from-version)
                       (cl-incf upgrade-calls))))
            (ekg-connect)
            (should (= upgrade-calls 1))
            (ekg-connect)
            (should (= upgrade-calls 1))
            (let ((ekg--upgrade-code-generation
                   (make-symbol "ekg-upgrade-code-generation")))
              (ekg-connect)
              (should (= upgrade-calls 2))
              (ekg-connect)
              (should (= upgrade-calls 2)))
            (setq ekg--last-upgrade-check-key (ekg--upgrade-check-key))
            (triples-set-type ekg-db 'ekg 'ekg :version '(0 7 9))
            (ekg-connect)
            (should (= upgrade-calls 3))
            (ekg-connect)
            (should (= upgrade-calls 3)))
        (when ekg-db
          (triples-close ekg-db))
        (delete-directory ekg-db-dir t)))))

(ekg-deftest-with-db ekg-test-extract-inlines ()
  (pcase (ekg-extract-inlines "Foo %(transclude 1) %n(transclude \"abc\") Bar")
    (`(,text . ,inlines)
     (should (equal "Foo   Bar" text))
     (should (equal
              (list
               (make-ekg-inline :pos 4 :command '(transclude 1) :type 'command)
               (make-ekg-inline :pos 5 :command '(transclude "abc") :type 'note))
              inlines)))
    (_ (ert-fail "Expected cons"))))

(ekg-deftest-with-db ekg-test-extract-and-insert-inlines ()
  (cl-loop for testcase in '("foo" "Foo %(transclude 1) %n(transclude \"abc\") Bar"
                             "Foo%(transclude 1)%(transclude 2)Bar")
           do
           (should (equal testcase
                          (let ((ex-cons (ekg-extract-inlines testcase)))
                            (ekg-insert-inlines-representation
                             (car ex-cons) (cdr ex-cons)))))))

(ekg-deftest-with-db ekg-test-edit-note-display-text ()
  (let ((note (ekg-note-create :text "transcluded text" :mode 'org-mode :tags nil)))
    (ekg-save-note note)
    (ekg-capture :mode 'text-mode)
    (insert (format "Foo %%(transclude-note %S) bar" (ekg-note-id note)))
    (should (string-equal "Foo transcluded text bar"
                          (ekg-edit-note-display-text)))))

(ekg-deftest-with-db ekg-test-transclude ()
  (let ((note1 (ekg-note-create :text "text1 text2" :mode 'org-mode :tags nil))
        (note2 (ekg-note-create :text "text3 text4" :mode 'text-mode :tags nil)))
    (ekg-save-note note1)
    (ekg-save-note note2)
    (let ((ex-cons (ekg-extract-inlines
                    (format "Foo %%(transclude-note %S 1) %%(transclude-note %S 1) Bar"
                            (ekg-note-id note1) (ekg-note-id note2)))))
      (should (string-equal "Foo text1… text3… Bar"
                            (ekg-insert-inlines-results
                             (car ex-cons) (cdr ex-cons) nil))))))

(ekg-deftest-with-db ekg-test-transclude-stability ()
  (let ((note (ekg-note-create :text "transcluded" :mode 'org-mode :tags nil)))
    (ekg-save-note note)
    (ekg-capture :tags '("tag"))
    (let ((transclude-txt (format "12%%(transclude-note %S)34 %%(transclude-note %S)"
                                  (ekg-note-id note)
                                  (ekg-note-id note)) ))
      (insert transclude-txt)
      (ert-simulate-command '(ekg-capture-finalize))
      (let ((transcluding-note (car (ekg-get-notes-with-tag "tag"))))
        ;; First, just make sure we put the transclusion in the right place.
        (ekg-edit transcluding-note)
        (should (string-match transclude-txt (buffer-substring-no-properties (point-min) (point-max))))
        (kill-buffer)
        ;; Now, add a tag and make sure the added text in the buffer doesn't
        ;; cause the transclusion to shift.
        (setf (ekg-note-tags transcluding-note) '("tag" "newtag"))
        (ekg-edit transcluding-note)
        (should (string-match transclude-txt (buffer-substring-no-properties (point-min) (point-max))))))))

(ekg-deftest ekg-test-inline-with-error ()
  (let ((target (concat "Inline: Error executing inline command "
                        "%(transclude-file \"/does/not/exist\"): ")))
    ;; We only want to compare to a certain point, since we don't want this test
    ;; to break if emacs decides to change the error message for file errors.
    (should (string-equal
             target
             (substring (ekg-insert-inlines-results
                         "Inline: "
                         (list (make-ekg-inline :pos 8 :command '(transclude-file "/does/not/exist")
                                                :type 'command))
                         nil) 0 (length target))))))

(ekg-deftest-with-db ekg-test-inline-storage ()
  (let ((id)
        (inlines (list
                  (make-ekg-inline :pos 3 :command '(transclude-file "transcluded") :type 'command)
                  (make-ekg-inline :pos 4 :command '(transclude-website "http://www.example.com")
                                   :type 'note)))
        (new-inlines (list
                      (make-ekg-inline :pos 0
                                       :command '(transclude-api-call "http://api.com" 'current-weather)
                                       :type 'command)
                      (make-ekg-inline :pos 1
                                       :command '(calc "2 ^ 10")
                                       :type 'command))))
    (let ((note (ekg-note-create :text "foo bar" :mode 'text-mode :tags nil)))
      (setf (ekg-note-inlines note) inlines)
      (ekg-save-note note)
      (setq id (ekg-note-id note)))
    (let ((note (ekg-get-note-with-id id)))
      (should (equal inlines (ekg-note-inlines note)))
      (setf (ekg-note-inlines note) new-inlines)
      (ekg-save-note note)
      (should (= 2 (length (triples-with-predicate ekg-db 'inline/command)))))
    (let ((note (ekg-get-note-with-id id)))
      (should (equal new-inlines (ekg-note-inlines note)))
      (ekg-note-delete note)
      (should (= 0 (length (triples-with-predicate ekg-db 'inline/command)))))))

(ekg-deftest-with-db ekg-test-double-transclude-note ()
  (let ((note (ekg-note-create :text "transclusion1" :mode 'text-mode :tags nil)))
    (ekg-save-note note)
    (ekg-capture :tags '("test1"))
    (insert (format "%%(transclude-note %S)" (ekg-note-id note)))
    (ekg-capture-finalize))
  (ekg-capture :tags '("test2"))
  (insert (format "%%(transclude-note %S)"
                  (ekg-note-id
                   (car (ekg-get-notes-with-tag "test1")))))
  (ekg-capture-finalize)
  (should (string-match-p "transclusion1"
                          (ekg-display-note-text
                           (car (ekg-get-notes-with-tag "test2"))))))

(ekg-deftest-with-db ekg-get-notes-cotagged-with-tags ()
  (ekg-save-note (ekg-note-create :text "Foo" :tags '("magic" "a")))
  (ekg-save-note (ekg-note-create :text "Bar" :tags '("magic" "a/b")))
  (ekg-save-note (ekg-note-create :text "Baz" :tags '("magic" "c")))
  (ekg-save-note (ekg-note-create :text "Other" :tags '("a/b/child" "c")))
  (should (equal (mapcar (lambda (note)
                           (string-trim (substring-no-properties (ekg-display-note-text note))))
                         (ekg-get-notes-cotagged-with-tags '("a/b/child" "c") "magic"))
                 '("Foo" "Bar" "Baz"))))

(ekg-deftest-with-db ekg-test-display-note-template ()
  (let ((ekg-display-note-template
         "%n(id)%n(tagged)%n(text 100)%n(other)%n(time-tracked)")
        (note (ekg-note-create :text "text" :mode 'text-mode :tags '("tag1" "tag2"))))
    (setf (ekg-note-properties note) '(:titled/title ("Title")
                                                     :unknown/ignored "unknown"
                                                     :rendered/text "rendered"))
    (setf (ekg-note-id note) 1)
    (setf (ekg-note-modified-time note) 1682139975)
    (setf (ekg-note-creation-time note) 1682053575)
    (set-time-zone-rule "UTC")
    (unwind-protect
        (should (string-equal "tag1 tag2\ntext\nTitle\nCreated: 2023-04-21   Modified: 2023-04-22\n"
                              (ekg-display-note note ekg-display-note-template)))
      (set-time-zone-rule nil))))

(ekg-deftest ekg-test-note-snippet ()
  (should (equal "" (ekg-note-snippet (ekg-note-create :text "" :mode 'text-mode :tags nil))))
  (should (equal "foo" (ekg-note-snippet (ekg-note-create :text "foo" :mode 'text-mode :tags nil))))
  (should (equal "foo…" (ekg-note-snippet (ekg-note-create :text "foo bar" :mode 'text-mode :tags nil) 3))))

(ekg-deftest-with-db ekg-test-header-line-metadata ()
  (let ((ekg-capture-auto-tag-funcs nil))
    (ekg-capture :tags '("test"))
    ;; Check that header-line is set
    (should header-line-format)
    ;; Check that the header line contains the tag
    (should (string-match-p "test" header-line-format))))

(ekg-deftest-with-db ekg-test-draft ()
  (ekg-capture :tags '("test"))
  (insert "foo")
  (ekg-save-draft)
  (let ((target-content (substring-no-properties (buffer-string))))
    (kill-buffer)
    ;; This note shouldn't show up in ordinary list of notes.
    (should-not (ekg-get-notes-with-tag "test"))
    (ekg-edit (car (ekg-get-notes-with-tag ekg-draft-tag)))
    (should (equal target-content (substring-no-properties (buffer-string))))
    ;; Now let's finalize the original
    (ekg-capture-finalize))
  ;; Now that we've finished, let's make sure it is no longer a draft.
  (let ((note (car (ekg-get-notes-with-tag "test"))))
    (should (equal "foo" (ekg-note-text note)))
    (should-not (member ekg-draft-tag (ekg-note-tags note))))
  (should (ekg-get-notes-with-tag "test")))

(ekg-deftest-with-db ekg-test-draftless ()
  (let ((ekg-draft-tag))
    (ekg-capture :tags '("test"))
    (insert "foo")
    (ekg-save-draft)
    ;; This time, we should save, but it shouldn't have a draft tag.
    (let ((note (car (ekg-get-notes-with-tag "test"))))
      (should (equal "foo" (ekg-note-text note)))
      (should-not (member ekg-draft-tag (ekg-note-tags note))))
    (ekg-capture-finalize)
    ;; And it should be the same after saving too.
    (let ((note (car (ekg-get-notes-with-tag "test"))))
      (should (equal "foo" (ekg-note-text note)))
      (should-not (member ekg-draft-tag (ekg-note-tags note))))))

(ekg-deftest ekg-test-should-show-id-p ()
  (should-not (ekg-should-show-id-p (ekg--generate-id)))
  (should (ekg-should-show-id-p "foo"))
  (should (ekg-should-show-id-p "http://gnu.org"))
  (should (ekg-should-show-id-p "/usr/bin/emacs")))

(ekg-deftest ekg-test-generate-id-unique ()
  (let ((ids (make-hash-table)))
    (dotimes (_ 1000)
      (puthash (ekg--generate-id) t ids))
    (should (= 1000 (hash-table-count ids)))))

(ekg-deftest-with-db ekg-test-rename ()
  (let ((note (ekg-note-create :text "foo" :mode 'text-mode :tags '("a" "b"))))
    (ekg-save-note note)
    (ekg-global-rename-tag "a" "b")
    (should (equal '("b") (ekg-note-tags (ekg-get-note-with-id (ekg-note-id note)))))))

(ekg-deftest ekg--populate-inline-tags ()
  (cl-flet ((assert-tag-population (text target-tags)
              (let ((note (make-ekg-note :text text)))
                (ekg--populate-inline-tags note)
                (should (equal (ekg-note-tags note) target-tags)))))
    (assert-tag-population "foo bar" nil)
    (assert-tag-population "foo #[bar]" '("bar"))
    (assert-tag-population "foo #[bar] @[baz]" '("bar" "person/baz"))
    (assert-tag-population "foo #[bar]\n@[baz]\n#[quux]" '("bar" "person/baz" "quux"))
    (assert-tag-population "foo [[bar]]" nil)))

(ekg-deftest ekg--populate-inline-tags-normalizes-before-deduplication ()
  (let ((note (make-ekg-note
               :text "#[ Mixed Case ] @[Alice] #[mixed case]"
               :tags '("existing" "mixed case"))))
    (ekg--populate-inline-tags note)
    (should (equal (ekg-note-tags note)
                   '("existing" "mixed case" "person/alice")))))

(ekg-deftest ekg--populate-inline-tags-links-org ()
  (let ((note (make-ekg-note :text "link: #[[ekg-tag:foo][foo]]" :mode 'org-mode)))
    (ekg--populate-inline-tags note)
    (should (equal (ekg-note-tags note) '("foo")))))

(ekg-deftest ekg--populate-inline-tags-links-markdown-plain-tag ()
  (let ((note (make-ekg-note :text "link: [[foo]]" :mode 'markdown-mode)))
    (ekg--populate-inline-tags note)
    (should (equal (ekg-note-tags note) '("foo")))))

(ekg-deftest ekg--populate-inline-tags-links-markdown-special-tag ()
  (let ((note (make-ekg-note :text "foo [[@foo]]" :mode 'markdown-mode)))
    (ekg--populate-inline-tags note)
    (should (equal (ekg-note-tags note) '("person/foo")))))

(ekg-deftest ekg--convert-inline-tags-to-links ()
  (let ((note (make-ekg-note :text "foo #[bar]")))
    (ekg--populate-inline-tags note)
    (ekg--convert-inline-tags-to-links note)
    (should (equal (ekg-note-text note) "foo #[[ekg-tag:bar][bar]]"))))

(ekg-deftest ekg-test-convert-emoji-tags-to-links ()
  (let ((note (make-ekg-note :text "foo #[🦜]")))
    (ekg--populate-inline-tags note)
    (ekg--convert-inline-tags-to-links note)
    (should (equal (ekg-note-text note) "foo #[[ekg-tag:🦜][🦜]]"))))

(ekg-deftest test-ekg-truncate-at-word ()
  "Test ekg-truncate-at with word-based truncation."
  (let ((ekg-truncation-method 'word)
        (english-text "This is a sample English text for testing truncation.")
        (chinese-text "这是一段用于测试截断的示例文本"))
    (should (string= (ekg-truncate-at english-text 4) "This is a sample…"))
    (should (string= (ekg-truncate-at english-text 9) english-text))
    (should (string= (ekg-truncate-at english-text 10) english-text))
    ;; forward-word treats the entire chinese-text as one word if no spaces
    (should (string= (ekg-truncate-at chinese-text 1) chinese-text))
    (should (string= (ekg-truncate-at chinese-text 0) "…"))
    (dolist (char '("\"" "“" "”" "‘" "’" "[" "]" "{" "}" "(" ")" "，" "。" "_" "-"))
      (let ((test-string (format "Should be %swill%s not trigger truncation" char char)))
        (should (string= (ekg-truncate-at test-string 50) test-string))))))

(ekg-deftest test-ekg-truncate-at-character ()
  "Test ekg-truncate-at with character-based truncation."
  (let ((ekg-truncation-method 'character)
        (english-text "This is a sample English text for testing truncation.")
        (chinese-text "这是一段用于测试截断的示例文本"))
    (should (string= (ekg-truncate-at english-text 10) "This is a …"))
    (should (string= (ekg-truncate-at english-text 54) english-text))
    (should (string= (ekg-truncate-at english-text 53) english-text))
    (should (string= (ekg-truncate-at chinese-text 5) "这是一段用…"))
    (should (string= (ekg-truncate-at chinese-text 15) chinese-text))
    (should (string= (ekg-truncate-at chinese-text 20) chinese-text))))

(ekg-deftest test-ekg-embedding-text-selector-initial ()
  "Test ekg-embedding-text-selector-initial with both truncation methods."
  (let ((short-english "Short English.") ;; 2 words, 15 chars
        (short-chinese "简短中文测试")      ;; 4 chars (effectively 4 words for char mode, 1 for word mode)
        ;; Target words for embedding: floor(8191/1.5) = 5460
        ;; Target chars for embedding: floor(8191/1.0) = 8191
        (long-english (apply #'concat (make-list 3000 "word "))) ;; 3000 words
        (long-chinese (make-string 7000 ?中)))               ;; 7000 chars

    ;; Test word-based selection
    (setq ekg-truncation-method 'word)
    (should (string= (ekg-embedding-text-selector-initial short-english) short-english))
    (should (string= (ekg-embedding-text-selector-initial short-chinese) short-chinese)) ;; treated as 1 word
    (should (string= (ekg-embedding-text-selector-initial long-english) long-english)) ;; 3000 words < 5460 words

    ;; Test character-based selection
    (setq ekg-truncation-method 'character)
    (should (string= (ekg-embedding-text-selector-initial short-english) short-english))
    (should (string= (ekg-embedding-text-selector-initial short-chinese) short-chinese))
    (should (string= (ekg-embedding-text-selector-initial long-chinese) long-chinese)) ;; 7000 chars < 8191 chars

    ;; Test actual truncation for embeddings by exceeding limits
    (let ((very-long-chinese (make-string 9000 ?测))) ;; 9000 chars > 8191 chars
      (setq ekg-truncation-method 'character)
      (let ((selected-text (ekg-embedding-text-selector-initial very-long-chinese)))
        ;; Check that it's truncated, and also that it's truncated to the target char count
        (should (< (length selected-text) (length very-long-chinese)))
        (should (= (length selected-text) 8191))))

    (let ((very-long-english (apply #'concat (make-list 6000 "word ")))) ;; 6000 words > 5460 words
      (setq ekg-truncation-method 'word)
      (let ((selected-text (ekg-embedding-text-selector-initial very-long-english)))
        (should (< (ekg-test-count-words-in-string selected-text) 6000))
        ;; This assertion might be tricky due to how forward-word handles end of buffer
        ;; and potential addition of "..." if that's part of the selector's behavior.
        ;; The selector itself doesn't add "...", it just substrings.
        ;; The primary check is that fewer words are returned than originally present.
        (should (= (ekg-test-count-words-in-string selected-text) 5460))))))

(ekg-deftest-with-db ekg-test-embedding-refresh-skips-unfixable ()
  "Refreshing a tag embedding skips notes whose embeddings can't be fixed."
  (let* ((good-embedding [0.1 0.2 0.3])
         (bad-embedding [0 0 0])
         (ekg-embedding-provider 'fake)
         (ekg-vecdb-provider nil))
    ;; Create two notes under the same tag.
    (let ((good-note (ekg-note-create :text "good note" :mode 'text-mode :tags '("test-tag")))
          (bad-note (ekg-note-create :text "" :mode 'text-mode :tags '("test-tag"))))
      (ekg-save-note good-note)
      (ekg-save-note bad-note)
      ;; Store a valid embedding for the good note and an invalid one for the bad note.
      (ekg-embedding-add-schema)
      (triples-set-type ekg-db (ekg-note-id good-note) 'embedding :embedding good-embedding)
      (triples-set-type ekg-db (ekg-note-id bad-note) 'embedding :embedding bad-embedding)
      ;; Mock llm-embedding to always return an invalid embedding, so the
      ;; fix attempt for the bad note will fail.
      (cl-letf (((symbol-function 'llm-embedding)
                 (lambda (_provider _text) bad-embedding)))
        ;; This should NOT error -- it should skip the unfixable note.
        (ekg-embedding-refresh-tag-embedding "test-tag")
        ;; The good note's embedding should still be retrievable.
        (should (ekg-embedding-valid-p (ekg-embedding-get (ekg-note-id good-note))))))))

(ekg-deftest-with-db ekg-test-embedding-refresh-tag-vecdb ()
  "Tag averages and repaired note embeddings are stored in vecdb."
  (let* ((ekg-vecdb-provider (cons :provider :collection))
         (ekg-embedding-provider 'fake)
         (items (make-hash-table :test #'equal))
         (first (ekg-note-create :text "first" :mode 'text-mode
                                 :tags '("agent")))
         (second (ekg-note-create :text "second" :mode 'text-mode
                                  :tags '("agent"))))
    (ekg-save-note first)
    (ekg-save-note second)
    (cl-letf (((symbol-function 'vecdb-exists)
               (lambda (_provider _collection) t))
              ((symbol-function 'vecdb-get-item)
               (lambda (_provider _collection id) (gethash id items)))
              ((symbol-function 'vecdb-upsert-items)
               (lambda (provider collection batch &optional _sync)
                 (should (eq provider :provider))
                 (should (eq collection :collection))
                 (dolist (item batch)
                   (puthash (vecdb-item-id item) item items))))
              ((symbol-function 'llm-embedding)
               (lambda (_provider _text) [0.2 0.4])))
      ;; Exercise both existing embeddings and synchronous repair of a
      ;; missing embedding during tag refresh.
      (dolist (missing '(nil t))
        (clrhash items)
        (ekg-embedding-batch-store-vecdb
         (list (ekg-embedding--note-to-embed-item first [0.4 0.8])))
        (unless missing
          (ekg-embedding-batch-store-vecdb
           (list (ekg-embedding--note-to-embed-item second [0.2 0.4]))))
        (ekg-embedding-refresh-tag-embedding "agent")
        (let ((average (ekg-embedding-get "agent")))
          (should (vectorp average))
          (should (< (abs (- (aref average 0) 0.3)) 0.000001))
          (should (< (abs (- (aref average 1) 0.6)) 0.000001)))
        (should (equal (ekg-embedding-note-get second) [0.2 0.4]))
        (should (equal
                 (vecdb-item-payload
                  (gethash (ekg-embedding-id-to-embed-id "agent") items))
                 '(:ekg-id "\"agent\"")))))))

(ekg-deftest-with-db ekg-test-embedding-generate-sync-sqlite ()
  "Synchronous generation still stores embeddings in SQLite without vecdb."
  (let ((ekg-vecdb-provider nil)
        (ekg-embedding-provider 'fake)
        (note (ekg-note-create :text "note" :mode 'text-mode)))
    (ekg-save-note note)
    (cl-letf (((symbol-function 'llm-embedding)
               (lambda (_provider _text) [0.2 0.4])))
      (ekg-embedding-generate-for-note-sync note)
      (should (equal (ekg-embedding-note-get note) [0.2 0.4])))))

(ekg-deftest ekg-test-embedding-get-vecdb-returns-vector ()
  "When using vecdb, `ekg-embedding-get' returns the vector, not the struct."
  (let* ((ekg-vecdb-provider (cons :provider :collection))
         (expected-vector [0.1 0.2 0.3])
         (fake-item (make-vecdb-item :id 1 :vector expected-vector)))
    (cl-letf (((symbol-function 'vecdb-get-item)
               (lambda (_provider _collection _embed-id) fake-item)))
      (should (equal (ekg-embedding-get 'note-id) expected-vector)))))

(ekg-deftest ekg-test-embedding-get-vecdb-returns-nil-when-missing ()
  "When using vecdb and no item exists, `ekg-embedding-get' returns nil."
  (let ((ekg-vecdb-provider (cons :provider :collection)))
    (cl-letf (((symbol-function 'vecdb-get-item)
               (lambda (_provider _collection _embed-id) nil)))
      (should (eq (ekg-embedding-get 'note-id) nil)))))

(ekg-deftest-with-db ekg-test-always-have-header-line ()
  (ekg-capture)
  (should header-line-format)
  (ekg-change-mode 'text-mode)
  (should header-line-format)
  (let* ((note (ekg-note-create :text "" :mode 'text-mode :tags '("a" "b")))
         (note-buf (ekg-edit note)))
    (should header-line-format)))

(ekg-deftest-with-db ekg-test-notes-navigation ()
  (mapc #'ekg-save-note
        (list (ekg-note-create :text "first" :mode 'text-mode :tags '("nav"))
              (ekg-note-create :text "second" :mode 'text-mode :tags '("nav"))
              (ekg-note-create :text "third" :mode 'text-mode :tags '("nav"))))
  (ekg-show-notes-with-tag "nav")
  (let ((buf (get-buffer "*ekg tag: nav*")))
    (unwind-protect
        (with-current-buffer buf
          (goto-char (point-min))
          (let ((note1-id (get-text-property (point) 'ekg-note-id)))
            (should note1-id)
            ;; Move forward to note 2.
            (ekg-notes-next)
            (let ((note2-id (get-text-property (point) 'ekg-note-id)))
              (should note2-id)
              (should-not (equal note1-id note2-id))
              ;; Move back to note 1 — this is the bug scenario.
              (ekg-notes-previous)
              (should (equal (get-text-property (point) 'ekg-note-id)
                             note1-id))
              ;; Move forward twice to note 3.
              (ekg-notes-next)
              (ekg-notes-next)
              (let ((note3-id (get-text-property (point) 'ekg-note-id)))
                (should-not (equal note2-id note3-id))
                ;; Move back to note 2.
                (ekg-notes-previous)
                (should (equal (get-text-property (point) 'ekg-note-id)
                               note2-id))
                ;; Move back to note 1.
                (ekg-notes-previous)
                (should (equal (get-text-property (point) 'ekg-note-id)
                               note1-id))))))
      (kill-buffer buf))))

(ekg-deftest-with-db ekg-test-notes-navigation-from-mid-note ()
  "Navigating backward and forward works when point is inside a note body."
  (mapc #'ekg-save-note
        (list (ekg-note-create :text "first\nbody line"
                               :mode 'text-mode :tags '("nav-mid"))
              (ekg-note-create :text "second\nbody line"
                               :mode 'text-mode :tags '("nav-mid"))
              (ekg-note-create :text "third\nbody line"
                               :mode 'text-mode :tags '("nav-mid"))))
  (ekg-show-notes-with-tag "nav-mid")
  (let ((buf (get-buffer "*ekg tag: nav-mid*")))
    (unwind-protect
        (with-current-buffer buf
          (let* ((ids (ekg-notes-visible-ids))
                 (note1-id (nth 0 ids))
                 (note2-id (nth 1 ids))
                 (note3-id (nth 2 ids))
                 (note1-start (text-property-any (point-min) (point-max)
                                                 'ekg-note-id note1-id))
                 (note2-start (text-property-any (point-min) (point-max)
                                                 'ekg-note-id note2-id))
                 (note3-start (text-property-any (point-min) (point-max)
                                                 'ekg-note-id note3-id)))
            (should (= (length ids) 3))
            ;; From inside note 3, move backward to start of note 2.
            (goto-char (+ note3-start 5))
            (ekg-notes-previous)
            (should (= (point) note2-start))
            ;; From inside note 2, move backward to start of note 1.
            (goto-char (+ note2-start 5))
            (ekg-notes-previous)
            (should (= (point) note1-start))
            ;; From inside note 1, moving backward is a no-op.
            (goto-char (+ note1-start 5))
            (ekg-notes-previous)
            (should (= (point) (+ note1-start 5)))
            ;; From inside note 1, move forward to start of note 2.
            (ekg-notes-next)
            (should (= (point) note2-start))
            ;; From inside note 2, move forward to start of note 3.
            (goto-char (+ note2-start 5))
            (ekg-notes-next)
            (should (= (point) note3-start))
            ;; From point-max, move backward to start of last note.
            (goto-char (point-max))
            (ekg-notes-previous)
            (should (= (point) note3-start))))
      (kill-buffer buf))))

(ekg-deftest ekg-test-notes-find-note-start-gaps-and-string-ids ()
  "Finding note starts skips property gaps and handles equal string IDs."
  (with-temp-buffer
    (insert (propertize "aaa" 'ekg-note-id (copy-sequence "id-1"))
            (propertize "bbb" 'ekg-note-id (copy-sequence "id-1"))
            "  "
            (propertize "ccc" 'ekg-note-id (copy-sequence "id-2"))
            "  ")
    ;; From inside note 2, backward lands at the very start of note 1.
    (should (= (ekg--notes-find-note-start 10 :backward) 1))
    ;; From the gap after note 1, backward lands at the start of note 1.
    (should (= (ekg--notes-find-note-start 8 :backward) 1))
    ;; From trailing gap or point-max, backward lands at start of note 2.
    (should (= (ekg--notes-find-note-start (point-max) :backward) 9))
    ;; Forward from inside note 1 skips the non-eq equal run and the gap.
    (should (= (ekg--notes-find-note-start 2 :forward) 9))
    ;; Forward from the gap moves to note 2.
    (should (= (ekg--notes-find-note-start 7 :forward) 9))
    ;; Forward from note 2 returns nil.
    (should-not (ekg--notes-find-note-start 9 :forward))))

(ekg-deftest-with-db ekg-test-response-inherited-tags ()
  (let ((root (ekg-note-create
               :text "Root"
               :tags '("topic" "date/2000-01-01" "template")))
        (parent (ekg-note-create :text "Parent" :tags '("specific"))))
    (ekg-save-note root)
    (ekg-note-set-parent parent root)
    (ekg-save-note parent)
    (should (equal (ekg-response-inherited-tags parent)
                   '("topic" "specific")))))

(ekg-deftest ekg-test-resolve-markdown-mode ()
  (let ((auto-mode-alist '(("\\.md\\'" . text-mode)
                          ("\\.md\\'" . markdown-mode))))
    (should (eq (ekg--resolve-mode 'markdown-mode) 'text-mode))
    (should (eq (ekg--resolve-mode 'org-mode) 'org-mode))
    ;; Resolve on each use, so configuration changes take effect immediately.
    (setq auto-mode-alist nil)
    (should (eq (ekg--resolve-mode 'markdown-mode) 'markdown-mode))))

(ekg-deftest ekg-test-resolve-markdown-mode-remapping ()
  (let ((auto-mode-alist '(("\\.md\\'" . markdown-mode))))
    (cl-progv '(major-mode-remap-alist) '(((markdown-mode . text-mode)))
      (should (eq (ekg--resolve-mode 'markdown-mode) 'text-mode)))))

(define-derived-mode ekg-test-markdown-mode text-mode "EKG Markdown"
  "Markdown test mode independent of `markdown-mode'.")

(ekg-deftest-with-db ekg-test-markdown-association-preserves-text-notes ()
  (let ((auto-mode-alist '(("\\.md\\'" . text-mode))))
    (ekg-capture :text "[[not a tag]] #[plain tag]" :mode 'text-mode)
    (ekg-edit-save)
    (should (eq (ekg-note-mode ekg-note) 'text-mode))
    (should (member "plain tag" (ekg-note-tags ekg-note)))
    (should-not (member "not a tag" (ekg-note-tags ekg-note)))
    (ekg-change-mode 'markdown-mode)
    (ekg-edit-save)
    (should (eq (ekg-note-mode ekg-note) 'markdown-mode))
    (ekg-change-mode 'text-mode)
    (ekg-edit-save)
    (should (eq (ekg-note-mode ekg-note) 'text-mode))))

(ekg-deftest-with-db ekg-test-markdown-open-note-keeps-format ()
  (let ((auto-mode-alist '(("\\.md\\'" . ekg-test-markdown-mode))))
    (ekg-capture :mode 'markdown-mode)
    (setq auto-mode-alist nil)
    (insert "#foo")
    (ekg--inline-tag-exit "foo" 'finished)
    (should (equal (ekg-edit-note-display-text) "[[foo]]"))
    (ekg-edit-save)
    (should (eq (ekg-note-mode ekg-note) 'markdown-mode))
    (should (member "foo" (ekg-note-tags ekg-note))))
  (let ((auto-mode-alist '(("\\.md\\'" . ekg-test-markdown-mode))))
    (ekg-capture :text "" :mode 'markdown-mode)
    (setq auto-mode-alist nil)
    ;; Saving without completion must also preserve the Markdown format.
    (insert "[[bar]]")
    (ekg-edit-save)
    (should (eq (ekg-note-mode ekg-note) 'markdown-mode))
    (should (member "bar" (ekg-note-tags ekg-note)))))

(ekg-deftest-with-db ekg-test-markdown-mode-inline-tags ()
  (let ((auto-mode-alist '(("\\.md\\'" . ekg-test-markdown-mode))))
    (ekg-capture :mode 'markdown-mode)
    (insert "#multi word")
    (ekg--inline-tag-exit "multi word" 'finished)
    (should (equal (ekg-edit-note-display-text) "[[multi word]]"))
    (insert " @Alice")
    (ekg--inline-tag-exit "Alice" 'finished)
    (ekg-edit-save)
    (should (eq (ekg-note-mode ekg-note) 'markdown-mode))
    (should (member "multi word" (ekg-note-tags ekg-note)))
    (should (member "person/alice" (ekg-note-tags ekg-note)))
    (let ((note (ekg-get-note-with-id (ekg-note-id ekg-note))))
      (ekg-edit note)
      (should (eq major-mode 'ekg-test-markdown-mode))
      (ekg-edit-save)
      (should (member "multi word" (ekg-note-tags ekg-note))))))

(ekg-deftest ekg-test-markdown-derived-mode-inline-tags ()
  (let ((note (make-ekg-note :text "[[foo]] [[@Alice]]" :mode 'gfm-mode)))
    (ekg--populate-inline-tags note)
    (should (equal (ekg-note-tags note) '("foo" "person/alice"))))
  (with-temp-buffer
    (gfm-mode)
    (ekg--set-local-variables)
    (should markdown-enable-wiki-links)
    (should (eq (lookup-key (current-local-map)
                           [remap markdown-follow-thing-at-point])
                #'ekg--markdown-follow-thing-at-point))
    (insert "#foo")
    (ekg--inline-tag-exit "foo" 'finished)
    (should (equal (buffer-string) "[[foo]]"))))

(ekg-deftest-with-db ekg-test-markdown-mode-association ()
  (let ((auto-mode-alist '(("\\.md\\'" . text-mode))))
    (ekg-capture :text "Markdown" :mode 'markdown-mode)
    (should (eq major-mode 'text-mode))
    (ekg-change-mode 'org-mode)
    (should (eq major-mode 'org-mode))
    (ekg-change-mode 'markdown-mode)
    (should (eq major-mode 'text-mode))
    (let ((note (ekg-note-create :text "Markdown" :mode 'markdown-mode))
          (ekg-format-funcs
           (list (lambda () (should (eq major-mode 'text-mode))))))
      (ekg-display-note-text note)
      (ekg-save-note note)
      (ekg-edit note)
      (should (eq major-mode 'text-mode))
      (ekg-respond-to-note note)
      (should (eq major-mode 'text-mode)))))

(ekg-deftest-with-db ekg-test-respond-to-note-captures-markdown-child ()
  (let ((parent (ekg-note-create
                 :text "Parent"
                 :tags '("topic" "date/2000-01-01"))))
    (ekg-save-note parent)
    (ekg-respond-to-note parent)
    (should ekg-capture-mode)
    (should (eq major-mode 'markdown-mode))
    (should (member "topic" (ekg-note-tags ekg-note)))
    (should-not (member "date/2000-01-01" (ekg-note-tags ekg-note)))
    (should (equal (ekg-note-parent-id ekg-note)
                   (ekg-note-id parent)))
    (should (= (ekg--note-text-beginning) (point-min)))
    (should (= (point) (ekg--note-text-beginning)))
    (should-not (bound-and-true-p cursor-intangible-mode))
    ;; The displayed parent is not part of the response text.
    (should (string-empty-p
             (ekg-edit-note-display-text)))
    ;; Fontification must not make the sentinel's trailing boundary
    ;; read-only; this happens asynchronously in a live Markdown buffer.
    (font-lock-ensure)
    (insert "Response")
    (ekg-note-update-from-buffer)
    (should (equal (ekg-note-text ekg-note) "Response"))))

(ekg-deftest-with-db ekg-test-upgrade-org-parent-to-hierarchy ()
  (triples-add-schema ekg-db 'org
                      '(parent :base/type integer :base/unique t))
  (let ((parent (ekg-note-create :text "Parent"))
        (child (ekg-note-create :text "Child")))
    (ekg-save-note parent)
    (ekg-save-note child)
    (triples-set-type ekg-db (ekg-note-id child) 'org
                      :parent (ekg-note-id parent))
    (ekg-upgrade-db '(0 9 2))
    (should-not (triples-db-select ekg-db (ekg-note-id child)
                                   'org/parent nil))
    (should (equal (ekg-note-parent-id
                    (ekg-get-note-with-id (ekg-note-id child)))
                   (ekg-note-id parent)))
    ;; The migration is safe to repeat.
    (ekg-upgrade-db '(0 9 2))
    (should (= (length (triples-db-select
                        ekg-db (ekg-note-id child)
                        'hierarchy/parent nil))
               1))))

(ekg-deftest-with-db ekg-test-set-parent-after-repeated-saves ()
  (let ((parent (ekg-note-create :text "Parent"))
        (child (ekg-note-create :text "Child")))
    (ekg-save-note parent)
    (ekg-note-set-parent child parent)
    (ekg-save-note child)
    ;; Repeated saves of fetched notes can contain duplicate properties.
    (dotimes (_ 2)
      (setq child (ekg-get-note-with-id (ekg-note-id child)))
      (ekg-save-note child))
    (ekg-note-set-parent child nil)
    (ekg-save-note child)
    (should-not (ekg-note-parent-id
                 (ekg-get-note-with-id (ekg-note-id child))))
    (should-not (ekg-note-child-notes parent))))

(ekg-deftest-with-db ekg-test-trash-and-delete-hierarchy-subtree ()
  (let ((parent (ekg-note-create :text "Parent"))
        (child (ekg-note-create :text "Child")))
    (ekg-save-note parent)
    (ekg-note-set-parent child parent)
    (ekg-save-note child)
    (ekg-note-trash parent)
    (should (member ekg-trash-tag
                    (ekg-note-tags
                     (ekg-get-note-with-id (ekg-note-id child)))))
    (ekg-note-trash parent)
    (should-not (ekg-get-note-with-id (ekg-note-id parent)))
    (should-not (ekg-get-note-with-id (ekg-note-id child)))))

(ekg-deftest-with-db ekg-test-respond-to-note-explicit-target ()
  "Explicit NOTE argument to `ekg-respond-to-note' is preserved."
  (let* ((target (ekg-note-create :id "target" :text "Target text"))
         (buffer-note (ekg-note-create :id "buffer-note" :text "Buffer text")))
    (ekg-save-note target)
    (ekg-save-note buffer-note)
    (with-temp-buffer
      (ekg-edit-mode 1)
      (setq-local ekg-note buffer-note)
      (cl-letf (((symbol-function 'ekg-capture)
                 (lambda (&rest args)
                   (plist-get (plist-get args :properties) :hierarchy/parent))))
        (should (equal (ekg-respond-to-note target) "target"))))))

(ekg-deftest-with-db ekg-test-notes-display-cycle ()
  "Cycling a subtree preserves selection and independently controls children."
  (let* ((parent (ekg-note-create :text "Parent body" :tags '("cycle")))
         (child (ekg-note-create :text "Child body" :tags '("cycle")))
         (ekg-display-note-template "%n(text)\nFULL-CONTENT")
         (ekg-display-note-summary-template "%n(text 2 oneline)"))
    (ekg-save-note parent)
    (ekg-save-note child)
    (ekg-note-set-parent child (ekg-note-id parent))
    (ekg-save-note child)
    (ekg-show-notes-with-tag "cycle")
    (ekg-notes--goto-id (ekg-note-id parent))
    (should (eq (ekg-notes-display-state) 'full))
    (ekg-notes-toggle-collapse)
    (should (eq (ekg-notes-display-state) 'outline))
    (should (eq (ekg-notes-display-state (ekg-note-id child)) 'outline))
    (should (= 2 (length (ekg-notes-visible-ids))))
    (ekg-notes--goto-id (ekg-note-id child))
    (ekg-notes-toggle-collapse)
    (should (eq (ekg-notes-display-state) 'folded))
    (ekg-notes-toggle-collapse)
    (should (eq (ekg-notes-display-state) 'full))
    (should (string-match-p "FULL-CONTENT" (buffer-string)))
    (ekg-notes--goto-id (ekg-note-id parent))
    (ekg-notes-toggle-collapse)
    (should (eq (ekg-notes-display-state) 'folded))
    (should (equal (ekg-notes-visible-ids) (list (ekg-note-id parent))))
    (ekg-notes-refresh)
    (should (eq (ekg-notes-display-state) 'folded))
    (ekg-notes-toggle-collapse)
    (should (eq (ekg-notes-display-state) 'full))
    (should (= 2 (length (ekg-notes-visible-ids))))))

(ekg-deftest-with-db ekg-test-notes-tab-key-events ()
  "Both TAB event forms cycle display state in notes buffers."
  (with-temp-buffer
    (ekg-notes-mode)
    (should (eq (key-binding (kbd "TAB")) #'ekg-notes-toggle-collapse))
    (should (eq (key-binding (kbd "<tab>")) #'ekg-notes-toggle-collapse))))

(ekg-deftest ekg-test-notes-title-text-fallback ()
  "Compact labels prefer titles and apply the word limit to fallback text."
  (dolist (case '((nil "First line\nSecond line" "First line Second line")
                  (("Title") "First line\nSecond line" "Title")
                  ("Scalar title" "Body" "Scalar title")
                  (nil "" "Untitled")))
    (let ((note (ekg-note-create :text (nth 1 case)
                                 :properties (list :titled/title (car case)))))
      (should (equal (string-trim
                      (substring-no-properties
                       (ekg-display-note-titled note 12 'text-fallback 'oneline)))
                     (nth 2 case)))))
  (let ((ekg-truncation-method 'word))
    (dolist (titles '(nil ("One two\nthree four five")))
      (let ((note (ekg-note-create
                   :text "One two\nthree four five"
                   :properties (list :titled/title titles))))
        (should (equal (string-trim
                        (substring-no-properties
                         (ekg-display-note-titled
                          note 3 'text-fallback 'oneline)))
                       "One two three…")))))
  (dolist (titles '(nil ("Title")))
    (let* ((note (ekg-note-create :text "Fallback text"
                                  :properties (list :titled/title titles)))
           (text (ekg-display-note-titled note 12 'text-fallback 'plaintext)))
      (should-not (text-properties-at 0 text)))))

(ekg-deftest-with-db ekg-test-notes-rendered-properties ()
  "Note metadata remains available on mount and refresh."
  (let* ((parent (ekg-note-create :text "Parent"))
         (child (ekg-note-create :text "Child"))
         (notes (list parent child)))
    (ekg-save-note parent)
    (ekg-note-set-parent child (ekg-note-id parent))
    (ekg-save-note child)
    (with-temp-buffer
      (ekg--show-notes "Notes" (lambda () notes) nil)
      (dotimes (pass 2)
        (when (> pass 0)
          (setf (ekg-note-text child) "Updated child")
          (ekg-save-note child)
          (ekg-notes-refresh))
        (should (equal (ekg-notes-visible-ids)
                       (mapcar #'ekg-note-id notes)))
        (cl-loop for note in notes
                 for depth from 0
                 do (should (ekg-notes--goto-id (ekg-note-id note)))
                 (should (equal (get-text-property (point) 'ekg-note-depth)
                                depth))
                 (should (eq (get-text-property
                              (point) 'ekg-note-display-state)
                             'full)))))))

(ekg-deftest-with-db ekg-test-notes-refresh-reuses-vui-items ()
  "Refreshing retains the mounted tree and skips unchanged note regions."
  (let ((first (ekg-note-create :text "Unchanged"))
        (second (ekg-note-create :text "Before")))
    (mapc #'ekg-save-note (list first second))
    (with-temp-buffer
      (ekg--show-notes "Notes" (lambda () (list first second)) nil)
      ;; Establish VUI's incremental render record after the initial mount.
      (ekg-notes-refresh)
      (let ((root ekg-notes--instance)
            (item (car (vui-instance-children ekg-notes--instance)))
            (inhibit-read-only t))
        (put-text-property (point-min) (1+ (point-min)) 'ekg-test-retained t)
        (setf (ekg-note-text second) "After\nMore content")
        (ekg-save-note second)
        (ekg-notes-refresh)
        (should (eq ekg-notes--instance root))
        (should (eq (car (vui-instance-children root)) item))
        (should (get-text-property (point-min) 'ekg-test-retained))
        (should (string-match-p "After\nMore content" (buffer-string)))))))

(ekg-deftest-with-db ekg-test-latest-captured-selects-new-note ()
  "Background refresh retains point; explicitly opening latest shows newest."
  (save-window-excursion
    (delete-other-windows)
    (ekg-capture)
    (insert "First captured note")
    (setf (ekg-note-creation-time ekg-note) 1)
    (ekg-capture-finalize)
    (ekg-show-notes-latest-captured)
    (let ((first (ekg-note-id (ekg-current-note-or-error))))
      (ekg-capture)
      (insert "Second captured note")
      (setf (ekg-note-creation-time ekg-note) 2)
      (let ((second (ekg-note-id ekg-note)))
        (ekg-capture-finalize)
        ;; Saving updates the existing view without changing its selection.
        (should (equal (ekg-notes-visible-ids) (list second first)))
        (should (equal (ekg-note-id (ekg-current-note-or-error)) first))
        (ekg-show-notes-latest-captured)
        ;; An explicit navigation command must bring the newest note into view.
        (should (equal (ekg-note-id (ekg-current-note-or-error)) second))
        (should (= (window-start) (point-min)))
        (should (= (point) (point-min)))))))

(ekg-deftest-with-db ekg-test-notes-kill-refreshes-retained-tree ()
  "Hiding a note keeps VUI's regions valid for later refreshes."
  (let ((first (ekg-note-create :text "First"))
        (second (ekg-note-create :text "Second")))
    (mapc #'ekg-save-note (list first second))
    (with-temp-buffer
      (ekg--show-notes "Notes" (lambda () (list first second)) nil)
      (ekg-notes-refresh)
      (let ((root ekg-notes--instance))
        (ekg-notes--goto-id (ekg-note-id first))
        (ekg-notes-kill)
        (should (equal (ekg-notes-visible-ids) (list (ekg-note-id second))))
        (ekg-notes-refresh)
        (should (eq ekg-notes--instance root))
        (should (equal (ekg-notes-visible-ids)
                       (list (ekg-note-id first) (ekg-note-id second))))))))

(ekg-deftest-with-db ekg-test-notes-fold-preserves-window-start ()
  "Changing a note's state preserves the viewport and action target."
  (let* ((first (ekg-note-create :text "Above\nUnchanged content" :tags '("fold")))
         (target (ekg-note-create :text "Target\nLong body\nMore body"
                                  :tags '("fold"))))
    (ekg-save-note first)
    (ekg-save-note target)
    (save-window-excursion
      (ekg-show-notes-with-tag "fold")
      (ekg-notes--goto-id (ekg-note-id first))
      (set-window-start (selected-window) (point))
      (ekg-notes--goto-id (ekg-note-id target))
      (set-window-point (selected-window) (point))
      (let ((start (window-start))
            (rows (count-screen-lines (window-start) (point))))
        (dotimes (_ 3)
          (ekg-notes-toggle-collapse)
          (should (= (window-start) start))
          (should (= (count-screen-lines (window-start) (point)) rows))
          (should (equal (ekg-note-id (ekg-current-note-or-error))
                         (ekg-note-id target))))))))

(ekg-deftest-with-db ekg-test-notes-fold-preserves-other-window-selection ()
  "Folding preserves independent selections in windows sharing a note list."
  (let ((first (ekg-note-create :text "First\nBody" :tags '("windows")))
        (second (ekg-note-create :text "Second\nBody" :tags '("windows"))))
    (ekg-save-note first)
    (ekg-save-note second)
    (save-window-excursion
      (delete-other-windows)
      (ekg-show-notes-with-tag "windows")
      (let* ((action (selected-window))
             (other (split-window-right))
             (other-pos (text-property-any (point-min) (point-max)
                                            'ekg-note-id (ekg-note-id second))))
        (set-window-point other other-pos)
        (set-window-start other other-pos t)
        (ekg-notes--goto-id (ekg-note-id first))
        (dotimes (_ 3)
          (ekg-notes-toggle-collapse)
          (should (equal (get-text-property (window-point action) 'ekg-note-id)
                         (ekg-note-id first)))
          (should (equal (get-text-property (window-point other) 'ekg-note-id)
                         (ekg-note-id second)))
          (should (equal (get-text-property (window-start other) 'ekg-note-id)
                         (ekg-note-id second))))))))

(ekg-deftest-with-db ekg-test-notes-state-query-hidden-descendants ()
  "State queries report effective visible states and nil for hidden notes."
  (let* ((parent (ekg-note-create :text "Parent" :tags '("states")))
         (child (ekg-note-create :text "Child" :tags '("states")))
         (grandchild (ekg-note-create :text "Grandchild" :tags '("states"))))
    (dolist (note (list parent child grandchild)) (ekg-save-note note))
    (ekg-note-set-parent child (ekg-note-id parent))
    (ekg-note-set-parent grandchild (ekg-note-id child))
    (ekg-save-note child)
    (ekg-save-note grandchild)
    (ekg-show-notes-with-tag "states")
    (ekg-notes--goto-id (ekg-note-id child))
    (ekg-notes-toggle-collapse)
    (should (eq (ekg-notes-display-state (ekg-note-id grandchild)) 'outline))
    (ekg-notes--goto-id (ekg-note-id parent))
    (ekg-notes-toggle-collapse)
    (ekg-notes-toggle-collapse)
    (should-not (ekg-notes-display-state (ekg-note-id grandchild)))
    (should-not (ekg-notes-display-state "missing"))
    (ekg-notes-toggle-collapse)
    (should (eq (ekg-notes-display-state (ekg-note-id grandchild)) 'outline))))

(provide 'ekg-test)
;;; ekg-test.el ends here
