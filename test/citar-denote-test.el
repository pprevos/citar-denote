;;; citar-denote-test.el --- Unit tests for citar-denote.el -*- lexical-binding: t -*-

;; Copyright (C) 2022-2026 Peter Prevos

;; Author: Peter Prevos <peter@prevos.net>
;; Maintainer: Peter Prevos <peter@prevos.net>
;; Homepage: https://github.com/pprevos/citar-denote

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; ERT unit test suite for citar-denote.el covering both interactive
;; commands and auxiliary functions.
;;
;; Run tests in batch mode:
;;   emacs -Q --batch -L . -L test -l test/citar-denote-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'citar-denote)

;;; Test Fixtures and Helpers

(defmacro citar-denote-test-with-temp-env (&rest body)
  "Execute BODY in an isolated environment with temporary notes and bibliography."
  (declare (indent 0) (debug t))
  `(let* ((temp-dir (make-temp-file "citar-denote-test-" t))
          (bib-file (expand-file-name "test.bib" temp-dir))
          (denote-dir (file-name-as-directory (expand-file-name "notes" temp-dir)))
          (denote-directory denote-dir)
          (citar-denote-keyword "bib")
          (citar-denote-file-type 'org)
          (citar-denote-subdir nil)
          (citar-denote-signature nil)
          (citar-denote-template nil)
          (citar-denote-title-format "title")
          (citar-denote-title-format-authors 1)
          (citar-denote-title-format-andstr "and")
          (citar-denote-use-bib-keywords nil)
          (citar-denote-cite-includes-reference nil)
          (citar-denote-open-attachment nil)
          (citar-bibliography (list bib-file))
          (denote-known-keywords nil)
          (denote-infer-keywords nil)
          (denote-rename-confirmations nil))
     (make-directory denote-dir t)
     (with-temp-file bib-file
       (insert "@article{smith2020,\n"
               "  author = {Smith, John and Doe, Jane},\n"
               "  title = {A Study on Everything},\n"
               "  year = {2020},\n"
               "  journal = {Journal of Testing},\n"
               "  keywords = {science, testing},\n"
               "  doi = {10.1000/182},\n"
               "  url = {https://example.com/smith2020},\n"
               "  file = {/tmp/smith2020.pdf}\n"
               "}\n\n"
               "@book{jones2021,\n"
               "  editor = {Jones, Bob},\n"
               "  title = {The Big Handbook},\n"
               "  year = {2021},\n"
               "  publisher = {Academic Press}\n"
               "}\n\n"
               "@misc{unused2022,\n"
               "  author = {Unused, Arthur},\n"
               "  title = {Unused Reference},\n"
               "  year = {2022}\n"
               "}\n"))
     (when (fboundp 'citar-cache--clear)
       (citar-cache--clear))
     (setq citar--entries nil)
     (unwind-protect
         (progn ,@body)
       (dolist (buf (buffer-list))
         (when-let* ((file (buffer-file-name buf)))
           (when (string-prefix-p temp-dir file)
             (with-current-buffer buf
               (set-buffer-modified-p nil))
             (kill-buffer buf))))
       (delete-directory temp-dir t))))

(defun citar-denote-test--create-test-note (title keywords content &optional file-type)
  "Create and save a Denote note in `denote-directory'.
Set note TITLE, KEYWORDS, and CONTENT, optionally using FILE-TYPE."
  (let* ((ft (or file-type 'org))
         (file (denote title keywords ft))
         (buf (find-file-noselect file)))
    (with-current-buffer buf
      (goto-char (point-max))
      (insert content)
      (save-buffer))
    file))

;;; Minor Mode Tests

(ert-deftest citar-denote-test-minor-mode ()
  "Test enabling and disabling `citar-denote-mode'."
  (let ((initial-mode citar-denote-mode)
        (target-orig (if citar-denote-mode
                         citar-denote--orig-source
                       citar-notes-source)))
    (unwind-protect
        (progn
          (citar-denote-mode 1)
          (should (eq citar-notes-source 'citar-denote))
          (should (assoc 'citar-denote citar-notes-sources))
          (citar-denote-mode -1)
          (should (eq citar-notes-source target-orig))
          (should-not (assoc 'citar-denote citar-notes-sources)))
      (if initial-mode
          (citar-denote-mode 1)
        (citar-denote-mode -1)))))

;;; Configuration & Auxiliary Function Tests

(ert-deftest citar-denote-test-reference-format-and-regex ()
  "Test `citar-denote--reference-format' and `citar-denote--reference-regex'."
  (should (equal (citar-denote--reference-format 'org) "#+reference:  %s\n"))
  (should (equal (citar-denote--reference-format 'markdown-yaml) "reference:  %s\n"))
  (should (equal (citar-denote--reference-format 'markdown-toml) "reference  = %s\n"))
  (should (equal (citar-denote--reference-format 'text) "reference:  %s\n"))
  (should (equal (citar-denote--reference-format nil) "#+reference:  %s\n"))

  (should (string-match-p (citar-denote--reference-regex 'org) "#+reference: key1"))
  (should (string-match-p (citar-denote--reference-regex 'markdown-yaml) "reference: key1"))
  (should (string-match-p (citar-denote--reference-regex 'markdown-toml) "reference  = key1"))
  (should (string-match-p (citar-denote--reference-regex 'text) "reference: key1")))

(ert-deftest citar-denote-test-format-author-editor ()
  "Test author and editor formatting in `citar-denote--format-author-editor'."
  (citar-denote-test-with-temp-env
    (let ((citar-denote-title-format-authors 1)
          (citar-denote-title-format-andstr "and"))
      (should (equal (citar-denote--format-author-editor "smith2020")
                     "Smith et al."))
      (setq citar-denote-title-format-authors 2)
      (should (equal (citar-denote--format-author-editor "smith2020")
                     "Smith and Doe"))
      ;; Falls back to editor when author is missing
      (should (equal (citar-denote--format-author-editor "jones2021")
                     "Jones")))))

(ert-deftest citar-denote-test-generate-title ()
  "Test title generation for various `citar-denote-title-format' options."
  (citar-denote-test-with-temp-env
    (let ((citar-denote-title-format "title"))
      (should (equal (citar-denote--generate-title "smith2020")
                     "A Study on Everything")))

    (let ((citar-denote-title-format "author-year")
          (citar-denote-title-format-authors 1))
      (should (equal (citar-denote--generate-title "smith2020")
                     "Smith et al. (2020)")))

    (let ((citar-denote-title-format "author-year-title")
          (citar-denote-title-format-authors 1))
      (should (equal (citar-denote--generate-title "smith2020")
                     "Smith et al. (2020) A Study on Everything")))

    (let ((citar-denote-title-format nil))
      (should (equal (citar-denote--generate-title "smith2020")
                     "smith2020")))))

(ert-deftest citar-denote-test-extract-keywords ()
  "Test `citar-denote--extract-keywords'."
  (citar-denote-test-with-temp-env
    (should (equal (citar-denote--extract-keywords "smith2020")
                   '("science" "testing")))
    (should (null (citar-denote--extract-keywords "jones2021")))))

(ert-deftest citar-denote-test-keywords-prompt ()
  "Test `citar-denote--keywords-prompt'."
  (citar-denote-test-with-temp-env
    ;; When citar-denote-use-bib-keywords is t
    (let ((citar-denote-use-bib-keywords t))
      (should (equal (citar-denote--keywords-prompt "smith2020")
                     '("science" "testing" "bib"))))
    ;; When citar-denote-use-bib-keywords is nil
    (let ((citar-denote-use-bib-keywords nil))
      (cl-letf (((symbol-function 'completing-read-multiple)
                 (lambda (&rest _) '("custom" "tag"))))
        (should (equal (citar-denote--keywords-prompt "smith2020")
                       '("custom" "tag" "bib")))))))

(ert-deftest citar-denote-test-citation-extraction ()
  "Test citation parsing helpers."
  (let ((line "Here is a citation [cite:@smith2020;@jones2021] and [cite/t:@unused2022]."))
    (let ((blocks (citar-denote--extract-citations-blocks line)))
      (should (= (length blocks) 2))
      (should (member "[cite:@smith2020;@jones2021]" blocks))
      (should (member "[cite/t:@unused2022]" blocks))
      (let ((multi-block (cl-find-if (lambda (b) (string-match-p "smith2020" b)) blocks))
            (single-block (cl-find-if (lambda (b) (string-match-p "unused2022" b)) blocks)))
        (should (equal (citar-denote--extract-citation-keys multi-block)
                       '("smith2020" "jones2021")))
        (should (equal (citar-denote--extract-citation-keys single-block)
                       '("unused2022")))))))

(ert-deftest citar-denote-test-template-macro-expansion ()
  "Test expanding citation macros in `citar-denote--expand-citation-macros'."
  (citar-denote-test-with-temp-env
    (with-temp-buffer
      (insert "Title: %^{title}\n"
              "Author: %^{author-or-editor}\n"
              "DOI/URL: %^{doi-url}\n"
              "File: %^{file}\n"
              "Journal: %^{journal}\n")
      (citar-denote--expand-citation-macros "smith2020")
      (goto-char (point-min))
      (should (search-forward "Title: A Study on Everything" nil t))
      (goto-char (point-min))
      (should (search-forward "Author: Smith et al." nil t))
      (goto-char (point-min))
      (should (search-forward "DOI/URL: doi:10.1000/182" nil t))
      (goto-char (point-min))
      (should (search-forward "File: /tmp/smith2020.pdf" nil t))
      (goto-char (point-min))
      (should (search-forward "Journal: Journal of Testing" nil t)))))

(ert-deftest citar-denote-test-references-retrieve-and-add ()
  "Test reading and modifying references in note front matter."
  (citar-denote-test-with-temp-env
    (let ((note (citar-denote-test--create-test-note
                 "Reference Note" '("bib")
                 "#+reference:  smith2020; jones2021 \n\nNote text.")))
      ;; Retrieve references with whitespace trimmed
      (should (equal (citar-denote--retrieve-references note)
                     '("smith2020" "jones2021")))
      ;; Add another reference to existing buffer
      (with-current-buffer (find-file-noselect note)
        (citar-denote--add-reference '("unused2022"))
        (save-buffer))
      (should (equal (citar-denote--retrieve-references note)
                     '("smith2020" "jones2021" "unused2022"))))))

(ert-deftest citar-denote-test-get-notes ()
  "Test `citar-denote--get-notes'."
  (citar-denote-test-with-temp-env
    (citar-denote-test--create-test-note
     "Note Smith" '("bib") "#+reference:  smith2020\n\nContent.")
    (citar-denote-test--create-test-note
     "Note Jones" '("bib") "#+reference:  jones2021\n\nContent.")
    (citar-denote-test--create-test-note
     "Regular Note" '("other") "No reference here.")

    (let ((all-notes (citar-denote--get-notes)))
      (should (= (hash-table-count all-notes) 2))
      (should (= (length (gethash "smith2020" all-notes)) 1))
      (should (= (length (gethash "jones2021" all-notes)) 1)))

    (let ((filtered (citar-denote--get-notes '("smith2020"))))
      (should (= (length (gethash "smith2020" filtered)) 1))
      (should-not (gethash "jones2021" filtered)))))

(ert-deftest citar-denote-test-retrieve-cite-files ()
  "Test `citar-denote--retrieve-cite-files'."
  (citar-denote-test-with-temp-env
    (let ((citing-file (citar-denote-test--create-test-note
                        "Citing Note" '("project")
                        "Mentioning [cite:@smith2020] in text.")))
      (let ((files (citar-denote--retrieve-cite-files "smith2020")))
        (should (= (length files) 1))
        (should (equal (car files) citing-file))))))

(ert-deftest citar-denote-test-extract-local-bibliographies ()
  "Test `citar-denote--extract-local-bibliographies'."
  (citar-denote-test-with-temp-env
    (citar-denote-test--create-test-note
     "Local Bib Note" '("bib")
     "#+reference: smith2020\n#+BIBLIOGRAPHY: local1.bib; local2.bib\n")
    (let ((local-bibs (citar-denote--extract-local-bibliographies)))
      (should (member "local1.bib" local-bibs))
      (should (member "local2.bib" local-bibs)))))

;;; Interactive Command Tests

(ert-deftest citar-denote-test-open-note ()
  "Test command `citar-denote-open-note'."
  (citar-denote-test-with-temp-env
    (let ((note (citar-denote-test--create-test-note
                 "Smith Note" '("bib") "#+reference:  smith2020\n")))
      (cl-letf (((symbol-function 'citar-select-refs) (lambda (&rest _) '("smith2020")))
                ((symbol-function 'citar--select-resource) (lambda (&rest _) (cons 'file note))))
        (citar-denote-open-note)
        (should (equal (buffer-file-name) note))))))

(ert-deftest citar-denote-test-find-citation ()
  "Test command `citar-denote-find-citation'."
  (citar-denote-test-with-temp-env
    (let ((note (citar-denote-test--create-test-note
                 "Paper citing Smith" '("draft")
                 "Introduction paragraph.\n\nHere we cite [cite:@smith2020] extensively.\n")))
      (citar-denote-find-citation "smith2020")
      (should (equal (buffer-file-name) note))
      (should (looking-back "smith2020" nil)))))

(ert-deftest citar-denote-test-find-citation-user-error ()
  "Test `citar-denote-find-citation' signals user-error when no citations exist."
  (citar-denote-test-with-temp-env
    ;; Note exists in denote-directory, but contains no citations
    (citar-denote-test--create-test-note
     "Empty Note" '("draft") "No citations in this file.\n")
    (should-error
     (call-interactively #'citar-denote-find-citation)
     :type 'user-error)))

(ert-deftest citar-denote-test-dwim ()
  "Test command `citar-denote-dwim'."
  (citar-denote-test-with-temp-env
    (let ((note (citar-denote-test--create-test-note
                 "Smith Note" '("bib") "#+reference:  smith2020\n"))
          (opened-key nil))
      (with-current-buffer (find-file-noselect note)
        (cl-letf (((symbol-function 'citar-open) (lambda (keys) (setq opened-key (car keys)))))
          (citar-denote-dwim)
          (should (equal opened-key "smith2020")))))))

(ert-deftest citar-denote-test-dwim-non-denote-buffer ()
  "Test `citar-denote-dwim' in non-Denote buffer."
  (with-temp-buffer
    (let ((msg-log nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (push (apply #'format fmt args) msg-log))))
        (citar-denote-dwim)
        (should (member "Buffer is not a Denote file" msg-log))))))

(ert-deftest citar-denote-test-open-reference-entry ()
  "Test command `citar-denote-open-reference-entry'."
  (citar-denote-test-with-temp-env
    (let ((note (citar-denote-test--create-test-note
                 "Smith Note" '("bib") "#+reference:  smith2020\n"))
          (opened-entry nil))
      (with-current-buffer (find-file-noselect note)
        (cl-letf (((symbol-function 'citar-open-entry)
                   (lambda (key) (setq opened-entry key))))
          (citar-denote-open-reference-entry)
          (should (equal opened-entry "smith2020")))))))

(ert-deftest citar-denote-test-add-and-remove-reference ()
  "Test commands `citar-denote-add-reference' and `citar-denote-remove-reference'."
  (citar-denote-test-with-temp-env
    (let ((note (citar-denote-test--create-test-note
                 "Plain Note" '("writing") "Some thoughts.")))
      ;; 1. Add reference to a non-bibliographic note
      (with-current-buffer (find-file-noselect note)
        (cl-letf (((symbol-function 'citar-select-refs)
                   (lambda (&rest _) '("smith2020"))))
          (citar-denote-add-reference)
          (should (equal (citar-denote--retrieve-references (buffer-file-name))
                         '("smith2020")))
          ;; Verify "bib" keyword was added to tags
          (should (member "bib" (denote-extract-keywords-from-path (buffer-file-name))))))

      ;; 2. Add second reference
      (let ((current-file (car (denote-directory-files))))
        (with-current-buffer (find-file-noselect current-file)
          (cl-letf (((symbol-function 'citar-select-refs)
                     (lambda (&rest _) '("jones2021"))))
            (citar-denote-add-reference)
            (should (equal (citar-denote--retrieve-references (buffer-file-name))
                           '("smith2020" "jones2021"))))))

      ;; 3. Remove one reference
      (let ((current-file (car (denote-directory-files))))
        (with-current-buffer (find-file-noselect current-file)
          (cl-letf (((symbol-function 'citar-select-ref)
                     (lambda (&rest _) "smith2020")))
            (citar-denote-remove-reference)
            (should (equal (citar-denote--retrieve-references (buffer-file-name))
                           '("jones2021")))
            ;; "bib" tag is still present because one reference remains
            (should (member "bib" (denote-extract-keywords-from-path (buffer-file-name)))))))

      ;; 4. Remove the last reference -> removes "bib" tag
      (let ((current-file (car (denote-directory-files))))
        (with-current-buffer (find-file-noselect current-file)
          (citar-denote-remove-reference)
          (should-not (citar-denote--retrieve-references (buffer-file-name)))
          (should-not (member "bib" (denote-extract-keywords-from-path (buffer-file-name)))))))))

(ert-deftest citar-denote-test-find-reference ()
  "Test command `citar-denote-find-reference'."
  (citar-denote-test-with-temp-env
    (let ((note-a (citar-denote-test--create-test-note
                   "Note A" '("bib") "#+reference:  smith2020\n"))
          (note-b (citar-denote-test--create-test-note
                   "Note B" '("research")
                   "Citing previous work [cite:@smith2020] here.\n")))
      (with-current-buffer (find-file-noselect note-a)
        (cl-letf (((symbol-function 'denote-select-from-files-prompt)
                   (lambda (files &rest _) (car files))))
          (citar-denote-find-reference)
          (should (equal (buffer-file-name) note-b))
          (should (looking-back "smith2020" nil)))))))

(ert-deftest citar-denote-test-link-reference ()
  "Test command `citar-denote-link-reference'."
  (citar-denote-test-with-temp-env
    (citar-denote-test--create-test-note
     "Target Note" '("bib") "#+reference:  smith2020\n")
    (let ((source-note (citar-denote-test--create-test-note
                        "Source Note" '("general") "Notes:\n")))
      (with-current-buffer (find-file-noselect source-note)
        (cl-letf (((symbol-function 'citar-select-refs) (lambda (&rest _) '("smith2020")))
                  ((symbol-function 'read-string) (lambda (_prompt default) default)))
          (citar-denote-link-reference)
          (save-buffer)
          (goto-char (point-min))
          (should (search-forward "Target Note" nil t)))))))

(ert-deftest citar-denote-test-nocite-and-cite-nocite ()
  "Test commands `citar-denote-nocite' and `citar-denote-cite-nocite'."
  (citar-denote-test-with-temp-env
    ;; Reference smith2020, so jones2021 and unused2022 are nocite
    (citar-denote-test--create-test-note
     "Smith Note" '("bib") "#+reference:  smith2020\n")

    ;; 1. citar-denote-nocite opens unused entries
    (let ((opened-keys nil))
      (cl-letf (((symbol-function 'citar-select-refs) (lambda (&rest _) '("unused2022")))
                ((symbol-function 'citar-open) (lambda (keys) (setq opened-keys keys))))
        (citar-denote-nocite)
        (should (equal opened-keys '("unused2022")))))

    ;; 2. citar-denote-cite-nocite inserts citation
    (let ((active-note (citar-denote-test--create-test-note
                        "Draft Note" '("draft") "Draft text.\n"))
          (inserted-keys nil))
      (with-current-buffer (find-file-noselect active-note)
        (cl-letf (((symbol-function 'citar-select-refs) (lambda (&rest _) '("jones2021")))
                  ((symbol-function 'citar-insert-citation) (lambda (keys) (setq inserted-keys keys))))
          (citar-denote-cite-nocite)
          (should (equal inserted-keys '("jones2021"))))))))

(ert-deftest citar-denote-test-nobib ()
  "Test command `citar-denote-nobib'."
  (citar-denote-test-with-temp-env
    ;; Create notes referencing and citing dead keys
    (citar-denote-test--create-test-note
     "Dead Reference" '("bib") "#+reference: deadkey2099\n")
    (citar-denote-test--create-test-note
     "Dead Citation" '("misc") "See [cite:@anotherdead2099].\n")

    (let ((msg nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (setq msg (apply #'format fmt args)))))
        (citar-denote-nobib)
        (should (string-match-p "2 citations not in bibliography" msg))
        (should (string-match-p "deadkey2099" msg))
        (should (string-match-p "anotherdead2099" msg))))))

(ert-deftest citar-denote-test-check-keywords ()
  "Test command `citar-denote-check-keywords' adds and removes `citar-denote-keyword'."
  (citar-denote-test-with-temp-env
    ;; Note 1: has "bib" tag, but NO reference line
    (citar-denote-test--create-test-note
     "False Bib Note" '("bib" "misc") "No references here.\n")
    ;; Note 2: has reference line, but MISSING "bib" tag
    (citar-denote-test--create-test-note
     "Missing Bib Tag" '("study") "#+reference: smith2020\n\nContent.\n")
    (citar-denote-check-keywords)
    ;; Note 1 should have had "bib" removed
    (let ((files (denote-directory-files)))
        (let ((n1 (cl-find-if (lambda (f) (string-match-p "false-bib-note" f)) files))
              (n2 (cl-find-if (lambda (f) (string-match-p "missing-bib-tag" f)) files)))
          (should n1)
          (should-not (member "bib" (denote-extract-keywords-from-path n1)))
          (should n2)
          (should (member "bib" (denote-extract-keywords-from-path n2)))))))

(ert-deftest citar-denote-test-create-silo-note ()
  "Test `citar-denote-create-silo-note'."
  (let ((silo-bound nil))
    (cl-letf (((symbol-function 'citar-create-note)
               (lambda () (interactive) (setq silo-bound denote-directory))))
      (citar-denote-create-silo-note "/tmp/test-silo")
      (should (equal silo-bound "/tmp/test-silo")))))

(provide 'citar-denote-test)
;;; citar-denote-test.el ends here
