;;; markuplint-tests.el --- Test definitions for markuplint  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; URL: https://github.com/conao3/markuplint.el

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Test definitions for `markuplint'.


;;; Code:

(require 'cort)
(require 'markuplint)

(defconst markuplint-test--json
  "[{\"line\":1,\"col\":5,\"severity\":\"error\",
     \"message\":\"Duplicate attribute\",\"ruleId\":\"no-duplicate-attr\"},
    {\"line\":2,\"col\":1,\"severity\":\"warning\",
     \"message\":\"Deprecated rule\",\"ruleId\":\"rule-deprecation\"}]")

(defun markuplint-test--check (stdout stderr status &optional action)
  "Run a stub with STDOUT, STDERR, STATUS and optional ACTION."
  (let* ((workdir (make-temp-file "markuplint-test-" t))
         (file (expand-file-name "-demo [test].html" workdir))
         (markuplint-executable (expand-file-name "markuplint" workdir))
         (markuplint-arguments '("wrapper-argument"))
         (process nil)
         (result 'pending))
    (unwind-protect
        (progn
          (with-temp-file file (insert "\t😀<img src=\"a\" src=\"b\">\n<p>Hi</p>\n"))
          (with-temp-file markuplint-executable
            (insert
             "#!/bin/sh\n"
             "test \"$1\" = wrapper-argument && test \"$2\" = --format && "
             "test \"$3\" = JSON && test \"$4\" = --no-color && "
             "test \"$5\" = --problem-only && "
             "test \"$6\" = \"$PWD/-demo [[]test[]].html\" || exit 8\n"
             "printf '%s' " (shell-quote-argument stdout) "\n"
             "printf '%s' " (shell-quote-argument stderr) " >&2\n"
             (format "exit %d\n" status)))
          (set-file-modes markuplint-executable #o700)
          (with-current-buffer (find-file-noselect file)
            (unwind-protect
                (let ((deadline (+ (float-time) 5)))
                  (setq process
                        (markuplint--start
                         (lambda (violations failure)
                           (setq result (list violations failure)))))
                  (when action (funcall action process))
                  (while (and (eq result 'pending)
                              (not (process-get process 'markuplint-cancelled))
                              (< (float-time) deadline))
                    (accept-process-output nil 0.05))
                  result)
              (set-buffer-modified-p nil)
              (kill-buffer (current-buffer)))))
      (markuplint--cancel process)
      (delete-directory workdir t))))

(defun markuplint-test--flymake-range ()
  "Return the diagnostic positions and text for a tab and emoji."
  (with-temp-buffer
    (insert "\t😀<img>\n")
    (narrow-to-region 4 (point-max))
    (let ((diagnostic
           (markuplint--flymake-diagnostic
            '(1 5 error "Duplicate attribute" "no-duplicate-attr"))))
      (list (flymake--diag-beg diagnostic)
            (flymake--diag-end diagnostic)
            (flymake-diagnostic-type diagnostic)
            (string-trim (flymake-diagnostic-text diagnostic))))))

(defun markuplint-test--flymake-messages ()
  "Run Flymake normally and return the diagnostic messages."
  (flymake-start)
  (let ((deadline (+ (float-time) 5)))
    (while (and markuplint--flymake-process (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (when markuplint--flymake-process
      (error "Timed out waiting for Markuplint")))
  (mapcar (lambda (diagnostic)
            (string-trim (flymake-diagnostic-text diagnostic)))
          (flymake-diagnostics)))

(defun markuplint-test--flymake-recovery ()
  "Check recovery from launch and CLI failures in one Flymake session."
  (let* ((workdir (make-temp-file "markuplint-test-" t))
         (file (expand-file-name "demo.html" workdir))
         (markuplint-executable (expand-file-name "markuplint" workdir)))
    (unwind-protect
        (progn
          (with-temp-file file (insert "<main>Demo</main>\n"))
          (with-current-buffer (find-file-noselect file)
            (unwind-protect
                (progn
                  (setq-local trusted-content (list (abbreviate-file-name file)))
                  (setq-local flymake-diagnostic-functions '(markuplint-flymake))
                  (flymake-mode 1)
                  (let ((launch-failure (car (markuplint-test--flymake-messages))))
                    (with-temp-file markuplint-executable
                      (insert "#!/bin/sh\nprintf 'CLI failed' >&2\nexit 2\n"))
                    (set-file-modes markuplint-executable #o700)
                    (let ((cli-failure (markuplint-test--flymake-messages)))
                      (with-temp-file markuplint-executable
                        (insert "#!/bin/sh\nprintf '[]'\n"))
                      (list (and launch-failure
                                 (string-prefix-p "Markuplint check failed: "
                                                  launch-failure))
                            cli-failure
                            (markuplint-test--flymake-messages)
                            (flymake-disabled-backends)))))
              (markuplint--flymake-stop)
              (kill-buffer (current-buffer)))))
      (delete-directory workdir t))))

(cort-deftest markuplint-test-parse
  '((:equal (markuplint--parse markuplint-test--json)
            '((1 5 error "Duplicate attribute" "no-duplicate-attr")
              (2 1 warning "Deprecated rule" "rule-deprecation")))
    (:equal (markuplint--parse " []\n") nil)
    (:equal (condition-case nil (markuplint--parse "{}") (error 'invalid))
            'invalid)
    (:equal (condition-case nil (markuplint--parse "[]\n[]") (error 'invalid))
            'invalid)))

(cort-deftest markuplint-test-file-argument
  '((:equal (condition-case nil
                (markuplint--file-argument "/tmp/{a,b}.html")
              (user-error 'unrepresentable))
            'unrepresentable)))

(cort-deftest markuplint-test-process
  '((:equal (markuplint-test--check markuplint-test--json "CLI notice" 1)
            '(((1 5 error "Duplicate attribute" "no-duplicate-attr")
               (2 1 warning "Deprecated rule" "rule-deprecation")) nil))
    (:equal (markuplint-test--check "[]" "" 0) '(nil nil))
    (:equal (markuplint-test--check "" "Invalid configuration" 1)
            '(nil "Invalid configuration"))
    (:equal (markuplint-test--check "[]" "" 1)
            '(nil "Markuplint exited with status 1 without violations"))
    (:equal (markuplint-test--check markuplint-test--json "" 1
                                   (lambda (_) (insert "edit")))
            '(nil nil))
    (:equal (markuplint-test--check markuplint-test--json "" 1
                                   #'markuplint--cancel)
            'pending)))

(cort-deftest markuplint-test-flymake-range
  '((:equal (markuplint-test--flymake-range)
            '(4 5 :error "Duplicate attribute [no-duplicate-attr]"))))

(cort-deftest markuplint-test-flymake-recovery
  '((:equal (markuplint-test--flymake-recovery)
            '(t ("Markuplint check failed: CLI failed") nil nil))))

;;; markuplint-tests.el ends here
