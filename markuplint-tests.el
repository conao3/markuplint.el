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

(require 'cl-lib)
(require 'ert)
(require 'markuplint)

(defconst markuplint-test--json
  "[{\"line\":1,\"col\":5,\"severity\":\"error\",
     \"message\":\"Duplicate attribute\",\"ruleId\":\"no-duplicate-attr\"},
    {\"line\":2,\"col\":1,\"severity\":\"warning\",
     \"message\":\"Deprecated rule\",\"ruleId\":\"rule-deprecation\"}]")

(defun markuplint-test--check (stdout stderr status &optional action start)
  "Run a stub with STDOUT, STDERR and STATUS.
If STATUS is nil, wait for input instead of exiting.
Call ACTION with the process immediately after launching it with START.
START defaults to the shared runner."
  (let* ((workdir (make-temp-file "markuplint-test-" t))
         (file (expand-file-name "-試験 [test].html" workdir))
         (markuplint-executable (expand-file-name "markuplint" workdir))
         (markuplint-arguments '("wrapper-argument"))
         (coding-system-for-write 'utf-8-unix)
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
             "test \"$6\" = \"$PWD/-試験 [[]test[]].html\" || exit 8\n"
             "printf '%s' " (shell-quote-argument stdout) "\n"
             "printf '%s' " (shell-quote-argument stderr) " >&2\n"
             (if status (format "exit %d\n" status) "read input\n")))
          (set-file-modes markuplint-executable #o700)
          (with-current-buffer (find-file-noselect file)
            (unwind-protect
                (let ((deadline (+ (float-time) 5)))
                  (setq process
                        (funcall (or start #'markuplint--start)
                                 (lambda (&rest args) (setq result args))))
                  (should (processp process))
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

(ert-deftest markuplint-test-parse ()
  (should (equal (markuplint--parse markuplint-test--json)
                 '((1 5 error "Duplicate attribute" "no-duplicate-attr")
                   (2 1 warning "Deprecated rule" "rule-deprecation"))))
  (should-not (markuplint--parse " []\n"))
  (dolist (invalid '("{}" "[]\n[]" "[null]" "[42]" "[[]]"
                     "[{\"line\":0,\"col\":1,\"severity\":\"error\",\"message\":\"x\"}]"
                     "[{\"line\":1,\"col\":1,\"severity\":\"fatal\",\"message\":\"x\"}]"))
    (should-error (markuplint--parse invalid))))

(ert-deftest markuplint-test-parse-null-rule ()
  (let ((json-null :custom-null)
        (json-false nil)
        (fixture "[{\"line\":2,\"col\":1,\"severity\":\"info\",
                     \"message\":\"試験 😀\",\"ruleId\":%s}]"))
    (should (equal (markuplint--parse (format fixture "null"))
                   '((2 1 info "試験 😀" nil))))
    (should-error (markuplint--parse (format fixture "false")))))

(ert-deftest markuplint-test-file-argument ()
  (should (equal (markuplint--file-argument "/tmp/-試験 [a]*.html")
                 "/tmp/-試験 [[]a[]][*].html"))
  (should-error (markuplint--file-argument "/tmp/{a,b}.html")
                :type 'user-error)
  (should-error (markuplint--file-argument "/tmp/a\\b.html")
                :type 'user-error))

(ert-deftest markuplint-test-process-success ()
  (should (equal (markuplint-test--check markuplint-test--json "CLI notice" 1)
                 '(((1 5 error "Duplicate attribute" "no-duplicate-attr")
                    (2 1 warning "Deprecated rule" "rule-deprecation"))
                   nil)))
  (should (equal (markuplint-test--check "[]" "" 0) '(nil nil)))
  (should (equal (markuplint-test--check
                  "[{\"line\":1,\"col\":1,\"severity\":\"info\",\"message\":\"試験 😀\"}]"
                  "" 0)
                 '(((1 1 info "試験 😀" nil)) nil))))

(ert-deftest markuplint-test-process-failure ()
  (should (equal (markuplint-test--check "" "設定エラー 😀" 1)
                 '(nil "設定エラー 😀")))
  (should (equal (markuplint-test--check markuplint-test--json "" 2)
                 '(nil "Markuplint exited with status 2")))
  (should (equal (markuplint-test--check "[]" "" 1)
                 '(nil "Markuplint exited with status 1 without violations"))))

(ert-deftest markuplint-test-process-discards-stale-results ()
  (should (equal (markuplint-test--check markuplint-test--json "" 1
                                        (lambda (_) (insert "edit")))
                 '(nil nil)))
  (should (equal (markuplint-test--check
                  markuplint-test--json "" 1
                  (lambda (_)
                    (set-file-times buffer-file-name
                                    (time-subtract (current-time) 60))))
                 '(nil nil))))

(ert-deftest markuplint-test-process-cancellation ()
  (should
   (eq (markuplint-test--check
        "" "" nil
        (lambda (process)
          (let ((output (process-buffer process)))
            (should (process-live-p process))
            (should (buffer-live-p output))
            (markuplint--cancel process)
            (should-not (process-live-p process))
            (should-not (buffer-live-p output)))))
       'pending)))

(ert-deftest markuplint-test-minimum-severity ()
  (let ((markuplint-minimum-severity 'error))
    (should (equal (markuplint-test--check markuplint-test--json "" 1)
                   '(((1 5 error "Duplicate attribute" "no-duplicate-attr"))
                     nil)))
    ;; A real finding that is hidden must not become an execution error.
    (should (equal (markuplint-test--check
                    "[{\"line\":1,\"col\":1,\"severity\":\"warning\",\"message\":\"x\"}]"
                    "" 1)
                   '(nil nil)))
    (should (equal (markuplint-test--check "[]" "Config failed" 2)
                   '(nil "Config failed"))))
  (let ((markuplint-minimum-severity 'warning))
    (should (equal (markuplint--filter-violations
                    '((1 1 info "x" nil) (1 2 warning "y" nil)
                      (1 3 error "z" nil) (1 4 info "w" nil)))
                   '((1 2 warning "y" nil) (1 3 error "z" nil))))))

(ert-deftest markuplint-test-flymake-range ()
  (should (equal (markuplint-test--flymake-range)
                 '(4 5 :error "Duplicate attribute [no-duplicate-attr]"))))

(ert-deftest markuplint-test-column-unit-conversion ()
  (with-temp-buffer
    (insert "\t😀<img>\nlast")
    (should (= (markuplint--column-position 1 2) 2))
    (should (= (markuplint--column-position 1 3) 2))
    (should (= (markuplint--column-position 1 4) 3))
    (should (= (markuplint--column-position 2 100) (point-max)))
    (should (= (markuplint--column-position 9 1) (point-max)))))

(ert-deftest markuplint-test-flymake-recovery ()
  (should (equal (markuplint-test--flymake-recovery)
                 '(t ("Markuplint check failed: CLI failed") nil nil))))

(ert-deftest markuplint-test-flycheck-result-and-location ()
  ;; Flycheck is optional; exercise our adapter at its documented API.
  (cl-letf (((symbol-function 'flycheck-error-new-at) #'list))
    (should (equal (markuplint-test--check
                    markuplint-test--json "" 1 nil
                    (apply-partially #'markuplint--flycheck-start 'html-markuplint))
                   '(finished
                     ((1 4 error "Duplicate attribute" :checker html-markuplint
                         :id "no-duplicate-attr")
                      (2 1 warning "Deprecated rule" :checker html-markuplint
                         :id "rule-deprecation")))))
    (with-temp-buffer
      (insert "first\nlast")
      (narrow-to-region 7 (point-max))
      (should (equal (markuplint--flycheck-diagnostic
                      'html-markuplint '(9 100 warning "x" nil))
                     '(2 5 warning "x" :checker html-markuplint :id nil))))))

(ert-deftest markuplint-test-flycheck-failure ()
  (should (equal (markuplint-test--check
                  "[]" "CLI failed" 2 nil
                  (apply-partially #'markuplint--flycheck-start 'html-markuplint))
                 '(errored "CLI failed"))))

(ert-deftest markuplint-test-flycheck-launch-failure ()
  (let ((file (make-temp-file "markuplint-test-" nil ".html"))
        (result 'pending)
        (buffers (buffer-list)))
    (unwind-protect
        (with-current-buffer (find-file-noselect file)
          (unwind-protect
              ;; Older Emacs releases instead report a missing executable
              ;; asynchronously; inject a synchronous launcher error here.
              (cl-letf (((symbol-function 'make-process)
                         (lambda (&rest _args) (error "Launcher failed"))))
                (should-not (markuplint--flycheck-start
                             'html-markuplint (lambda (&rest args)
                                                (setq result args))))
                (should (equal result '(errored "Launcher failed"))))
            (kill-buffer (current-buffer))))
      (delete-file file))
    (dolist (buffer (cl-set-difference (buffer-list) buffers))
      (should-not (string-prefix-p " *markuplint " (buffer-name buffer))))))

(ert-deftest markuplint-test-skip-nonregular-files ()
  (let ((directory (make-temp-file "markuplint-test-" t)))
    (unwind-protect
        (with-temp-buffer
          (setq buffer-file-name directory)
          (should-not (markuplint--start #'ignore)))
      (delete-directory directory))))

(provide 'markuplint-tests)

;;; markuplint-tests.el ends here
