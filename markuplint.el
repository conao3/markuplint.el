;;; markuplint.el --- Frontend for markuplint  -*- lexical-binding: t; -*-

;; Copyright (C) 2020  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Version: 0.0.1
;; Keywords: convenience
;; Package-Requires: ((emacs "26.1"))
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

;; Check saved markup with the Markuplint CLI.  Add
;; `markuplint-flymake-setup' to a major mode hook, or register the
;; optional Flycheck checker with `markuplint-flycheck-setup'.


;;; Code:

(require 'flymake)
(require 'json)
(require 'seq)
(require 'subr-x)

(declare-function flycheck-define-generic-checker "ext:flycheck"
                  (symbol docstring &rest properties))
(declare-function flycheck-error-new-at "ext:flycheck"
                  (line column &optional level message &rest properties))
(defvar flycheck-checkers)

(defgroup markuplint nil
  "Frontend for markuplint."
  :group 'convenience
  :link '(url-link :tag "Github" "https://github.com/conao3/markuplint.el"))

(defcustom markuplint-executable "markuplint"
  "Program to use to run Markuplint."
  :type 'string)

(defcustom markuplint-arguments nil
  "Arguments to place before the Markuplint output flags and filename.
For example, use the list (\"--no\" \"--\" \"markuplint\") with npx
to run an already installed project copy."
  :type '(repeat string))

(defcustom markuplint-minimum-severity 'info
  "Lowest severity of violations to display in Flymake and Flycheck.
This does not hide failures to run Markuplint."
  :type '(choice (const :tag "Info and above" info)
                 (const :tag "Warning and above" warning)
                 (const :tag "Errors only" error))
  :safe (lambda (value) (memq value '(info warning error))))

(defun markuplint--severity-rank (severity)
  "Return the numeric rank of SEVERITY."
  (pcase severity
    ('error 2)
    ('warning 1)
    (_ 0)))

(defun markuplint--filter-violations (violations)
  "Keep VIOLATIONS at or above `markuplint-minimum-severity'."
  (let ((minimum (markuplint--severity-rank markuplint-minimum-severity)))
    (seq-filter (lambda (violation)
                  (>= (markuplint--severity-rank (nth 2 violation)) minimum))
                violations)))

(defvar-local markuplint--flymake-process nil
  "Current Markuplint process for the Flymake backend.")

(defun markuplint--file-argument (file)
  "Escape glob metacharacters in FILE for the Markuplint CLI."
  (when (string-match-p "[{}\\\\]" file)
    (user-error "Markuplint cannot pass this filename literally: %s" file))
  (replace-regexp-in-string
   "[][?*()!+@]" (lambda (character) (concat "[" character "]"))
   file t t))

(defun markuplint--parse (output)
  "Parse Markuplint JSON OUTPUT into a list of violations."
  (with-temp-buffer
    (insert output)
    (goto-char (point-min))
    (let* ((json-array-type 'vector)
           (json-object-type 'alist)
           (json-key-type 'symbol)
           (json-null nil)
           (json-false :false)
           (violations (json-read)))
      (skip-chars-forward " \t\r\n")
      (unless (and (eobp) (vectorp violations))
        (error "Expected a Markuplint JSON array"))
      (mapcar
       (lambda (item)
         (unless (consp item)
           (error "Expected a Markuplint violation object"))
         (let ((line (alist-get 'line item))
               (column (alist-get 'col item))
               (severity (alist-get 'severity item))
               (message (alist-get 'message item))
               (rule (alist-get 'ruleId item)))
           (unless (and (integerp line) (> line 0)
                        (integerp column) (> column 0)
                        (member severity '("error" "warning" "info"))
                        (stringp message)
                        (or (null rule) (stringp rule)))
             (error "Invalid Markuplint violation: %S" item))
           (list line column
                 (cond ((equal severity "error") 'error)
                       ((equal severity "warning") 'warning)
                       (t 'info))
                 message rule)))
       violations))))

(defun markuplint--process-result (process output stderr)
  "Read PROCESS results from OUTPUT and STDERR buffers."
  (let ((stderr-process (get-buffer-process stderr)))
    (when stderr-process
      (while (accept-process-output stderr-process 0 nil 1))))
  (let ((status (process-exit-status process))
        (details (with-current-buffer stderr (string-trim (buffer-string)))))
    (condition-case err
        (progn
          (unless (eq (process-status process) 'exit)
            (error "Markuplint did not exit normally (status %s)" status))
          (unless (memq status '(0 1))
            (error "Markuplint exited with status %s" status))
          (let ((violations (markuplint--parse
                             (with-current-buffer output (buffer-string)))))
            (when (and (= status 1) (null violations))
              (error "Markuplint exited with status 1 without violations"))
            violations))
      (error (error "%s" (if (equal details "")
                            (error-message-string err)
                          details))))))

(defun markuplint--local-file-p ()
  "Return non-nil when the current buffer visits a local file."
  (and buffer-file-name (not (file-remote-p buffer-file-name))))

(defun markuplint--saved-p ()
  "Return non-nil when the current buffer matches a saved local file."
  (and (markuplint--local-file-p)
       (not (buffer-modified-p))
       (file-regular-p buffer-file-name)
       (file-readable-p buffer-file-name)
       (verify-visited-file-modtime (current-buffer))))

(defun markuplint--start (callback)
  "Start Markuplint for the current buffer and return its process.
Call CALLBACK with violations and an optional error message."
  (when (markuplint--saved-p)
    (let* ((source (current-buffer))
           (visited-file buffer-file-name)
           (file (expand-file-name visited-file))
           (file-argument (markuplint--file-argument file))
           (tick (buffer-chars-modified-tick))
           (default-directory (file-name-directory file))
           (output (generate-new-buffer " *markuplint stdout*"))
           (stderr (generate-new-buffer " *markuplint stderr*")))
      (condition-case err
          (make-process
           :name "markuplint" :buffer output
           :stderr (make-pipe-process :name "markuplint stderr" :buffer stderr
                                      :noquery t :coding 'utf-8-unix
                                      :sentinel #'ignore)
           :connection-type 'pipe :noquery t :coding 'utf-8-unix
           :command (append (list markuplint-executable) markuplint-arguments
                            (list "--format" "JSON" "--no-color" "--problem-only"
                                  file-argument))
           :sentinel
           (lambda (process _event)
             (when (memq (process-status process) '(exit signal failed))
               (unwind-protect
                   (when (and (not (process-get process 'markuplint-cancelled))
                              (buffer-live-p source))
                     (with-current-buffer source
                       (if (and (equal buffer-file-name visited-file)
                                (= tick (buffer-chars-modified-tick))
                                (markuplint--saved-p))
                           (let (violations failure)
                             (condition-case result-error
                                 (setq violations
                                       (markuplint--filter-violations
                                        (markuplint--process-result
                                         process output stderr)))
                               (error
                                (setq failure (error-message-string result-error))))
                             (funcall callback violations failure))
                         (funcall callback nil nil))))
                 (kill-buffer output)
                 (kill-buffer stderr)))))
        (error
         (kill-buffer output)
         (kill-buffer stderr)
         (signal (car err) (cdr err)))))))

(defun markuplint--cancel (process)
  "Stop PROCESS and suppress its callback."
  (when (processp process)
    (process-put process 'markuplint-cancelled t)
    (when (process-live-p process)
      (delete-process process))))

(defun markuplint--column-position (line column)
  "Return the position at Markuplint's one-based LINE and COLUMN.
COLUMN counts UTF-16 code units, including one unit per tab.
Clamp past the end of a line or buffer and do not split surrogate pairs."
  (save-excursion
    (goto-char (point-min))
    (forward-line (1- line))
    (let* ((start (point))
           (end (line-end-position))
           (remaining (1- column))
           (target (+ start (min remaining (- end start)))))
      ;; Each BMP character occupies exactly one UTF-16 unit.
      (skip-chars-forward "\000-\uffff" target)
      (unless (= (point) target)
        (goto-char start)
        (while (and (> remaining 0) (< (point) end))
          (setq remaining (- remaining (if (> (char-after) #xffff) 2 1)))
          (when (>= remaining 0)
            (forward-char 1)))))
    (point)))

(defun markuplint--flymake-diagnostic (violation)
  "Convert VIOLATION to a Flymake diagnostic in the current buffer."
  (pcase-let ((`(,line ,column ,severity ,message ,rule) violation))
    (save-restriction
      (widen)
      (let ((position (markuplint--column-position line column)))
        (flymake-make-diagnostic
         (current-buffer) (if (= position (point-max))
                              (max (point-min) (1- position))
                            position)
         (min (1+ position) (point-max))
         (cond ((eq severity 'error) :error)
               ((eq severity 'warning) :warning)
               (t :note))
         (if rule (format "%s [%s]" message rule) message))))))

(defun markuplint--flymake-stop ()
  "Stop the current buffer's Markuplint Flymake process."
  (markuplint--cancel markuplint--flymake-process)
  (setq markuplint--flymake-process nil))

(defun markuplint--flymake-report (report violations &optional failure)
  "Call Flymake's REPORT with VIOLATIONS or a diagnostic for FAILURE."
  (funcall report
           (mapcar #'markuplint--flymake-diagnostic
                   (if failure
                       (list (list 1 1 'error
                                   (format "Markuplint check failed: %s" failure)
                                   nil))
                     violations))))

(defun markuplint-flymake (report &rest _args)
  "Check the current buffer's saved file and call Flymake's REPORT."
  (markuplint--flymake-stop)
  (condition-case err
      (setq markuplint--flymake-process
            (or (markuplint--start
                 (lambda (violations failure)
                   (setq markuplint--flymake-process nil)
                   (when flymake-mode
                     (markuplint--flymake-report report violations failure))))
                (progn (funcall report nil) nil)))
    (error (markuplint--flymake-report report nil (error-message-string err)))))

;;;###autoload
(defun markuplint-flymake-setup ()
  "Enable Markuplint diagnostics through Flymake in the current buffer."
  (interactive)
  (add-hook 'flymake-diagnostic-functions #'markuplint-flymake nil t)
  (add-hook 'kill-buffer-hook #'markuplint--flymake-stop nil t)
  (add-hook 'change-major-mode-hook #'markuplint--flymake-stop nil t)
  (flymake-mode 1))

(defun markuplint--flycheck-diagnostic (checker violation)
  "Convert VIOLATION to a diagnostic for Flycheck CHECKER."
  (pcase-let ((`(,line ,column ,severity ,message ,rule) violation))
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (markuplint--column-position line column))
        (flycheck-error-new-at
         (line-number-at-pos) (1+ (- (point) (line-beginning-position)))
         severity message
         :checker checker :id rule)))))

(defun markuplint--flycheck-start (checker callback)
  "Start Flycheck CHECKER and report results through CALLBACK."
  (let (failure)
    (or (condition-case err
            (markuplint--start
             (lambda (violations run-failure)
               (if run-failure
                   (funcall callback 'errored run-failure)
                 (funcall callback 'finished
                          (mapcar (apply-partially
                                   #'markuplint--flycheck-diagnostic checker)
                                  violations)))))
          (error (setq failure (error-message-string err)) nil))
        (progn
          (if failure (funcall callback 'errored failure)
            (funcall callback 'finished nil))
          nil))))

(defun markuplint--flycheck-stop (_checker process)
  "Stop the Flycheck PROCESS."
  (markuplint--cancel process))

;;;###autoload
(defun markuplint-flycheck-setup ()
  "Register Markuplint as a Flycheck checker for markup modes."
  (interactive)
  (require 'flycheck)
  (flycheck-define-generic-checker 'html-markuplint
    "Check a saved markup file with Markuplint."
    :start #'markuplint--flycheck-start
    :interrupt #'markuplint--flycheck-stop
    :predicate #'markuplint--local-file-p
    :modes '(html-mode mhtml-mode html-ts-mode web-mode))
  (add-to-list 'flycheck-checkers 'html-markuplint))

(provide 'markuplint)

;;; markuplint.el ends here
