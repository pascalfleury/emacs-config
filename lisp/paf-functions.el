;;; paf-functions.el --- Collection of personal helper functions -*- lexical-binding: t; -*-

;;; Commentary:
;; Personal utility commands and reusable helpers (including functions parked
;; here from emacs_setup.org for future reuse).

;;; Code:

(require 'seq)
(require 'subr-x)

(declare-function ansi-color-apply-on-region "ansi-color")
(declare-function calc-eval "calc")
(declare-function ledger-mode-clean-buffer "ledger-mode")
(declare-function ledger-sort-buffer "ledger-mode")
(declare-function org-align-tags "org")
(declare-function org-back-to-heading "org")
(declare-function org-at-heading-p "org")
(declare-function org-heading-components "org")
(declare-function org-entry-get "org")
(declare-function org-re-timestamp "org")
(declare-function org-time-stamp-format "org")
(declare-function org-element-at-point "org-element")
(declare-function org-element-property "org-element")
(declare-function org-element-timestamp-parser "org-element")
(declare-function org-timestamp-format "org-element")
(declare-function org-gcal--get-time-and-desc "org-gcal")
(declare-function org-gcal--format-iso2org "org-gcal")
(defvar org-gcal-local-timezone)

;; Function to run a hook only once
;; Found here: https://emacs.stackexchange.com/questions/3323/is-there-any-way-to-run-a-hook-function-only-once
(defmacro add-hook-run-once (hook function &optional append local)
  "Like `add-hook', but remove the hook after it is called."
  (let ((sym (make-symbol "#once")))
    `(progn
       (defun ,sym ()
         (remove-hook ,hook ',sym ,local)
         (funcall ,function))
       (add-hook ,hook ',sym ,append ,local))))

(defun paf/truncate-string (text &optional len ellipsis)
  "Truncate TEXT to LEN columns using built-in `truncate-string-to-width'.
Defaults ELLIPSIS to \"…\"."
  (if (numberp len)
      (truncate-string-to-width text len nil nil (or ellipsis "…"))
    text))

;; Compute the arithmetic expression selected in region and replace it.
(defun apply-function-to-region (fn)
  "Apply FN to the active region and replace it with the result."
  (interactive "XFunction to apply to region: ")
  (save-excursion
    (let* ((beg (region-beginning))
           (end (region-end))
           (had-region (use-region-p))
           (resulting-text
            (funcall
             fn
             (buffer-substring-no-properties beg end)))
           (new-end (+ beg (length resulting-text))))
      (kill-region beg end)
      (insert resulting-text)
      ;; Restore active region if it was active originally.
      (when had-region
        (goto-char beg)
        (push-mark new-end)
        (setq mark-active t)))))

(defun paf/sum-amount (expression)
  "Compute the sum from the arithmetic EXPRESSION string."
  (format "%.2f" (string-to-number (calc-eval expression))))

(defun paf/sum-amount-of-region ()
  "Evaluate the region as an arithmetic expression and replace it with its sum."
  (interactive)
  (when (use-region-p)
    (apply-function-to-region #'paf/sum-amount)
    (goto-char (region-end))))

(defun paf/uniquify-region-lines (beg end)
  "Remove duplicate lines in region BEG..END."
  (interactive "*r")
  (delete-duplicate-lines beg end nil t))

(defun paf/sort-and-uniquify-region (beg end)
  "Sort lines and remove duplicates in region BEG..END."
  (interactive "*r")
  (sort-lines nil beg end)
  (delete-duplicate-lines beg end nil t))

;; --- Ledger helpers (kept for reuse) ---

(defun single-lines-only ()
  "Replace multiple blank lines with a single blank line."
  (interactive)
  (goto-char (point-min))
  (while (re-search-forward "\\(^\\s-*$\\)\n" nil t)
    (replace-match "\n")
    (forward-char 1)))

(defun paf/cleanup-ledger-buffer ()
  "Clean up and sort the current ledger buffer."
  (interactive)
  (delete-trailing-whitespace)
  (single-lines-only)
  (ledger-mode-clean-buffer)
  (ledger-sort-buffer))

;; --- Org / Agenda helpers (kept for reuse) ---

(defun paf/replace-many-regexp-in-string (text substitutions)
  "Apply each (REGEXP . REP) pair in SUBSTITUTIONS sequentially to TEXT."
  (dolist (elt substitutions text)
    (setq text (replace-regexp-in-string (car elt) (cdr elt) text))))

(defcustom paf/my-location "ZRH"
  "Location of the office, used to filter agenda locations."
  :type 'string
  :group 'paf)

(defun paf/cleanup-location (loc)
  "Remove unneeded fluff around location string LOC."
  (let* ((clean-loc (paf/replace-many-regexp-in-string loc '(("([^)]*)" . "")
                                                             ("\\[[^]]+\\]" . ""))))
         (locs (seq-filter (lambda (e) (string-match-p (regexp-quote paf/my-location) e))
                           (split-string clean-loc ",")))
         (full-loc (mapconcat #'string-trim locs ", ")))
    (paf/replace-many-regexp-in-string full-loc '(("CH-ZRH" . "ZRH")
                                                  ("\\([0-9]+\\)-\\([a-zA-Z]+\\)" . "\\1\\2")
                                                  (" *$" . "")))))

(defun paf/org-agenda-get-location ()
  "Return the formatted LOCATION property for the current Org entry."
  (let* ((loc (org-entry-get (point) "LOCATION"))
         (clean-loc (if loc (paf/cleanup-location loc) "")))
    (if (> (length clean-loc) 0)
        (concat "[" clean-loc "] ")
      "")))

(defun paf/org-agenda-get-location-print ()
  "Print the extracted location to the echo area for debugging."
  (interactive)
  (message "'%s'" (paf/org-agenda-get-location)))

(defun paf/org-align-all-tags ()
  "Align all Org tags in the current buffer."
  (interactive)
  (org-align-tags t))

(defun paf/org-timestamp-in-entry ()
  "Find the first timestamp in the current Org entry, or nil if none."
  (interactive)
  (let* ((org-elem (save-excursion
                     (org-back-to-heading)
                     (org-element-at-point)))
         (elem-min (org-element-property :begin org-elem))
         (elem-max (org-element-property :end org-elem))
         (timestamp-re (org-re-timestamp 'all)))
    (save-excursion
      (goto-char elem-min)
      (when (re-search-forward timestamp-re elem-max t)
        (goto-char (match-beginning 0))
        (org-element-timestamp-parser)))))

(defun paf/replace-current-heading (new-text)
  "Replace Org heading at point with NEW-TEXT."
  (interactive "sNew Title: ")
  (when (org-at-heading-p)
    (let ((hl-text (nth 4 (org-heading-components))))
      (unless (or (null hl-text)
                  (string-match-p "^[ \t]*:[^:]+:$" hl-text))
        (beginning-of-line)
        (when (search-forward hl-text (line-end-position) t)
          (replace-match new-text t t))))))

(defun paf/org-gcal-date-as-heading ()
  "Replace the current Org heading with its org-gcal / entry date."
  (interactive)
  (save-excursion
    (let* ((time-desc (org-gcal--get-time-and-desc))
           (start-date (plist-get time-desc :start))
           (elem-timestamp (paf/org-timestamp-in-entry))
           (formatted-date
            (if start-date
                (org-gcal--format-iso2org start-date org-gcal-local-timezone)
              (org-timestamp-format elem-timestamp (org-time-stamp-format t t)))))
      (org-back-to-heading)
      (paf/replace-current-heading
       (format "[%s]" (substring formatted-date 1 (- (length formatted-date) 1)))))))

(defun paf/colored-bash-output (raw)
  "Convert ANSI-colored tab-separated RAW output into a propertized Org table."
  (require 'ansi-color)
  (mapcar
   (lambda (line)
     (mapcar
      (lambda (cell)
        (if (string-empty-p cell)
            cell
          (with-temp-buffer
            (insert cell)
            (ansi-color-apply-on-region (point-min) (point-max))
            (buffer-string))))
      (split-string line "\t")))
   (split-string raw "\n" t)))

(provide 'paf-functions)
;;; paf-functions.el ends here
