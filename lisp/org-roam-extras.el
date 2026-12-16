;; -*- lexical-binding: t; -*-
;; Some functions to use GTD withint org-roam files without
;; taxing the org-agenda too much.

;; TODO: org-roam has changed, and there are no org-roam--* functions anymore.
;;       need to find otu how to implement this functionality here, or
;;       ditch org-roam.

(require 'org)
(require 'org-element)

(defvar org-agenda-files)
(defvar org-roam-db-autosync-mode)
(declare-function org-roam-get-keyword "org-roam-utils")
(declare-function org-roam-set-keyword "org-roam-utils")
(declare-function org-roam-file-p "org-roam")
(declare-function org-roam-db-sync "org-roam-db")
(declare-function org-roam-node-tags "org-roam-node")
(declare-function org-roam-node-list "org-roam-node")
(declare-function org-roam-node-file "org-roam-node")

(defcustom roam-extras-todo-tag-name "todo"
  "The tag to use to mark files containing org-mode todo items."
  :type '(string)
  :group 'org-roam-extras)

(defun roam-extras/extract-agenda-category ()
  "Get category of item at point for agenda.

Category is defined by one of the following items:

- CATEGORY property
- TITLE keyword
- TITLE property
- filename without directory and extension

Usage example:

  (setq org-agenda-prefix-format
        \='((agenda . \" %(roam-extras/extract-agenda-category) %?-12t %12s\")))

Refer to \=`org-agenda-prefix-format\=' for more information."
  (let* ((file-name (when buffer-file-name
                      (file-name-sans-extension
                       (file-name-nondirectory buffer-file-name))))
         (title (pcase (org-collect-keywords '("TITLE"))
                  (`(("TITLE" . ,val))
                   (car val))))
         (category (org-get-category)))
    (or (if (and
             title
             (string-equal category file-name))
            title
          category)
        "")))

;; Layer to get the roam tags as lists. Note that Magnus uses space
;; but #+filetags: are sometimes ':' separated actually. So I split them
;; leniently, and assemble them with space.
(defun roam-extras/get-filetags ()
  ; should use org-collect-keywords
  ; that returns an alist (KEYWORDS . LIST-OF-VALUES)
  (split-string (or (org-roam-get-keyword "filetags") "") "[ :]+" t))

(defun roam-extras/set-filetags (tags)
  (let* ((sep " ")  ;; assembling with space
         (tags-str (combine-and-quote-strings tags sep))
         (filetags (if (= (length tags-str) 0)
                     ""
                     (if (string= sep " ")
                         tags-str
                         (concat sep tags-str sep)))))
    (org-roam-set-keyword "filetags" filetags)))

(defun roam-extras/add-filetag (tag)
  (let* ((new-tags (cons tag (roam-extras/get-filetags))))
    (roam-extras/set-filetags new-tags)))

(defun roam-extras/del-filetag (tag)
  (let* ((new-tags (seq-difference (roam-extras/get-filetags) `(,tag))))
    (roam-extras/set-filetags new-tags)))

(defun roam-extras/todo-p ()
  "Return non-nil if current buffer has any TODO entry.

TODO entries marked as done are ignored, meaning the this
function returns nil if current buffer contains only completed
tasks."
  (org-element-map
      (org-element-parse-buffer 'headline)
      'headline
    (lambda (h)
      (eq (org-element-property :todo-type h)
          'todo))
    nil 'first-match))

(defun roam-extras/update-todo-tag ()
  "Update TODO tag in the current buffer."
  (when (and (not buffer-read-only)
             (not (active-minibuffer-window))
             (org-roam-file-p))
    (org-with-point-at 1
      (let* ((tags (roam-extras/get-filetags))
             (is-todo (roam-extras/todo-p)))
        (cond ((and is-todo (not (seq-contains-p tags roam-extras-todo-tag-name)))
               (roam-extras/add-filetag roam-extras-todo-tag-name))
              ((and (not is-todo) (seq-contains-p tags roam-extras-todo-tag-name))
               (roam-extras/del-filetag roam-extras-todo-tag-name)))))))

(defun roam-extras/todo-files ()
  "Return a list of roam files containing todo tag."
  (require 'org-roam)
  (unless (bound-and-true-p org-roam-db-autosync-mode)
    (org-roam-db-sync))
  (let ((todo-nodes (seq-filter (lambda (n)
                                  (seq-contains-p (org-roam-node-tags n) roam-extras-todo-tag-name))
                                 (org-roam-node-list))))
    (seq-uniq (seq-map #'org-roam-node-file todo-nodes))))

(defun roam-extras/update-todo-files (&rest _)
  "Sets the value of `org-agenda-files' to only relevant org-roam files."
  (setq org-agenda-files (roam-extras/todo-files)))

(defun roam-extras/with-todo-files (orig-fn &rest args)
  "Call ORIG-FN with ARGS while `org-agenda-files' includes roam TODO files."
  (let ((org-agenda-files (append org-agenda-files (roam-extras/todo-files))))
    (apply orig-fn args)))

(provide 'org-roam-extras)
