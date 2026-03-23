;;; org-roam-tag-nodes.el --- Auto-create org-roam nodes for new tags -*- lexical-binding: t; -*-

;; Author: Stéphan Sainléger <stephan@sainleger.fr>
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1") (org "9.6") (org-roam "2.0"))
;; Keywords: org-mode, org-roam, tags

;;; Commentary:

;; Automatically creates org-roam nodes in the `pages/' subdirectory
;; whenever a previously unknown tag appears in an org file on save.
;;
;; Each created node follows the existing convention:
;;   :PROPERTIES:
;;   :ID: <uuid>
;;   :END:
;;   #+title: <tag>
;;   #+filetags: :<tag>:
;;
;; Enable with: (org-roam-tag-nodes-mode 1)

;;; Code:

(require 'org)
(require 'org-roam)
(require 'org-id)

(defgroup org-roam-tag-nodes nil
  "Auto-create org-roam nodes for new tags."
  :group 'org-roam
  :prefix "org-roam-tag-nodes-")

(defcustom org-roam-tag-nodes-pages-directory "pages/"
  "Subdirectory within `org-roam-directory' where tag nodes are created."
  :type 'string
  :group 'org-roam-tag-nodes)

(defcustom org-roam-tag-nodes-excluded-tags '("ARCHIVE" "noexport" "crypt")
  "Tags that should never trigger node creation."
  :type '(repeat string)
  :group 'org-roam-tag-nodes)

;;; Tag collection

(defun org-roam-tag-nodes--collect-filetags ()
  "Collect all #+filetags from the current buffer."
  (let (tags)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^#\\+filetags:[ \t]*\\(.*\\)" nil t)
        (dolist (tag (split-string (match-string-no-properties 1) ":" t "[ \t]+"))
          (push tag tags))))
    tags))

(defun org-roam-tag-nodes--collect-heading-tags ()
  "Collect all local heading tags from the current buffer."
  (let (tags)
    (org-map-entries
     (lambda ()
       (dolist (tag (org-get-tags nil t))
         (push tag tags))))
    tags))

(defun org-roam-tag-nodes--collect-buffer-tags ()
  "Collect all unique tags from current org buffer.
Includes both #+filetags and heading-level tags."
  (delete-dups
   (append (org-roam-tag-nodes--collect-filetags)
           (org-roam-tag-nodes--collect-heading-tags))))

;;; Node existence check

(defun org-roam-tag-nodes--page-file (tag)
  "Return the expected file path for TAG's node."
  (expand-file-name
   (concat org-roam-tag-nodes-pages-directory tag ".org")
   org-roam-directory))

(defun org-roam-tag-nodes--page-exists-p (tag)
  "Check if an org-roam node already exists for TAG."
  (file-exists-p (org-roam-tag-nodes--page-file tag)))

;;; Node creation

(defun org-roam-tag-nodes--create-page (tag)
  "Create a new org-roam node for TAG in the pages directory."
  (let ((page-file (org-roam-tag-nodes--page-file tag)))
    ;; Ensure parent directory exists
    (make-directory (file-name-directory page-file) t)
    ;; Write the node
    (with-temp-file page-file
      (insert ":PROPERTIES:\n"
              ":ID: " (org-id-new) "\n"
              ":END:\n"
              "#+title: " tag "\n"
              "#+filetags: :" tag ":\n"))
    ;; Register in org-roam DB
    (org-roam-db-update-file page-file)
    tag))

;;; Hook logic

(defun org-roam-tag-nodes--file-in-roam-p ()
  "Return non-nil if current buffer's file is inside `org-roam-directory'."
  (when-let ((file (buffer-file-name)))
    (string-prefix-p (expand-file-name org-roam-directory)
                     (expand-file-name file))))

(defun org-roam-tag-nodes--process-buffer ()
  "Scan current buffer for tags and create missing nodes.
Only runs in org-mode buffers within `org-roam-directory'."
  (when (and (derived-mode-p 'org-mode)
             (org-roam-tag-nodes--file-in-roam-p))
    (let* ((tags (org-roam-tag-nodes--collect-buffer-tags))
           (new-tags (seq-filter
                      (lambda (tag)
                        (and (not (member tag org-roam-tag-nodes-excluded-tags))
                             (not (org-roam-tag-nodes--page-exists-p tag))))
                      tags))
           created)
      (dolist (tag new-tags)
        (condition-case err
            (progn
              (org-roam-tag-nodes--create-page tag)
              (push tag created))
          (error
           (message "org-roam-tag-nodes: failed to create node for '%s': %s"
                    tag (error-message-string err)))))
      (when created
        (message "org-roam-tag-nodes: created %d node(s): %s"
                 (length created)
                 (string-join (nreverse created) ", "))))))

;;; Minor mode

;;;###autoload
(define-minor-mode org-roam-tag-nodes-mode
  "Auto-create org-roam nodes for new tags on save.
When enabled, saving any org file within `org-roam-directory'
will scan for tags and create a dedicated node in the pages
subdirectory for each tag that doesn't already have one."
  :global t
  :group 'org-roam-tag-nodes
  :lighter " tag-nodes"
  (if org-roam-tag-nodes-mode
      (add-hook 'before-save-hook #'org-roam-tag-nodes--process-buffer)
    (remove-hook 'before-save-hook #'org-roam-tag-nodes--process-buffer)))

(provide 'org-roam-tag-nodes)
;;; org-roam-tag-nodes.el ends here
