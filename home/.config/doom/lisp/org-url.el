;;; org-url.el --- Functions for building Org links from urls -*- lexical-binding: t; -*-
;;
;; Author: noncog
;; Maintainer: noncog
;; Version: 0.0.1
;; Homepage: https://github.com/noncog/.dotfiles/home/.config/doom/lisp/org-url.el
;; Package-Requires: ((emacs "29.1"))
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;; Functions to format Org links from urls.
;;
;; Development Notes:
;; NOTE: url-handler-regexp vs. url-p
;; TODO: Create format link at point function.
;;; Code:

(require 'ol)
(require 'url-parse)

(defvar org-url-title-formatters (make-hash-table :test #'equal)
  "Hash table mapping a bookmark DOMAIN to a TITLE-TRANSFORMER applied to it.")

(defun org-url-add-title-formatter (domain title-transformer)
  "Add TITLE-TRANSFORMER function for DOMAIN to org-bookmark-formatters."
  (puthash domain title-transformer org-url-title-formatters))

(defun org-url-replace-in-title (regex replacement)
  "Replace REGEX of a link's title with REPLACEMENT."
  (lambda (title)
    (replace-regexp-in-string regex replacement title)))

(defun org-url-retrieve-title (url)
  "Return the page title for a given URL."
  (with-temp-buffer
    (when (ignore-errors (url-insert-file-contents url))
      (goto-char (point-min))
      (when-let* ((start (search-forward "<title>" nil t))
                  (end (search-forward "</title>" nil t)))
        (string-clean-whitespace
         (replace-regexp-in-string
          "&\\(copy\\|amp\\|ndash\\|mdash\\|lt\\|gt\\);?"
          (lambda (m)
            (pcase (match-string 1 m)
              ("copy" "(c)")
              ("amp"  "&")
              ("ndash" "-")
              ("mdash" "-")
              ("lt"   "<")
              ("gt"   ">")))
          (buffer-substring start (match-beginning 0))))))))

(defun org-url-yank-title-at-point ()
  "Get the url title at the point in the buffer."
  (interactive)
  (when-let* ((url (thing-at-point 'url)) ; Used with org's provider.
              (title (org-url-retrieve-title url)))
    (message title)
    (kill-new title)))

;; TODO: Update description to state where it's used and how its temporarily let-bound.
(defun org-url-title-make-link-description-fn (link description)
  "Function used with `org-link-make-description-function' to format LINK DESCRIPTION as titles."
  (ignore description)
  (when-let* ((plink (url-generic-parse-url link))
              (title (org-url-retrieve-title link))
              (domain (concat (url-type plink) "://" (url-host plink))))
    (if-let ((formatter (gethash domain org-url-title-formatters)))
        (funcall formatter title) title)))

;; NOTE: These two could be one command with prefix argument.
(defun org-url-reformat-link ()
  "Update the format of the org link at point interactively."
  (interactive)
  (let ((org-link-make-description-function 'org-url-title-make-link-description-fn))
    (funcall-interactively 'org-insert-link)))

(defun org-url-format-link-at-point ()
  "Update the link description (title) at point using org-insert."
  (interactive)
  (let ((org-link-make-description-function 'org-url-title-make-link-description-fn))
    (org-insert-link)))

;; TODO: Review logic of optional title.
(defun org-url-format-link (link &optional title)
  "Return a formatted org LINK string with optional explicit TITLE."
  (when-let* ((plink (url-generic-parse-url link))
              (title (or title (org-url-retrieve-title link)))
              (domain (concat (url-type plink) "://" (url-host plink))))
    (org-link-make-string link (if-let ((formatter (gethash domain org-url-title-formatters)))
                                   (funcall formatter title) title))))

(provide 'org-url)
;;; org-url.el ends here
