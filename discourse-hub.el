;;; discourse-hub.el --- Browse and post to Discourse forums  -*- lexical-binding: t; coding: utf-8 -*-

;; Copyright (C) 2024 Glenn Thompson

;; Author: Glenn Thompson <glennt40@gmail.com>
;; Maintainer: Glenn Thompson <glennt40@gmail.com>
;; Version: 0.3.3
;; Keywords: comm, forum
;; URL: https://github.com/glenneth1/discourse.el
;; Package-Requires: ((emacs "27.1"))

;; This file is NOT part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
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

;; discourse-hub.el is a standalone Emacs package for browsing and interacting
;; with Discourse forums.  Unlike nndiscourse (a Gnus backend), this package
;; provides its own buffer-based UI without depending on Gnus.
;;
;; Use the sidebar to switch forums, browse categories or search.
;; M-x discourse-hub-unread combines unread topics from signed-in forums.
;; In a thread, n and p load adjacent posts, j jumps to a post number,
;; and N visits the first unread post.  Reading positions are local to
;; each account unless `discourse-hub-read-tracking' is set to `server'.
;; Signed-in users can reply, quote, edit, attach files, bookmark posts
;; and change notification levels, subject to the forum's permissions.
;;
;; Authentication:
;;   Public browsing is anonymous by default.  M-x discourse-hub-authorize
;;   requests browser approval using OpenSSL.  Use a prefix argument to
;;   request write access.  To reuse a saved grant, set the forum's
;;   :auth-method to `user-api-key' in `discourse-hub-site-configs'.
;;   For managed keys or session login, configure `auth-source' and
;;   select the method explicitly for the forum.
;;
;;   For API key auth, add to your .authinfo.gpg:
;;     machine discourse.example.com login YOUR_USERNAME password YOUR_API_KEY
;;
;;   For session auth (username/password), same format:
;;     machine discourse.example.com login YOUR_USERNAME password YOUR_PASSWORD
;;
;;   Set `discourse-hub-api-auth-method' for sites without an override.
;;   Optional draft files are plain text.  Enable them by setting
;;   `discourse-hub-compose-draft-directory'.  Install cmark for a local
;;   Markdown preview.  Background refresh and live updates are opt-in.
;;
;; Quick start:
;;   M-x discourse-hub-connect RET https://meta.discourse.org RET
;;
;; Or configure a default site:
;;   (setq discourse-hub-default-url "https://discourse.example.com")
;;   M-x discourse-hub

;;; Code:

(require 'discourse-hub-api)
(require 'discourse-hub-ui)
(require 'discourse-hub-compose)
(require 'discourse-hub-auth)
(require 'discourse-hub-live)

;;; Customization

(defgroup discourse-hub nil
  "Browse and post to Discourse forums from Emacs."
  :group 'comm
  :prefix "discourse-hub-")

(defcustom discourse-hub-default-url nil
  "Default Discourse forum URL.
When set, `discourse-hub' connects to this site automatically."
  :type '(choice (const :tag "None (always prompt)" nil)
                 (string :tag "URL"))
  :group 'discourse-hub)

(defcustom discourse-hub-saved-sites nil
  "List of saved Discourse site URLs for quick switching."
  :type '(repeat string)
  :group 'discourse-hub)

(defcustom discourse-hub-site-configs nil
  "Per-site configuration alist.
Each entry is (URL . PLIST) where PLIST can contain:
  :auth-method  - `anonymous', `user-api-key', `api-key' or `session'
Example:
  \\='((\"https://forum.example.com\" :auth-method session)
    (\"https://meta.discourse.org\" :auth-method anonymous))"
  :type '(alist :key-type string :value-type plist)
  :group 'discourse-hub)

;;; Interactive commands

(defun discourse-hub-internal-save-on-exit ()
  "Persist pending local changes without starting requests during shutdown."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when discourse-hub-buffer-site
        (when (and discourse-hub-compose-internal-type discourse-hub-compose-draft-directory)
          (discourse-hub-compose-save))
        (when discourse-hub-state-internal-dirty
          (let ((discourse-hub-read-tracking 'local)) (discourse-hub-state-flush)))))))

(add-hook 'kill-emacs-hook #'discourse-hub-internal-save-on-exit)

(defun discourse-hub-internal-site-auth-method (url)
  "Return the auth method for URL, checking per-site config first."
  (let ((config (cdr (assoc url discourse-hub-site-configs))))
    (or (plist-get config :auth-method)
        discourse-hub-api-auth-method)))

;;;###autoload
(defun discourse-hub-authorize (url write &optional callback)
  "Authorize Emacs on URL via the browser.  With prefix WRITE, request writing.
If provided, call CALLBACK with the verified site instead of opening Latest."
  (interactive (list (read-string "Forum URL: " "https://") current-prefix-arg))
  (let* ((base (discourse-hub-api-base-url url))
         (key (discourse-hub-auth-internal-pair base write))
         (save (y-or-n-p "Offer to save this key using your auth-source backend? ")))
    (discourse-hub-api-connect
     base 'user-api-key key
     (lambda (site)
       (cl-pushnew base discourse-hub-saved-sites :test #'equal)
       (funcall (or callback #'discourse-hub-ui-show-forum) site)
       (when save (discourse-hub-auth-save site))))))

(defun discourse-hub-internal-offer-authorization (base callback generation caller)
  "Offer browser approval for BASE if GENERATION and CALLER are still active.
Resume CALLBACK only after the browser grant is verified."
  (when (and (= generation discourse-hub-api-internal-connect-generation)
             (buffer-live-p caller))
    (let ((write (eq discourse-hub-read-tracking 'server))
          (inhibit-quit nil))
      (if (and (not (active-minibuffer-window))
               (string-prefix-p "https://" base)
               (y-or-n-p (format "%s requires 2FA. Authorize %s in your browser? "
                                 base (if write "read/write access" "read access"))))
          (discourse-hub-authorize base write callback)
        (message "Discourse Hub: %s requires 2FA; use M-x discourse-hub-authorize" base)))))

(defun discourse-hub-internal-connect (url callback)
  "Connect to URL and resume CALLBACK after any browser approval."
  (discourse-hub-api-connect
   url (discourse-hub-internal-site-auth-method url) nil callback
   (lambda (base)
     ;; Finish the URL callback before reading from the minibuffer.
     (run-at-time 0 nil #'discourse-hub-internal-offer-authorization
                  base callback discourse-hub-api-internal-connect-generation (current-buffer)))))

;;;###autoload
(defun discourse-hub-connect (url)
  "Connect to a Discourse forum at URL and show categories.
With a prefix argument, prompt instead of using `discourse-hub-default-url'."
  (interactive
   (list (or (and (not current-prefix-arg) discourse-hub-default-url)
             (completing-read "Discourse URL: "
                              (append discourse-hub-saved-sites
                                      (mapcar #'car discourse-hub-site-configs))
                              nil nil "https://"))))
  (setq url (discourse-hub-api-base-url url))
  (discourse-hub-internal-connect
   url
   (lambda (site)
     (cl-pushnew url discourse-hub-saved-sites :test #'equal)
     (discourse-hub-ui-show-forum site))))

;;;###autoload
(defun discourse-hub ()
  "Open Discourse Hub.
If already connected, show categories and latest topics for the current site.
If `discourse-hub-default-url' is set, connect to it.
Otherwise prompt for a URL."
  (interactive)
  (let ((site (or discourse-hub-internal-current-site
                  (car (hash-table-values discourse-hub-internal-sites)))))
    (cond (site (discourse-hub-switch-site (discourse-hub-site-url site)))
          (discourse-hub-default-url (discourse-hub-connect discourse-hub-default-url))
          (t (call-interactively #'discourse-hub-connect)))))

(defun discourse-hub-forum-urls ()
  "Return connected URLs first, then configured and saved forums."
  (delete-dups
   (append (sort (hash-table-keys discourse-hub-internal-sites) #'string<)
           (mapcar #'car discourse-hub-site-configs)
           (copy-sequence discourse-hub-saved-sites))))

;;;###autoload
(defun discourse-hub-switch-site (url)
  "Switch to URL, reusing its connection if it is already open."
  (interactive
   (list (let ((completion-extra-properties
                (list :annotation-function
                      (lambda (candidate)
                        (when (gethash candidate discourse-hub-internal-sites)
                          " [connected]")))))
           (completing-read "Switch to Discourse site: " (discourse-hub-forum-urls)))))
  (let ((existing (gethash (discourse-hub-api-base-url url) discourse-hub-internal-sites)))
    (if existing
        (progn
          (cl-incf discourse-hub-api-internal-connect-generation)
          (setq discourse-hub-internal-current-site existing)
          (discourse-hub-ui-show-forum existing))
      (discourse-hub-connect url))))

;;;###autoload
(defun discourse-hub-unread ()
  "Show unread topics across all currently signed-in forums."
  (interactive)
  (discourse-hub-ui-show-unread))

;;;###autoload
(defun discourse-hub-disconnect ()
  "Disconnect from the current Discourse site."
  (interactive)
  (let ((site (discourse-hub-site-current)))
    (cl-incf discourse-hub-api-internal-connect-generation)
    (discourse-hub-api-disconnect site)
    (when-let* ((sidebar (discourse-hub-site-sidebar site))
                (window (and (buffer-live-p sidebar) (get-buffer-window sidebar))))
      (when (window-parameter window 'window-side) (delete-window window)))
    (unless discourse-hub-internal-current-site
      (setq discourse-hub-internal-current-site (car (hash-table-values discourse-hub-internal-sites))))
    (when discourse-hub-internal-current-site
      (discourse-hub-ui-internal-ensure-sidebar discourse-hub-internal-current-site))
    (message "Disconnected from %s" (discourse-hub-site-url site))))

;;;###autoload
(defun discourse-hub-browse-topic (url)
  "Open a Discourse topic by its full URL.
Parses the URL to extract the topic ID and displays it."
  (interactive "sDiscourse topic URL: ")
  (unless (string-match
           "\\`\\(https?://.+?\\)/t/\\(?:[^/]*[^/0-9][^/]*/\\)?\\([0-9]+\\)\\(?:/\\([0-9]+\\)\\)?/?\\(?:[?#].*\\)?\\'"
           url)
    (user-error "Not a Discourse topic URL"))
  (let* ((id (string-to-number (match-string 2 url)))
         (number (and (match-string 3 url) (string-to-number (match-string 3 url))))
         (base (discourse-hub-api-base-url (match-string 1 url)))
         (existing (gethash base discourse-hub-internal-sites))
         (open (lambda (site)
                 (setq discourse-hub-internal-current-site site)
                 (discourse-hub-ui-show-categories site)
                 (with-current-buffer (discourse-hub-site-sidebar site)
                   (discourse-hub-ui-show-topic id number)))))
    (if existing (funcall open existing)
      (discourse-hub-internal-connect base open))))

(provide 'discourse-hub)

;;; discourse-hub.el ends here
