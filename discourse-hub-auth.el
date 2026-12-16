;;; discourse-hub-auth.el --- Browser approval for Discourse -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Glenn Thompson

;; Author: Glenn Thompson <glennt40@gmail.com>

;; This file is part of discourse-hub.el.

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

;; Discourse User API Keys, manual encrypted payload flow.  OpenSSL is
;; optional and used only while pairing a new client.

;;; Code:

(require 'discourse-hub-api)
(require 'browse-url)
(defvar discourse-hub-live-updates)

(defun discourse-hub-auth-internal-openssl (input &rest args)
  "Run OpenSSL with ARGS and binary INPUT, without exposing key material."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (when input (insert input))
    (let ((coding-system-for-read 'binary) (coding-system-for-write 'binary))
      (unless (equal 0 (apply #'call-process-region (point-min) (point-max)
                              "openssl" t '(t nil) nil args))
        (user-error "OpenSSL pairing failed; verify the authorization payload")))
    (buffer-string)))

(defun discourse-hub-auth-internal-pair (base write)
  "Ask the browser to approve BASE for reading and optionally WRITE."
  (unless (executable-find "openssl") (user-error "Pairing requires OpenSSL"))
  (unless (string-prefix-p "https://" base) (user-error "Pairing requires HTTPS"))
  (let ((default-directory temporary-file-directory)
        (file (make-temp-file "discourse-hub-pair-")))
    (unwind-protect
        (let* ((nonce (string-trim (discourse-hub-auth-internal-openssl nil "rand" "-hex" "16")))
               (client (string-trim (discourse-hub-auth-internal-openssl nil "rand" "-hex" "16")))
               (public (progn
                         (discourse-hub-auth-internal-openssl nil "genrsa" "-out" file "2048")
                         (discourse-hub-auth-internal-openssl nil "pkey" "-in" file "-pubout")))
               (params `(("application_name" . "Discourse Hub")
                         ("client_id" . ,client) ("nonce" . ,nonce)
                         ("public_key" . ,public)
                         ("scopes" . ,(concat (if write "read,write" "read")
                                              (when (bound-and-true-p discourse-hub-live-updates)
                                                ",message_bus"))))))
          (browse-url (concat base "/user-api-key/new?" (discourse-hub-api-internal-url-encode-params params)))
          (let* ((payload (read-passwd "Paste the encrypted response from Discourse Hub: "))
                 (json-object-type 'alist)
                 (json-key-type 'symbol)
                 (data (ignore-errors
                         (json-read-from-string
                          (discourse-hub-auth-internal-openssl (base64-decode-string payload)
                                                               "pkeyutl" "-decrypt" "-inkey" file)))))
            (unless (and (listp data) (equal nonce (alist-get 'nonce data))
                         (stringp (alist-get 'key data)))
              (user-error "Discourse authorization did not match this request"))
            (alist-get 'key data)))
      (delete-file file))))

(defun discourse-hub-auth-save (site)
  "Offer to save SITE's authorized key using the selected auth-source backend."
  (let* ((auth-sources (if discourse-hub-api-auth-source-file
                           (list discourse-hub-api-auth-source-file) auth-sources))
         (entry (car (auth-source-search
                      :host (concat "discourse:" (discourse-hub-site-url site))
                      :user (discourse-hub-site-username site)
                      :secret (discourse-hub-site-api-key site) :create t :max 1)))
         (save (plist-get entry :save-function)))
    (if save (funcall save)
      (message "No new auth-source entry saved; authorization active for this session"))))

(provide 'discourse-hub-auth)
;;; discourse-hub-auth.el ends here
