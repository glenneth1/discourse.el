;;; discourse-hub-api.el --- Discourse REST API client  -*- lexical-binding: t; coding: utf-8 -*-

;; Copyright (C) 2024 Glenn Thompson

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

;; HTTP client and REST API wrapper for Discourse forums.
;; Public browsing, scoped application keys, managed keys and session auth.
;;
;; Credentials come from the configured auth-source backend.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'json)
(require 'url)
(require 'url-http)
(require 'auth-source)

(defvar url-http-response-status)
(defvar url-http-end-of-headers)

;;; Connection structures

(cl-defstruct (discourse-hub-site (:constructor discourse-hub-site-internal-create))
  "Represents a connection to a Discourse forum."
  url
  username
  auth-method
  api-key
  csrf-token
  sidebar
  retry-at
  tracking
  tracking-error
  recent-reads
  pm-tracking
  notification-count
  user-id
  disconnected)

(defvar discourse-hub-internal-sites (make-hash-table :test 'equal)
  "Hash table mapping site URL strings to `discourse-hub-site' structs.")

(defvar discourse-hub-internal-current-site nil
  "The currently active `discourse-hub-site'.")

(defvar discourse-hub-sites-changed-hook nil
  "Hook run after a connection is registered or removed.")

(defvar-local discourse-hub-buffer-site nil
  "Connection that owns this buffer, independent of the active forum.")

(defun discourse-hub-site-current (&optional site)
  "Resolve SITE without redirecting disconnected buffers to a new account."
  (let ((connection (or site discourse-hub-buffer-site discourse-hub-internal-current-site)))
    (unless (and connection (not (discourse-hub-site-disconnected connection)))
      (user-error "Not connected; run M-x discourse-hub-connect"))
    connection))

(defun discourse-hub-site-label (site)
  "Return a display label for SITE including account, port and base path."
  (format "%s@%s" (or (discourse-hub-site-username site) "anonymous")
          (discourse-hub-site-url site)))

(defun discourse-hub-site-buffer (site label)
  "Return a buffer for LABEL owned by SITE."
  (get-buffer-create (format "*Discourse Hub: %s - %s*" (discourse-hub-site-label site) label)))

(defun discourse-hub-api-success-p (result)
  "Return non-nil for a successful API RESULT."
  (and result
       (or (vectorp result)
           (and (listp result)
                (not (alist-get 'error result))
                (seq-empty-p (alist-get 'errors result))
                (not (eq :json-false (alist-get 'success result)))))))

(defun discourse-hub-api-error-message (result)
  "Describe a failed RESULT without dumping the HTTP response."
  (let* ((data (or (alist-get 'body result) result))
         (errors (alist-get 'errors data)))
    (cond ((alist-get 'retry-after result)
           (format "Rate limited; wait %s seconds" (alist-get 'retry-after result)))
          ((and (vectorp errors) (> (length errors) 0))
           (mapconcat (lambda (e) (format "%s" e)) errors "; "))
          ((stringp (alist-get 'error data)) (alist-get 'error data))
          ((alist-get 'status result) (format "HTTP %s" (alist-get 'status result)))
          (t "No valid response from Discourse"))))

;;; Customization

(defgroup discourse-hub-api nil
  "Discourse API settings."
  :group 'discourse-hub
  :prefix "discourse-hub-api-")

(defcustom discourse-hub-api-auth-method 'anonymous
  "Authentication method for Discourse sites.
`anonymous' reads public forums without consulting auth-source.
`user-api-key' uses a saved browser grant from `discourse-hub-authorize'.
`api-key' uses Api-Key + Api-Username headers.
`session' uses CSRF token + session cookie login.
`auto' is a compatibility alias for managed API keys, never passwords."
  :type '(choice (const anonymous) (const user-api-key)
                 (const :tag "API Key" api-key)
                 (const :tag "Session (username/password)" session)
                 (const :tag "Legacy API key" auto))
  :group 'discourse-hub-api)

(defcustom discourse-hub-api-auth-source-file nil
  "Specific auth-source file for Discourse credentials.
When nil, uses the default `auth-sources'."
  :type '(choice (const :tag "Default auth-sources" nil)
                 (file :tag "Specific file"))
  :group 'discourse-hub-api)

;;; Auth-source integration (ported from nndiscourse)

(defun discourse-hub-api-internal-get-auth-info (host)
  "Get authentication info for HOST from auth-source.
Returns a plist (:user USER :secret SECRET) or nil."
  (let ((auth-sources (if discourse-hub-api-auth-source-file
                          (list discourse-hub-api-auth-source-file)
                        auth-sources)))
    (when-let* ((entry (car (auth-source-search :host host :require '(:user :secret) :max 1)))
                (secret (plist-get entry :secret)))
      (list :user (plist-get entry :user)
            :secret (if (functionp secret) (funcall secret) secret)))))

;;; HTTP request infrastructure

(defun discourse-hub-api-internal-parse-json-response ()
  "Parse JSON response from current URL buffer.
Returns parsed JSON or nil on failure."
  ;; Force buffer to unibyte so raw bytes are preserved for proper decoding
  (set-buffer-multibyte nil)
  (goto-char (point-min))
  (when (re-search-forward "^\r?\n" nil t)
    (let* ((start (point))
           (json-string (decode-coding-string
                         (buffer-substring-no-properties start (point-max))
                         'utf-8)))
      (condition-case err
          (let ((json-object-type 'alist)
                (json-array-type 'vector)
                (json-key-type 'symbol))
            (json-read-from-string json-string))
        (json-readtable-error
         (message "discourse-hub-api: JSON parse error: %s"
                  (error-message-string err))
         nil)))))

(defun discourse-hub-api-internal-build-headers (site &optional extra-headers)
  "Build HTTP headers for SITE request with optional EXTRA-HEADERS."
  (let ((headers (append
                  (list (cons "Accept" "application/json")
                        (cons "User-Agent" "discourse-hub.el"))
                  extra-headers)))
    (when site
      (cl-case (discourse-hub-site-auth-method site)
        (user-api-key
         (push (cons "User-Api-Key" (discourse-hub-site-api-key site)) headers))
        (api-key
         (when (discourse-hub-site-api-key site)
           (push (cons "Api-Key" (discourse-hub-site-api-key site)) headers))
         (when (discourse-hub-site-username site)
           (push (cons "Api-Username" (discourse-hub-site-username site)) headers)))
        (session
         (push '("X-Requested-With" . "XMLHttpRequest") headers)
         (when (discourse-hub-site-csrf-token site)
           (push (cons "X-CSRF-Token" (discourse-hub-site-csrf-token site)) headers)))))
    headers))

(defvar-local discourse-hub-api-internal-pending nil)

(defun discourse-hub-api-internal-decode (site)
  "Normalize the current HTTP response and record rate limits on SITE."
  (let* ((status (or (bound-and-true-p url-http-response-status) 0))
         (wait (when (= status 429)
                 (goto-char (point-min))
                 (if (re-search-forward "^Retry-After: *\\([0-9]+\\)" url-http-end-of-headers t)
                     (max 1 (string-to-number (match-string 1))) 60)))
         (data (ignore-errors (discourse-hub-api-internal-parse-json-response))))
    (when wait (setf (discourse-hub-site-retry-at site) (+ (float-time) wait)))
    (cond ((not (<= 200 status 299))
           `((error . t) (status . ,status) (retry-after . ,wait) (body . ,data)))
          ((or (= status 204)
               (and (bound-and-true-p url-http-end-of-headers)
                    (string-blank-p (buffer-substring-no-properties
                                     url-http-end-of-headers (point-max)))))
           '((success . t)))
          (data)
          (t '((error . "Invalid Discourse response"))))))

(defun discourse-hub-api-internal-check-request (site method path)
  "Check that METHOD and PATH are appropriate for SITE."
  (unless (and (string-prefix-p "/" path) (not (string-prefix-p "//" path)))
    (user-error "Expected a relative Discourse path"))
  (when (and (eq (discourse-hub-site-auth-method site) 'anonymous)
             (not (equal method "GET")))
    (user-error "Sign in to write to Discourse"))
  (let ((wait (- (or (discourse-hub-site-retry-at site) 0) (float-time))))
    (when (> wait 0) (user-error "Rate limited; wait %d seconds" (ceiling wait)))))

(defun discourse-hub-api-async (method path data callback &optional channel site content-type)
  "Request PATH using METHOD on SITE, invoking CALLBACK in the caller.
Only the most recent request on a buffer-local CHANNEL may update that
buffer.  Writes are never retried.  CONTENT-TYPE indicates pre-encoded DATA."
  (let* ((site (discourse-hub-site-current site))
         (caller (current-buffer))
         (ticket (list channel))
         (url-request-method method)
         (url-request-extra-headers
          (discourse-hub-api-internal-build-headers
           site (when data `(("Content-Type" . ,(or content-type "application/json"))))))
         (url-request-data (if content-type data
                             (when data (encode-coding-string (json-encode data) 'utf-8))))
         (url-max-redirections 0)
         (url-show-status nil)
         (timer nil)
         (finished nil))
    (discourse-hub-api-internal-check-request site method path)
    (when channel (setf (alist-get channel discourse-hub-api-internal-pending) ticket))
    (cl-labels
        ((finish (result)
           (unless finished
             (setq finished t)
             (when timer (cancel-timer timer))
             (when (and (buffer-live-p caller) (not (discourse-hub-site-disconnected site)))
               (with-current-buffer caller
                 (when (or (not channel) (eq ticket (alist-get channel discourse-hub-api-internal-pending)))
                   (when channel (setf (alist-get channel discourse-hub-api-internal-pending) nil))
                   (funcall callback result)))))))
      (let ((response
             (condition-case nil
                 (url-retrieve
                  (concat (discourse-hub-site-url site) path)
                  (lambda (_status)
                    (let ((buffer (current-buffer)))
                      (unwind-protect
                          (finish (discourse-hub-api-internal-decode site))
                        (when (buffer-live-p buffer) (kill-buffer buffer)))))
                  nil t (not (eq (discourse-hub-site-auth-method site) 'session)))
               (error nil))))
        (unless finished
          (if (not response)
              (finish '((error . "Could not start request")))
            (setq timer
                  (run-at-time
                   45 nil
                   (lambda ()
                     (when (buffer-live-p response)
                       (let ((process (get-buffer-process response)))
                         (when process (delete-process process)))
                       (when (buffer-live-p response) (kill-buffer response)))
                     (finish '((error . "Request timed out; check before resending"))))))))))))

(defun discourse-hub-api-fetch (path callback &optional channel site on-error)
  "GET PATH, passing successes to CALLBACK on CHANNEL for SITE.
If provided, call ON-ERROR with a failure message instead of echoing it."
  (discourse-hub-api-async
   "GET" path nil
   (lambda (result)
     (if (discourse-hub-api-success-p result)
         (funcall callback result)
       (let ((reason (discourse-hub-api-error-message result)))
         (if on-error (funcall on-error reason)
           (message "Discourse Hub: %s" reason)))))
   channel site))

(defun discourse-hub-api-internal-request (method url-path &optional data site timeout)
  "Make an HTTP request to the Discourse API.
METHOD is \"GET\", \"POST\", \"PUT\", or \"DELETE\".
URL-PATH is the path (e.g. \"/categories.json\").
DATA is an alist to JSON-encode as the request body.
SITE defaults to the buffer's connection, then the active forum.
TIMEOUT is the request timeout in seconds (defaults to 30).
Return decoded JSON, an HTTP error alist, or nil on transport failure."
  (let ((site (discourse-hub-site-current site)))
    (discourse-hub-api-internal-request-1 method url-path data site timeout)))

(defun discourse-hub-api-internal-request-1 (method url-path data site &optional timeout)
  "Internal: perform the actual HTTP request for METHOD URL-PATH.
See `discourse-hub-api-internal-request' for DATA, SITE and TIMEOUT."
  (let* ((base-url (and site (discourse-hub-site-url site)))
         (full-url (concat base-url url-path))
         (url-request-method method)
         (url-request-extra-headers
          (discourse-hub-api-internal-build-headers
           site
           (when data
             (list (cons "Content-Type" "application/json")))))
         (url-request-data
          (when data
            (encode-coding-string (json-encode data) 'utf-8)))
         (url-max-redirections 0)
         (url-mime-accept-string "application/json"))
    (discourse-hub-api-internal-check-request site method url-path)
    (condition-case err
        (with-current-buffer (url-retrieve-synchronously
                              full-url t (not (eq (discourse-hub-site-auth-method site) 'session))
                              (or timeout 30))
          (unwind-protect (discourse-hub-api-internal-decode site) (kill-buffer (current-buffer))))
      (error
       (message "discourse-hub-api: request error %s %s: %s"
                method full-url (error-message-string err))
       nil))))

(defun discourse-hub-api-internal-get (path &optional site timeout)
  "GET request to PATH on SITE with optional TIMEOUT."
  (discourse-hub-api-internal-request "GET" path nil site timeout))

(defun discourse-hub-api-internal-post (path data &optional site)
  "POST request to PATH with DATA on SITE."
  (discourse-hub-api-internal-request "POST" path data site))

(defun discourse-hub-api-internal-url-encode-params (params)
  "URL-encode PARAMS, an alist of (KEY . VALUE) string pairs."
  (mapconcat (lambda (pair)
               (concat (url-hexify-string (car pair))
                       "="
                       (url-hexify-string (cdr pair))))
             params "&"))

(defun discourse-hub-api-internal-put (path data &optional site)
  "PUT request to PATH with DATA on SITE."
  (discourse-hub-api-internal-request "PUT" path data site))

(defun discourse-hub-api-internal-delete (path &optional site)
  "DELETE request to PATH on SITE."
  (discourse-hub-api-internal-request "DELETE" path nil site))

(defun discourse-hub-api-base-url (url)
  "Normalize forum URL while retaining ports and subdirectory installs."
  (let ((parsed (url-generic-parse-url (string-trim url))))
    (unless (and (member (url-type parsed) '("https" "http"))
                 (url-host parsed) (not (url-user parsed))
                 (not (string-match-p "[?#]" url)))
      (user-error "Enter a forum base URL including https://"))
    (replace-regexp-in-string "/+\\'" "" (url-recreate-url parsed))))

(defvar discourse-hub-api-internal-connect-generation 0)

(defun discourse-hub-api-internal-second-factor-p (response)
  "Recognize a Discourse second-factor challenge in a login RESPONSE."
  (let ((data (or (alist-get 'body response) response)))
    (and (listp data)
         (or (member (alist-get 'reason data)
                     '("invalid_second_factor" "invalid_second_factor_method"
                       "second_factor_required" "invalid_security_key"))
             (eq t (alist-get 'second_factor_required data))
             (eq t (alist-get 'security_key_required data))
             (and (or (alist-get 'failed data) (eq :json-false (alist-get 'ok data)))
                  (seq-some (lambda (field) (eq t (alist-get field data)))
                            '(totp_enabled security_key_enabled backup_enabled)))))))

(defun discourse-hub-api-connect (url &optional method user-key callback on-second-factor)
  "Connect to URL using METHOD and optionally an authorized USER-KEY.
With CALLBACK, verify asynchronously and call it with the verified site.
On a session challenge, call ON-SECOND-FACTOR with the forum URL instead."
  (let* ((base (discourse-hub-api-base-url url))
         (method (or method discourse-hub-api-auth-method))
         (method (if (eq method 'auto) 'api-key method))
         (host (url-host (url-generic-parse-url base)))
         (site (discourse-hub-site-internal-create :url base :auth-method method))
         (existing (gethash base discourse-hub-internal-sites))
         (generation (cl-incf discourse-hub-api-internal-connect-generation)))
    (cl-labels
        ((finish ()
           (when existing (discourse-hub-api-disconnect existing))
           (puthash base site discourse-hub-internal-sites)
           (setq discourse-hub-internal-current-site site)
           (run-hooks 'discourse-hub-sites-changed-hook)
           (if callback (funcall callback site) site))
         (request (path data next)
           (if callback
               (discourse-hub-api-async
                (if data "POST" "GET") path data
                (lambda (result)
                  (when (= generation discourse-hub-api-internal-connect-generation)
                    (condition-case err (funcall next result)
                      (user-error (message "Discourse Hub: %s" (error-message-string err))))))
                'connect site)
             (funcall next (if data (discourse-hub-api-internal-post path data site)
                             (discourse-hub-api-internal-get path site 15)))))
         (verify (username)
           (request
            "/session/current.json" nil
            (lambda (response)
              (let* ((user (alist-get 'current_user response))
                     (actual (alist-get 'username user)))
                (unless (and actual (or (null username) (equal (downcase actual) (downcase username))))
                  (user-error "Cannot verify account; check credentials and scope: %s"
                              (discourse-hub-api-error-message response)))
                (setf (discourse-hub-site-username site) actual
                      (discourse-hub-site-user-id site) (alist-get 'id user)
                      (discourse-hub-site-notification-count site) (alist-get 'unread_notifications user))
                (finish)))))
         (csrf (next)
           (request "/session/csrf.json" nil
                    (lambda (result)
                      (setf (discourse-hub-site-csrf-token site)
                            (or (alist-get 'csrf result) (user-error "Session unavailable")))
                      (funcall next)))))
      (if (eq method 'anonymous) (finish)
        (unless (or (string-prefix-p "https://" base) (member host '("localhost" "127.0.0.1" "[::1]")))
          (user-error "Use HTTPS for authenticated connections"))
        (let* ((auth (unless user-key
                       (discourse-hub-api-internal-get-auth-info
                        (if (eq method 'user-api-key) (concat "discourse:" base) host))))
               (username (plist-get auth :user))
               (secret (or user-key (plist-get auth :secret))))
          (unless secret
            (user-error "No %s credential; configure auth-source or M-x discourse-hub-authorize" method))
          (pcase method
            ((or 'user-api-key 'api-key)
             (setf (discourse-hub-site-api-key site) secret
                   (discourse-hub-site-username site) username)
             (verify username))
            ('session
             (when (and existing (eq (discourse-hub-site-auth-method existing) 'session))
               (discourse-hub-api-disconnect existing))
             (csrf
              (lambda ()
                (request
                 "/session.json" `((login . ,username) (password . ,secret))
                 (lambda (login)
                   (let ((user (alist-get 'username (alist-get 'user login))))
                     (cond
                      ((and user (discourse-hub-api-success-p login))
                       (csrf (lambda () (verify user))))
                      ((discourse-hub-api-internal-second-factor-p login)
                       (unless on-second-factor
                         (user-error "%s requires 2FA; use M-x discourse-hub-authorize" base))
                       (funcall on-second-factor base))
                      (t (user-error "Login failed; try M-x discourse-hub-authorize")))))))))
            (_ (user-error "Unknown Discourse authentication method"))))))))

(defun discourse-hub-api-disconnect (&optional site)
  "Disconnect from SITE (defaults to current site)."
  (let ((site (or site discourse-hub-internal-current-site)))
    (when site
      (when (buffer-live-p (discourse-hub-site-sidebar site))
        (with-current-buffer (discourse-hub-site-sidebar site)
          (run-hooks 'discourse-hub-api-disconnect-hook)))
      (setf (discourse-hub-site-disconnected site) t
            (discourse-hub-site-api-key site) nil
            (discourse-hub-site-csrf-token site) nil)
      (when (eq site discourse-hub-internal-current-site)
        (setq discourse-hub-internal-current-site nil))
      (when (eq site (gethash (discourse-hub-site-url site) discourse-hub-internal-sites))
        (remhash (discourse-hub-site-url site) discourse-hub-internal-sites)
        (run-hooks 'discourse-hub-sites-changed-hook)))))

;;; API endpoint wrappers

;; Categories

(defun discourse-hub-api-get-categories (&optional site)
  "Fetch all categories from SITE.
Returns a vector of category alists."
  (when-let* ((data (discourse-hub-api-internal-get "/categories.json" site))
              (cats (alist-get 'category_list data)))
    (alist-get 'categories cats)))

(defun discourse-hub-api-get-all-categories (&optional site)
  "Fetch ALL categories from SITE, including subcategories.
Uses the /site.json endpoint, which returns every category in a flat list.
Returns a list of category alists."
  (when-let* ((data (discourse-hub-api-internal-get "/site.json" site))
              (cats (alist-get 'categories data)))
    (append cats nil)))

;; Topics

(defun discourse-hub-api-get-latest-topics (&optional page site)
  "Fetch latest topics, optionally at PAGE, from SITE.
Returns an alist with `topic_list' containing `topics' vector."
  (let ((path (if (and page (> page 0))
                  (format "/latest.json?page=%d" page)
                "/latest.json")))
    (discourse-hub-api-internal-get path site)))

(defun discourse-hub-api-category-path (slug category-id)
  "Return the latest topics path for CATEGORY-ID using its full SLUG.
For subcategories SLUG includes the parent, as in \"general/site-feedback\"."
  (format "/c/%s/%d/l/latest.json" slug category-id))

(defun discourse-hub-api-get-category-topics (slug category-id &optional page site)
  "Fetch topics for full SLUG and CATEGORY-ID, optionally at PAGE, from SITE."
  (let ((path (discourse-hub-api-category-path slug category-id)))
    (discourse-hub-api-internal-get
     (if (and page (> page 0)) (format "%s?page=%d" path page) path) site)))

(defun discourse-hub-api-get-topic (topic-id &optional site)
  "Fetch a single topic by TOPIC-ID from SITE.
Returns the full topic alist including the post stream."
  (discourse-hub-api-internal-get (format "/t/%d.json" topic-id) site))

(defun discourse-hub-api-posts-path (topic-id post-ids)
  "Build the Rails array query for POST-IDS in TOPIC-ID."
  (format "/t/%d/posts.json?%s" topic-id
          (mapconcat (lambda (id) (format "post_ids%%5B%%5D=%d" id)) post-ids "&")))

(defun discourse-hub-api-get-topic-posts (topic-id post-ids &optional site)
  "Fetch specific posts by POST-IDS (list of ints) from TOPIC-ID on SITE."
  (discourse-hub-api-internal-get (discourse-hub-api-posts-path topic-id post-ids) site))

;; Posts

(defun discourse-hub-api-get-post (post-id &optional site)
  "Fetch a single post by POST-ID from SITE."
  (discourse-hub-api-internal-get (format "/posts/%d.json" post-id) site))

(defun discourse-hub-api-create-topic (title raw category-id &optional site)
  "Create a new topic with TITLE, RAW markdown body, in CATEGORY-ID on SITE."
  (discourse-hub-api-internal-post "/posts.json"
                                   `((title . ,title)
                                     (raw . ,raw)
                                     (category . ,category-id))
                                   site))

(defun discourse-hub-api-create-reply (topic-id raw &optional reply-to-post-number site)
  "Create a reply in TOPIC-ID with RAW body on SITE.
If REPLY-TO-POST-NUMBER is provided, this is a reply to that specific post."
  (let ((data `((topic_id . ,topic-id)
                (raw . ,raw))))
    (when reply-to-post-number
      (push (cons 'reply_to_post_number reply-to-post-number) data))
    (discourse-hub-api-internal-post "/posts.json" data site)))

(defun discourse-hub-api-update-post (post-id raw &optional site)
  "Update POST-ID with new RAW body on SITE."
  (discourse-hub-api-internal-put (format "/posts/%d.json" post-id)
                                  `((post (raw . ,raw)))
                                  site))

;; Actions (like, bookmark, etc.)

(defun discourse-hub-api-like-post (post-id &optional site)
  "Like POST-ID on SITE.  Post action type 2 = like."
  (discourse-hub-api-internal-post "/post_actions.json"
                                   `((id . ,post-id)
                                     (post_action_type_id . 2))
                                   site))

(defun discourse-hub-api-unlike-post (post-id &optional site)
  "Remove like from POST-ID on SITE."
  (discourse-hub-api-internal-delete
   (format "/post_actions/%d.json?post_action_type_id=2" post-id)
   site))

(defun discourse-hub-api-bookmark-topic (topic-id &optional site)
  "Bookmark TOPIC-ID on SITE."
  (discourse-hub-api-internal-post "/bookmarks.json"
                                   `((bookmarkable_type . "Topic") (bookmarkable_id . ,topic-id)) site))

;; Search

(defun discourse-hub-api-search (query &optional site)
  "Search for QUERY on SITE."
  (discourse-hub-api-internal-get
   (format "/search.json?q=%s" (url-hexify-string query))
   site))

;; User

(defun discourse-hub-api-search-users (term &optional site)
  "Search for usernames matching TERM on SITE.
Returns a list of user alists with `username' and `name' keys."
  (let ((result (discourse-hub-api-internal-get
                 (format "/u/search/users.json?term=%s"
                         (url-hexify-string (or term "")))
                 site)))
    (when result
      (append (alist-get 'users result) nil))))

(defun discourse-hub-api-get-user (username &optional site)
  "Fetch user profile for USERNAME from SITE."
  (discourse-hub-api-internal-get (format "/u/%s.json" username) site))

(defun discourse-hub-api-get-notifications (&optional site)
  "Fetch notifications for the authenticated user from SITE."
  (discourse-hub-api-internal-get "/notifications.json" site))

(defun discourse-hub-api-get-unread-topics (&optional site)
  "Fetch unread topics for the authenticated user from SITE."
  (discourse-hub-api-internal-get "/unread.json" site))

(defun discourse-hub-api-get-new-topics (&optional site)
  "Fetch new topics for the authenticated user from SITE."
  (discourse-hub-api-internal-get "/new.json" site))

(defun discourse-hub-api-get-user-topics (username &optional site)
  "Fetch topics created by USERNAME from SITE."
  (discourse-hub-api-internal-get (format "/topics/created-by/%s.json" username) site))

(defun discourse-hub-api-get-private-messages (username &optional site)
  "Fetch private messages for USERNAME from SITE."
  (discourse-hub-api-internal-get (format "/topics/private-messages/%s.json" username) site))

(defun discourse-hub-api-get-categories-with-counts (&optional site)
  "Fetch categories including subcategories with unread/new counts from SITE.
Returns a flat list of all categories including subcategories.
Uses a longer timeout because the response can be large."
  (when-let* ((data (discourse-hub-api-internal-get
                     "/categories.json?include_subcategories=true"
                     site
                     60))
              (cats (alist-get 'category_list data))
              (top-cats (alist-get 'categories cats)))
    ;; Flatten: collect top-level categories and their subcategories
    (let ((all-cats nil))
      (seq-doseq (cat (if (vectorp top-cats) top-cats (vconcat top-cats)))
        (push cat all-cats)
        ;; Check for subcategory_list (vector of sub-category alists)
        (let ((subcats (alist-get 'subcategory_list cat)))
          (when subcats
            (seq-doseq (sub (if (vectorp subcats) subcats (vconcat subcats)))
              (push sub all-cats)))))
      (nreverse all-cats))))

;;; File uploads

(defun discourse-hub-api-upload-file (file-path callback &optional site)
  "Upload FILE-PATH to SITE asynchronously and pass its result to CALLBACK."
  (let* ((boundary (format "discourse-hub-%x-%x" (random most-positive-fixnum)
                           (random most-positive-fixnum)))
         (prefix (make-string 2 ?-))
         (delimiter (concat prefix boundary))
         (filename (replace-regexp-in-string "[\"\r\n\\\\]" "_" (file-name-nondirectory file-path)))
         (body (with-temp-buffer
                 (set-buffer-multibyte nil)
                 (insert delimiter "\r\nContent-Disposition: form-data; name=\"type\"\r\n\r\ncomposer\r\n"
                         delimiter "\r\nContent-Disposition: form-data; name=\"file\"; filename=\""
                         (encode-coding-string filename 'utf-8)
                         "\"\r\nContent-Type: application/octet-stream\r\n\r\n")
                 (save-excursion (insert-file-contents-literally file-path))
                 (goto-char (point-max))
                 (insert "\r\n" delimiter prefix "\r\n")
                 (buffer-string))))
    (discourse-hub-api-async "POST" "/uploads.json" body callback nil site
                             (concat "multipart/form-data; boundary=" boundary))))

(provide 'discourse-hub-api)

;;; discourse-hub-api.el ends here
