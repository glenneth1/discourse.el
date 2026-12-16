;;; discourse-hub-compose.el --- Compose new topics and replies  -*- lexical-binding: t; coding: utf-8 -*-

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

;; Compose Markdown topics, replies and edits.  Drafts stay in memory
;; unless a local draft directory is configured.  File uploads are
;; immediate, but submitting or discarding the post requires confirmation.

;;; Code:

(require 'cl-lib)
(require 'discourse-hub-api)

(declare-function discourse-hub-ui-show-topic "discourse-hub-ui" (topic-id &optional number site))
(declare-function discourse-hub-ui-internal-refresh-after-post "discourse-hub-ui" (&optional topic-id))
(declare-function discourse-hub-ui-internal-render-html "discourse-hub-ui" (html))

(defvar discourse-hub-compose-after-send-hook nil
  "Hook run after a post is successfully sent.
Each function receives the topic id of the newly created or replied-to topic.")

;;; Customization

(defgroup discourse-hub-compose nil
  "Discourse compose settings."
  :group 'discourse-hub
  :prefix "discourse-hub-compose-")

(defcustom discourse-hub-compose-use-markdown-mode t
  "If non-nil and `markdown-mode' is available, use it for compose buffers."
  :type 'boolean
  :group 'discourse-hub-compose)

(defcustom discourse-hub-compose-fill-column 72
  "Fill column for compose buffers."
  :type 'integer
  :group 'discourse-hub-compose)

;;; Buffer-local state

(defvar-local discourse-hub-compose-internal-type nil
  "Type of compose: `new-topic' or `reply'.")

(defvar-local discourse-hub-compose-internal-category-id nil
  "Category ID for new topics.")

(defvar-local discourse-hub-compose-internal-category-name nil
  "Category name for new topics.")

(defvar-local discourse-hub-compose-internal-topic-id nil
  "Topic ID for replies.")

(defvar-local discourse-hub-compose-internal-reply-to-post-number nil
  "Post number being replied to, or nil for topic-level reply.")

(defvar-local discourse-hub-compose-internal-title nil
  "Title for new topics (stored in header), or topic title for replies.")

(defvar-local discourse-hub-compose-internal-post-id nil)
(defvar-local discourse-hub-compose-internal-original nil)
(defvar-local discourse-hub-compose-internal-sending nil)
(defvar-local discourse-hub-compose-internal-draft nil)
(defvar-local discourse-hub-compose-internal-timer nil)
(defvar-local discourse-hub-compose-internal-uploads 0)
(defvar-local discourse-hub-compose-internal-min-tags 0)

(defcustom discourse-hub-compose-draft-directory nil
  "Directory for automatic local drafts, or nil for in-memory drafts only.
Drafts may contain private messages and are stored as plain text."
  :type '(choice (const nil) directory) :group 'discourse-hub-compose)

;;; Compose mode

(defvar discourse-hub-compose-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'discourse-hub-compose-send)
    (define-key map (kbd "C-c C-k") #'discourse-hub-compose-cancel)
    (define-key map (kbd "C-c C-p") #'discourse-hub-compose-preview)
    (define-key map (kbd "C-c C-i") #'discourse-hub-compose-attach-file)
    (define-key map (kbd "C-c C-s") #'discourse-hub-compose-save)
    map)
  "Keymap for `discourse-hub-compose-mode'.")

(define-derived-mode discourse-hub-compose-mode text-mode "Discourse Hub-Compose"
  "Major mode for composing Discourse posts.
Discourse uses Markdown for formatting.

\\{discourse-hub-compose-mode-map}"
  (setq-local fill-column discourse-hub-compose-fill-column)
  ;; Try to activate markdown-mode features if available
  (when (and discourse-hub-compose-use-markdown-mode
             (fboundp 'markdown-mode))
    (markdown-mode)
    ;; Re-apply our keymap on top
    (use-local-map (let ((map (make-sparse-keymap)))
                     (set-keymap-parent map (current-local-map))
                     (define-key map (kbd "C-c C-c") #'discourse-hub-compose-send)
                     (define-key map (kbd "C-c C-k") #'discourse-hub-compose-cancel)
                     (define-key map (kbd "C-c C-p") #'discourse-hub-compose-preview)
                     (define-key map (kbd "C-c C-i") #'discourse-hub-compose-attach-file)
                     (define-key map (kbd "C-c C-s") #'discourse-hub-compose-save)
                     map)))
  ;; @mention username completion
  (add-hook 'completion-at-point-functions
            #'discourse-hub-compose-internal-mention-capf nil t))

;;; Entry points

(defun discourse-hub-compose-internal-start (label)
  "Create a unique draft for LABEL in the originating account."
  (let* ((site (discourse-hub-site-current))
         (buf (generate-new-buffer (format "*Discourse Hub: %s - %s*"
                                           (discourse-hub-site-label site) label))))
    (with-current-buffer buf
      (discourse-hub-compose-mode)
      (setq discourse-hub-buffer-site site
            header-line-format " Markdown | C-c C-c: send   C-c C-k: cancel   C-c C-i: attach   C-c C-p: preview")
      (when discourse-hub-compose-draft-directory
        (add-hook 'after-change-functions #'discourse-hub-compose-internal-schedule nil t)
        (add-hook 'kill-buffer-hook #'discourse-hub-compose-internal-save-on-close nil t)))
    buf))

(defun discourse-hub-compose-internal-schedule (&rest _)
  "Debounce draft saves."
  (when discourse-hub-compose-internal-timer (cancel-timer discourse-hub-compose-internal-timer))
  (setq discourse-hub-compose-internal-timer
        (run-with-idle-timer 3 nil
                             (lambda (buf)
                               (when (buffer-live-p buf)
                                 (with-current-buffer buf (discourse-hub-compose-save))))
                             (current-buffer))))

(defun discourse-hub-compose-internal-directory ()
  "Account-specific directory without forum text in the filename."
  (unless discourse-hub-compose-draft-directory
    (user-error "Set discourse-hub-compose-draft-directory to enable disk drafts"))
  (expand-file-name (secure-hash 'sha256 (discourse-hub-site-label discourse-hub-buffer-site))
                    discourse-hub-compose-draft-directory))

(defun discourse-hub-compose-save ()
  "Save this draft locally."
  (interactive)
  (let* ((dir (discourse-hub-compose-internal-directory))
         (data (list discourse-hub-compose-internal-type discourse-hub-compose-internal-topic-id
                     discourse-hub-compose-internal-reply-to-post-number discourse-hub-compose-internal-category-id
                     discourse-hub-compose-internal-category-name discourse-hub-compose-internal-post-id
                     discourse-hub-compose-internal-original (buffer-substring-no-properties (point-min) (point-max))
                     discourse-hub-compose-internal-min-tags)))
    (make-directory dir t)
    (unless discourse-hub-compose-internal-draft
      (setq discourse-hub-compose-internal-draft (make-temp-file (expand-file-name "draft-" dir))))
    (let ((print-length nil) (print-level nil) (coding-system-for-write 'utf-8-unix))
      (with-temp-file discourse-hub-compose-internal-draft (prin1 data (current-buffer))))))

(defun discourse-hub-compose-internal-save-on-close ()
  "Preserve an unfinished draft when its buffer closes."
  (when discourse-hub-compose-internal-timer (cancel-timer discourse-hub-compose-internal-timer))
  (when discourse-hub-compose-internal-type (discourse-hub-compose-save)))

(defun discourse-hub-compose-internal-finish ()
  "Retire a sent or explicitly discarded draft."
  (setq discourse-hub-compose-internal-type nil)
  (when (and discourse-hub-compose-internal-draft (file-exists-p discourse-hub-compose-internal-draft))
    (delete-file discourse-hub-compose-internal-draft))
  (kill-buffer (current-buffer)))

(defun discourse-hub-compose-drafts ()
  "Select a live or saved draft belonging to this account."
  (interactive)
  (let* ((site (discourse-hub-site-current))
         (live (seq-filter (lambda (buf)
                             (and (eq (buffer-local-value 'discourse-hub-buffer-site buf) site)
                                  (buffer-local-value 'discourse-hub-compose-internal-type buf)))
                           (buffer-list)))
         (dir (and discourse-hub-compose-draft-directory (discourse-hub-compose-internal-directory)))
         (choices (mapcar (lambda (buf) (cons (buffer-name buf) buf)) live)))
    (when (and dir (file-directory-p dir))
      (dolist (file (directory-files dir t "\\`draft-"))
        (unless (seq-some (lambda (buf) (equal file (buffer-local-value 'discourse-hub-compose-internal-draft buf))) live)
          (push (cons (file-name-nondirectory file) file) choices))))
    (unless choices (user-error "No drafts for this account"))
    (let ((choice (cdr (assoc (completing-read "Draft: " choices nil t) choices))))
      (if (bufferp choice) (pop-to-buffer choice)
        (let ((data (with-temp-buffer (insert-file-contents choice) (read (current-buffer)))))
          (pop-to-buffer (discourse-hub-compose-internal-start "Recovered draft"))
          (setq discourse-hub-compose-internal-draft choice
                discourse-hub-compose-internal-type (nth 0 data)
                discourse-hub-compose-internal-topic-id (nth 1 data)
                discourse-hub-compose-internal-reply-to-post-number (nth 2 data)
                discourse-hub-compose-internal-category-id (nth 3 data)
                discourse-hub-compose-internal-category-name (nth 4 data)
                discourse-hub-compose-internal-post-id (nth 5 data)
                discourse-hub-compose-internal-original (nth 6 data)
                discourse-hub-compose-internal-min-tags (or (nth 8 data) 0))
          (insert (nth 7 data)))))))

(defun discourse-hub-compose-internal-new-topic (category-id &optional category-name category)
  "Start a topic in CATEGORY-ID with CATEGORY-NAME and CATEGORY metadata."
  (let ((buf (discourse-hub-compose-internal-start
              (format "New Topic in %s"
                      (or category-name (format "cat:%d" category-id))))))
    (with-current-buffer buf
      (setq discourse-hub-compose-internal-type 'new-topic
            discourse-hub-compose-internal-category-id category-id
            discourse-hub-compose-internal-category-name category-name
            discourse-hub-compose-internal-min-tags (or (alist-get 'minimum_required_tags category) 0))
      (erase-buffer)
      (insert "Title: \n")
      (insert "Tags: \n")
      (insert (make-string 40 ?─) "\n")
      (when-let* ((template (alist-get 'topic_template category)))
        (insert template))
      (goto-char (point-min))
      (end-of-line))
    (switch-to-buffer buf)))

(defun discourse-hub-compose-internal-reply (topic-id &optional reply-to-post-number
                                                      topic-title reply-to-username)
  "Open a compose buffer for a reply in TOPIC-ID.
If REPLY-TO-POST-NUMBER is non-nil, this is a reply to that specific post.
TOPIC-TITLE and REPLY-TO-USERNAME are used for display."
  (let* ((label (if reply-to-post-number
                    (format "Reply to %s #%d"
                            (or reply-to-username "post")
                            reply-to-post-number)
                  (format "Reply to: %s" (or topic-title "topic"))))
         (buf (discourse-hub-compose-internal-start label)))
    (with-current-buffer buf
      (setq discourse-hub-compose-internal-type 'reply
            discourse-hub-compose-internal-topic-id topic-id
            discourse-hub-compose-internal-reply-to-post-number reply-to-post-number
            discourse-hub-compose-internal-title topic-title)
      (erase-buffer)
      (goto-char (point-max)))
    (switch-to-buffer buf)))

;;; Send / Cancel

(defun discourse-hub-compose-edit (post)
  "Edit POST using its original raw Markdown as a conflict check."
  (let ((buf (discourse-hub-compose-internal-start (format "Edit #%d" (alist-get 'post_number post)))))
    (with-current-buffer buf
      (setq discourse-hub-compose-internal-type 'edit
            discourse-hub-compose-internal-topic-id (alist-get 'topic_id post)
            discourse-hub-compose-internal-post-id (alist-get 'id post)
            discourse-hub-compose-internal-original (alist-get 'raw post))
      (insert discourse-hub-compose-internal-original))
    (pop-to-buffer buf)))

(defun discourse-hub-compose-internal-extract-title ()
  "Extract the title from the compose buffer header line.
Returns the title string or nil."
  (save-excursion
    (goto-char (point-min))
    (when (looking-at "Title:[ \t]*\\(.*\\)$")
      (let ((title (string-trim (match-string 1))))
        (when (> (length title) 0) title)))))

(defun discourse-hub-compose-internal-new-data (body)
  "Build the new topic payload from the header and BODY."
  (let* ((title (or (discourse-hub-compose-internal-extract-title) (user-error "A title is required")))
         (tags (save-excursion
                 (goto-char (point-min))
                 (forward-line)
                 (when (looking-at "Tags:[ \t]*\\(.*\\)$")
                   (delete-dups (split-string (match-string-no-properties 1) "[, \t]+" t))))))
    (when (< (length tags) discourse-hub-compose-internal-min-tags)
      (user-error "This category requires at least %d tags" discourse-hub-compose-internal-min-tags))
    `((title . ,title) (raw . ,body) (category . ,discourse-hub-compose-internal-category-id)
      ,@(when tags `((tags . ,(vconcat tags)))))))

(defun discourse-hub-compose-internal-extract-body ()
  "Extract the body text from the compose buffer.
Strips the header/separator lines for new topics."
  (save-excursion
    (goto-char (point-min))
    (let ((body-start (point-min)))
      ;; For new topics, skip past the Title: line and separator
      (when (eq discourse-hub-compose-internal-type 'new-topic)
        (unless (re-search-forward "^─+" nil t) (user-error "Missing topic header separator"))
        (forward-line 1)
        (setq body-start (point)))
      ;; Older saved drafts included the compose hints as HTML comments.
      (goto-char body-start)
      (while (and (not (eq discourse-hub-compose-internal-type 'edit)) (not (eobp))
                  (looking-at "^[ \t]*<!-\\{2\\}.*-\\{2\\}>[ \t]*$"))
        (forward-line 1)
        (setq body-start (point)))
      ;; Skip leading blank lines
      (goto-char body-start)
      (while (and (not (eobp)) (looking-at "^\\s-*$"))
        (forward-line 1)
        (setq body-start (point)))
      (if (eq discourse-hub-compose-internal-type 'edit)
          (buffer-substring-no-properties (point-min) (point-max))
        (string-trim-right (buffer-substring-no-properties body-start (point-max)))))))

(defun discourse-hub-compose-internal-submitted (result tick)
  "Handle RESULT without discarding edits after modification TICK."
  (setq discourse-hub-compose-internal-sending nil)
  (let* ((post (or (alist-get 'post result) result))
         (topic (or (alist-get 'topic_id post) discourse-hub-compose-internal-topic-id))
         (queued (equal (alist-get 'action result) "enqueued"))
         (site discourse-hub-buffer-site)
         (selected (eq (window-buffer (selected-window)) (current-buffer))))
    (cond
     ((not (discourse-hub-api-success-p result))
      (message "Draft retained: %s" (discourse-hub-api-error-message result)))
     ((not (or queued (and topic (alist-get 'id post))))
      (message "Unconfirmed response; check the forum before resending"))
     ((/= tick (buffer-chars-modified-tick))
      (message "Submitted earlier version; newer edits retained"))
     (t
      (discourse-hub-compose-internal-finish)
      (if queued (message "Submitted for moderator approval")
        (with-temp-buffer
          (setq discourse-hub-buffer-site site)
          (when selected (discourse-hub-ui-show-topic topic (alist-get 'post_number post)))
          (discourse-hub-ui-internal-refresh-after-post topic)
          (run-hook-with-args 'discourse-hub-compose-after-send-hook topic))
        (message "Post published"))))))

(defun discourse-hub-compose-send ()
  "Validate and submit this draft to its original forum."
  (interactive)
  (when discourse-hub-compose-internal-sending (user-error "Already sending this draft"))
  (when (> discourse-hub-compose-internal-uploads 0) (user-error "Wait for attachments to finish"))
  (let* ((site (discourse-hub-site-current))
         (body (discourse-hub-compose-internal-extract-body))
         (edit (eq discourse-hub-compose-internal-type 'edit))
         (tick (buffer-chars-modified-tick))
         (data
          (pcase discourse-hub-compose-internal-type
            ('new-topic (discourse-hub-compose-internal-new-data body))
            ('reply
             `((topic_id . ,discourse-hub-compose-internal-topic-id) (raw . ,body)
               ,@(when discourse-hub-compose-internal-reply-to-post-number
                   `((reply_to_post_number . ,discourse-hub-compose-internal-reply-to-post-number)))))
            ('edit `((post (raw . ,body) (original_text . ,discourse-hub-compose-internal-original))))
            (_ (user-error "Not a draft")))))
    (when (string-blank-p body) (user-error "Cannot send an empty post"))
    (when (yes-or-no-p (format "Submit %s to %s (%s)? " discourse-hub-compose-internal-type
                               (discourse-hub-site-label site)
                               (or discourse-hub-compose-internal-category-name discourse-hub-compose-internal-topic-id)))
      (setq discourse-hub-compose-internal-sending t)
      (condition-case err
          (discourse-hub-api-async
           (if edit "PUT" "POST")
           (if edit (format "/posts/%d.json" discourse-hub-compose-internal-post-id) "/posts.json")
           data (lambda (result) (discourse-hub-compose-internal-submitted result tick)) nil site)
        (error (setq discourse-hub-compose-internal-sending nil) (signal (car err) (cdr err)))))))

(defun discourse-hub-compose-cancel ()
  "Cancel composing and kill the compose buffer."
  (interactive)
  (when discourse-hub-compose-internal-sending (user-error "Submission in progress"))
  (when (yes-or-no-p "Discard this draft? ")
    (discourse-hub-compose-internal-finish)))

(defun discourse-hub-compose-preview ()
  "Preview Markdown with cmark and libxml, or display the source."
  (interactive)
  (let ((body (discourse-hub-compose-internal-extract-body))
        (title (when (eq discourse-hub-compose-internal-type 'new-topic)
                 (discourse-hub-compose-internal-extract-title))))
    (with-current-buffer (get-buffer-create "*Discourse Hub: Preview*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (when title
          (insert (propertize title 'face '(:weight bold :height 1.2)) "\n\n"))
        (if (and (executable-find "cmark") (fboundp 'libxml-parse-html-region))
            (with-temp-buffer
              (insert body)
              (if (zerop (call-process-region (point-min) (point-max) "cmark" t t))
                  (let ((html (buffer-string)))
                    (with-current-buffer "*Discourse Hub: Preview*"
                      (insert (discourse-hub-ui-internal-render-html html))))
                (user-error "Markdown preview failed")))
          (insert body))
        (goto-char (point-min))
        (special-mode))
      (display-buffer (current-buffer)))))

;;; @mention username completion

(defvar-local discourse-hub-compose-internal-user-cache nil
  "Cache of (TIMESTAMP . USERS-ALIST) for mention completion.")

(defvar discourse-hub-compose-internal-user-cache-ttl 30
  "Seconds to cache user search results.")

(defvar-local discourse-hub-compose-internal-query nil)

(defun discourse-hub-compose-internal-search-users (term)
  "Search for users matching TERM, with caching."
  (let* ((now (float-time))
         (cached discourse-hub-compose-internal-user-cache)
         (cache-key (downcase (or term ""))))
    ;; Return cached if same prefix and fresh
    (if (and cached
             (string-prefix-p (car cached) cache-key)
             (< (- now (cadr cached)) discourse-hub-compose-internal-user-cache-ttl))
        (cddr cached)
      (unless (equal discourse-hub-compose-internal-query cache-key)
        (setq discourse-hub-compose-internal-query cache-key)
        (discourse-hub-api-async
         "GET" (format "/u/search/users.json?term=%s" (url-hexify-string term)) nil
         (lambda (result)
           (setq discourse-hub-compose-internal-query nil)
           (when (discourse-hub-api-success-p result)
             (setq discourse-hub-compose-internal-user-cache
                   (cons cache-key (cons now (append (alist-get 'users result) nil))))
             (when (and (eq (window-buffer (selected-window)) (current-buffer))
                        (looking-back (concat "@" (regexp-quote term)) (line-beginning-position)))
               (completion-at-point))))
         'mentions))
      nil)))

(defun discourse-hub-compose-internal-mention-capf ()
  "Completion-at-point function for @mentions in compose buffers."
  (when-let* ((end (point))
              (start (save-excursion
                       (when (re-search-backward "@\\([A-Za-z0-9_.-]*\\)\\="
                                                 (line-beginning-position) t)
                         (1+ (match-beginning 0))))))
    (let ((prefix (buffer-substring-no-properties start end)))
      (list start end
            (completion-table-dynamic
             (lambda (_)
               (mapcar (lambda (u) (alist-get 'username u))
                       (discourse-hub-compose-internal-search-users prefix))))
            :annotation-function
            (lambda (candidate)
              (when-let* ((users (cddr discourse-hub-compose-internal-user-cache))
                          (user (seq-find
                                 (lambda (u)
                                   (string= (alist-get 'username u) candidate))
                                 users))
                          (name (alist-get 'name user)))
                (when (and name (not (string= name "")))
                  (format "  (%s)" name))))
            :exclusive 'no))))

;;; File/Image attachments

(defun discourse-hub-compose-internal-image-p (filename)
  "Return non-nil if FILENAME looks like an image."
  (let ((ext (downcase (or (file-name-extension filename) ""))))
    (member ext '("jpg" "jpeg" "png" "gif" "webp" "svg" "bmp" "ico"))))

(defun discourse-hub-compose-attach-file (file-path)
  "Upload FILE-PATH to Discourse and insert a markdown link at point.
For images, inserts ![name](url).  For other files, inserts [name](url).
Prompts for a file path interactively."
  (interactive
   (list (read-file-name "Attach file: " nil nil t)))
  (unless (file-exists-p file-path)
    (user-error "File does not exist: %s" file-path))
  (let ((marker (copy-marker (point) t))
        (site (discourse-hub-site-current)))
    (cl-incf discourse-hub-compose-internal-uploads)
    (condition-case err
        (discourse-hub-api-upload-file
         file-path
         (lambda (result)
           (cl-decf discourse-hub-compose-internal-uploads)
           (let* ((path (or (alist-get 'short_url result) (alist-get 'url result)))
                  (name (or (alist-get 'original_filename result) (file-name-nondirectory file-path))))
             (if (and (discourse-hub-api-success-p result) (stringp path) (not (string-empty-p path)))
                 (save-excursion
                   (goto-char marker)
                   (insert (format (if (discourse-hub-compose-internal-image-p name)
                                       "![%s](%s)" "[%s|attachment](%s)")
                                   name (if (string-prefix-p "upload://" path) path
                                          (url-expand-file-name path (concat (discourse-hub-site-url site) "/"))))))
               (message "Upload failed: %s" (discourse-hub-api-error-message result))))
           (set-marker marker nil))
         site)
      (error (cl-decf discourse-hub-compose-internal-uploads) (signal (car err) (cdr err))))))

(provide 'discourse-hub-compose)

;;; discourse-hub-compose.el ends here
