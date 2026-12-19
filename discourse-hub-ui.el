;;; discourse-hub-ui.el --- Buffer-based UI for Discourse  -*- lexical-binding: t; coding: utf-8 -*-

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

;; Buffer-based UI for browsing Discourse forums.
;; Provides the following views:
;;   - Forum sidebar with navigation, categories and account counts
;;   - Topic list (tabulated-list-mode)
;;   - Incrementally loaded topic threads, search and notifications

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'sgml-mode)
(require 'tabulated-list)
(require 'shr)
(require 'url-expand)
(require 'discourse-hub-api)
(require 'discourse-hub-state)

(declare-function discourse-hub-compose-internal-reply "discourse-hub-compose" (topic-id &optional reply-to-post-number topic-title reply-to-username))
(declare-function discourse-hub-compose-internal-new-topic "discourse-hub-compose" (category-id &optional category-name category))
(declare-function discourse-hub-compose-drafts "discourse-hub-compose" ())
(declare-function discourse-hub-compose-edit "discourse-hub-compose" (post))
(declare-function discourse-hub-forum-urls "discourse-hub" ())
(declare-function discourse-hub-switch-site "discourse-hub" (url))

;;; Customization

(defgroup discourse-hub-ui nil
  "Discourse UI settings."
  :group 'discourse-hub
  :prefix "discourse-hub-ui-")

(defcustom discourse-hub-ui-render-html 'auto
  "How to display HTML in posts and local Markdown previews.
Use `auto' for `shr' with a plain-text fallback, `plain-text' to
always use the fallback, or `raw' to inspect the original HTML.
For compatibility, t means `auto' and nil means `raw'."
  :type '(choice (const auto) (const plain-text) (const raw)
                 (const :tag "Automatic (legacy)" t)
                 (const :tag "Raw HTML (legacy)" nil))
  :group 'discourse-hub-ui)

(defcustom discourse-hub-ui-sidebar-width 35
  "Width of the sidebar window in columns."
  :type 'integer
  :group 'discourse-hub-ui)

(defun discourse-hub-ui-internal-sidebar (&optional site)
  "Return the sidebar belonging to SITE or the current account."
  (discourse-hub-site-sidebar (discourse-hub-site-current site)))

(defface discourse-hub-ui-category-face
  '((t :inherit font-lock-keyword-face))
  "Face for category names."
  :group 'discourse-hub-ui)

(defface discourse-hub-ui-topic-title-face
  '((t :inherit font-lock-function-name-face))
  "Face for topic titles."
  :group 'discourse-hub-ui)

(defface discourse-hub-ui-pinned-face
  '((t :inherit font-lock-warning-face))
  "Face for pinned topics."
  :group 'discourse-hub-ui)

(defface discourse-hub-ui-author-face
  '((t :inherit font-lock-variable-name-face))
  "Face for post author names."
  :group 'discourse-hub-ui)

(defface discourse-hub-ui-date-face
  '((t :inherit font-lock-comment-face))
  "Face for dates."
  :group 'discourse-hub-ui)

(defface discourse-hub-ui-unread-face
  '((((class color) (background dark))
     :weight bold :foreground "#51afef")
    (((class color) (background light))
     :weight bold :foreground "#0054b6")
    (t :weight bold))
  "Face for unread/unseen topics."
  :group 'discourse-hub-ui)

(defface discourse-hub-ui-read-face
  '((t :inherit shadow))
  "Face for already-read topics."
  :group 'discourse-hub-ui)

(defface discourse-hub-ui-post-separator-face
  '((t :inherit font-lock-comment-face))
  "Face for the separator between posts."
  :group 'discourse-hub-ui)

(defface discourse-hub-ui-likes-face
  '((t :inherit font-lock-constant-face))
  "Face for like counts."
  :group 'discourse-hub-ui)

;;; Time formatting (ported from nndiscourse)

(defun discourse-hub-ui-internal-dense-time (time)
  "Convert TIME to a floating point number.
Written by John Wiegley (https://github.com/jwiegley/dot-emacs)."
  (float-time time))

(defun discourse-hub-ui-internal-format-time-elapsed (date-string)
  "Return human-readable time elapsed since DATE-STRING."
  (condition-case nil
      (if (not (and date-string (> (length date-string) 0))) "?"
        (let* ((then (float-time (date-to-time date-string)))
               (now (float-time (current-time)))
               (diff (- now then)))
          (cond
           ((>= diff (* 86400 365))
            (format "%dy" (floor (/ diff (* 86400 365)))))
           ((>= diff (* 86400 30))
            (format "%dmo" (floor (/ diff (* 86400 30)))))
           ((>= diff (* 86400 7))
            (format "%dw" (floor (/ diff (* 86400 7)))))
           ((>= diff 86400)
            (format "%dd" (floor (/ diff 86400))))
           ((>= diff 3600)
            (format "%dh" (floor (/ diff 3600))))
           ((>= diff 60)
            (format "%dm" (floor (/ diff 60))))
           (t (format "%ds" (floor diff))))))
    (error "?")))

;;; HTML rendering

(defconst discourse-hub-ui-internal-extra-entities
  '(("lsquo" . 8216) ("rsquo" . 8217) ("ldquo" . 8220) ("rdquo" . 8221)
    ("ndash" . 8211) ("mdash" . 8212) ("hellip" . 8230) ("bull" . 8226)
    ("rarr" . 8594) ("larr" . 8592) ("euro" . 8364) ("trade" . 8482)
    ("times" . 215) ("le" . 8804) ("ge" . 8805) ("ne" . 8800))
  "Common HTML characters missing from or different in `sgml-char-names'.")

(defun discourse-hub-ui-internal-decode-entities (text)
  "Decode numeric and common named HTML entities once in TEXT."
  (replace-regexp-in-string
   "&#?[[:alnum:]]+;"
   (lambda (entity)
     (let* ((name (substring entity 1 -1))
            (code (cond
                   ((string-match-p "\\`#[xX][[:xdigit:]]+\\'" name)
                    (string-to-number (substring name 2) 16))
                   ((string-match-p "\\`#[0-9]+\\'" name)
                    (string-to-number (substring name 1)))
                   (t (or (cdr (assoc name discourse-hub-ui-internal-extra-entities))
                          (cl-position name sgml-char-names :test #'equal))))))
       (if (and code (<= 1 code #x10ffff) (not (<= #xd800 code #xdfff)))
           (char-to-string code)
         entity)))
   text t t))

(defun discourse-hub-ui-internal-attribute (tag name)
  "Read the value of attribute NAME in the HTML opening TAG."
  (when (string-match (concat "[[:space:]]" name "[[:space:]]*=[[:space:]]*"
                              "\\(?:\"\\([^\"]*\\)\"\\|'\\([^']*\\)'\\|\\([^ \t\r\n>]+\\)\\)")
                      tag)
    (discourse-hub-ui-internal-decode-entities
     (or (match-string 1 tag) (match-string 2 tag) (match-string 3 tag)))))

(defconst discourse-hub-ui-internal-tag-regexp
  (rx "<" (or (seq "!" (= 2 "-"))
              (seq (group (? "/") alpha (* (or alnum "-" ":")))
                   (? space (* (or (not (in "<>\"'")) (seq "\"" (* (not (in "\""))) "\"")
                                    (seq "'" (* (not (in "'"))) "'"))))
                   (? "/") ">")))
  "Match a tag in cooked HTML, allowing quoted attributes to contain `>'.")

(defun discourse-hub-ui-internal-plain-text (html base)
  "Convert cooked HTML to readable text, resolving links against BASE."
  (with-temp-buffer
    (let ((pos 0) (case-fold-search t) (depth 0) lists pre code link link-start space)
      (cl-labels
          ((line ()
             (setq space nil)
             (unless (bolp) (insert "\n")))
           (paragraph ()
             (line)
             (unless (or (bobp) (eq (char-before (1- (point))) ?\n))
               (insert "\n")))
           (emit (text)
             (unless (string-empty-p text)
               (when (and (bolp) (> depth 0)) (insert (make-string depth ?>) " "))
               (when (and space (not (bolp)) (not (eq (char-before) ?\s))) (insert " "))
               (setq space nil)
               (insert text)))
           (content (text)
             ;; Tokenize before decoding so escaped code never becomes markup.
             (setq text (discourse-hub-ui-internal-decode-entities text))
             (if (or pre code)
                 (let ((lines (split-string text "\n" nil)))
                   (emit (car lines))
                   (dolist (part (cdr lines)) (insert "\n") (emit part)))
               (setq text (replace-regexp-in-string "[ \t\r\n]+" " " text))
               (when (string-prefix-p " " text) (setq space t))
               (emit (string-trim text))
               (when (string-suffix-p " " text) (setq space t)))))
        (while (string-match discourse-hub-ui-internal-tag-regexp html pos)
          (let ((tag (match-string 0 html))
                (name (downcase (or (match-string 1 html) "comment")))
                (start (match-beginning 0))
                (end (match-end 0)))
            (content (substring html pos start))
            (setq pos end)
            (pcase name
              ((or "comment" "script" "style")
               (let ((close (if (equal name "comment") (rx (= 2 "-") ">")
                              (concat "</" name ">"))))
                 (setq pos (if (string-match close html pos) (match-end 0) (length html)))))
              ;; Keep the first paragraph of a list item beside its marker.
              ("p" (unless (or pre (and lists (not (bolp)))) (paragraph)))
              ("/p" (unless pre (if lists (line) (paragraph))))
              ((or "div" "/div" "hr" "/h1" "/h2" "/h3" "/h4" "/h5" "/h6")
               (unless pre (paragraph)))
              ("br" (setq space nil) (insert "\n"))
              ((or "tr" "/tr") (line))
              ((or "/td" "/th") (setq space t))
              ("blockquote" (paragraph) (cl-incf depth))
              ("/blockquote" (paragraph) (setq depth (max 0 (1- depth))))
              ("pre" (paragraph) (setq pre t))
              ("/pre" (setq pre nil) (paragraph))
              ((or "code" "/code")
               (unless pre (emit "`") (setq code (equal name "code"))))
              ((or "ol" "ul")
               (if lists (line) (paragraph))
               (push (and (equal name "ol")
                          (string-to-number (or (discourse-hub-ui-internal-attribute tag "start") "1")))
                     lists))
              ((or "/ol" "/ul") (pop lists) (if lists (line) (paragraph)))
              ("li"
               (line)
               (emit (concat (make-string (* 2 (max 0 (1- (length lists)))) ?\s)
                             (if (car lists) (prog1 (format "%d. " (car lists)) (cl-incf (car lists)))
                               "- "))))
              ("/li" (line))
              ("a"
               (setq link (discourse-hub-ui-internal-attribute tag "href")
                     link-start (point)))
              ("/a"
               (when (and link (not (string-empty-p link)))
                 (let ((url (if base (or (ignore-errors (url-expand-file-name link base)) link) link)))
                   (unless (equal url (string-trim (buffer-substring link-start (point))))
                     (emit (if (= link-start (point)) url (format " (%s)" url))))))
               (setq link nil))
              ("img" (emit (or (discourse-hub-ui-internal-attribute tag "alt") ""))))))
        (content (substring html pos))
        (string-trim (buffer-string) "\n+" "\n+")))))

(defun discourse-hub-ui-internal-try-shr (html base)
  "Insert HTML with `shr' relative to BASE, returning nil on failure."
  (when (and (fboundp 'libxml-parse-html-region)
             (fboundp 'libxml-available-p) (libxml-available-p))
    (condition-case nil
        (when-let* ((dom (with-temp-buffer
                           (insert html)
                           (libxml-parse-html-region (point-min) (point-max)))))
          (let ((shr-width (min (- (window-width) 4) 80))
                (shr-use-fonts nil))
            ;; Roll back partial output before falling back to plain text.
            (atomic-change-group
              (shr-insert-document (if base `(html nil (base ((href . ,base))) ,dom) dom)))
            t))
      (error nil))))

(defun discourse-hub-ui-internal-insert-html (html site)
  "Insert HTML from SITE using the selected rendering mode."
  (let ((base (when site (concat (discourse-hub-site-url site) "/"))))
    (if (memq discourse-hub-ui-render-html '(nil raw))
        (insert html)
      (unless (and (not (eq discourse-hub-ui-render-html 'plain-text))
                   (discourse-hub-ui-internal-try-shr html base))
        (insert (discourse-hub-ui-internal-plain-text html base))))))

;; ======================================================================
;;; Category List View (Sidebar-style)
;; ======================================================================

(defvar-local discourse-hub-ui-internal-categories-data nil
  "Cached category data for the current buffer.")

(defvar discourse-hub-ui-sidebar-ready-hook nil
  "Hook run in an initialized, account-bound sidebar.")

(defvar-local discourse-hub-ui-internal-nav-items nil
  "Navigation item counts: plist with :unread :new :messages.")

(defvar discourse-hub-ui-categories-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'discourse-hub-ui-activate-item)
    (define-key map [mouse-2] #'discourse-hub-ui-activate-click)
    (define-key map (kbd "U") #'discourse-hub-ui-show-unread)
    (define-key map (kbd "g") #'discourse-hub-ui-refresh-categories)
    (define-key map (kbd "q") #'quit-window)
    (define-key map (kbd "s") #'discourse-hub-ui-search)
    (define-key map (kbd "o") #'discourse-hub-ui-focus-main)
    (define-key map (kbd "n") #'discourse-hub-ui-sidebar-next-item)
    (define-key map (kbd "p") #'discourse-hub-ui-sidebar-prev-item)
    (define-key map (kbd "TAB") #'discourse-hub-ui-sidebar-next-item)
    (define-key map (kbd "<backtab>") #'discourse-hub-ui-sidebar-prev-item)
    map)
  "Keymap for `discourse-hub-ui-categories-mode'.")

(define-derived-mode discourse-hub-ui-categories-mode special-mode
  "Discourse Hub"
  "Browse Discourse forums - sidebar view."
  (setq truncate-lines t
        buffer-read-only t))

(defun discourse-hub-ui-internal-sidebar-window (&optional site)
  "Return the sidebar window of SITE if visible."
  (let ((sidebar (discourse-hub-ui-internal-sidebar site)))
    (when (buffer-live-p sidebar) (get-buffer-window sidebar))))

(defun discourse-hub-ui-internal-ensure-sidebar (&optional site)
  "Ensure the sidebar window of SITE is visible on the left.
Returns the sidebar window."
  (let ((sidebar-win (discourse-hub-ui-internal-sidebar-window site)))
    (unless sidebar-win
      (when (buffer-live-p (discourse-hub-ui-internal-sidebar site))
        (setq sidebar-win
              (display-buffer-in-side-window
               (discourse-hub-ui-internal-sidebar site)
               `((side . left)
                 (slot . 0)
                 (window-width . ,discourse-hub-ui-sidebar-width)
                 (preserve-size . (t . nil)))))
        (when sidebar-win
          (set-window-dedicated-p sidebar-win t))))
    sidebar-win))

(defun discourse-hub-ui-focus-sidebar ()
  "Switch focus to the sidebar window."
  (interactive)
  (let ((sidebar-win (discourse-hub-ui-internal-sidebar-window)))
    (if sidebar-win
        (select-window sidebar-win)
      (message "Sidebar not visible.  Press M-x discourse-hub to open it."))))

(defun discourse-hub-ui-focus-main ()
  "Switch focus from the sidebar to the main content window."
  (interactive)
  (let* ((sidebar-win (discourse-hub-ui-internal-sidebar-window))
         (main-win (when sidebar-win
                     (seq-find (lambda (w)
                                 (and (not (eq w sidebar-win))
                                      (not (window-minibuffer-p w))))
                               (window-list)))))
    (if main-win
        (select-window main-win)
      (message "No content window open.  Select a category first."))))

(defun discourse-hub-ui-internal-display-in-main (buffer &optional site)
  "Display BUFFER in the main (non-sidebar) window.
Ensure the sidebar of SITE is visible and show BUFFER alongside it."
  (let ((sidebar-win (discourse-hub-ui-internal-ensure-sidebar site)))
    (if sidebar-win
        ;; Find or create a window that isn't the sidebar
        (let ((main-win (seq-find (lambda (w)
                                    (and (not (eq w sidebar-win))
                                         (not (window-minibuffer-p w))))
                                  (window-list))))
          (if main-win
              (progn
                (set-window-buffer main-win buffer)
                (select-window main-win))
            ;; No main window found, split from root
            (select-window (split-window (frame-root-window) nil 'right))
            (switch-to-buffer buffer)))
      ;; No sidebar - just switch normally.
      (switch-to-buffer buffer))))

(defun discourse-hub-ui-internal-hex-to-color (hex)
  "Convert a HEX color string (without #) to an Emacs color string."
  (if (and hex (> (length hex) 0))
      (concat "#" hex)
    "#888888"))

(defun discourse-hub-ui-internal-forums ()
  "Insert forum switches with the last known unread topic counts."
  (insert (propertize "  FORUMS\n" 'face 'discourse-hub-ui-date-face))
  (dolist (url (discourse-hub-forum-urls))
    (let* ((site (gethash url discourse-hub-internal-sites))
           (count (cond ((not site) "connect")
                        ((not (discourse-hub-site-username site)) "public")
                        ((discourse-hub-site-tracking-error site) "?")
                        ((discourse-hub-site-tracking site)
                         (let* ((counts (discourse-hub-state-counts site))
                                (new (plist-get counts :new)))
                           (concat (number-to-string (plist-get counts :unread))
                                   (when (> new 0) (format " +%d new" new)))))
                        (t "?")))
           (name (replace-regexp-in-string "\\`https?://" "" url))
           (width (max 8 (- discourse-hub-ui-sidebar-width (length count) 9))))
      (discourse-hub-ui-internal-insert-nav-item
       (if (eq site discourse-hub-buffer-site) "  >  " "     ")
       (propertize (truncate-string-to-width name width nil nil "...")
                   'help-echo (if site (discourse-hub-site-label site) url))
       (cons 'forum url) count)))
  (discourse-hub-ui-internal-insert-nav-item "  U  " "All unread" 'all-unread)
  (insert (propertize "\n  NAVIGATION\n" 'face 'discourse-hub-ui-date-face)))

(defun discourse-hub-ui-internal-render-sidebar (categories nav-counts)
  "Render the sidebar-style buffer with CATEGORIES and NAV-COUNTS."
  (let ((inhibit-read-only t)
        (unread (or (plist-get nav-counts :unread) 0))
        (new-count (or (plist-get nav-counts :new) 0))
        (msg-count (or (plist-get nav-counts :messages) 0)))
    (erase-buffer)
    ;; Navigation section
    (insert "\n")
    (discourse-hub-ui-internal-forums)
    (discourse-hub-ui-internal-insert-nav-item "  ⊙  " "Latest" 'latest)
    (discourse-hub-ui-internal-insert-nav-item "     " "Top" 'top)
    (discourse-hub-ui-internal-insert-nav-item "  #  " "Tag..." 'tag)
    (when (discourse-hub-site-username discourse-hub-buffer-site)
      (let* ((failure (discourse-hub-site-tracking-error discourse-hub-buffer-site))
             (known (and (not failure) (discourse-hub-site-tracking discourse-hub-buffer-site))))
        (discourse-hub-ui-internal-insert-nav-item
         "     " "New" 'new (if known (number-to-string new-count) "?"))
        (discourse-hub-ui-internal-insert-nav-item
         "     " "Unread" 'unread (if known (number-to-string unread) "?"))
        (when failure
          (insert (propertize "     Tracking failed (g: retry)\n" 'face 'warning
                              'help-echo failure))))
      (discourse-hub-ui-internal-insert-nav-item "  ✎  " "My Topics" 'mine)
      (discourse-hub-ui-internal-insert-nav-item "     " "My Replies" 'replies)
      (discourse-hub-ui-internal-insert-nav-item "  ✉  " "Messages" 'messages (when (> msg-count 0) (number-to-string msg-count)))
      (discourse-hub-ui-internal-insert-nav-item "  ☆  " "Bookmarks" 'bookmarks)
      (let ((count (discourse-hub-site-notification-count discourse-hub-buffer-site)))
        (discourse-hub-ui-internal-insert-nav-item "  🔔 " "Notifications" 'nav-notifications
                                                   (when (and (numberp count) (> count 0)) (number-to-string count))))
      (discourse-hub-ui-internal-insert-nav-item "     " "Drafts" 'drafts))
    (discourse-hub-ui-internal-insert-nav-item "  🔍 " "Search" 'nav-search nil)
    ;; Separator
    (insert "\n")
    (insert (propertize "  ⌄  CATEGORIES"
                        'face '(:weight bold :inherit discourse-hub-ui-date-face))
            "\n\n")
    ;; Category list (with subcategory hierarchy)
    (let ((children (make-hash-table :test 'eql)))
      (dolist (cat categories)
        (push cat (gethash (alist-get 'parent_category_id cat) children)))
      ;; Discourse redirects a leaf-only slug to its full ancestor path.
      (cl-labels
          ((by-name (a b)
             (string< (downcase (or (alist-get 'name a) ""))
                      (downcase (or (alist-get 'name b) ""))))
           (render-children (parent prefix depth)
             (dolist (cat (sort (gethash parent children) #'by-name))
               (let ((slug (concat prefix (alist-get 'slug cat))))
                 (discourse-hub-ui-internal-insert-category-item cat slug depth)
                 (when-let* ((id (alist-get 'id cat)))
                   (render-children id (concat slug "/") (1+ depth)))))))
        (render-children nil "" 0)))
    ;; Footer with keybinding hints
    (insert "\n")
    (insert (propertize "  RET:open  n/p:navigate  o:content  s:search  g:refresh  q:quit"
                        'face 'discourse-hub-ui-date-face)
            "\n")))

(defun discourse-hub-ui-internal-insert-nav-item (icon label action &optional count-str)
  "Insert a navigation item with ICON, LABEL, ACTION type, and optional COUNT-STR."
  (let ((start (point)))
    (insert (propertize icon 'face 'discourse-hub-ui-date-face))
    (insert (propertize label 'face '(:weight bold)))
    (when count-str
      (insert "  "
              (propertize count-str 'face '(:inherit discourse-hub-ui-unread-face :weight bold))))
    (insert "\n")
    (put-text-property start (point) 'discourse-hub-action action)
    (put-text-property start (1- (point)) 'discourse-hub-item t)))

(defun discourse-hub-ui-internal-insert-category-item (cat slug depth)
  "Insert CAT at DEPTH, storing its full SLUG for navigation."
  (let* ((id (alist-get 'id cat))
         (name (or (alist-get 'name cat) ""))
         (color (alist-get 'color cat))
         (unread (or (alist-get 'unread cat) 0))
         (new-topics (or (alist-get 'new_topics cat) 0))
         (has-activity (or (> unread 0) (> new-topics 0)))
         (color-str (discourse-hub-ui-internal-hex-to-color color))
         (start (point)))
    ;; Colored square indicator
    (insert (make-string (* 2 (1+ depth)) ?\s)
            (propertize "■ " 'face `(:foreground ,color-str)))
    ;; Category name
    (insert (propertize name 'face (if has-activity
                                       'discourse-hub-ui-unread-face
                                     'discourse-hub-ui-category-face)))
    ;; Unread / new counts
    (when (> unread 0)
      (insert "  "
              (propertize (format "%d unread" unread)
                          'face '(:inherit discourse-hub-ui-unread-face))))
    (when (> new-topics 0)
      (insert "  "
              (propertize (format "%d new" new-topics)
                          'face '(:foreground "#3c8dbc" :weight bold))))
    (insert "\n")
    ;; Store metadata on the region
    (put-text-property start (point) 'discourse-hub-category-id id)
    (put-text-property start (point) 'discourse-hub-category-slug slug)
    (put-text-property start (point) 'discourse-hub-category-name name)
    (put-text-property start (point) 'discourse-hub-action 'category)
    (add-text-properties start (1- (point))
                         '(discourse-hub-item t mouse-face highlight follow-link t))))

(defun discourse-hub-ui-internal-topic-read-post (topic)
  "Return the reading position for TOPIC under the current tracking policy."
  (let* ((id (alist-get 'id topic))
         (server-read (alist-get 'last_read_post_number topic))
         (site (or discourse-hub-buffer-site discourse-hub-internal-current-site)))
    (discourse-hub-state-position site id server-read)))

(defun discourse-hub-ui-internal-topic-unread-count (topic)
  "Return the post activity count to display for TOPIC in this forum.
Discourse reports zero unread posts for regular (untracked) topics.
Show later replies in the topic list without adding them to Unread."
  (let* ((site (or discourse-hub-buffer-site discourse-hub-internal-current-site))
         (count (or (discourse-hub-state-unread-count site topic) 0))
         (last (alist-get 'last_read_post_number topic))
         (highest (alist-get 'highest_post_number topic)))
    (cond
     ((> count 0) count)
     ((and (eq 1 (alist-get 'notification_level topic)) last (> last 0) highest)
      (max 0 (- highest (discourse-hub-ui-internal-topic-read-post topic))))
     ((eq t (alist-get 'has_new_replies topic)) 1)
     (t 0))))

(defun discourse-hub-ui-internal-rerender-sidebar ()
  "Render cached categories with fresh tracking data, preserving point."
  (when (buffer-live-p (discourse-hub-ui-internal-sidebar))
    (with-current-buffer (discourse-hub-ui-internal-sidebar)
      (let* ((action (get-text-property (point) 'discourse-hub-action))
             (category (get-text-property (point) 'discourse-hub-category-id))
             (counts (discourse-hub-state-counts discourse-hub-buffer-site))
             (categories
              (mapcar
               (lambda (cat)
                 (let ((copy (copy-alist cat))
                       (entry (gethash (alist-get 'id cat) (plist-get counts :categories))))
                   (when (discourse-hub-site-tracking discourse-hub-buffer-site)
                     (setf (alist-get 'unread copy) (or (car entry) 0)
                           (alist-get 'new_topics copy) (or (cdr entry) 0)))
                   copy))
               discourse-hub-ui-internal-categories-data)))
        (setq discourse-hub-ui-internal-nav-items counts)
        (discourse-hub-ui-internal-render-sidebar categories counts)
        (goto-char (point-min))
        (while (and (not (eobp))
                    (not (and (equal (or action 'latest)
                                     (get-text-property (point) 'discourse-hub-action))
                              (equal category (get-text-property (point) 'discourse-hub-category-id)))))
          (forward-line))
        (when (eobp)
          (goto-char (point-min))
          (discourse-hub-ui-sidebar-next-item))))))

(defun discourse-hub-ui-internal-refresh-sidebars ()
  "Redisplay forum counts from cached tracking reports without making requests."
  (maphash
   (lambda (_url site)
     (when (buffer-live-p (discourse-hub-site-sidebar site))
       (with-current-buffer (discourse-hub-site-sidebar site)
         (discourse-hub-ui-internal-rerender-sidebar))))
   discourse-hub-internal-sites))

(defun discourse-hub-ui-show-categories (&optional site)
  "Show the sidebar for SITE."
  (interactive)
  (let* ((site (discourse-hub-site-current site))
         (buf (discourse-hub-site-buffer site "Categories")))
    (with-current-buffer buf
      (discourse-hub-ui-categories-mode)
      (setq discourse-hub-buffer-site site
            header-line-format (discourse-hub-site-label site))
      (setf (discourse-hub-site-sidebar site) buf)
      (discourse-hub-ui-internal-rerender-sidebar)
      (discourse-hub-ui-refresh-categories)
      (run-hooks 'discourse-hub-ui-sidebar-ready-hook)
      (discourse-hub-ui-internal-ensure-sidebar))
    (when-let* ((win (get-buffer-window buf)))
      (select-window win))))

(defun discourse-hub-ui-show-forum (site)
  "Show SITE's sidebar and replace the content pane with its latest topics."
  (discourse-hub-ui-show-categories site)
  (save-selected-window
    (with-current-buffer (discourse-hub-site-sidebar site)
      (discourse-hub-ui-show-latest-topics))))

(defun discourse-hub-ui-refresh-categories ()
  "Fetch categories and account tracking independently.
When invoked from the sidebar, also reload visible topic lists."
  (interactive)
  (discourse-hub-api-fetch
   "/site.json"
   (lambda (data)
     (setq discourse-hub-ui-internal-categories-data (append (alist-get 'categories data) nil))
     (discourse-hub-ui-internal-rerender-sidebar))
   'categories)
  (discourse-hub-state-refresh #'discourse-hub-ui-internal-refresh-sidebars)
  (when (called-interactively-p 'any)
    (let ((site discourse-hub-buffer-site))
      (dolist (buffer (delete-dups (mapcar #'window-buffer (window-list))))
        (with-current-buffer buffer
          (cond
           ((and (derived-mode-p 'discourse-hub-ui-topics-mode)
                 (eq discourse-hub-buffer-site site))
            (discourse-hub-ui-refresh-topics))
           ((derived-mode-p 'discourse-hub-ui-unread-mode)
            (discourse-hub-ui-refresh-unread))))))))

(defun discourse-hub-ui-sidebar-next-item ()
  "Move to the next actionable item in the sidebar."
  (interactive)
  (let ((pos (next-single-property-change (point) 'discourse-hub-item)))
    (when pos
      (goto-char pos)
      ;; If we landed between items, find the start of the next one
      (unless (get-text-property (point) 'discourse-hub-item)
        (let ((next (next-single-property-change (point) 'discourse-hub-item)))
          (when next (goto-char next)))))
    (beginning-of-line)))

(defun discourse-hub-ui-sidebar-prev-item ()
  "Move to the previous actionable item in the sidebar."
  (interactive)
  (beginning-of-line)
  (let ((pos (previous-single-property-change (point) 'discourse-hub-item)))
    (when pos
      (goto-char pos)
      (unless (get-text-property (point) 'discourse-hub-item)
        (let ((prev (previous-single-property-change (point) 'discourse-hub-item)))
          (when prev (goto-char prev)))))
    (beginning-of-line)))

(defun discourse-hub-ui-activate-click (event)
  "Open the sidebar item clicked in EVENT."
  (interactive "e")
  (mouse-set-point event)
  (discourse-hub-ui-activate-item))

(defun discourse-hub-ui-activate-item ()
  "Activate the sidebar item at point."
  (interactive)
  (let ((action (get-text-property (point) 'discourse-hub-action)))
    (pcase action
      (`(forum . ,url) (discourse-hub-switch-site url))
      ('all-unread (discourse-hub-ui-show-unread))
      ('category
       (let ((slug (get-text-property (point) 'discourse-hub-category-slug))
             (id (get-text-property (point) 'discourse-hub-category-id))
             (name (get-text-property (point) 'discourse-hub-category-name)))
         (when (and slug id)
           (discourse-hub-ui-show-topics slug id name))))
      ('nav-notifications (discourse-hub-ui-notifications))
      ('nav-search (discourse-hub-ui-search))
      ('drafts (discourse-hub-compose-drafts))
      ('tag (let ((tag (string-trim (read-string "Tag: "))))
              (unless (string-empty-p tag)
                (discourse-hub-ui-internal-open-list (concat "#" tag)
                                                     (format "/tag/%s.json" (url-hexify-string tag))))))
      ((or 'latest 'new 'unread 'top 'mine 'replies 'messages 'bookmarks)
       (let ((user (url-hexify-string (or (discourse-hub-site-username discourse-hub-buffer-site) ""))))
         (discourse-hub-ui-internal-open-list
          (pcase action ('mine "My Topics") ('replies "My Replies")
                 (_ (capitalize (symbol-name action))))
          (pcase action
            ('mine (format "/topics/created-by/%s.json" user))
            ('replies (format "/user_actions.json?username=%s&filter=5&offset=0" user))
            ('messages (format "/topics/private-messages/%s.json" user))
            ('bookmarks (format "/u/%s/bookmarks.json" user))
            (_ (format "/%s.json" action))))))
      (_ (message "Nothing to open at point.")))))

;; ======================================================================
;;; Topic List View
;; ======================================================================

(defvar-local discourse-hub-ui-internal-topics-data nil
  "Cached topic data for the current buffer.")

(defvar-local discourse-hub-ui-internal-list-path nil)

(defvar-local discourse-hub-ui-internal-topics-category-id nil
  "Current category ID.")

(defvar-local discourse-hub-ui-internal-topics-category-name nil
  "Current category name.")

(defvar-local discourse-hub-ui-internal-topics-page 0
  "Current page number for topic listing.")

(defvar-local discourse-hub-ui-internal-topics-users nil
  "User lookup data from topic listing response.")

(defvar discourse-hub-ui-topics-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'discourse-hub-ui-open-topic)
    (define-key map (kbd "g") #'discourse-hub-ui-refresh-topics)
    (define-key map (kbd "q") #'discourse-hub-ui-topics-quit)
    (define-key map (kbd "n") #'next-line)
    (define-key map (kbd "p") #'previous-line)
    (define-key map (kbd "N") #'discourse-hub-ui-topics-next-page)
    (define-key map (kbd "P") #'discourse-hub-ui-topics-prev-page)
    (define-key map (kbd "c") #'discourse-hub-ui-new-topic)
    (define-key map (kbd "s") #'discourse-hub-ui-search)
    (define-key map (kbd "o") #'discourse-hub-ui-focus-sidebar)
    map)
  "Keymap for `discourse-hub-ui-topics-mode'.")

(define-derived-mode discourse-hub-ui-topics-mode tabulated-list-mode
  "Discourse Hub-Topics"
  "Major mode for browsing Discourse forum topics."
  (setq tabulated-list-format
        [("" 1 nil)           ; pinned indicator
         ("Title" 50 t)
         ("Author" 15 t)
         ("Posts" 7 (lambda (a b) (< (string-to-number (elt (cadr a) 3))
                                     (string-to-number (elt (cadr b) 3)))))
         ("Views" 7 (lambda (a b) (< (string-to-number (elt (cadr a) 4))
                                     (string-to-number (elt (cadr b) 4)))))
         ("Activity" 8 (lambda (a b)
                         (let ((ta (get-text-property 0 'sort-key (elt (cadr a) 5)))
                               (tb (get-text-property 0 'sort-key (elt (cadr b) 5))))
                           (string< (or ta "") (or tb "")))))])
  (setq tabulated-list-sort-key nil) ; keep server order (newest first)
  (setq tabulated-list-padding 2)
  (tabulated-list-init-header))

(defun discourse-hub-ui-internal-find-user-by-id (user-id users)
  "Find username for USER-ID in USERS vector."
  (when users
    (let ((user (seq-find (lambda (u) (= (alist-get 'id u) user-id))
                          (append users nil))))
      (when user
        (alist-get 'username user)))))

(defun discourse-hub-ui-internal-topic-sort-key (topic)
  "Return a sort key for TOPIC: unread/new first, then newest last post."
  (let ((last-posted (or (alist-get 'last_posted_at topic)
                         (alist-get 'created_at topic) "")))
    (cons (if (> (discourse-hub-ui-internal-topic-unread-count topic) 0) 0 1)
          last-posted)))

(defun discourse-hub-ui-internal-sort-topics (topics)
  "Sort TOPICS so unread/new items come first, then by most recent activity."
  (sort (append topics nil)
        (lambda (a b)
          (let ((ka (discourse-hub-ui-internal-topic-sort-key a))
                (kb (discourse-hub-ui-internal-topic-sort-key b)))
            (or (< (car ka) (car kb))
                (and (= (car ka) (car kb))
                     (string> (cdr ka) (cdr kb))))))))

(defun discourse-hub-ui-internal-format-topic-entry (topic users)
  "Format a TOPIC alist as a tabulated-list entry, using USERS for lookup."
  (let* ((id (alist-get 'id topic))
         (title (or (alist-get 'title topic) ""))
         (pinned (eq (alist-get 'pinned topic) t))
         (posts-count (or (alist-get 'posts_count topic)
                          (1+ (or (alist-get 'reply_count topic) 0))))
         (views (or (alist-get 'views topic) 0))
         (last-posted (or (alist-get 'last_posted_at topic)
                          (alist-get 'created_at topic) ""))
         ;; Server reports new/unseen; read marker reflects website read state
         (unread-count (discourse-hub-ui-internal-topic-unread-count topic))
         (is-new (and (or (eq (alist-get 'unseen topic) t)
                          (equal discourse-hub-ui-internal-list-path "/new.json"))
                      (zerop (discourse-hub-ui-internal-topic-read-post topic))))
         (is-unread (or is-new (> unread-count 0)))
         (title-display (cond
                         (is-new
                          (format "%s  [NEW]" title))
                         ((and is-unread (eq t (alist-get 'has_new_replies topic)))
                          (format "%s  [UPDATED]" title))
                         (is-unread
                          (format "%s  (%d new)" title unread-count))
                         (t title)))
         (title-face (cond (is-unread 'discourse-hub-ui-unread-face)
                           (t 'discourse-hub-ui-read-face)))
         (posters (alist-get 'posters topic))
         (author-name
          (or (when posters
                (let* ((original (seq-find
                                  (lambda (p)
                                    (string-match-p "Original"
                                                    (or (alist-get 'description p) "")))
                                  (append posters nil)))
                       (user-id (and original (alist-get 'user_id original))))
                  (when user-id
                    (discourse-hub-ui-internal-find-user-by-id user-id users))))
              "")))
    (list id
          (vector
           (cond (is-new (propertize "N" 'face 'discourse-hub-ui-unread-face))
                 ((and is-unread (eq 1 (alist-get 'notification_level topic)))
                  (propertize "+" 'face 'discourse-hub-ui-unread-face))
                 (is-unread (propertize "●" 'face 'discourse-hub-ui-unread-face))
                 (pinned (propertize "*" 'face 'discourse-hub-ui-pinned-face))
                 (t " "))
           (propertize title-display 'face title-face)
           (propertize author-name 'face (if is-unread
                                             'discourse-hub-ui-unread-face
                                           'discourse-hub-ui-date-face))
           (number-to-string posts-count)
           (number-to-string views)
           (propertize (discourse-hub-ui-internal-format-time-elapsed last-posted)
                       'face 'discourse-hub-ui-date-face
                       'sort-key last-posted)))))

(defun discourse-hub-ui-internal-topics-header-line (site-host category-name page)
  "Build a header-line string for SITE-HOST, CATEGORY-NAME, and PAGE number."
  (concat " "
          (propertize site-host 'face 'discourse-hub-ui-category-face)
          "  ›  "
          (propertize (or category-name "Topics") 'face '(:weight bold))
          "  "
          (propertize (format "[Page %d]" (1+ page)) 'face 'discourse-hub-ui-date-face)
          "    "
          (propertize "RET:open  c:new  N/P:page  o:sidebar  s:search  g:refresh  q:back"
                      'face 'discourse-hub-ui-date-face)))

(defvar-local discourse-hub-ui-internal-pages nil)
(defvar-local discourse-hub-ui-internal-next-url nil)

(defun discourse-hub-ui-internal-open-list (label path &optional category-id page)
  "Open LABEL at PATH for CATEGORY-ID, starting on PAGE."
  (let* ((site (discourse-hub-site-current))
         (buf (discourse-hub-site-buffer site (concat label " " path))))
    (with-current-buffer buf
      (discourse-hub-ui-topics-mode)
      (setq discourse-hub-buffer-site site
            discourse-hub-ui-internal-list-path path
            discourse-hub-ui-internal-topics-category-id category-id
            discourse-hub-ui-internal-topics-category-name label
            discourse-hub-ui-internal-pages (list path))
      (discourse-hub-ui-internal-fetch-page (if (and page (> page 0)) (format "%s?page=%d" path page) path)
                                            (or page 0)))
    (discourse-hub-ui-internal-display-in-main buf)))

(defun discourse-hub-ui-show-topics (slug category-id category-name &optional page)
  "Show PAGE of CATEGORY-NAME identified by full SLUG and CATEGORY-ID."
  (discourse-hub-ui-internal-open-list category-name
                                       (discourse-hub-api-category-path slug category-id)
                                       category-id page))

(defun discourse-hub-ui-show-latest-topics (&optional page)
  "Show the latest topics on PAGE."
  (discourse-hub-ui-internal-open-list "Latest" "/latest.json" nil page))

(defun discourse-hub-ui-internal-page-path (url &optional site)
  "Normalize a server pagination URL relative to the root of SITE."
  (when (and (stringp url) (string-prefix-p "/" url) (not (string-prefix-p "//" url)))
    (let* ((base (url-filename (url-generic-parse-url
                                (discourse-hub-site-url (or site discourse-hub-buffer-site)))))
           (path (if (string-prefix-p (concat base "/") url) (substring url (length base)) url))
           (query (or (string-match "?" path) (length path))))
      (concat (string-remove-suffix ".json" (substring path 0 query)) ".json"
              (substring path query)))))

(defun discourse-hub-ui-internal-linked-topic (item)
  "Convert a bookmark or reply ITEM to a list row targeting a specific post."
  (when-let* ((id (alist-get 'topic_id item)))
    `((id . ,id) (target . t)
      (title . ,(or (alist-get 'title item) (alist-get 'topic_title item) (alist-get 'name item)
                    (format "Topic %d" id)))
      (post_number . ,(alist-get 'post_number item))
      (created_at . ,(alist-get 'created_at item)))))

(defun discourse-hub-ui-internal-list-topics ()
  "Apply local progress to the current page without changing cached rows."
  (pcase discourse-hub-ui-internal-list-path
    ("/unread.json"
     (seq-remove (lambda (topic)
                   (eq 0 (discourse-hub-state-unread-count discourse-hub-buffer-site topic)))
                 discourse-hub-ui-internal-topics-data))
    ("/new.json"
     (seq-remove (lambda (topic) (> (discourse-hub-ui-internal-topic-read-post topic) 0))
                 discourse-hub-ui-internal-topics-data))
    (_ discourse-hub-ui-internal-topics-data)))

(defun discourse-hub-ui-internal-render-list ()
  "Reformat cached rows without changing the current topic."
  (setq tabulated-list-entries
        (mapcar (lambda (topic)
                  (let ((row (discourse-hub-ui-internal-format-topic-entry topic discourse-hub-ui-internal-topics-users)))
                    (when (alist-get 'target topic)
                      (setcar row (cons (car row) (alist-get 'post_number topic))))
                    row))
                (discourse-hub-ui-internal-sort-topics (discourse-hub-ui-internal-list-topics))))
  (tabulated-list-print t)
  (when (null tabulated-list-entries)
    (let ((inhibit-read-only t))
      (cond
       ((equal discourse-hub-ui-internal-list-path "/unread.json")
        (insert (if discourse-hub-ui-internal-next-url
                    "No unread topics on this page. Press N for more."
                  "No unread topics.")))
       (discourse-hub-ui-internal-topics-category-id
        (insert (format "No topics in %s." discourse-hub-ui-internal-topics-category-name)))))))

(defun discourse-hub-ui-internal-list-error (reason)
  "Show REASON in an empty topic pane or flag existing rows as stale."
  (let ((text (format "Could not load %s: %s"
                      discourse-hub-ui-internal-topics-category-name reason)))
    (if tabulated-list-entries
        (setq mode-line-process " [refresh failed: g to retry]")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert text "\nPress g to retry.")))
    (message "Discourse Hub: %s" text)))

(defun discourse-hub-ui-internal-fetch-page (path page)
  "Display PAGE from PATH only after a successful response."
  (discourse-hub-api-fetch
   path
   (lambda (data)
     (let* ((payload (and (listp data) (or (alist-get 'topic_list data)
                                           (alist-get 'user_bookmark_list data) data)))
            (list-data (and (listp payload) payload))
            (actions (alist-get 'user_actions list-data))
            (linked (or (alist-get 'bookmarks list-data) actions))
            (topics (if linked (delq nil (mapcar #'discourse-hub-ui-internal-linked-topic linked))
                      (alist-get 'topics list-data))))
       (cond
        ((and discourse-hub-ui-internal-topics-category-id (not (vectorp topics)))
         (discourse-hub-ui-internal-list-error "Invalid category response"))
        ((and (> page 0) (seq-empty-p topics)) (message "No more topics"))
        (t
         (when (> page discourse-hub-ui-internal-topics-page) (push path discourse-hub-ui-internal-pages))
         (when (< page discourse-hub-ui-internal-topics-page) (pop discourse-hub-ui-internal-pages))
         (setq mode-line-process nil
               discourse-hub-ui-internal-topics-data topics
               discourse-hub-ui-internal-topics-users (alist-get 'users data)
               discourse-hub-ui-internal-topics-page page
               discourse-hub-ui-internal-next-url
               (if (and actions (> (length actions) 0) (string-match "offset=\\([0-9]+\\)" path))
                   (replace-match (number-to-string (+ (string-to-number (match-string 1 path))
                                                       (length actions))) t t path 1)
                 (discourse-hub-ui-internal-page-path (or (alist-get 'more_topics_url list-data)
                                                          (alist-get 'more_bookmarks_url list-data))))
               header-line-format (discourse-hub-ui-internal-topics-header-line
                                   (discourse-hub-site-label discourse-hub-buffer-site)
                                   discourse-hub-ui-internal-topics-category-name page))
         (discourse-hub-ui-internal-render-list)
         (when (seq-empty-p topics) (message "No topics"))))))
   'list nil #'discourse-hub-ui-internal-list-error))

(defun discourse-hub-ui-refresh-topics ()
  "Refresh the current list, retaining its original endpoint."
  (interactive)
  (discourse-hub-ui-internal-fetch-page (car discourse-hub-ui-internal-pages) discourse-hub-ui-internal-topics-page))

(defun discourse-hub-ui-topics-next-page ()
  "Follow the next page provided by Discourse."
  (interactive)
  (if discourse-hub-ui-internal-next-url
      (discourse-hub-ui-internal-fetch-page discourse-hub-ui-internal-next-url (1+ discourse-hub-ui-internal-topics-page))
    (message "No more topics")))

(defun discourse-hub-ui-topics-prev-page ()
  "Return to the previously loaded page."
  (interactive)
  (when (cadr discourse-hub-ui-internal-pages)
    (discourse-hub-ui-internal-fetch-page (cadr discourse-hub-ui-internal-pages) (1- discourse-hub-ui-internal-topics-page))))

(defun discourse-hub-ui-internal-refresh-after-post (&optional _topic-id)
  "Refresh the originating account's visible views."
  (let ((site (discourse-hub-site-current)))
    (dolist (buf (buffer-list))
      (when (and (get-buffer-window buf) (eq site (buffer-local-value 'discourse-hub-buffer-site buf)))
        (with-current-buffer buf
          (when (derived-mode-p 'discourse-hub-ui-topics-mode)
            (discourse-hub-ui-refresh-topics)))))
    (when (buffer-live-p (discourse-hub-site-sidebar site))
      (with-current-buffer (discourse-hub-site-sidebar site)
        (discourse-hub-state-refresh #'discourse-hub-ui-internal-refresh-sidebars)))))

(defun discourse-hub-ui-topics-quit ()
  "Quit topic list and return to sidebar."
  (interactive)
  (let ((buf (current-buffer))
        (site (or discourse-hub-buffer-site discourse-hub-internal-current-site)))
    (when (and site (not (discourse-hub-site-disconnected site)))
      (discourse-hub-ui-focus-sidebar))
    (kill-buffer buf)))

(defun discourse-hub-ui-open-topic ()
  "Open the topic at point, showing its posts."
  (interactive)
  (let ((topic-id (tabulated-list-get-id)))
    (when topic-id
      (if (consp topic-id)
          (discourse-hub-ui-show-topic (car topic-id) (cdr topic-id))
        (let ((row (seq-find (lambda (topic) (equal (alist-get 'id topic) topic-id))
                             discourse-hub-ui-internal-topics-data)))
          (discourse-hub-ui-show-topic
           topic-id (+ (discourse-hub-ui-internal-topic-read-post row)
                       (if (equal discourse-hub-ui-internal-list-path "/unread.json") 1 0))))))))

(defun discourse-hub-ui-latest-topics ()
  "Show latest topics across all categories."
  (interactive)
  (discourse-hub-ui-show-latest-topics))

;;; Unread topics across forums

(defconst discourse-hub-ui-internal-unread-buffer "*Discourse Hub: All unread*")

(cl-defstruct (discourse-hub-feed (:constructor discourse-hub-feed-create))
  "One account's pages in the combined unread view."
  site (topics (make-hash-table :test 'eql)) (next "/unread.json") status paged)

(defvar-local discourse-hub-ui-internal-feeds nil)

(defvar discourse-hub-ui-unread-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'discourse-hub-ui-open-unread)
    (define-key map (kbd "g") #'discourse-hub-ui-refresh-unread)
    (define-key map (kbd "N") #'discourse-hub-ui-more-unread)
    (define-key map (kbd "o") #'discourse-hub-ui-focus-sidebar)
    (define-key map (kbd "q") #'discourse-hub-ui-topics-quit)
    map))

(define-derived-mode discourse-hub-ui-unread-mode tabulated-list-mode "Hub-Unread"
  "Browse unread topics from multiple forums, most recent activity first."
  (setq tabulated-list-format
        [("Forum" 26 t) ("Unread" 7 nil) ("Activity" 9 nil) ("Topic" 0 t)]
        tabulated-list-padding 1)
  (tabulated-list-init-header))

(defun discourse-hub-ui-internal-render-unread ()
  "Merge the cached pages, keeping topic IDs local to each forum."
  (let (entries notices more)
    (dolist (feed discourse-hub-ui-internal-feeds)
      (let* ((site (discourse-hub-feed-site feed))
             (url (discourse-hub-site-url site))
             (forum (propertize (replace-regexp-in-string "\\`https?://" "" url)
                                'help-echo (discourse-hub-site-label site)))
             (status (discourse-hub-feed-status feed)))
        (when status
          (push (list url (vector forum "" "" (if (eq status 'loading) "Loading..." status)))
                notices))
        (when (and (not status) (discourse-hub-feed-next feed)) (setq more t))
        (maphash
         (lambda (id topic)
           (let ((date (or (alist-get 'last_posted_at topic) (alist-get 'created_at topic) ""))
                 (count (discourse-hub-state-unread-count site topic)))
             (unless (eq 0 count)
               (push (list (cons url id)
                           (vector forum (if count (number-to-string count) "")
                                   (propertize (discourse-hub-ui-internal-format-time-elapsed date)
                                               'sort-key date)
                                   (or (alist-get 'title topic) (format "Topic %d" id))))
                     entries))))
         (discourse-hub-feed-topics feed))))
    (setq mode-line-process (format " [%d topics%s]" (length entries) (if more ", N: more" ""))
          tabulated-list-entries
          (append (sort entries
                        (lambda (a b)
                          (string> (get-text-property 0 'sort-key (aref (cadr a) 2))
                                   (get-text-property 0 'sort-key (aref (cadr b) 2)))))
                  (nreverse notices)))
    (tabulated-list-print t)
    (unless tabulated-list-entries
      (let ((inhibit-read-only t))
        (insert (cond (more "No unread topics on these pages. Press N for more.")
                      (discourse-hub-ui-internal-feeds "No unread topics.")
                      (t "No signed-in forums. Connect to a forum and press g.")))))))

(defun discourse-hub-ui-internal-progress (site id)
  "Update cached lists and counts after progress on SITE's topic ID."
  (discourse-hub-ui-internal-refresh-sidebars)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (cond
       ((and (eq discourse-hub-buffer-site site)
             (derived-mode-p 'discourse-hub-ui-topics-mode)
             (seq-some (lambda (topic) (equal id (alist-get 'id topic)))
                       discourse-hub-ui-internal-topics-data))
        (discourse-hub-ui-internal-render-list))
       ((and (derived-mode-p 'discourse-hub-ui-unread-mode)
             (seq-some (lambda (feed)
                         (and (eq site (discourse-hub-feed-site feed))
                              (gethash id (discourse-hub-feed-topics feed))))
                       discourse-hub-ui-internal-feeds))
        (discourse-hub-ui-internal-render-unread))))))

(add-hook 'discourse-hub-state-progress-hook #'discourse-hub-ui-internal-progress)

(defun discourse-hub-ui-internal-fetch-unread (feed &optional refresh)
  "Fetch the next unread page of FEED, or update its first page on REFRESH.
Leave manually expanded feeds alone until the user explicitly reloads."
  (let ((site (discourse-hub-feed-site feed))
        (path (if refresh "/unread.json" (discourse-hub-feed-next feed))))
    (when (and path
               (not (eq (discourse-hub-feed-status feed) 'loading))
               (not (if refresh (discourse-hub-feed-paged feed)
                      (discourse-hub-feed-status feed))))
      (setf (discourse-hub-feed-status feed) 'loading)
      (condition-case err
          (discourse-hub-api-async
           "GET" path nil
           (lambda (result)
             ;; Refresh replaces the feed objects, even for the same URL.
             (when (memq feed discourse-hub-ui-internal-feeds)
               (let* ((data (and (listp result) (alist-get 'topic_list result)))
                      (topics (and (listp data) (alist-get 'topics data))))
                 (if (and (discourse-hub-api-success-p result) (vectorp topics))
                     (let ((next (discourse-hub-ui-internal-page-path
                                  (alist-get 'more_topics_url data) site)))
                       (when refresh (clrhash (discourse-hub-feed-topics feed)))
                       (unless (equal path "/unread.json")
                         (setf (discourse-hub-feed-paged feed) t))
                       (seq-doseq (topic topics)
                         (when-let* ((id (alist-get 'id topic)))
                           (puthash id topic (discourse-hub-feed-topics feed))))
                       (setf (discourse-hub-feed-status feed) nil
                             (discourse-hub-feed-next feed)
                             (and (> (length topics) 0) (not (equal path next)) next)))
                   (setf (discourse-hub-feed-status feed)
                         (if (and (listp result) (not (discourse-hub-api-success-p result)))
                             (discourse-hub-api-error-message result)
                           "Invalid unread response")))
                 (discourse-hub-ui-internal-render-unread))))
           nil site)
        (user-error
         (setf (discourse-hub-feed-status feed) (error-message-string err))
         (when refresh (discourse-hub-ui-internal-render-unread)))))))

(defun discourse-hub-ui-more-unread ()
  "Append one page from each forum with more unread topics."
  (interactive)
  (mapc #'discourse-hub-ui-internal-fetch-unread discourse-hub-ui-internal-feeds)
  (discourse-hub-ui-internal-render-unread))

(defun discourse-hub-ui-refresh-unread ()
  "Reload the first unread page from each signed-in forum."
  (interactive)
  (setq discourse-hub-ui-internal-feeds nil)
  (maphash
   (lambda (_url site)
     (when (discourse-hub-site-username site)
       (push (discourse-hub-feed-create :site site) discourse-hub-ui-internal-feeds)))
   discourse-hub-internal-sites)
  (discourse-hub-ui-more-unread))

(defun discourse-hub-ui-internal-sites-changed ()
  "Remove disconnected accounts from cached views immediately."
  (discourse-hub-ui-internal-refresh-sidebars)
  (when-let* ((buf (get-buffer discourse-hub-ui-internal-unread-buffer)))
    (with-current-buffer buf
      (when (derived-mode-p 'discourse-hub-ui-unread-mode)
        (setq discourse-hub-ui-internal-feeds
              (seq-remove (lambda (feed)
                            (discourse-hub-site-disconnected (discourse-hub-feed-site feed)))
                          discourse-hub-ui-internal-feeds))
        (discourse-hub-ui-internal-render-unread)))))

(add-hook 'discourse-hub-sites-changed-hook #'discourse-hub-ui-internal-sites-changed)

(defun discourse-hub-ui-show-unread ()
  "Display the unified unread view without assigning it a single owner."
  (interactive)
  (let* ((site (or discourse-hub-internal-current-site
                   (car (hash-table-values discourse-hub-internal-sites))
                   (user-error "Connect with M-x discourse-hub-connect first")))
         (buf (get-buffer-create discourse-hub-ui-internal-unread-buffer)))
    (with-current-buffer buf
      (discourse-hub-ui-unread-mode)
      (discourse-hub-ui-refresh-unread))
    (discourse-hub-ui-internal-display-in-main buf site)))

(defun discourse-hub-ui-open-unread ()
  "Open the selected topic near its first unread post on the original site."
  (interactive)
  (let* ((key (tabulated-list-get-id))
         (site (and (consp key) (gethash (car key) discourse-hub-internal-sites)))
         (feed (and site (cl-find site discourse-hub-ui-internal-feeds
                                  :key #'discourse-hub-feed-site)))
         (topic (and feed (gethash (cdr key) (discourse-hub-feed-topics feed)))))
    (unless topic (user-error "Select an unread topic"))
    (cl-incf discourse-hub-api-internal-connect-generation)
    (setq discourse-hub-internal-current-site site)
    (let ((next (1+ (discourse-hub-state-position site (cdr key)
                                                  (alist-get 'last_read_post_number topic)))))
      (discourse-hub-ui-show-topic
       (cdr key) (min next (or (alist-get 'highest_post_number topic) next)) site))))

;; ======================================================================
;;; Topic/Post Thread View
;; ======================================================================

(defvar-local discourse-hub-ui-internal-topic-data nil
  "Full topic data for the current buffer.")

(defvar-local discourse-hub-ui-internal-topic-id nil
  "Topic ID for the current buffer.")

(defvar-local discourse-hub-ui-internal-origin nil)
(defvar-local discourse-hub-ui-internal-loading nil)

(defvar discourse-hub-ui-topic-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "q") #'discourse-hub-ui-topic-quit)
    (define-key map (kbd "g") #'discourse-hub-ui-refresh-topic)
    (define-key map (kbd "r") #'discourse-hub-ui-reply-to-topic)
    (define-key map (kbd "R") #'discourse-hub-ui-reply-to-post)
    (define-key map (kbd "l") #'discourse-hub-ui-like-post-at-point)
    (define-key map (kbd "B") #'discourse-hub-ui-bookmark)
    (define-key map (kbd "w") #'discourse-hub-ui-watch)
    (define-key map (kbd "j") #'discourse-hub-ui-jump)
    (define-key map (kbd "m") #'discourse-hub-ui-mark-read)
    (define-key map (kbd "Q") #'discourse-hub-ui-quote)
    (define-key map (kbd "e") #'discourse-hub-ui-edit)
    (define-key map (kbd "M-<") #'discourse-hub-ui-first)
    (define-key map (kbd "M->") #'discourse-hub-ui-last)
    (define-key map (kbd "n") #'discourse-hub-ui-next-post)
    (define-key map (kbd "N") #'discourse-hub-ui-first-unread)
    (define-key map (kbd "p") #'discourse-hub-ui-prev-post)
    (define-key map (kbd "b") #'discourse-hub-ui-open-in-browser)
    (define-key map (kbd "SPC") #'discourse-hub-ui-scroll)
    (define-key map (kbd "DEL") #'scroll-down-command)
    (define-key map (kbd "o") #'discourse-hub-ui-focus-sidebar)
    map)
  "Keymap for `discourse-hub-ui-topic-mode'.")

(define-derived-mode discourse-hub-ui-topic-mode special-mode
  "Discourse Hub-Topic"
  "Major mode for viewing a Discourse topic thread.")

(defun discourse-hub-ui-show-topic (topic-id &optional number site)
  "Open TOPIC-ID on SITE around post NUMBER or the saved position."
  (let* ((site (discourse-hub-site-current site))
         (origin (current-buffer))
         (buf (discourse-hub-site-buffer site (format "Topic %d" topic-id))))
    (with-current-buffer buf
      (unless (eq site discourse-hub-buffer-site)
        (discourse-hub-ui-topic-mode)
        (setq discourse-hub-buffer-site site discourse-hub-ui-internal-topic-id topic-id)
        (discourse-hub-state-start topic-id))
      (unless (eq buf origin) (setq discourse-hub-ui-internal-origin origin))
      (discourse-hub-ui-internal-load-topic (max 1 (or number (discourse-hub-state-position site topic-id)))))
    (discourse-hub-ui-internal-display-in-main buf site)))

(defun discourse-hub-ui-internal-post-position (number)
  "Find the start of post NUMBER in the rendered thread."
  (text-property-any (point-min) (point-max) 'discourse-hub-post-number number))

(defun discourse-hub-ui-internal-load-topic (number)
  "Fetch a fresh window of posts near NUMBER."
  (let* ((topic discourse-hub-ui-internal-topic-id)
         (path (if (<= number 1) (format "/t/%d.json" topic)
                 (format "/t/%d/%d.json" topic number))))
    (setq discourse-hub-ui-internal-loading nil)
    (discourse-hub-api-fetch
     path
     (lambda (data)
       (when (alist-get 'post_stream data)
         (setq discourse-hub-ui-internal-topic-data data
               mode-line-process nil
               header-line-format (format " %s | %s" (discourse-hub-site-label discourse-hub-buffer-site)
                                          (alist-get 'title data)))
         (discourse-hub-ui-internal-render-topic data)
         (goto-char (or (discourse-hub-ui-internal-post-position number) (point-min)))))
     'topic)))

(defun discourse-hub-ui-jump (number)
  "Jump to post NUMBER."
  (interactive "nPost number: ")
  (if-let* ((position (discourse-hub-ui-internal-post-position number)))
      (goto-char position)
    (discourse-hub-ui-internal-load-topic number)))

(defun discourse-hub-ui-first ()
  "Jump to the start of this topic."
  (interactive)
  (discourse-hub-ui-jump 1))

(defun discourse-hub-ui-last ()
  "Jump to the most recent post."
  (interactive)
  (discourse-hub-ui-jump (or (alist-get 'highest_post_number discourse-hub-ui-internal-topic-data) 1)))

(defun discourse-hub-ui-first-unread ()
  "Visit the first unread post according to the server and local marker."
  (interactive)
  (let ((last (discourse-hub-state-position discourse-hub-buffer-site discourse-hub-ui-internal-topic-id
                                            (alist-get 'last_read_post_number discourse-hub-ui-internal-topic-data))))
    (if (>= last (or (alist-get 'highest_post_number discourse-hub-ui-internal-topic-data) 0))
        (message "No unread posts")
      (discourse-hub-ui-jump (1+ last)))))

(defun discourse-hub-ui-refresh-topic ()
  "Refresh around the post at point."
  (interactive)
  (when discourse-hub-ui-internal-topic-id
    (discourse-hub-ui-internal-load-topic (or (cdr (discourse-hub-ui-internal-post-at-point)) 1))))

(defun discourse-hub-ui-internal-more-posts (backward)
  "Load the adjacent chunk of post IDs, going BACKWARD if requested."
  (unless discourse-hub-ui-internal-loading
    (let* ((stream (alist-get 'post_stream discourse-hub-ui-internal-topic-data))
           (posts (alist-get 'posts stream))
           (ids (alist-get 'stream stream))
           (edge (if backward (seq-first posts) (car (last (append posts nil)))))
           (index (seq-position ids (alist-get 'id edge)))
           (chunk (when index
                    (if backward (seq-subseq ids (max 0 (- index 20)) index)
                      (seq-subseq ids (1+ index) (min (length ids) (+ index 21)))))))
      (cond
       ((not edge) (message "No posts loaded"))
       ((seq-empty-p chunk)
        (let ((next (+ (alist-get 'post_number edge) (if backward -1 1))))
          (when (<= 1 next (alist-get 'highest_post_number discourse-hub-ui-internal-topic-data))
            (discourse-hub-ui-internal-load-topic next))))
       (t
        (setq discourse-hub-ui-internal-loading t)
        (discourse-hub-api-async
         "GET" (discourse-hub-api-posts-path discourse-hub-ui-internal-topic-id chunk) nil
         (lambda (result)
           (setq discourse-hub-ui-internal-loading nil)
           (let* ((more (alist-get 'posts (alist-get 'post_stream result)))
                  (new (seq-filter (lambda (post)
                                     (not (discourse-hub-ui-internal-post-position (alist-get 'post_number post))))
                                   more)))
             (if (seq-empty-p new)
                 (message "No additional posts: %s" (discourse-hub-api-error-message result))
               (setq new (sort (append new nil)
                               (lambda (a b) (< (alist-get 'post_number a) (alist-get 'post_number b)))))
               (setf (alist-get 'posts stream)
                     (if backward (vconcat new posts) (vconcat posts new)))
               (let ((inhibit-read-only t))
                 (goto-char (if backward (discourse-hub-ui-internal-post-position (alist-get 'post_number edge))
                              (point-max)))
                 (mapc #'discourse-hub-ui-internal-render-post new)
                 (goto-char (discourse-hub-ui-internal-post-position
                             (alist-get 'post_number (if backward (car (last new)) (car new)))))))))
         'topic))))))

(defun discourse-hub-ui-next-post ()
  "Visit the next post, loading another chunk at the boundary."
  (interactive)
  (if-let* ((pos (next-single-property-change (point) 'discourse-hub-post-number)))
      (goto-char pos)
    (discourse-hub-ui-internal-more-posts nil)))

(defun discourse-hub-ui-prev-post ()
  "Visit the previous post, loading earlier replies as needed."
  (interactive)
  (let* ((number (cdr (discourse-hub-ui-internal-post-at-point)))
         (pos (or (and number (discourse-hub-ui-internal-post-position number)) (point)))
         (previous (and (> pos (point-min)) (get-text-property (1- pos) 'discourse-hub-post-number))))
    (if previous (goto-char (discourse-hub-ui-internal-post-position previous))
      (discourse-hub-ui-internal-more-posts t))))

(defun discourse-hub-ui-scroll ()
  "Scroll through this thread, loading further replies at the end."
  (interactive)
  (condition-case nil (scroll-up-command)
    (end-of-buffer (discourse-hub-ui-internal-more-posts nil))))

(defun discourse-hub-ui-mark-read ()
  "Save the local reading position at point."
  (interactive)
  (unless discourse-hub-read-tracking (user-error "Read tracking is disabled"))
  (discourse-hub-state-record (alist-get 'post_number (discourse-hub-ui-internal-post-data)))
  (discourse-hub-state-flush)
  (message "Reading position saved locally"))

(defun discourse-hub-ui-topic-quit ()
  "Return to the originating list or sidebar."
  (interactive)
  (let ((origin discourse-hub-ui-internal-origin) (buf (current-buffer)))
    (when discourse-hub-state-internal-last-sample
      (discourse-hub-state-internal-sample buf))
    (when (buffer-live-p origin)
      (if (eq origin (discourse-hub-ui-internal-sidebar)) (discourse-hub-ui-focus-sidebar)
        (switch-to-buffer origin)))
    (kill-buffer buf)))

(defun discourse-hub-ui-internal-render-topic (data)
  "Render topic DATA into the current buffer."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (let* ((title (alist-get 'title data))
           (post-stream (alist-get 'post_stream data))
           (posts (alist-get 'posts post-stream))
           (views (or (alist-get 'views data) 0))
           (posts-count (or (alist-get 'posts_count data)
                            (1+ (or (alist-get 'reply_count data) 0))))
           (created (alist-get 'created_at data))
           (tags (alist-get 'tags data)))
      ;; Title header
      (insert (propertize (or title "Untitled")
                          'face '(:inherit discourse-hub-ui-topic-title-face :height 1.3))
              "\n")
      ;; Metadata line
      (insert (propertize
               (format "%s  |  %d views  |  %d posts"
                       (discourse-hub-ui-internal-format-time-elapsed created)
                       views posts-count)
               'face 'discourse-hub-ui-date-face))
      (when (and tags (> (length tags) 0))
        (insert "  |  tags: "
                (mapconcat (lambda (tag)
                             (if (stringp tag) tag
                               (or (alist-get 'name tag)
                                   (format "%S" tag))))
                           (append tags nil) ", ")))
      (insert "\n")
      (insert (propertize (make-string (min 80 (window-width)) ?─)
                          'face 'discourse-hub-ui-post-separator-face)
              "\n\n")
      ;; Posts
      (when posts
        (seq-doseq (post (if (vectorp posts) posts (vconcat posts)))
          (discourse-hub-ui-internal-render-post post))))))

(defun discourse-hub-ui-internal-render-post (post)
  "Render a single POST alist into the current buffer."
  (let* ((username (or (alist-get 'username post) "unknown"))
         (name (alist-get 'name post))
         (created (alist-get 'created_at post))
         (cooked (alist-get 'cooked post))
         (post-number (alist-get 'post_number post))
         (post-id (alist-get 'id post))
         (likes (or (alist-get 'count (discourse-hub-ui-internal-like-action post))
                    (alist-get 'like_count post) 0))
         (reply-to (alist-get 'reply_to_post_number post))
         (start (point)))
    ;; Post header
    (insert (propertize (format "#%d " post-number)
                        'face 'discourse-hub-ui-date-face)
            (propertize username 'face 'discourse-hub-ui-author-face))
    (when (and name (not (string= name username)) (not (string= name "")))
      (insert " (" name ")"))
    (insert "  "
            (propertize (discourse-hub-ui-internal-format-time-elapsed created)
                        'face 'discourse-hub-ui-date-face))
    (when (and reply-to (> reply-to 0))
      (insert (propertize (format "  (reply to #%d)" reply-to)
                          'face 'discourse-hub-ui-date-face)))
    (when (> likes 0)
      (insert "  "
              (propertize (format "♥ %d" likes) 'face 'discourse-hub-ui-likes-face)))
    (insert "\n")
    ;; Post body
    (when cooked
      (discourse-hub-ui-internal-insert-html cooked discourse-hub-buffer-site))
    (insert "\n")
    ;; Separator
    (insert (propertize (make-string (min 80 (window-width)) ?─)
                        'face 'discourse-hub-ui-post-separator-face)
            "\n\n")
    ;; Store post metadata as text properties on the region
    (put-text-property start (point) 'discourse-hub-post-id post-id)
    (put-text-property start (point) 'discourse-hub-post-number post-number)
    (put-text-property start (point) 'discourse-hub-post-username username)))

;;; Topic view commands

(defun discourse-hub-ui-internal-post-at-point ()
  "Return (post-id . post-number) at point, or nil."
  (let ((id (get-text-property (point) 'discourse-hub-post-id))
        (num (get-text-property (point) 'discourse-hub-post-number)))
    (when (and id num)
      (cons id num))))

(defun discourse-hub-ui-internal-like-action (post)
  "Return the like action in POST."
  (seq-find (lambda (action) (equal (alist-get 'id action) 2))
            (alist-get 'actions_summary post)))

(defun discourse-hub-ui-internal-post-data ()
  "Return the post under point or signal an error."
  (or (seq-find (lambda (post)
                  (equal (alist-get 'id post) (car (discourse-hub-ui-internal-post-at-point))))
                (alist-get 'posts (alist-get 'post_stream discourse-hub-ui-internal-topic-data)))
      (user-error "No post at point")))

(defun discourse-hub-ui-internal-action (method path data message)
  "Perform METHOD on PATH with DATA, showing MESSAGE only on success."
  (discourse-hub-api-async
   method path data
   (lambda (result)
     (if (discourse-hub-api-success-p result)
         (progn (discourse-hub-ui-refresh-topic) (message "%s" message))
       (message "Discourse Hub: %s" (discourse-hub-api-error-message result))))))

(defun discourse-hub-ui-like-post-at-point ()
  "Toggle like on the post at point."
  (interactive)
  (let* ((post (discourse-hub-ui-internal-post-data)) (id (alist-get 'id post)))
    (if (eq t (alist-get 'acted (discourse-hub-ui-internal-like-action post)))
        (discourse-hub-ui-internal-action "DELETE" (format "/post_actions/%d.json?post_action_type_id=2" id)
                                          nil "Like removed")
      (discourse-hub-ui-internal-action "POST" "/post_actions.json"
                                        `((id . ,id) (post_action_type_id . 2)) "Post liked"))))

(defun discourse-hub-ui-reply-to-topic ()
  "Reply to the current topic (not to a specific post)."
  (interactive)
  (discourse-hub-ui-internal-can-reply)
  (when discourse-hub-ui-internal-topic-id
    (let ((title (alist-get 'title discourse-hub-ui-internal-topic-data)))
      (discourse-hub-compose-internal-reply discourse-hub-ui-internal-topic-id nil title))))

(defun discourse-hub-ui-reply-to-post ()
  "Reply to the specific post at point."
  (interactive)
  (discourse-hub-ui-internal-can-reply)
  (when discourse-hub-ui-internal-topic-id
    (if-let* ((info (discourse-hub-ui-internal-post-at-point)))
        (let ((title (alist-get 'title discourse-hub-ui-internal-topic-data))
              (username (get-text-property (point) 'discourse-hub-post-username)))
          (discourse-hub-compose-internal-reply discourse-hub-ui-internal-topic-id (cdr info)
                                                title username))
      (message "No post at point."))))

(defun discourse-hub-ui-internal-can-reply ()
  "Check server permissions before starting a reply."
  (unless (discourse-hub-site-username (discourse-hub-site-current))
    (user-error "Sign in to reply"))
  (when (eq :json-false (alist-get 'can_create_post (alist-get 'details discourse-hub-ui-internal-topic-data)))
    (user-error "Replies are not permitted in this topic")))

(defun discourse-hub-ui-quote (start end)
  "Reply with a native quote of the region from START to END."
  (interactive "r")
  (discourse-hub-ui-internal-can-reply)
  (let ((number (get-text-property start 'discourse-hub-post-number))
        (user (get-text-property start 'discourse-hub-post-username))
        (id discourse-hub-ui-internal-topic-id)
        (text (buffer-substring-no-properties start end)))
    (unless (and number (< start end)
                 (not (text-property-not-all start end 'discourse-hub-post-number number)))
      (user-error "Select text within one post"))
    (discourse-hub-compose-internal-reply id number (alist-get 'title discourse-hub-ui-internal-topic-data) user)
    (insert (format "[quote=\"%s, post:%d, topic:%d\"]\n%s\n[/quote]\n\n" user number id text))))

(defun discourse-hub-ui-edit ()
  "Fetch editable Markdown for the post at point."
  (interactive)
  (let ((post (discourse-hub-ui-internal-post-data)))
    (unless (eq t (alist-get 'can_edit post)) (user-error "This post is not editable"))
    (discourse-hub-api-fetch
     (format "/posts/%d.json" (alist-get 'id post))
     (lambda (data)
       (if (stringp (alist-get 'raw data)) (discourse-hub-compose-edit data)
         (message "Discourse did not return editable Markdown")))
     'edit)))

(defun discourse-hub-ui-bookmark ()
  "Add or remove a bookmark on the post at point."
  (interactive)
  (let* ((post (discourse-hub-ui-internal-post-data)) (id (alist-get 'bookmark_id post)))
    (if id
        (when (yes-or-no-p "Remove this bookmark and its reminder? ")
          (discourse-hub-ui-internal-action "DELETE" (format "/bookmarks/%d.json" id) nil "Bookmark removed"))
      (discourse-hub-ui-internal-action "POST" "/bookmarks.json"
                                        `((bookmarkable_type . "Post") (bookmarkable_id . ,(alist-get 'id post)))
                                        "Bookmark added"))))

(defun discourse-hub-ui-watch ()
  "Set the notification level for this topic."
  (interactive)
  (let* ((levels '("Muted" "Normal" "Tracking" "Watching"))
         (choice (completing-read "Notifications: " levels nil t)))
    (discourse-hub-ui-internal-action "POST" (format "/t/%d/notifications.json" discourse-hub-ui-internal-topic-id)
                                      `((notification_level . ,(seq-position levels choice)))
                                      (concat "Notifications: " choice))))

(defun discourse-hub-ui-open-in-browser ()
  "Open the current topic in a web browser."
  (interactive)
  (when discourse-hub-ui-internal-topic-id
    (let* ((slug (or (alist-get 'slug discourse-hub-ui-internal-topic-data) ""))
           (url (format "%s/t/%s/%d/%d"
                        (discourse-hub-site-url (discourse-hub-site-current))
                        slug discourse-hub-ui-internal-topic-id (or (cdr (discourse-hub-ui-internal-post-at-point)) 1))))
      (browse-url url))))

;;; Search

(defun discourse-hub-ui-search ()
  "Search the current Discourse site."
  (interactive)
  (let ((query (read-string "Search Discourse Hub: ")))
    (when (and query (not (string-empty-p query)))
      (message "Searching for '%s'..." query)
      (discourse-hub-api-fetch
       (format "/search.json?q=%s" (url-hexify-string query))
       (lambda (results) (discourse-hub-ui-internal-show-search-results query results)) 'search))))

(defun discourse-hub-ui-internal-show-search-results (query data)
  "Display search results for QUERY from DATA."
  (let* ((topics (alist-get 'topics data))
         (posts (alist-get 'posts data))
         (site (discourse-hub-site-current))
         (buf (discourse-hub-site-buffer site (concat "Search " query))))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (special-mode)
        (setq discourse-hub-buffer-site site)
        (insert (propertize (format "Search results for: %s\n\n" query)
                            'face '(:weight bold :height 1.2)))
        (when topics
          (insert (propertize "Topics:\n" 'face '(:weight bold)) "\n")
          (seq-doseq (topic (if (vectorp topics) topics (vconcat topics)))
            (let ((id (alist-get 'id topic))
                  (title (or (alist-get 'title topic) "")))
              (insert-text-button title
                                  'action (lambda (_) (discourse-hub-ui-show-topic id))
                                  'face 'discourse-hub-ui-topic-title-face)
              (insert "\n")))
          (insert "\n"))
        (when posts
          (insert (propertize "Posts:\n" 'face '(:weight bold)) "\n")
          (seq-doseq (post (if (vectorp posts) posts (vconcat posts)))
            (let ((topic-id (alist-get 'topic_id post))
                  (number (alist-get 'post_number post))
                  (blurb (or (alist-get 'blurb post) ""))
                  (username (or (alist-get 'username post) "")))
              (insert (propertize username 'face 'discourse-hub-ui-author-face) ": ")
              (insert-text-button (truncate-string-to-width blurb 80 nil nil t)
                                  'action (lambda (_)
                                            (discourse-hub-ui-show-topic topic-id number))
                                  'face 'default)
              (insert "\n")))))
      (goto-char (point-min))
      (discourse-hub-ui-internal-display-in-main buf))))

;;; Notifications

(defun discourse-hub-ui-notifications ()
  "Show notifications for the current user."
  (interactive)
  (message "Fetching notifications...")
  (discourse-hub-api-fetch "/notifications.json" #'discourse-hub-ui-internal-show-notifications 'notifications))

(defun discourse-hub-ui-internal-notification-type-name (type-id)
  "Return a human-readable name for notification TYPE-ID."
  (pcase type-id
    (1 "mentioned")
    (2 "replied")
    (3 "quoted")
    (4 "edited")
    (5 "liked")
    (6 "private message")
    (7 "invited to topic")
    (8 "invitee accepted")
    (9 "posted")
    (10 "moved post")
    (11 "linked")
    (12 "granted badge")
    (13 "invited to PM")
    (14 "watching first post")
    (15 "topic reminder")
    (16 "liked consolidated")
    (17 "post approved")
    (_ (format "type:%d" type-id))))

(define-derived-mode discourse-hub-ui-notifications-mode special-mode "Notifications"
  "Read Discourse notifications."
  (local-set-key (kbd "g") #'discourse-hub-ui-notifications))

(defun discourse-hub-ui-internal-show-notifications (data)
  "Display notifications from DATA."
  (let* ((notifications (alist-get 'notifications data))
         (site (discourse-hub-site-current))
         (buf (discourse-hub-site-buffer site "Notifications")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (discourse-hub-ui-notifications-mode)
        (setq discourse-hub-buffer-site site)
        (insert (propertize "Notifications\n\n" 'face '(:weight bold :height 1.3)))
        (if (or (null notifications) (= 0 (length notifications)))
            (insert "No notifications.\n")
          (seq-doseq (notif (if (vectorp notifications)
                                notifications
                              (vconcat notifications)))
            (let* ((type (alist-get 'notification_type notif))
                   (read-p (alist-get 'read notif))
                   (data (alist-get 'data notif))
                   (number (alist-get 'post_number notif))
                   (topic-title (or (alist-get 'fancy_title notif) (alist-get 'topic_title data) "Topic"))
                   (display-name (or (alist-get 'display_username data) ""))
                   (topic-id (alist-get 'topic_id notif))
                   (created (alist-get 'created_at notif)))
              (insert (if (eq read-p :json-false) "● " "  "))
              (insert (propertize (discourse-hub-ui-internal-notification-type-name type)
                                  'face 'discourse-hub-ui-category-face)
                      " ")
              (when (not (string-empty-p display-name))
                (insert (propertize display-name 'face 'discourse-hub-ui-author-face)
                        " "))
              (when (and topic-id topic-title)
                (insert-text-button topic-title
                                    'action (lambda (_)
                                              (discourse-hub-ui-show-topic topic-id number))
                                    'face 'discourse-hub-ui-topic-title-face))
              (insert "  "
                      (propertize (discourse-hub-ui-internal-format-time-elapsed created)
                                  'face 'discourse-hub-ui-date-face)
                      "\n")))))
      (goto-char (point-min))
      (discourse-hub-ui-internal-display-in-main buf))))

;;; New topic from topic list

(defun discourse-hub-ui-new-topic ()
  "Compose a new topic in the current category."
  (interactive)
  (unless (discourse-hub-site-username (discourse-hub-site-current)) (user-error "Sign in to post"))
  (unless discourse-hub-ui-internal-topics-category-id (user-error "Navigate to a category first"))
  (let ((category (and (buffer-live-p (discourse-hub-ui-internal-sidebar))
                       (seq-find (lambda (cat) (equal discourse-hub-ui-internal-topics-category-id (alist-get 'id cat)))
                                 (buffer-local-value 'discourse-hub-ui-internal-categories-data (discourse-hub-ui-internal-sidebar))))))
    (when (memq (alist-get 'permission category) '(2 3))
      (user-error "You cannot start topics in this category"))
    (discourse-hub-compose-internal-new-topic discourse-hub-ui-internal-topics-category-id
                                              discourse-hub-ui-internal-topics-category-name category)))

(provide 'discourse-hub-ui)

;;; discourse-hub-ui.el ends here
