;;; discourse-hub-test.el --- Offline Discourse integration tests -*- lexical-binding: t; -*-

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

;; Run the offline ERT suite as described in README.org.

;;; Code:

(require 'ert)
(require 'discourse-hub)

;; Emacs 27 starts batch mode with only ten columns, too few for a sidebar.
(when (and noninteractive (< (window-total-width (frame-root-window)) 80))
  (set-frame-size (selected-frame) 100 32))

(defmacro discourse-hub-test-with-site (&rest body)
  "Run BODY without allowing network access or changes to user files."
  (declare (indent 0))
  `(let* ((discourse-hub-internal-sites (make-hash-table :test 'equal))
          (discourse-hub-internal-current-site (discourse-hub-site-internal-create :url "https://a.invalid"
                                                                                   :username "alex" :auth-method 'api-key))
          (discourse-hub-internal-read-state (make-hash-table :test 'equal))
          (discourse-hub-site-configs nil)
          (discourse-hub-saved-sites nil)
          (discourse-hub-auto-refresh-interval nil)
          (discourse-hub-live-updates nil)
          (discourse-hub-compose-draft-directory nil)
          (discourse-hub-read-tracking 'manual)
          (discourse-hub-compose-use-markdown-mode nil)
          (old-buffers (buffer-list)))
     (cl-letf (((symbol-function 'url-retrieve) (lambda (&rest _) (ert-fail "Unexpected network")))
               ((symbol-function 'url-retrieve-synchronously) (lambda (&rest _) (ert-fail "Unexpected network"))))
       (save-window-excursion
         (unwind-protect
             (with-temp-buffer
               (setq discourse-hub-buffer-site discourse-hub-internal-current-site)
               ,@body)
           (dolist (buf (buffer-list))
             (when (and (not (memq buf old-buffers))
                        (string-prefix-p "*Discourse Hub:" (buffer-name buf)))
               (kill-buffer buf))))))))

(ert-deftest discourse-hub-json-topic-flags ()
  (discourse-hub-test-with-site
   (let* ((row (json-read-from-string
                "{\"id\":9,\"title\":\"Example\",\"pinned\":false,\"unread_posts\":3,\"new_posts\":3}"))
          (cells (cadr (discourse-hub-ui-internal-format-topic-entry row nil))))
     (should-not (equal "*" (aref cells 0)))
     (should (equal "Example  (3 new)" (aref cells 1))))))

(ert-deftest discourse-hub-cooked-code-is-literal ()
  (skip-unless (and (fboundp 'libxml-parse-html-region) (libxml-available-p)))
  (discourse-hub-test-with-site
   (discourse-hub-ui-internal-render-post
    '((id . 7) (post_number . 1)
      (cooked . "<p>- item<br>\nmore</p><pre><code>&lt;div&gt;**literal**&lt;/div&gt;</code></pre><a href=\"/t/foo/8\">Relative</a>")))
   (should (string-match-p (regexp-quote "<div>**literal**</div>") (buffer-string)))
   (goto-char (point-min))
   (search-forward "Relat")
   (should (equal "https://a.invalid/t/foo/8" (get-text-property (point) 'shr-url)))))

(ert-deftest discourse-hub-plain-text-preserves-structure ()
  (let ((discourse-hub-ui-render-html 'plain-text)
        (site (discourse-hub-site-internal-create :url "https://a.invalid/forum")))
    (cl-letf (((symbol-function 'discourse-hub-ui-internal-try-shr)
               (lambda (&rest _) (ert-fail "Plain text must not invoke shr"))))
      (with-temp-buffer
        (discourse-hub-ui-internal-insert-html
         (concat "<p>Hello <strong>there</strong>!<br>\nA&nbsp;&amp; B &#39;&#x41;&eacute;</p>"
                 "<blockquote><p>Line one<br/>Line two</p></blockquote>"
                 "<ol start='3'><li><p>First</p><p>More</p></li>"
                 "<li>Next<ul><li>Nested</li></ul></li></ol>"
                 "<p>See <a title='1 > 0' href=\"t/demo/7?x=1&amp;y=2\">Example</a>.</p>"
                 "<p>Try <code>a  &lt;b&gt;</code>.</p>"
                 "<pre><code>  &lt;tag&gt;\n\n    &amp;lt;literal&amp;gt;</code></pre>"
                 "<script>ignored()</script><style>hidden</style>")
         site)
        (should (equal (buffer-string)
                       (concat "Hello there!\nA & B 'A\u00e9\n\n"
                               "> Line one\n> Line two\n\n"
                               "3. First\n\nMore\n4. Next\n  - Nested\n\n"
                               "See Example (https://a.invalid/forum/t/demo/7?x=1&y=2).\n\n"
                               "Try `a  <b>`.\n\n  <tag>\n\n    &lt;literal&gt;")))))))

(ert-deftest discourse-hub-automatic-rendering-without-libxml ()
  (discourse-hub-test-with-site
   (cl-letf (((symbol-function 'libxml-available-p) #'ignore))
     (dolist (mode '(auto t))
       (let ((discourse-hub-ui-render-html mode))
         (erase-buffer)
         (discourse-hub-ui-internal-render-post
          '((id . 55) (post_number . 3) (cooked . "<p>See <a href='/t/8'>discussion</a>.</p>")))
         (goto-char (point-min))
         (search-forward "See discussion (https://a.invalid/t/8).")
         (should (= 3 (get-text-property (1- (point)) 'discourse-hub-post-number)))
         (should-not (string-match-p "<p>" (buffer-string))))))))

(ert-deftest discourse-hub-renderer-failure-and-raw-mode ()
  (let ((html "<p>A &amp; B</p>"))
    (cl-letf (((symbol-function 'libxml-available-p) (lambda () t))
              ((symbol-function 'libxml-parse-html-region) (lambda (&rest _) '(p nil "Text")))
              ((symbol-function 'shr-insert-document)
               (lambda (_) (insert "Partial output") (error "Rendering failed"))))
      (dolist (mode '(auto raw nil))
        (with-temp-buffer
          (let ((discourse-hub-ui-render-html mode))
            (insert "Before: ")
            (discourse-hub-ui-internal-insert-html html nil)
            (should (equal (buffer-string)
                           (concat "Before: " (if (eq mode 'auto) "A & B" html))))))))))

(ert-deftest discourse-hub-preview-without-libxml ()
  (discourse-hub-test-with-site
   (insert "Read [this](/t/test/3)")
   (cl-letf (((symbol-function 'libxml-available-p) #'ignore)
             ((symbol-function 'executable-find) (lambda (_) "cmark"))
             ((symbol-function 'call-process-region)
              (lambda (&rest _)
                (erase-buffer)
                (insert "<p>Read <a href='/t/test/3'>this</a></p>")
                0)))
     (discourse-hub-compose-preview)
     (with-current-buffer "*Discourse Hub: Preview*"
       (should (equal (buffer-string) "Read this (https://a.invalid/t/test/3)"))))))

(ert-deftest discourse-hub-draft-follows-owner-and-failure-preserves-text ()
  (discourse-hub-test-with-site
   (let ((owner discourse-hub-internal-current-site) destination)
     (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
               ((symbol-function 'discourse-hub-api-async)
                (lambda (_method _path _data cb _channel site)
                  (setq destination site)
                  (funcall cb '((error . t) (status . 422) (body (errors . ["Too short"])))))))
       (discourse-hub-compose-internal-reply 99 nil "Draft")
       (insert "My reply")
       (setq discourse-hub-internal-current-site (discourse-hub-site-internal-create :url "https://b.invalid"))
       (discourse-hub-compose-send)
       (should (eq destination owner))
       (should (equal "My reply" (discourse-hub-compose-internal-extract-body)))
       (should-not discourse-hub-compose-internal-sending)
       (let ((first (current-buffer)))
         (discourse-hub-compose-internal-reply 99 nil "Draft")
         (should-not (eq first (current-buffer)))
         (should (buffer-live-p first)))))))

(ert-deftest discourse-hub-thread-loads-by-id-without-marking-unseen-posts ()
  (discourse-hub-test-with-site
   (let (requests)
     (cl-letf (((symbol-function 'discourse-hub-api-async)
                (lambda (method path _data cb &rest _)
                  (push (concat method " " path) requests)
                  (funcall cb
                           (if (equal path "/t/4.json")
                               '((highest_post_number . 42)
                                 (post_stream (stream . [55 65 98])
                                              (posts . [((id . 55) (post_number . 1))])))
                             '((post_stream (posts . [((id . 65) (post_number . 7))
                                                      ((id . 98) (post_number . 42))]))))))))
       (discourse-hub-ui-show-topic 4)
       (discourse-hub-ui-next-post)
       (should (equal (discourse-hub-ui-internal-post-at-point) '(65 . 7)))
       (should (equal requests '("GET /t/4/posts.json?post_ids%5B%5D=65&post_ids%5B%5D=98"
                                 "GET /t/4.json")))
       (should (= 0 (hash-table-count discourse-hub-internal-read-state)))
       (discourse-hub-ui-prev-post)
       (should (equal (discourse-hub-ui-internal-post-at-point) '(55 . 1)))))))

(ert-deftest discourse-hub-anonymous-is-read-only ()
  (discourse-hub-test-with-site
   (cl-letf (((symbol-function 'auth-source-search) (lambda (&rest _) (ert-fail "Prompted"))))
     (let ((site (discourse-hub-api-connect "https://a.invalid:8443/forum/" 'anonymous)))
       (should (equal (discourse-hub-site-url site) "https://a.invalid:8443/forum"))
       (should-error (discourse-hub-api-internal-post "/posts.json" nil site) :type 'user-error)
       (should-error (discourse-hub-api-async "POST" "/posts.json" nil #'ignore nil site)
                     :type 'user-error)))))

(ert-deftest discourse-hub-auth-requires-current-user ()
  (discourse-hub-test-with-site
   (cl-letf (((symbol-function 'discourse-hub-api-internal-get)
              (lambda (path &rest _)
                (should (equal path "/session/current.json"))
                '((error . t) (status . 403)))))
     (should-error (discourse-hub-api-connect "https://b.invalid" 'user-api-key "fixture") :type 'user-error)
     (should-not (gethash "https://b.invalid" discourse-hub-internal-sites)))))

(ert-deftest discourse-hub-read-state-separated-by-account ()
  (discourse-hub-test-with-site
   (let ((other (copy-discourse-hub-site discourse-hub-buffer-site)))
     (setf (discourse-hub-site-username other) "sam")
     (setq discourse-hub-state-internal-topic 1)
     (discourse-hub-state-record 8)
     (should (= 8 (discourse-hub-state-position discourse-hub-buffer-site 1)))
     (should (= 0 (discourse-hub-state-position other 1))))))

(ert-deftest discourse-hub-private-list-keeps-endpoint ()
  (discourse-hub-test-with-site
   (let (paths)
     (cl-letf (((symbol-function 'discourse-hub-api-fetch)
                (lambda (path cb &rest _)
                  (push path paths)
                  (funcall cb '((topic_list (topics . [((id . 3) (title . "PM"))])
                                            (more_topics_url . "/topics/private-messages/alex?page=1")))))))
       (discourse-hub-ui-internal-open-list "Messages" "/topics/private-messages/alex.json")
       (discourse-hub-ui-topics-next-page)
       (discourse-hub-ui-refresh-topics)
       (discourse-hub-ui-topics-prev-page)
       (should (equal paths '("/topics/private-messages/alex.json"
                              "/topics/private-messages/alex.json?page=1"
                              "/topics/private-messages/alex.json?page=1"
                              "/topics/private-messages/alex.json")))))))

(ert-deftest discourse-hub-category-click-uses-ancestor-slugs ()
  (discourse-hub-test-with-site
   (let (requests)
     (cl-letf (((symbol-function 'discourse-hub-api-async)
                (lambda (method path _data callback &rest _)
                  (should (equal method "GET"))
                  (cond
                   ((equal path "/site.json")
                    (funcall callback
                             '((categories . [((id . 17) (name . "Discourse.el Testing")
                                               (slug . "test-area") (parent_category_id . 4))
                                              ((id . 4) (name . "General") (slug . "general"))
                                              ((id . 21) (name . "Releases") (slug . "versions")
                                               (parent_category_id . 17))]))))
                   ((string-prefix-p "/c/" path)
                    (push path requests)
                    (funcall callback
                             '((topic_list (topics . [((id . 88) (title . "Test topic"))])
                                           (more_topics_url . "/c/general/test-area/17/l/latest?page=1")))))))))
       (discourse-hub-ui-show-categories)
       (goto-char (point-min))
       (search-forward "Discourse.el")
       (should (get-text-property (point) 'follow-link))
       (let ((event (list 'mouse-2 (list (selected-window) (point) '(0 . 0) 0))))
         (goto-char (point-min))
         (funcall (key-binding [mouse-2]) event))
       (should (equal (car requests) "/c/general/test-area/17/l/latest.json"))
       (should (equal discourse-hub-ui-internal-topics-category-id 17))
       (should (string-match-p "Test topic" (buffer-string)))
       (discourse-hub-ui-topics-next-page)
       (should (equal (car requests) "/c/general/test-area/17/l/latest.json?page=1"))
       (discourse-hub-ui-focus-sidebar)
       (search-forward "Releases")
       (discourse-hub-ui-activate-item)
       (should (equal (car requests) "/c/general/test-area/versions/21/l/latest.json"))
       (discourse-hub-ui-focus-sidebar)
       (goto-char (point-min))
       (search-forward "General")
       (discourse-hub-ui-activate-item)
       (should (equal (car requests) "/c/general/4/l/latest.json"))))))

(ert-deftest discourse-hub-category-failure-is-not-an-empty-list ()
  (discourse-hub-test-with-site
   (let ((result '((error . t) (status . 403))))
     (cl-letf (((symbol-function 'discourse-hub-api-async)
                (lambda (_method path _data callback &rest _)
                  (should (equal path "/c/general/test-area/17/l/latest.json"))
                  (funcall callback result))))
       (discourse-hub-ui-show-topics "general/test-area" 17 "Testing")
       (should (string-match-p "Could not load Testing: HTTP 403" (buffer-string)))
       (should-not (string-match-p "No topics" (buffer-string)))
       (setq result '((topic_list (topics . []))))
       (discourse-hub-ui-refresh-topics)
       (should (string-match-p "No topics in Testing" (buffer-string)))
       (should-not (string-match-p "403" (buffer-string)))
       (setq result '((topic_list (topics . [((id . 88) (title . "Accessible topic"))]))))
       (discourse-hub-ui-refresh-topics)
       (setq result '((error . t) (status . 503)))
       (discourse-hub-ui-refresh-topics)
       (should (string-match-p "Accessible topic" (buffer-string)))))))

(ert-deftest discourse-hub-like-rejection-does-not-claim-success ()
  (discourse-hub-test-with-site
   (let (notice)
     (cl-letf (((symbol-function 'discourse-hub-api-async)
                (lambda (_method _path _data cb &rest _)
                  (funcall cb '((error . t) (status . 403)))))
               ((symbol-function 'message)
                (lambda (fmt &rest args) (setq notice (apply #'format fmt args)))))
       (setq discourse-hub-ui-internal-topic-data '((post_stream (posts . [((id . 11))]))))
       (insert (propertize "Hello" 'discourse-hub-post-id 11 'discourse-hub-post-number 1))
       (goto-char 1)
       (discourse-hub-ui-like-post-at-point)
       (should (string-match-p "403" notice))))))

(ert-deftest discourse-hub-http-cancels-stale-results ()
  (discourse-hub-test-with-site
   (let (callbacks results)
     (cl-letf (((symbol-function 'url-retrieve)
                (lambda (_url callback &rest _)
                  (push callback callbacks)
                  (current-buffer))))
       (dotimes (i 2)
         (let ((id i))
           (discourse-hub-api-fetch "/latest.json" (lambda (_) (push id results)) 'latest)))
       (dolist (callback callbacks)
         (with-temp-buffer
           (setq-local url-http-response-status 200)
           (insert "HTTP/1.1 200 OK\r\n\r\n{\"topics\":[]}")
           (funcall callback nil)))
       (should (equal results '(1)))))))

(ert-deftest discourse-hub-http-rate-limit ()
  (discourse-hub-test-with-site
   (let ((site discourse-hub-buffer-site))
     (with-temp-buffer
       (setq-local url-http-response-status 429)
       (insert "HTTP/1.1 429 Too Many Requests\r\nRetry-After: 10\r\n\r\n")
       (setq-local url-http-end-of-headers (point-marker))
       (insert "{\"errors\":[\"wait\"]}")
       (should (equal 10 (alist-get 'retry-after (discourse-hub-api-internal-decode site)))))
     (should-error (discourse-hub-api-internal-check-request site "GET" "/latest.json") :type 'user-error))))

(ert-deftest discourse-hub-queued-reply-is-not-published ()
  (discourse-hub-test-with-site
   (let ((discourse-hub-compose-after-send-hook (list (lambda (_) (ert-fail "Not published")))))
     (discourse-hub-compose-internal-reply 55)
     (let ((draft (current-buffer)))
       (discourse-hub-compose-internal-submitted '((success . t) (action . "enqueued")) (buffer-chars-modified-tick))
       (should-not (buffer-live-p draft))))))

(ert-deftest discourse-hub-attachment-error-does-not-insert-invalid-link ()
  (discourse-hub-test-with-site
   (cl-letf (((symbol-function 'discourse-hub-api-upload-file)
              (lambda (_file cb _site) (funcall cb '((errors . ["Not allowed"]))))))
     (discourse-hub-compose-attach-file (locate-library "discourse-hub"))
     (should (string-empty-p (buffer-string))))))

(ert-deftest discourse-hub-new-topic-requires-title-and-tags ()
  (discourse-hub-test-with-site
   (discourse-hub-compose-internal-new-topic 4 "Help" '((minimum_required_tags . 2) (topic_template . "Details")))
   (should-error (discourse-hub-compose-internal-new-data "Details") :type 'user-error)
   (insert "A new topic")
   (should-error (discourse-hub-compose-internal-new-data "Details") :type 'user-error)
   (forward-line)
   (end-of-line)
   (insert "emacs, lisp")
   (let ((data (discourse-hub-compose-internal-new-data (discourse-hub-compose-internal-extract-body))))
     (should (equal (alist-get 'raw data) "Details"))
     (should (equal (alist-get 'tags data) ["emacs" "lisp"])))))

(ert-deftest discourse-hub-edit-keeps-original-markdown ()
  (discourse-hub-test-with-site
   (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
             ((symbol-function 'discourse-hub-api-async)
              (lambda (method path data &rest _)
                (should (equal method "PUT"))
                (should (equal path "/posts/4.json"))
                (should (equal (json-encode data)
                               "{\"post\":{\"raw\":\"    example!\",\"original_text\":\"    example\"}}")))))
     (discourse-hub-compose-edit '((topic_id . 3) (id . 4) (post_number . 2) (raw . "    example")))
     (insert "!")
     (discourse-hub-compose-send))))

(ert-deftest discourse-hub-draft-round-trip ()
  (discourse-hub-test-with-site
   (let* ((discourse-hub-compose-draft-directory (make-temp-file "discourse-hub-test-" t))
          (dir (discourse-hub-compose-internal-directory)))
     (unwind-protect
         (progn
           (discourse-hub-compose-internal-reply 88 5 "Original" "sam")
           (insert "Draft text")
           (kill-buffer (current-buffer))
           (with-temp-buffer
             (setq discourse-hub-buffer-site discourse-hub-internal-current-site)
             (cl-letf (((symbol-function 'completing-read) (lambda (_ choices &rest _) (caar choices))))
               (discourse-hub-compose-drafts))
             (should (equal "Draft text" (discourse-hub-compose-internal-extract-body)))
             (should (equal 88 discourse-hub-compose-internal-topic-id))
             (should (equal 5 discourse-hub-compose-internal-reply-to-post-number))
             (discourse-hub-compose-internal-finish)))
       (when (file-directory-p dir) (delete-directory dir))
       (delete-directory discourse-hub-compose-draft-directory)))))

(ert-deftest discourse-hub-sampling-only-sends-visible-post-numbers ()
  (discourse-hub-test-with-site
   (let ((discourse-hub-read-tracking 'server)
         (discourse-hub-read-state-file (make-temp-file "discourse-hub-state-"))
         params)
     (unwind-protect
         (cl-letf (((symbol-function 'discourse-hub-api-async)
                    (lambda (_ path body &rest _)
                      (should (equal "/topics/timings.json" path))
                      (setq params (url-unhex-string body))))
                   ((symbol-function 'frame-focus-state) (lambda (&rest _) t))
                   ((symbol-function 'current-idle-time) #'ignore)
                   ((symbol-function 'discourse-hub-state-internal-visible) (lambda (_) '(8 11))))
           (switch-to-buffer (current-buffer))
           (setq discourse-hub-state-internal-topic 5 discourse-hub-state-internal-last-sample (list (- (float-time) 1) 1 8))
           (discourse-hub-state-internal-sample (current-buffer))
           (discourse-hub-state-flush)
           (should (string-match-p "timings\\[8\\]=" params))
           (should-not (string-match-p "timings\\[1" params))
           (should (= 8 (discourse-hub-state-position discourse-hub-buffer-site 5))))
       (delete-file discourse-hub-read-state-file)))))

(ert-deftest discourse-hub-pairing-verifies-encrypted-approval ()
  (skip-unless (executable-find "openssl"))
  (let ((file (make-temp-file "discourse-hub-test-public-"))
        (discourse-hub-live-updates nil)
        response)
    (unwind-protect
        (cl-letf (((symbol-function 'browse-url)
                   (lambda (url &rest _)
                     (let* ((params (url-parse-query-string (cadr (split-string url "?"))))
                            (nonce (cadr (assoc "nonce" params))))
                       (should (equal "read" (cadr (assoc "scopes" params))))
                       ;; Older url-parse-query-string flattens PEM newlines.
                       (should (string-match "public_key=\\([^&]+\\)" url))
                       (let ((pem (url-unhex-string (match-string 1 url) t)))
                         (with-temp-file file (insert pem)))
                       (setq response
                             (base64-encode-string
                              (discourse-hub-auth-internal-openssl
                               (json-encode `((nonce . ,nonce) (key . "test-only")))
                               "pkeyutl" "-encrypt" "-pubin" "-inkey" file))))))
                  ((symbol-function 'read-passwd) (lambda (&rest _) response)))
          (should (equal "test-only" (discourse-hub-auth-internal-pair "https://a.invalid" nil)))
          (cl-letf (((symbol-function 'browse-url) #'ignore))
            (should-error (discourse-hub-auth-internal-pair "https://a.invalid" nil) :type 'user-error)))
      (delete-file file))))

(ert-deftest discourse-hub-live-events-are-coalesced ()
  (discourse-hub-test-with-site
   (let ((refreshes 0)
         (events [((channel . "/__status") (data (/latest . 10)))
                  ((channel . "/topic/4") (message_id . 9))
                  ((channel . "/topic/4") (message_id . 10))]))
     (setq discourse-hub-live-internal-positions (make-hash-table :test 'equal))
     (cl-letf (((symbol-function 'discourse-hub-live-internal-refresh) (lambda () (cl-incf refreshes))))
       (discourse-hub-live-internal-events events)
       (discourse-hub-live-internal-events events)
       (should (= refreshes 1))
       (should (= (gethash "/latest" discourse-hub-live-internal-positions) 10))
       (should (= (gethash "/topic/4" discourse-hub-live-internal-positions) 10))))))

(ert-deftest discourse-hub-sidebar-switch-and-disconnect ()
  (discourse-hub-test-with-site
   (let ((a discourse-hub-internal-current-site)
         (b (discourse-hub-site-internal-create :url "https://b.invalid" :username "sam"))
         (discourse-hub-auto-refresh-interval 60))
     (cl-letf (((symbol-function 'discourse-hub-api-fetch) #'ignore))
       (discourse-hub-ui-show-categories a)
       (should (eq a discourse-hub-buffer-site))
       (discourse-hub-ui-show-categories b)
       (should (eq b discourse-hub-buffer-site))
       (should discourse-hub-live-internal-timer)
       (discourse-hub-api-disconnect b)
       (should-not discourse-hub-live-internal-timer)
       (should-error (discourse-hub-site-current) :type 'user-error)
       (should-not (discourse-hub-site-disconnected a))))))

(ert-deftest discourse-hub-async-sign-in-verifies-user-before-switching ()
  (discourse-hub-test-with-site
   (let (requests verified)
     (cl-letf (((symbol-function 'discourse-hub-api-async)
                (lambda (_method path _data cb &rest _) (push (cons path cb) requests))))
       (discourse-hub-api-connect "https://b.invalid" 'user-api-key "fixture"
                                  (lambda (site) (setq verified site)))
       (should-not verified)
       (should (equal (caar requests) "/session/current.json"))
       (funcall (cdar requests) '((current_user (username . "sam") (id . 5))))
       (should (eq verified discourse-hub-internal-current-site))
       (should (equal (discourse-hub-site-username verified) "sam"))
       (should (equal (discourse-hub-site-url discourse-hub-buffer-site) "https://a.invalid"))))))

(ert-deftest discourse-hub-forum-navigation-and-counts ()
  (discourse-hub-test-with-site
   (let* ((a discourse-hub-internal-current-site)
          (b (discourse-hub-site-internal-create
              :url "https://b.invalid" :username "sam"
              :tracking [((last_read_post_number . 1) (highest_post_number . 3)
                          (notification_level . 2))]))
          (discourse-hub-site-configs '(("https://c.invalid" :auth-method session)))
          late-response)
     (dolist (site (list a b))
       (puthash (discourse-hub-site-url site) site discourse-hub-internal-sites))
     (cl-letf (((symbol-function 'discourse-hub-api-fetch)
                (lambda (path callback &rest _)
                  (when (equal path "/latest.json")
                    (if (eq a discourse-hub-buffer-site)
                        (let ((buffer (current-buffer)))
                          (setq late-response
                                (lambda ()
                                  (with-current-buffer buffer
                                    (funcall callback '((topic_list (topics . [((id . 7) (title . "Forum A"))]))))))))
                      (funcall callback '((topic_list (topics . [((id . 7) (title . "Forum B"))])))))))))
       (discourse-hub)
       (should (string-match-p "b.invalid  1" (buffer-string)))
       (should (string-match-p "c.invalid  connect" (buffer-string)))
       (should (eq (get-text-property (point) 'discourse-hub-action) 'latest))
       (discourse-hub-ui-sidebar-prev-item)
       (should (eq (get-text-property (point) 'discourse-hub-action) 'all-unread))
       (discourse-hub-ui-sidebar-next-item)
       (should (eq (get-text-property (point) 'discourse-hub-action) 'latest))
       (goto-char (point-min))
       (search-forward "b.invalid")
       (discourse-hub-ui-activate-item)
       (should (eq discourse-hub-buffer-site b))
       (funcall late-response)
       (save-selected-window
         (discourse-hub-ui-focus-main)
         (should (eq discourse-hub-buffer-site b))
         (should (string-match-p "Forum B" (buffer-string)))
         (should-not (string-match-p "Forum A" (buffer-string))))
       (discourse-hub-disconnect)
       (should (eq discourse-hub-internal-current-site a))
       (should (get-buffer-window (discourse-hub-site-sidebar a)))))))

(ert-deftest discourse-hub-local-reading-updates-unread-views ()
  (discourse-hub-test-with-site
   (let* ((a discourse-hub-internal-current-site)
          (b (discourse-hub-site-internal-create :url "https://b.invalid" :username "sam"))
          (discourse-hub-read-tracking 'local)
          (discourse-hub-read-state-file (make-temp-file "discourse-hub-state-"))
          (report [((topic_id . 7) (category_id . 3) (notification_level . 2)
                    (last_read_post_number . 1) (highest_post_number . 4))])
          (topic '((id . 7) (title . "Discussion") (last_read_post_number . 1)
                   (highest_post_number . 4) (unread_posts . 3)))
          (visible '(2 3)) combined single)
     (dolist (site (list a b))
       (puthash (discourse-hub-site-url site) site discourse-hub-internal-sites)
       (setf (discourse-hub-site-tracking site) report))
     (unwind-protect
         (cl-letf (((symbol-function 'frame-focus-state) (lambda (&rest _) t))
                   ((symbol-function 'current-idle-time) #'ignore)
                   ((symbol-function 'discourse-hub-state-internal-visible) (lambda (_) visible))
                   ((symbol-function 'discourse-hub-api-async)
                    (lambda (method path _data cb &rest _)
                      (should (equal method "GET"))
                      (pcase path
                        ("/unread.json" (funcall cb `((topic_list (topics . [,topic])))))
                        ("/t/7/2.json"
                         (funcall cb '((post_stream (posts . [((id . 10) (post_number . 2))
                                                              ((id . 11) (post_number . 3))
                                                              ((id . 12) (post_number . 4))])))))
                        (_ (should-not (string-prefix-p "/t/" path)))))))
           (discourse-hub-ui-show-categories a)
           (discourse-hub-unread)
           (setq combined (current-buffer))
           (discourse-hub-ui-internal-open-list "Unread" "/unread.json")
           (setq single (current-buffer))
           (goto-char (point-min))
           (discourse-hub-ui-open-topic)
           (should (equal (discourse-hub-ui-internal-post-at-point) '(10 . 2)))
           (setq discourse-hub-state-internal-last-sample (list (- (float-time) 1) 2 3))
           (discourse-hub-state-internal-sample (current-buffer))
           (with-current-buffer single
             (should (string-match-p "1 new" (buffer-string))))
           (with-current-buffer combined
             (should (equal "1" (aref (cadr (assoc '("https://a.invalid" . 7) tabulated-list-entries)) 1))))
           (setq visible '(4)
                 discourse-hub-state-internal-last-sample (list (- (float-time) 1) 4))
           (discourse-hub-ui-topic-quit)
           (should (eq single (current-buffer)))
           (should-not tabulated-list-entries)
           (discourse-hub-ui-refresh-topics)
           (should-not tabulated-list-entries)
           (with-current-buffer combined
             (should (equal (mapcar #'car tabulated-list-entries) '(("https://b.invalid" . 7))))
             (discourse-hub-ui-refresh-unread)
             (should (equal (mapcar #'car tabulated-list-entries) '(("https://b.invalid" . 7)))))
           (with-current-buffer (discourse-hub-site-sidebar a)
             (should (string-match-p "a.invalid  0" (buffer-string)))
             (should (string-match-p "b.invalid  1" (buffer-string)))
             (should (zerop (car (gethash 3 (plist-get discourse-hub-ui-internal-nav-items :categories))))))
           (setq topic (cons '(highest_post_number . 5) topic))
           (discourse-hub-ui-refresh-topics)
           (should (string-match-p "1 new" (buffer-string))))
       (delete-file discourse-hub-read-state-file)))))

(ert-deftest discourse-hub-unread-routes-overlapping-ids ()
  (discourse-hub-test-with-site
   (let* ((a discourse-hub-internal-current-site)
          (b (discourse-hub-site-internal-create :url "https://b.invalid/sub" :username "sam"))
          (public (discourse-hub-site-internal-create :url "https://public.invalid"
                                                      :auth-method 'anonymous))
          calls opened)
     (dolist (site (list a b public))
       (puthash (discourse-hub-site-url site) site discourse-hub-internal-sites))
     (cl-letf (((symbol-function 'discourse-hub-api-fetch)
                (lambda (path &rest _)
                  (when (string-prefix-p "/t/" path)
                    (setq opened (cons discourse-hub-buffer-site path)))))
               ((symbol-function 'discourse-hub-api-async)
                (lambda (method path _data callback _channel site)
                  (should (equal method "GET"))
                  (push (cons site path) calls)
                  (funcall callback
                           (cond
                            ((eq site a)
                             '((topic_list (topics . [((id . 7) (title . "Older")
                                                       (last_posted_at . "2026-01-01"))]))))
                            ((equal path "/unread.json")
                             '((topic_list (topics . [((id . 7) (title . "Recent")
                                                       (last_posted_at . "2026-02-01")
                                                       (last_read_post_number . 4))])
                                           (more_topics_url . "/sub/unread?page=1"))))
                            (t '((topic_list (topics . [((id . 7) (title . "Recent"))
                                                        ((id . 9) (title . "More"))])))))))))
       (discourse-hub-ui-show-categories b)
       (discourse-hub-ui-show-categories a)
       (discourse-hub-unread)
       (should (= (length calls) 2))
       (should-not (assq public calls))
       (should-not discourse-hub-buffer-site)
       (should (= 2 (length tabulated-list-entries)))
       (should (equal (caar tabulated-list-entries) '("https://b.invalid/sub" . 7)))
       (goto-char (point-min))
       (discourse-hub-ui-open-unread)
       (should (eq (car opened) b))
       (should (equal (cdr opened) "/t/7/5.json"))
       (should (get-buffer-window (discourse-hub-site-sidebar b)))
       (discourse-hub-ui-topic-quit)
       (should (derived-mode-p 'discourse-hub-ui-unread-mode))
       (should-not discourse-hub-buffer-site)
       (discourse-hub-ui-more-unread)
       (should (eq (caar calls) b))
       (should (equal (cdar calls) "/unread.json?page=1"))
       (should (= 3 (length calls)))
       (should (= 3 (length tabulated-list-entries)))))))

(ert-deftest discourse-hub-unread-isolates-errors-and-stale-responses ()
  (discourse-hub-test-with-site
   (let* ((a discourse-hub-internal-current-site)
          (b (discourse-hub-site-internal-create :url "https://b.invalid" :username "sam"))
          callbacks)
     (dolist (site (list a b))
       (puthash (discourse-hub-site-url site) site discourse-hub-internal-sites))
     (cl-letf (((symbol-function 'discourse-hub-api-async)
                (lambda (_method _path _data cb _channel site)
                  (if (eq site a) (push cb callbacks) (user-error "Rate limited")))))
       (discourse-hub-unread)
       (discourse-hub-ui-refresh-unread)
       (funcall (car callbacks) '((topic_list (topics . [((id . 2) (title . "Current"))]))))
       (funcall (cadr callbacks) '((topic_list (topics . [((id . 1) (title . "Stale"))]))))
       (should (string-match-p "Current" (buffer-string)))
       (should (string-match-p "Rate limited" (buffer-string)))
       (should-not (string-match-p "Stale" (buffer-string)))
       (discourse-hub-api-disconnect a)
       (should-not (string-match-p "Current" (buffer-string)))
       (funcall (car callbacks) '((topic_list (topics . [((id . 2) (title . "Late"))]))))
       (should-not (string-match-p "Late" (buffer-string)))))))

(ert-deftest discourse-hub-unread-public-only-can-quit-after-disconnect ()
  (discourse-hub-test-with-site
   (discourse-hub-api-connect "https://public.invalid" 'anonymous)
   (discourse-hub-unread)
   (should (string-match-p "No signed-in forums" (buffer-string)))
   (discourse-hub-disconnect)
   (let ((view (current-buffer)))
     (discourse-hub-ui-topics-quit)
     (should-not (buffer-live-p view)))))

;;; discourse-hub-test.el ends here
