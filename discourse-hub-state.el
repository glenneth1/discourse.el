;;; discourse-hub-state.el --- Reading positions and topic tracking -*- lexical-binding: t; -*-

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

;; Separate post IDs (stream loading) from topic-relative numbers (read state).

;;; Code:

(require 'discourse-hub-api)

(defcustom discourse-hub-read-tracking 'local
  "Track visible posts locally, on the server, manually, or not at all.
Manual tracking records an explicit local position.  Anonymous sessions
never upload timings."
  :type '(choice (const local) (const server) (const manual) (const nil))
  :group 'discourse-hub)

(defcustom discourse-hub-read-state-file
  (expand-file-name "discourse-read-state.el" user-emacs-directory)
  "File containing per-account reading positions."
  :type 'file :group 'discourse-hub)

(defvar discourse-hub-internal-read-state nil)
(defvar discourse-hub-state-progress-hook nil
  "Functions called with the site and topic ID when a local marker advances.")
(defvar-local discourse-hub-state-internal-last-sample nil)
(defvar-local discourse-hub-state-internal-timings nil)
(defvar-local discourse-hub-state-internal-topic-time 0)
(defvar-local discourse-hub-state-internal-timer nil)
(defvar-local discourse-hub-state-internal-topic nil)
(defvar-local discourse-hub-state-internal-dirty nil)

(defun discourse-hub-state-internal-table ()
  "Load saved positions once.  Legacy unscoped keys are not assigned to users."
  (or discourse-hub-internal-read-state
      (setq discourse-hub-internal-read-state
            (or (and (file-readable-p discourse-hub-read-state-file)
                     (ignore-errors
                       (with-temp-buffer
                         (insert-file-contents discourse-hub-read-state-file)
                         (let ((data (read (current-buffer))))
                           (when (hash-table-p data) data)))))
                (make-hash-table :test 'equal)))))

(cl-defun discourse-hub-state-position (site id &optional (server nil reported))
  "Return SITE's reading position for ID, accounting for SERVER progress.
In server mode an explicit nil means the account has not read this topic.
Use the saved position for direct links without a report, not to suppress
new activity in a signed-in account's lists."
  (let ((local
         (when (and site id discourse-hub-read-tracking)
           (if (and reported (eq discourse-hub-read-tracking 'server)
                    (discourse-hub-site-username site))
               (alist-get id (discourse-hub-site-recent-reads site))
             (gethash (cons (discourse-hub-site-label site) id)
                      (discourse-hub-state-internal-table))))))
    (max (or local 0) (or server 0))))

(defun discourse-hub-state-unread-count (site topic)
  "Return remaining unread posts in TOPIC for SITE, or nil if unknown.
Use the server count until local reading advances beyond its marker.
Keep the original report intact so refreshing cannot undo local progress."
  (let* ((server (alist-get 'last_read_post_number topic))
         (read (discourse-hub-state-position site (alist-get 'id topic) server))
         (highest (alist-get 'highest_post_number topic))
         (count (or (alist-get 'unread_posts topic) (alist-get 'new_posts topic))))
    (cond
     ((and highest (> read 0) (>= read highest)) 0)
     ((and (> read (or server 0)) highest)
      (min (or count highest) (- highest read)))
     ((and server count (> read server)) (max 0 (- count (- read server))))
     ((and (zerop read) (eq (alist-get 'unseen topic) t)) 1)
     (count)
     ((and highest (> read 0)) (- highest read)))))

(defun discourse-hub-state-record (number)
  "Advance the current account's local marker to NUMBER."
  (when (and discourse-hub-read-tracking number discourse-hub-state-internal-topic)
    (let* ((site discourse-hub-buffer-site)
           (id discourse-hub-state-internal-topic)
           (key (cons (discourse-hub-site-label site) id))
           (table (discourse-hub-state-internal-table))
           (server (and (eq discourse-hub-read-tracking 'server)
                        (discourse-hub-site-username site)))
           (previous (if server (alist-get id (discourse-hub-site-recent-reads site) 0)
                       (gethash key table 0))))
      (when (> number (gethash key table 0))
        (puthash key number table)
        (setq discourse-hub-state-internal-dirty t))
      (when (> number previous)
        (when server (setf (alist-get id (discourse-hub-site-recent-reads site)) number))
        (run-hook-with-args 'discourse-hub-state-progress-hook site id)))))

(defun discourse-hub-state-flush ()
  "Persist local progress and send measured timings at most once."
  (when discourse-hub-state-internal-dirty
    (condition-case err
        (let ((print-level nil) (print-length nil))
          (make-directory (file-name-directory (expand-file-name discourse-hub-read-state-file)) t)
          (with-temp-file discourse-hub-read-state-file (prin1 discourse-hub-internal-read-state (current-buffer)))
          (set-file-modes discourse-hub-read-state-file #o600)
          (setq discourse-hub-state-internal-dirty nil))
      (file-error (message "Discourse Hub: %s" (error-message-string err)))))
  (when (and discourse-hub-state-internal-timings (eq discourse-hub-read-tracking 'server)
             (discourse-hub-site-username discourse-hub-buffer-site)
             (not (discourse-hub-site-disconnected discourse-hub-buffer-site)))
    (let ((params `(("topic_id" . ,(number-to-string discourse-hub-state-internal-topic))
                    ("topic_time" . ,(number-to-string discourse-hub-state-internal-topic-time))
                    ,@(mapcar (lambda (timing)
                                (cons (format "timings[%d]" (car timing))
                                      (number-to-string (cdr timing))))
                              discourse-hub-state-internal-timings))))
      (setq discourse-hub-state-internal-timings nil discourse-hub-state-internal-topic-time 0)
      (condition-case err
          (discourse-hub-api-async
           "POST" "/topics/timings.json" (discourse-hub-api-internal-url-encode-params params)
           (lambda (result)
             (unless (discourse-hub-api-success-p result)
               (message "Read progress saved locally: %s" (discourse-hub-api-error-message result))))
           nil discourse-hub-buffer-site "application/x-www-form-urlencoded")
        (user-error (message "%s" (error-message-string err)))))))

(defun discourse-hub-state-internal-visible (window)
  "Return the visible post numbers in WINDOW."
  (let ((pos (window-start window)) (end (window-end window t)) numbers)
    (while (< pos end)
      (when-let* ((number (get-text-property pos 'discourse-hub-post-number)))
        (push number numbers))
      (setq pos (next-single-property-change pos 'discourse-hub-post-number nil end)))
    numbers))

(defun discourse-hub-state-internal-sample (buffer)
  "Count time only for posts visible in two consecutive samples in BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let* ((win (selected-window))
             (visible (and (memq discourse-hub-read-tracking '(server local))
                           (eq buffer (window-buffer win))
                           (not (eq (frame-focus-state) nil))
                           (or (not (current-idle-time))
                               (< (float-time (current-idle-time)) 60))
                           (discourse-hub-state-internal-visible win)))
             (now (float-time))
             (elapsed (and discourse-hub-state-internal-last-sample
                           (round (* 1000 (- now (car discourse-hub-state-internal-last-sample))))))
             (seen (and elapsed (< 0 elapsed 4000)
                        (seq-intersection visible (cdr discourse-hub-state-internal-last-sample)))))
        (setq discourse-hub-state-internal-last-sample (and visible (cons now visible)))
        (when seen
          (discourse-hub-state-record (apply #'max seen))
          (cl-incf discourse-hub-state-internal-topic-time elapsed)
          (when (and (eq discourse-hub-read-tracking 'server)
                     (discourse-hub-site-username discourse-hub-buffer-site))
            (dolist (number seen)
              (cl-incf (alist-get number discourse-hub-state-internal-timings 0) elapsed))))
        (when (or (>= discourse-hub-state-internal-topic-time 15000)
                  (and (not visible) discourse-hub-state-internal-dirty))
          (discourse-hub-state-flush)
          (setq discourse-hub-state-internal-topic-time 0))))))

(defun discourse-hub-state-stop ()
  "Stop observing this topic and save outstanding progress."
  (when discourse-hub-state-internal-timer (cancel-timer discourse-hub-state-internal-timer))
  (setq discourse-hub-state-internal-timer nil)
  (discourse-hub-state-flush))

(defun discourse-hub-state-start (topic)
  "Begin observing TOPIC in the current buffer."
  (setq discourse-hub-state-internal-topic topic)
  (when (memq discourse-hub-read-tracking '(server local))
    (setq discourse-hub-state-internal-timer
          (run-at-time 1 1 #'discourse-hub-state-internal-sample (current-buffer))))
  (add-hook 'kill-buffer-hook #'discourse-hub-state-stop nil t)
  (add-hook 'change-major-mode-hook #'discourse-hub-state-stop nil t))

(defun discourse-hub-state-internal-kind (site item)
  "Classify a tracking ITEM using SITE's server and local positions."
  (let ((last (discourse-hub-state-position
               site (or (alist-get 'topic_id item) (alist-get 'id item))
               (alist-get 'last_read_post_number item)))
        (level (or (alist-get 'notification_level item) 1)))
    (cond ((and (> last 0) (>= level 2) (< last (or (alist-get 'highest_post_number item) 0))) 'unread)
          ((and (zerop last) (> level 0)
                (eq t (alist-get 'created_in_new_period item))) 'new))))

(defun discourse-hub-state-counts (site)
  "Return navigation and category counts from SITE's cached reports."
  (let ((cats (make-hash-table :test 'eql)) (new 0) (unread 0))
    (seq-doseq (item (discourse-hub-site-tracking site))
      (let* ((id (alist-get 'category_id item))
             (entry (or (gethash id cats) (cons 0 0))))
        (pcase (discourse-hub-state-internal-kind site item)
          ('new (cl-incf new) (cl-incf (cdr entry)))
          ('unread (cl-incf unread) (cl-incf (car entry))))
        (puthash id entry cats)))
    (list :new new :unread unread :categories cats
          :messages (seq-count (lambda (item) (discourse-hub-state-internal-kind site item))
                               (discourse-hub-site-pm-tracking site)))))

(defun discourse-hub-state-refresh (callback)
  "Refresh tracking data for this account, calling CALLBACK on arrival."
  (let* ((site (discourse-hub-site-current)) (user (discourse-hub-site-username site)))
    (when user
      (dolist (kind '(tracking private))
        (let* ((private (eq kind 'private))
               (pending (unless private (copy-alist (discourse-hub-site-recent-reads site))))
               (failed (lambda (reason)
                         (unless private
                           (setf (discourse-hub-site-tracking-error site) reason)
                           (funcall callback))
                         (message "Discourse Hub: %s tracking: %s"
                                  (if private "message" "topic") reason))))
          (discourse-hub-api-fetch
           (format "/u/%s/%stopic-tracking-state.json" (url-hexify-string user)
                   (if private "private-message-" ""))
           (lambda (rows)
             (cond
              ((not (vectorp rows)) (funcall failed "Invalid tracking report"))
              (private
               (setf (discourse-hub-site-pm-tracking site) rows)
               (funcall callback))
              (t
               ;; A fresh report supersedes local samples, except those
               ;; recorded while this request was in flight.
               (setf (discourse-hub-site-tracking site) rows
                     (discourse-hub-site-tracking-error site) nil
                     (discourse-hub-site-recent-reads site)
                     (seq-difference (discourse-hub-site-recent-reads site) pending #'equal))
               (funcall callback))))
           kind site failed))))))

(provide 'discourse-hub-state)
;;; discourse-hub-state.el ends here
