;;; discourse-hub-live.el --- Optional Discourse updates -*- lexical-binding: t; -*-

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

;; Timers belong to a sidebar, not the currently selected forum.  Polling is
;; opt-in; a thread gets a change indicator rather than moving the reader.

;;; Code:

(require 'discourse-hub-ui)

(defcustom discourse-hub-auto-refresh-interval nil
  "Seconds between background refreshes, or nil for manual refresh.
The minimum effective interval is 30 seconds."
  :type '(choice (const nil) integer) :group 'discourse-hub)

(defcustom discourse-hub-live-updates nil
  "Poll Discourse MessageBus for changes to visible discussions.
Requires a forum and authorization that allow MessageBus."
  :type 'boolean :group 'discourse-hub)

(defvar-local discourse-hub-live-internal-timer nil)
(defvar-local discourse-hub-live-internal-client nil)
(defvar-local discourse-hub-live-internal-positions nil)
(defvar-local discourse-hub-live-internal-last-refresh 0)

(defun discourse-hub-live-internal-stop ()
  "Stop background activity for this sidebar."
  (when discourse-hub-live-internal-timer (cancel-timer discourse-hub-live-internal-timer))
  (setq discourse-hub-live-internal-timer nil discourse-hub-live-internal-client nil)
  (setf (alist-get 'bus discourse-hub-api-internal-pending) nil))

(defun discourse-hub-live-internal-visible ()
  "Collect visible views that include the sidebar connection."
  (let ((site discourse-hub-buffer-site))
    (seq-filter (lambda (buf)
                  (and (get-buffer-window buf t)
                       (with-current-buffer buf
                         (or (eq site discourse-hub-buffer-site)
                             (cl-find site discourse-hub-ui-internal-feeds
                                      :key #'discourse-hub-feed-site :test #'eq)))))
                (buffer-list))))

(defun discourse-hub-live-internal-refresh ()
  "Refresh the visible lists, tracking reports and notification count."
  (setq discourse-hub-live-internal-last-refresh (float-time))
  (let ((site discourse-hub-buffer-site))
    (when (discourse-hub-site-username site)
      (discourse-hub-state-refresh #'discourse-hub-ui-internal-refresh-sidebars)
      (discourse-hub-api-fetch
       "/session/current.json"
       (lambda (data)
         (let ((user (alist-get 'current_user data)))
           (if (not (equal (alist-get 'username user) (discourse-hub-site-username site)))
               (setq mode-line-process " [account changed: reconnect]")
             (setq mode-line-process nil)
             (setf (discourse-hub-site-notification-count site) (alist-get 'unread_notifications user))
             (discourse-hub-ui-internal-rerender-sidebar))))
       'current site
       (lambda (reason)
         (setq mode-line-process " [account refresh failed]")
         (message "Discourse Hub: %s: %s" (discourse-hub-site-url site) reason))))
    (dolist (buf (discourse-hub-live-internal-visible))
      (with-current-buffer buf
        (cond
         ((and (derived-mode-p 'discourse-hub-ui-topics-mode)
               (not (alist-get 'list discourse-hub-api-internal-pending)))
          (discourse-hub-ui-refresh-topics))
         ((derived-mode-p 'discourse-hub-ui-unread-mode)
          (when-let* ((feed (cl-find site discourse-hub-ui-internal-feeds
                                     :key #'discourse-hub-feed-site :test #'eq)))
            (discourse-hub-ui-internal-fetch-unread feed t))))))))

(defun discourse-hub-live-internal-channels ()
  "Return the channels and cursors relevant to this sidebar."
  (let* ((uid (discourse-hub-site-user-id discourse-hub-buffer-site))
         (channels (list "/latest" "/new" "/unread")))
    (when uid
      (push (format "/notification/%d" uid) channels)
      (push (format "/unread/%d" uid) channels))
    (dolist (buf (discourse-hub-live-internal-visible))
      (when-let* ((id (buffer-local-value 'discourse-hub-ui-internal-topic-id buf)))
        (let* ((channel (format "/topic/%d" id))
               (data (buffer-local-value 'discourse-hub-ui-internal-topic-data buf))
               (initial (alist-get 'message_bus_last_id data)))
          (when (and initial (not (gethash channel discourse-hub-live-internal-positions)))
            (puthash channel initial discourse-hub-live-internal-positions))
          (push channel channels))))
    (mapcar (lambda (key) (cons key (number-to-string (gethash key discourse-hub-live-internal-positions -1))))
            channels)))

(defun discourse-hub-live-internal-events (events)
  "Advance channel cursors and coalesce updates from EVENTS."
  (if (not (vectorp events))
      (progn
        (setq discourse-hub-live-internal-client nil)
        (message "MessageBus unavailable; using periodic refresh"))
    (let (changed)
      (seq-doseq (event events)
        (let ((channel (alist-get 'channel event))
              (id (alist-get 'message_id event)))
          (cond
           ((equal channel "/__status")
            (dolist (pair (alist-get 'data event))
              (when (integerp (cdr pair))
                (puthash (format "%s" (car pair)) (cdr pair) discourse-hub-live-internal-positions))))
           ((and (stringp channel) (integerp id)
                 (> id (gethash channel discourse-hub-live-internal-positions -1)))
            (puthash channel id discourse-hub-live-internal-positions)
            (setq changed t)
            (when (string-prefix-p "/topic/" channel)
              (dolist (buf (discourse-hub-live-internal-visible))
                (with-current-buffer buf
                  (when (and discourse-hub-ui-internal-topic-id
                             (equal channel (format "/topic/%d" discourse-hub-ui-internal-topic-id)))
                    (setq mode-line-process " [updated: g]")
                    (force-mode-line-update)))))))))
      (when changed (discourse-hub-live-internal-refresh)))))

(defun discourse-hub-live-internal-tick (sidebar)
  "Update SIDEBAR only while the user is active and viewing this forum."
  (when (buffer-live-p sidebar)
    (with-current-buffer sidebar
      (when (and (not (discourse-hub-site-disconnected discourse-hub-buffer-site))
                 (> (float-time) (or (discourse-hub-site-retry-at discourse-hub-buffer-site) 0))
                 (or (not (current-idle-time)) (< (float-time (current-idle-time)) 300))
                 (discourse-hub-live-internal-visible))
        (when (and discourse-hub-live-internal-client (not (alist-get 'bus discourse-hub-api-internal-pending)))
          (discourse-hub-api-async
           "POST" (format "/message-bus/%s/poll?dlp=t" discourse-hub-live-internal-client)
           (discourse-hub-api-internal-url-encode-params (discourse-hub-live-internal-channels))
           #'discourse-hub-live-internal-events 'bus discourse-hub-buffer-site "application/x-www-form-urlencoded"))
        ;; Only MessageBus uses a faster timer than the refresh interval.
        (when (or (not discourse-hub-live-updates)
                  (>= (- (float-time) discourse-hub-live-internal-last-refresh)
                      (max 30 (or discourse-hub-auto-refresh-interval 120))))
          (discourse-hub-live-internal-refresh))))))

(defun discourse-hub-live-internal-start ()
  "Initialize optional polling for the current sidebar."
  (discourse-hub-live-internal-stop)
  (when (and discourse-hub-live-updates (discourse-hub-site-username discourse-hub-buffer-site))
    (setq discourse-hub-live-internal-client (md5 (format "%s-%s" (float-time) (random)))
          discourse-hub-live-internal-positions (make-hash-table :test 'equal)))
  (when (or discourse-hub-auto-refresh-interval discourse-hub-live-internal-client)
    (let ((delay (if discourse-hub-live-internal-client 15 (max 30 discourse-hub-auto-refresh-interval))))
      (setq discourse-hub-live-internal-last-refresh (float-time)
            discourse-hub-live-internal-timer (run-at-time delay delay #'discourse-hub-live-internal-tick (current-buffer))))
    (dolist (hook '(kill-buffer-hook change-major-mode-hook discourse-hub-api-disconnect-hook))
      (add-hook hook #'discourse-hub-live-internal-stop nil t))))

(add-hook 'discourse-hub-ui-sidebar-ready-hook #'discourse-hub-live-internal-start)

(provide 'discourse-hub-live)
;;; discourse-hub-live.el ends here
