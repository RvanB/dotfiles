;;; rvb-elfeed.el --- News dashboard and Elfeed article reader -*- lexical-binding: t; -*-

;;; Commentary:
;; A spacious, monochrome Elfeed search view for the rvb configuration.
;; Entries read like article cards: a variable-pitch title, an author and
;; source byline, and a relative publication date.

;;; Code:

(require 'rvb-list-view)
(require 'rvb-text-layout)

(defun rvb/elfeed-relative-date (date)
  "Format DATE as a short relative age."
  (let* ((age (max 0 (- (float-time) date)))
         (days (floor age 86400)))
    (cond
     ((< age 60) "just now")
     ((< age 3600) (format "%d min ago" (max 1 (floor (/ age 60)))))
     ((< age 86400) (format "%d hr ago" (max 1 (floor (/ age 3600)))))
     ((< days 14) (format "%d %s ago" days (if (= days 1) "day" "days")))
     ((< days 60)
      (let ((weeks (floor (/ days 7))))
        (format "%d %s ago" weeks (if (= weeks 1) "week" "weeks"))))
     ((< days 365)
      (let ((months (floor (/ days 30))))
        (format "%d %s ago" months (if (= months 1) "month" "months"))))
     (t (let ((years (floor (/ days 365))))
          (format "%d %s ago" years (if (= years 1) "year" "years")))))))

(defun rvb/news-author-name (entry)
  "Return the first author name for ENTRY, if available."
  (let ((author (car (elfeed-meta entry :authors))))
    (or (plist-get author :name)
        (plist-get author :email)
        (plist-get author :uri))))

(defconst rvb/news-buffer-name "*News*")

(defvar-local rvb/news-filter nil)
(defvar-local rvb/news-entries nil)
(defvar-local rvb/news-refresh-timer nil)
(defvar-local rvb/news-article-source nil)
(defvar-local rvb/news-article-entries nil)

(defun rvb/news-insert-entry (entry)
  "Insert a title and byline for ENTRY in the News list."
  (let* ((title (elfeed-meta--title entry))
         (title (if (and title (not (equal title ""))) title
                  (or (elfeed-entry-link entry) "(Untitled)")))
         (feed (elfeed-entry-feed entry))
         (source (or (and feed (elfeed-meta--title feed)) "Unknown feed"))
         (author (rvb/news-author-name entry))
         (byline (if author (format "%s for %s" author source) source)))
    (rvb-list-view-insert-entry
     (elfeed-entry-id entry) title
     (lambda () (rvb/news-show-article entry (current-buffer) rvb/news-entries))
     (concat (propertize byline 'face 'rvb/elfeed-byline-face)
             " · "
             (rvb/elfeed-relative-date (elfeed-entry-date entry)))
     nil "Read this article")))

(defun rvb/news-refresh ()
  "Redraw the News list from Elfeed's database."
  (interactive)
  (let ((inhibit-read-only t)
        (id (rvb-list-view-entry-at-point))
        (feeds (elfeed-feed-list t))
        previous-month)
    (setq rvb/news-entries
          (seq-filter (lambda (entry) (member (elfeed-entry-feed-id entry) feeds))
                      (elfeed-search-entries rvb/news-filter)))
    (erase-buffer)
    (dolist (entry rvb/news-entries)
      (let ((month (upcase (format-time-string "%B %Y" (elfeed-entry-date entry)))))
        (unless (equal month previous-month)
          (rvb-list-view-insert-heading month)
          (setq previous-month month)))
      (rvb/news-insert-entry entry))
    (unless rvb/news-entries
      (insert "No articles match this filter. Press G to fetch feeds or s to change the filter.\n"))
    (set-buffer-modified-p nil)
    (rvb-list-view-goto-entry id)))

(defun rvb/news-schedule-refresh (&rest _)
  "Refresh News once after nearby feed or tag changes."
  (when-let* ((buffer (get-buffer rvb/news-buffer-name)))
    (with-current-buffer buffer
      (when (derived-mode-p 'rvb-news-mode)
        (when (timerp rvb/news-refresh-timer) (cancel-timer rvb/news-refresh-timer))
        (setq rvb/news-refresh-timer
              (run-with-idle-timer
               0.2 nil
               (lambda (buffer)
                 (when (buffer-live-p buffer)
                   (with-current-buffer buffer
                     (setq rvb/news-refresh-timer nil)
                     (when (derived-mode-p 'rvb-news-mode) (rvb/news-refresh)))))
               buffer))))))

(defun rvb/news-set-filter ()
  "Set the Elfeed filter used by News."
  (interactive)
  (setq rvb/news-filter (read-string "News filter: " rvb/news-filter
                                    'elfeed-search-filter-history))
  (rvb/news-refresh))

(defun rvb/news-entry-at-point ()
  "Return the Elfeed entry at point."
  (or (when-let* ((id (rvb-list-view-entry-at-point)))
        (elfeed-db-get-entry id))
      (user-error "Point is not on an article")))

(defun rvb/news-mark-unread ()
  "Mark the current article unread."
  (interactive)
  (elfeed-tag (rvb/news-entry-at-point) 'unread))

(defun rvb/news-mark-read ()
  "Mark the current article read."
  (interactive)
  (elfeed-untag (rvb/news-entry-at-point) 'unread))

(defun rvb/news-browse ()
  "Open the current article in a browser."
  (interactive)
  (if-let* ((url (elfeed-entry-link (rvb/news-entry-at-point))))
      (elfeed-browse-url url nil)
    (user-error "This article has no link")))

(defun rvb/news-copy-link ()
  "Copy the current article's link."
  (interactive)
  (if-let* ((url (elfeed-entry-link (rvb/news-entry-at-point))))
      (kill-new url)
    (user-error "This article has no link")))

(defvar-keymap rvb-news-mode-map
  :parent rvb-list-view-mode-map
  "g" #'rvb/news-refresh
  "G" #'elfeed-update
  "s" #'rvb/news-set-filter
  "S" #'rvb/news-set-filter
  "u" #'rvb/news-mark-unread
  "r" #'rvb/news-mark-read
  "b" #'rvb/news-browse
  "y" #'rvb/news-copy-link
  "w" #'rvb/news-copy-link)

(define-derived-mode rvb-news-mode rvb-list-view-mode "News"
  "Read and manage the latest articles in Elfeed's database."
  :interactive nil
  (setq-local rvb/news-filter (default-value 'elfeed-search-filter)
              revert-buffer-function (lambda (&rest _) (rvb/news-refresh)))
  (elfeed-db--save-on-quit))

(defun rvb/news ()
  "Open the News list."
  (interactive)
  (require 'elfeed)
  (switch-to-buffer (get-buffer-create rvb/news-buffer-name))
  (unless (derived-mode-p 'rvb-news-mode) (rvb-news-mode))
  (rvb/news-refresh))

(defun rvb/news-show-article (entry source entries)
  "Open ENTRY with SOURCE and ENTRIES as its News navigation context."
  (unless current-prefix-arg (elfeed-untag entry 'unread))
  (let ((elfeed-show-entry-switch #'switch-to-buffer))
    (elfeed-show-entry entry))
  ;; Elfeed initializes the article mode anew on every open.
  (setq-local rvb/news-article-source source
              rvb/news-article-entries entries)
  (let ((map (copy-keymap (current-local-map))))
    (keymap-set map "s" #'rvb/news-search-from-article)
    (use-local-map map)))

(defun rvb/news-search-from-article ()
  "Return to the News list and change its filter."
  (interactive)
  (rvb/news)
  (rvb/news-set-filter))

(defun rvb/news-show-next (original &optional n)
  "Browse among News articles or let ORIGINAL handle stock Elfeed entries."
  (if (buffer-live-p rvb/news-article-source)
      (let* ((source rvb/news-article-source)
             (entries rvb/news-article-entries)
             (index (seq-position entries elfeed-show-entry #'eq))
             (target (and index (+ index (or n 1))))
             (entry (and target (>= target 0) (nth target entries))))
        (unless entry (user-error "No more articles"))
        (with-current-buffer source
          (rvb-list-view-goto-entry (elfeed-entry-id entry)))
        (let (current-prefix-arg)
          (rvb/news-show-article entry source entries)))
    (funcall original n)))

(with-eval-after-load 'elfeed
  (add-hook 'elfeed-update-hook #'rvb/news-schedule-refresh)
  (add-hook 'elfeed-tag-hook #'rvb/news-schedule-refresh)
  (add-hook 'elfeed-untag-hook #'rvb/news-schedule-refresh))

(with-eval-after-load 'elfeed-show
  (advice-add 'elfeed-show-next :around #'rvb/news-show-next))

(defface rvb/elfeed-byline-face
  '((t :inherit shadow :slant italic))
  "Face for author and source text in Elfeed's article list.")

(defun rvb/elfeed-show-render-paragraph (dom)
  "Render an HTML paragraph and mark it as eligible for justification."
  (let ((start (point)))
    (shr-tag-p dom)
    (add-text-properties start (point) '(rvb/elfeed-prose t))))

(defun rvb/elfeed-show-skip-layout-p (paragraph)
  "Keep headers and HTML outside prose paragraphs in their native layout."
  (not (text-property-not-all 0 (length paragraph)
                              'rvb/elfeed-prose nil paragraph)))

(defcustom rvb/elfeed-hyphenate-articles t
  "Whether graphical Elfeed articles use dictionary hyphenation by default."
  :type 'boolean
  :group 'elfeed)

(defun rvb/elfeed-show-protect-token-p (start end)
  "Return non-nil if a token from START to END is part of a link or code."
  (or (text-property-not-all start end 'shr-url nil)
      (cl-loop for pos = start then (next-single-property-change pos 'face nil end)
               while (< pos end)
               thereis (memq 'shr-code (ensure-list (get-text-property pos 'face))))))

(defun rvb/elfeed-show-hide-tags ()
  "Tidy the article's mail-style header.
Remove the Tags line, and hide the `Title:', `Author:' ... labels while
leaving their values, as Org buffers do with `#+title:'."
  (save-excursion
    (when-let* ((header-end (text-property-any (point-min) (point-max)
                                              'elfeed-entry-content t)))
      (with-silent-modifications
        (goto-char (point-min))
        (while (< (point) header-end)
          (cond
           ((looking-at-p "Tags: ")
            (let ((line-end (line-beginning-position 2)))
              (setq header-end (- header-end (- line-end (point))))
              (delete-region (point) line-end)))
           ((and (looking-at "[A-Z][a-z]+: ")
                 (eq (get-text-property (point) 'face) 'elfeed-show-header-face))
            (put-text-property (match-beginning 0) (match-end 0) 'invisible t)
            (forward-line 1))
           (t (forward-line 1))))))))

(defun rvb/elfeed-show-setup ()
  "Let the display wrap article paragraphs to the current window width."
  ;; This also applies when Elfeed inserts the fetched page asynchronously.
  (setq-local shr-fill-text nil)
  (visual-line-mode 1)
  (olivetti-mode 1)
  (add-function :after (local 'elfeed-show-refresh-function)
                #'rvb/elfeed-show-hide-tags)
  ;; SHR uses `highlight' for mouse hover on article links.
  (face-remap-add-relative 'highlight 'secondary-selection)
  (face-remap-add-relative 'elfeed-show-title-face 'rvb/ui-document-title)
  (dolist (heading '(shr-h1 shr-h2 shr-h3 shr-h4 shr-h5 shr-h6))
    (face-remap-add-relative heading 'rvb/variable-pitch-sans))
  (setq-local shr-external-rendering-functions
              (cons '(p . rvb/elfeed-show-render-paragraph)
                    shr-external-rendering-functions)
              rvb/text-layout-skip-predicate #'rvb/elfeed-show-skip-layout-p
              rvb/text-layout-no-hyphen-predicate #'rvb/elfeed-show-protect-token-p
              rvb/text-layout-inline-code-faces '(shr-code))
  (when (and rvb/elfeed-hyphenate-articles (display-graphic-p))
    (rvb/hyphenate-mode 1)))

(add-hook 'elfeed-show-mode-hook #'rvb/elfeed-show-setup)

(defun rvb/elfeed-show-update-layout (&rest _)
  "Reflow after SHR has finished rendering an Elfeed article."
  (when (derived-mode-p 'elfeed-show-mode)
    (rvb/text-layout-refresh)))

(with-eval-after-load 'elfeed-lib
  (advice-add 'elfeed-insert-html :after #'rvb/elfeed-show-update-layout))

(defun rvb/elfeed-startup-news-tab ()
  "Set up News with one Elfeed window, leaving Workspace 1 selected."
  (interactive)
  (rvb/tab-bar-prepare-tab "News" 2 #'rvb/news))

(add-hook 'emacs-startup-hook #'rvb/elfeed-startup-news-tab)

(add-to-list 'rvb/tab-bar-home-tabs (list rvb/news-buffer-name "News" 2))

(provide 'rvb-elfeed)

;;; rvb-elfeed.el ends here
