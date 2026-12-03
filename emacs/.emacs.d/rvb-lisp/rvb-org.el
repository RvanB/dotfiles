;;; -*- lexical-binding: t; -*-
;;; Org mode
;; Not loaded here -- Org takes half a second, and nothing needs it until
;; an Org buffer opens.  Its options are set ahead of it, which a
;; defcustom respects, and what needs Org itself waits for it below.

(setq org-directory
      (file-name-as-directory
       (expand-file-name "orgfiles" user-emacs-directory)))
(make-directory org-directory t)

(custom-set-faces
 ;; Emacs 27 and later
 '(org-block ((t (:inherit nil :background unspecified))))
 ;; For older Emacs versions
 '(org-block-background ((t (:background nil))))
 )

(custom-set-faces
 '(org-block-begin-line ((t (:background nil))))
 '(org-block-end-line ((t (:background nil))))
 )

;;; Set agenda files to the org directory
(setq org-agenda-files (list org-directory))
(setq org-hide-drawer-startup t)
(setq org-use-sub-superscripts '{})
(add-hook 'org-cycle-hook #'org-cycle-hide-drawers)

;;; Auto-add CLOSED timestamp when marking items DONE
(setq org-log-done 'time)

;;; Auto-delete completed items older than a month
(defun rvb/cleanup-old-done-items ()
  "Remove DONE items with CLOSED timestamp older than 30 days."
  (interactive)
  (when (eq major-mode 'org-mode)
    (let ((now (time-to-seconds))
          (cutoff-days 30))
      (org-map-entries
       (lambda ()
         (when (and (member (org-get-todo-state) org-done-keywords)
                    (org-entry-get nil "CLOSED"))
           (let* ((closed-str (org-entry-get nil "CLOSED"))
                  (closed-time (org-time-string-to-seconds closed-str))
                  (days-old (/ (- now closed-time) 86400)))
             (when (> days-old cutoff-days)
               (org-cut-subtree)))))
       nil 'file))))

(add-hook 'org-mode-hook (lambda () (add-hook 'before-save-hook 'rvb/cleanup-old-done-items nil t)))

(use-package mixed-pitch
  :ensure t
  :commands mixed-pitch-mode
  :custom (mixed-pitch-variable-pitch-cursor nil))

(defvar-local rvb/org-document-title-face 'rvb/ui-reader-title
  "Face for the document title in this Org buffer.")

(defun rvb/org-reading-layout ()
  "Use the shared reading style for Org prose, titles, and headings."
  (mixed-pitch-mode 1)
  (rvb/ui-reading-layout)
  (face-remap-add-relative 'org-document-title
                           `(:inherit ,rvb/org-document-title-face :underline nil))
  (face-remap-add-relative 'org-level-1
                           '(:inherit rvb/variable-pitch-sans
                             :height 1.05 :underline nil))
  (dolist (heading '(org-level-2 org-level-3 org-level-4 org-level-5
                                org-level-6 org-level-7 org-level-8))
    (face-remap-add-relative heading
                             '(:inherit rvb/variable-pitch-sans
                               :height 0.9 :underline nil))))

(add-hook 'org-mode-hook #'rvb/org-reading-layout)

(defun rvb/org-match-reading-label (limit)
  "Find a document metadata label before LIMIT, outside of code blocks."
  (let ((case-fold-search t))
    (catch 'label
      (while (re-search-forward
              "^[ \t]*#\\+\\(?:title\\|subtitle\\|author\\|date\\|issue\\|due\\|agent\\):[ \t]*"
              limit t)
        (when (save-match-data
                (save-excursion
                  (goto-char (match-beginning 0))
                  (eq (org-element-type (org-element-at-point)) 'keyword)))
          (throw 'label t))))))

(defun rvb/org-hide-reading-labels ()
  "Hide metadata labels while leaving their values and source text intact."
  (add-to-invisibility-spec 'rvb/org-reading-label)
  (setq-local font-lock-extra-managed-props
              (cl-adjoin 'invisible font-lock-extra-managed-props))
  (font-lock-add-keywords
   nil '((rvb/org-match-reading-label
          (0 '(face nil invisible rvb/org-reading-label)))) 'append))

;; Apply the full label treatment after Org Modern hides the #+ prefix.
(add-hook 'org-mode-hook #'rvb/org-hide-reading-labels 90)

;; Keep Org's display entirely ASCII: no modern bullets, pretty entities, or
;; Unicode folding marker.
(setq org-auto-align-tags nil
      org-tags-column 0
      org-special-ctrl-a/e t
      org-insert-heading-respect-content t
      org-hide-emphasis-markers t
      org-pretty-entities nil
      org-agenda-tags-column 0
      org-ellipsis nil)

(defun rvb/org-hide-fold-ellipsis ()
  "Remove the display text appended to every folded Org region.
Recent Org versions interpret an empty `org-ellipsis' string as a
request for the default three dots, so set the initialized folding
specifications to no ellipsis explicitly."
  (dolist (spec org-fold-core--specs)
    (when (assq :ellipsis (cdr spec))
      (org-fold-core-set-folding-spec-property
       (car spec) :ellipsis nil t))))

(add-hook 'org-mode-hook #'rvb/org-hide-fold-ellipsis)

(use-package org-tidy
  :ensure t
  :hook
  (org-mode . org-tidy-mode))

(use-package org-autolist
  :ensure t
  :hook (org-mode . org-autolist-mode))

(setq org-hide-emphasis-markers t)

;;; Mouse support.  `org-mouse' normally gives headline stars a
;;; `mouse-face' highlight.  With `org-indent-mode' that highlight
;;; reveals the raw leading stars, and the same artifact shows beside an
;;; Org Modern folding arrow.  Keep the click behavior but use a direct
;;; mouse binding with no hover face.
(defun rvb/org-mouse-cycle-heading (event)
  "Cycle the Org heading clicked in EVENT."
  (interactive "e")
  (mouse-set-point event)
  (org-cycle))

(defvar rvb/org-heading-mouse-map (make-sparse-keymap)
  "Mouse map for clickable Org heading markers without a hover face.")
(define-key rvb/org-heading-mouse-map [mouse-1] #'rvb/org-mouse-cycle-heading)

(with-eval-after-load 'org
  (require 'org-mouse)
  (setq org-mouse-features (remove 'activate-stars org-mouse-features))
  (set-keymap-parent rvb/org-heading-mouse-map org-mouse-map))

(defun rvb/org-activate-heading-mouse-map ()
  "Make Org heading markers clickable without highlighting them."
  (font-lock-add-keywords
   nil
   `((,org-outline-regexp
      0 `(face org-link keymap ,rvb/org-heading-mouse-map) 'prepend))
   t))

(add-hook 'org-mode-hook #'rvb/org-activate-heading-mouse-map)

(use-package org-modern
  :ensure t
  :hook (org-mode . org-modern-mode)
  :config
  (setq org-modern-todo nil
        org-modern-block-fringe t
        org-modern-table-vertical 0.5
        org-modern-table-horizontal 0.5))

;;; Hyphenation

(defcustom rvb/org-hyphenate nil
  "Whether Org buffers use dictionary hyphenation by default.
See `rvb/hyphenate-mode'; it lays out only graphical windows.  Off by
default: it re-lays out the whole buffer after each edit.  Turning the
mode on by hand in one buffer still skips code, tables and the like."
  :type 'boolean
  :group 'org)

(declare-function org-element-type "org-element" (node &optional anonymous))
(declare-function org-element-at-point "org-element" (&optional pom cached-only))

(defun rvb/org-skip-layout-p (_line)
  "Leave literal Org lines -- code, tables, headings, keywords -- as they are.
For `rvb/text-layout-skip-predicate', which the hyphenator calls with
point at the start of the line: what kind of line it is, Org knows."
  (memq (org-element-type (org-element-at-point))
        '(headline inlinetask src-block example-block export-block
          comment-block fixed-width table table-row keyword
          planning drawer property-drawer node-property clock)))

(defun rvb/org-hyphenate ()
  "Teach hyphenation about Org, and turn it on if `rvb/org-hyphenate' says to."
  (setq-local rvb/text-layout-skip-predicate #'rvb/org-skip-layout-p)
  (when rvb/org-hyphenate
    (rvb/hyphenate-mode 1)))

(add-hook 'org-mode-hook #'rvb/org-hyphenate)


(provide 'rvb-org)
