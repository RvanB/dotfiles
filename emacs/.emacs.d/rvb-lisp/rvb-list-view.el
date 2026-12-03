;;; rvb-list-view.el --- Shared read-only lists -*- lexical-binding: t; -*-

(require 'button)
(require 'subr-x)

;;;; Options, set buffer-locally by each list

(defvar-local rvb-list-view-style 'plain
  "How entries are drawn: `plain', or `cards' -- each entry ruled round
with a drop shadow in `rvb/ui-card-border' and `rvb/ui-card-shadow'.")

(defvar-local rvb-list-view-excerpt-lines 0
  "Lines of an entry's excerpt to show beneath its metadata; 0 for none.")

(defvar-local rvb-list-view-redraw-function nil
  "Function redrawing the list, called when its width changes.
Cards and excerpts are fitted to the window, so they need drawing again
when it is resized.")

(defconst rvb-list-view--card-padding 10
  "Pixels between a card's rule and its text, left and right.")

(defconst rvb-list-view--card-shadow 5
  "Width in pixels of a card's drop shadow.")

(defface rvb-list-view-card-edge
  '((t :inherit rvb/ui-card-border :inverse-video t))
  "Fill of a card's left and right rules: the border colour, as a background.")

;;;; Fitting text to the window
;;
;; Soft wrapping breaks at the window edge, not at a card's right rule,
;; so anything inside a card is fitted to the card beforehand.  Text is
;; measured in a scratch buffer carrying this one's face remapping --
;; `variable-pitch-mode' lives there -- which `string-pixel-width' does
;; not do in Emacs 30.

(defvar-local rvb-list-view--width nil
  "The width, in pixels, the entries were last fitted to.")

(defun rvb-list-view--window ()
  "Return the narrowest window showing this buffer, or nil."
  (car (sort (get-buffer-window-list (current-buffer) nil t)
             :key (lambda (w) (window-body-width w t)))))

(defun rvb-list-view--olivetti-width (frame)
  "Return the body width Olivetti gives a window filling FRAME, in pixels.

What the list will have once shown, worked out while it is not: the
Features and News tabs are single full-frame windows, so their width
is the frame's.  Olivetti's own arithmetic, `olivetti-set-window' and
`olivetti-normalize-width', for `olivetti-style' nil -- which leaves
the fringes alone -- including its rounding of each margin to whole
columns, which is why this is not simply `olivetti-body-width' of it."
  (let* ((window (frame-first-window frame))
         (cw (frame-char-width frame))
         (left (or (car (window-fringes window)) 0))
         (right (or (cadr (window-fringes window)) 0))
         (full (- (frame-inner-width frame) left right
                  (if (frame-parameter frame 'vertical-scroll-bars)
                      (frame-scroll-bar-width frame)
                    0)))
         (minimum (* cw (+ olivetti-minimum-body-width
                           (% olivetti-minimum-body-width 2))))
         (body olivetti-body-width)
         (safe (if (floatp body)
                   (floor (max minimum (* full (min body 1.0))))
                 (max minimum (min (* (or body 0) cw) full))))
         (margins (/ (- full safe) 2.0)))
    (- full (* cw (+ (max 0 (round (/ (- margins left) cw)))
                     (max 0 (round (/ (- margins right) cw))))))))

(defun rvb-list-view--available-width (&optional window)
  "Return the pixels a line can fill in WINDOW before it wraps.
With no WINDOW and the buffer not on screen, the width it will have
when shown, as Olivetti will lay it out."
  (let* ((window (or window (rvb-list-view--window)))
         (frame (if window (window-frame window) (selected-frame)))
         (right-fringe (cadr (window-fringes (or window (frame-first-window frame))))))
    (- (if (or window
               (not (bound-and-true-p olivetti-mode))
               (not (boundp 'olivetti-body-width)))
           (window-body-width (or window (selected-window)) t)
         (rvb-list-view--olivetti-width frame))
       ;; Without a right fringe the last column holds the wrap glyph.
       (if (zerop (or right-fringe 0)) (frame-char-width frame) 0))))

(defun rvb-list-view--pixel-width (string)
  "Return STRING's width in pixels as this buffer would draw it."
  (let ((remap face-remapping-alist))
    (with-temp-buffer
      (setq-local face-remapping-alist remap)
      (insert string)
      (car (buffer-text-pixel-size nil nil t)))))

(defun rvb-list-view--truncate (string pixels)
  "Return STRING cut to fit PIXELS, ending in an ellipsis if cut."
  (if (<= (rvb-list-view--pixel-width string) pixels)
      string
    (let ((ellipsis (propertize "…" 'face (get-text-property
                                           (max 0 (1- (length string)))
                                           'face string)))
          (lo 0) (hi (length string)))
      ;; The longest prefix that fits with the ellipsis after it.
      (while (< lo hi)
        (let ((mid (/ (+ lo hi 1) 2)))
          (if (<= (rvb-list-view--pixel-width
                   (concat (substring string 0 mid) ellipsis))
                  pixels)
              (setq lo mid)
            (setq hi (1- mid)))))
      (concat (string-trim-right (substring string 0 lo)) ellipsis))))

(defun rvb-list-view--wrap (text pixels lines)
  "Break TEXT into at most LINES lines of PIXELS, the last cut with an ellipsis."
  (let ((words (split-string text "[ \t\n]+" t))
        result)
    (while (and words (< (length result) (1- lines)))
      (let ((line (pop words)))
        (while (and words
                    (<= (rvb-list-view--pixel-width (concat line " " (car words)))
                        pixels))
          (setq line (concat line " " (pop words))))
        (push line result)))
    (when words
      (push (rvb-list-view--truncate (string-join words " ") pixels) result))
    (nreverse result)))

(defun rvb-list-view--reflow (window)
  "Redraw the list if WINDOW's width is not what it was fitted to.
For the buffer-local `window-size-change-functions' and
`window-buffer-change-functions'."
  (when (and rvb-list-view-redraw-function
             (or (eq rvb-list-view-style 'cards)
                 (> rvb-list-view-excerpt-lines 0))
             (eq window (rvb-list-view--window)))
    ;; Olivetti sets this window's margins from
    ;; `window-configuration-change-hook', which Emacs runs after these
    ;; hooks.  Measured before then, a window just given this buffer is
    ;; still its full width, and the cards drawn now would overflow
    ;; until the margins land and a second redraw puts them right.
    (when (and (bound-and-true-p olivetti-mode) (fboundp 'olivetti-set-window))
      (olivetti-set-window window))
    (unless (equal rvb-list-view--width (rvb-list-view--available-width window))
      (funcall rvb-list-view-redraw-function))))

;;;; Cards
;;
;; A card is its entry's lines with a stretch of rule at each end,
;; padded to a common right edge with an `:align-to' space -- worked out
;; at display time, so it holds in proportional type, where box-drawing
;; characters would not line up.  The top and bottom rules are an
;; overline and underline on thin padding lines; the shadow is a strip
;; down the right and one beneath.
;;
;; Each stretch is given the face of the tallest text on its line, so it
;; is exactly as tall as the line and the rules join up.

(defun rvb-list-view--card-chrome-width ()
  "Pixels a card takes beyond its text: rules, padding and shadow."
  (+ 1 rvb-list-view--card-padding rvb-list-view--card-padding 1
     rvb-list-view--card-shadow))

(defun rvb-list-view--faces (face tall)
  "Return FACE merged over TALL, the face giving the line its height."
  (if tall (list face tall) face))

(defun rvb-list-view--space (spec face)
  "Return a space displayed as stretch SPEC in FACE."
  (propertize " " 'display (cons 'space spec) 'face face))

(defun rvb-list-view--decorate-line (tall first)
  "Put card rules around the line at point.
TALL is the face of the line's tallest text, so the rules fill it.
FIRST is non-nil on the card's top line, which has no shadow beside it:
the shadow starts a little below, as if the card stood off the page."
  (let ((edge (rvb-list-view--faces 'rvb-list-view-card-edge tall))
        (right (+ 1 rvb-list-view--card-shadow)))
    (beginning-of-line)
    (insert (rvb-list-view--space '(:width (1)) edge)
            (rvb-list-view--space `(:width (,rvb-list-view--card-padding)) tall))
    (end-of-line)
    (insert (rvb-list-view--space `(:align-to (- right (,right))) tall)
            (rvb-list-view--space '(:width (1)) edge)
            (rvb-list-view--space `(:width (,rvb-list-view--card-shadow))
                                  (if first tall
                                    (rvb-list-view--faces 'rvb/ui-card-shadow tall))))
    (forward-line 1)))

(defun rvb-list-view--decorate-card (start end)
  "Draw the lines from START to END, each ending in a newline, as a card."
  (let ((pad '(:height 0.4))
        (end (copy-marker end)))
    (goto-char start)
    ;; Top padding, carrying the top rule.
    (insert (propertize "\n" 'face pad))
    (forward-line -1)
    (let ((line-start (point)))
      (rvb-list-view--decorate-line pad t)
      ;; Up to the right rule: not the shadow's space, nor the newline.
      (add-face-text-property line-start (- (point) 2) '(:overline t))
      (add-face-text-property line-start (- (point) 2) 'rvb/ui-card-border t))
    (while (< (point) end)
      (rvb-list-view--decorate-line
       (and (text-property-any (point) (line-end-position)
                               'face 'rvb/ui-reader-title)
            'rvb/ui-reader-title)
       nil))
    ;; Bottom padding, carrying the bottom rule.
    (let ((line-start (point)))
      (insert (propertize "\n" 'face pad))
      (forward-line -1)
      (rvb-list-view--decorate-line pad nil)
      (add-face-text-property line-start (- (point) 2) '(:underline (:position t)))
      (add-face-text-property line-start (- (point) 2) 'rvb/ui-card-border t))
    ;; The shadow beneath, offset right like the one down the side.
    (insert (rvb-list-view--space `(:width (,rvb-list-view--card-shadow)) pad)
            (rvb-list-view--space '(:align-to right)
                                  (rvb-list-view--faces 'rvb/ui-card-shadow pad))
            (propertize "\n" 'face pad))
    (set-marker end nil)))

;;;; Entries

(defun rvb-list-view-insert-heading (label)
  "Insert LABEL above a group of entries."
  ;; Cards end in a shadow strip and a blank line already, which is
  ;; room enough above the next group.
  (unless (or (bobp) (eq rvb-list-view-style 'cards))
    (insert "\n"))
  (insert (rvb/ui-reader-section-line label)))

(defun rvb-list-view-insert-entry (id title action &optional metadata details help excerpt)
  "Insert an entry identified by ID and labelled TITLE.
ACTION opens the entry. METADATA is a short line beneath the title.
DETAILS, if supplied, inserts extra lines. HELP describes the title button.
EXCERPT is text shown beneath the metadata, up to
`rvb-list-view-excerpt-lines' lines of it.

With `rvb-list-view-style' set to `cards', the entry is drawn as one,
and its title and metadata are cut to fit inside it."
  (let* ((start (point))
         (cards (eq rvb-list-view-style 'cards))
         (width (setq rvb-list-view--width (rvb-list-view--available-width)))
         ;; Two pixels short, so rounding never pushes a line that
         ;; just fits past the card's rule.
         (inner (- width (if cards (+ (rvb-list-view--card-chrome-width) 2) 0)))
         (fit (lambda (s) (if cards (rvb-list-view--truncate s inner) s))))
    (insert " ")
    (insert-text-button (if cards
                            ;; Less the space just inserted before it.
                            (rvb-list-view--truncate
                             (propertize title 'face 'rvb/ui-reader-title)
                             (- inner (rvb-list-view--pixel-width " ")))
                          title)
                        'face 'rvb/ui-reader-title
                        'mouse-face 'highlight
                        'follow-link t
                        'help-echo help
                        'rvb-list-view-title id
                        'action (lambda (_) (funcall action)))
    (insert "\n")
    (unless (or (null metadata) (equal metadata ""))
      (let ((metadata (copy-sequence metadata)))
        (add-face-text-property 0 (length metadata) 'rvb/ui-reader-meta t metadata)
        (insert (funcall fit (concat "  " metadata)) "\n")))
    (when (and excerpt (> rvb-list-view-excerpt-lines 0))
      (dolist (line (rvb-list-view--wrap excerpt (- inner (rvb-list-view--pixel-width "  "))
                                         rvb-list-view-excerpt-lines))
        (insert "  " line "\n")))
    (when details (funcall details))
    (when cards
      (rvb-list-view--decorate-card start (point)))
    (add-text-properties start (point)
                         (list 'rvb-list-view-entry id 'rvb-list-view-action action))
    (insert "\n")))

(defun rvb-list-view-entry-at-point ()
  "Return the current entry's ID, if any."
  (get-text-property (point) 'rvb-list-view-entry))

(defun rvb-list-view-goto-entry (&optional id)
  "Move to the title for ID, or the first title if ID is absent."
  (goto-char (point-min))
  (when-let* ((first (text-property-search-forward 'rvb-list-view-title))
              (target (or (and id
                               (if (equal id (prop-match-value first)) first
                                 (text-property-search-forward 'rvb-list-view-title id t)))
                          first)))
    (goto-char (prop-match-beginning target))))

(defun rvb-list-view-next (&optional count)
  "Move COUNT entries forward, or backward if COUNT is negative."
  (interactive "p")
  (let ((count (or count 1)))
    (dotimes (_ (abs count))
      (let ((match (save-excursion
                     (if (< count 0)
                         (progn (beginning-of-line)
                                (text-property-search-backward 'rvb-list-view-title))
                       (end-of-line)
                       (text-property-search-forward 'rvb-list-view-title)))))
        (unless match (user-error "No more entries"))
        (goto-char (prop-match-beginning match))))))

(defun rvb-list-view-previous (count)
  "Move COUNT entries backward."
  (interactive "p")
  (rvb-list-view-next (- count)))

(defun rvb-list-view-open ()
  "Open the entry at point."
  (interactive)
  (if-let* ((action (get-text-property (point) 'rvb-list-view-action)))
      (funcall action)
    (user-error "Point is not on an entry")))

(defvar-keymap rvb-list-view-mode-map
  :parent special-mode-map
  "n" #'rvb-list-view-next
  "p" #'rvb-list-view-previous
  "RET" #'rvb-list-view-open)

(define-derived-mode rvb-list-view-mode special-mode "Reader List"
  "Read-only list with cursor movement and actions on entries."
  :interactive nil
  (rvb/ui-reader-list-setup)
  (buffer-disable-undo)
  (add-hook 'window-size-change-functions #'rvb-list-view--reflow nil t)
  (add-hook 'window-buffer-change-functions #'rvb-list-view--reflow nil t))

(provide 'rvb-list-view)
