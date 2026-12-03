;;; rvb-text-layout.el --- Display-only hyphenation and justification -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'subr-x)

(declare-function ekp-hyphen-create "ekp-hyphen" (&optional lang file left right))
(declare-function ekp-hyphen-positions "ekp-hyphen" (h word))
(declare-function ekp-c-module-file "ekp-utils" ())
(declare-function ekp-c-module-load "ekp-utils" ())
(declare-function ekp-c-module-build "ekp-utils" (&optional profile))
(declare-function ekp-justify-buffer "ekp-buffer" (&optional pixel))
(declare-function ekp-unjustify-buffer "ekp-buffer" ())

(defconst rvb/text-layout--ekp-directory
  (expand-file-name "vendor/emacs-kp/" (file-name-directory load-file-name)))

(defvar-local rvb/text-layout-skip-predicate nil
  "Optional predicate that receives a line or paragraph with text properties.
A non-nil result leaves the text in its original layout.
When hyphenating, it is called with point at the start of the line, so
it may look at the buffer there rather than at the string.")

(defvar-local rvb/text-layout-no-hyphen-predicate nil
  "Optional predicate that protects a token from hyphenation.
It receives the token's start and end positions.")

(defvar-local rvb/text-layout-inline-code-faces nil
  "Additional inline faces to keep together during justification.")

(defvar rvb/text-layout--hyphenation-dictionary nil)

(defun rvb/text-layout--hyphenation-dictionary ()
  "Load only the vendored U.S. English hyphenation dictionary and matcher."
  (or rvb/text-layout--hyphenation-dictionary
      (progn
        (require 'ekp-hyphen (expand-file-name "lisp/ekp-hyphen" rvb/text-layout--ekp-directory))
        (setq rvb/text-layout--hyphenation-dictionary
              (ekp-hyphen-create
               nil (expand-file-name "dictionaries/hyph_en_US.dic"
                                     rvb/text-layout--ekp-directory))))))

(defun rvb/text-layout--hyphenation-split (start word-start word-end edge window width)
  "Find the rightmost dictionary split of the overflow word that fits."
  (save-restriction
    (widen)
    (save-excursion
      (goto-char word-start)
      (skip-chars-backward "^ \t\n")
      (setq word-start (point)))
    (let ((word (buffer-substring-no-properties word-start word-end)))
      (when (and (string-match "\\`\\([A-Za-z]\\{5,\\}\\)[.,;:!?]?\\'" word)
                 (not (and rvb/text-layout-no-hyphen-predicate
                           (save-match-data
                             (funcall rvb/text-layout-no-hyphen-predicate word-start word-end)))))
        (cl-loop with token = (match-string 1 word)
                 with dictionary = (rvb/text-layout--hyphenation-dictionary)
                 for offset in (reverse (ekp-hyphen-positions dictionary token))
                 for cut = (+ word-start offset)
                 when (and (> cut start) (<= cut edge)
                           (let ((truncate-lines t)
                                 (hyphen (propertize "-" 'face (get-text-property (1- cut) 'face))))
                             (save-restriction
                               (narrow-to-region start cut)
                               (<= (+ (car (window-text-pixel-size window start cut t))
                                      (string-pixel-width hyphen))
                                   width))))
                 return cut)))))

(defun rvb/text-layout--hyphenation-line-break (start end window width)
  "Return (BEGIN END TEXT) for the next display break, or nil if the rest fits."
  (save-restriction
    (narrow-to-region start end)
    (goto-char start)
    (when (and (> (vertical-motion 1 window) 0) (< (point) end))
      (let* ((edge (max (1+ start) (point)))
             (word-start (if (memq (char-after edge) '(?\s ?\t))
                             edge
                           (goto-char edge)
                           (skip-chars-backward "^ \t" start)
                           (point)))
             (cut (when (< word-start edge)
                    (goto-char edge)
                    (skip-chars-forward "^ \t" end)
                    (rvb/text-layout--hyphenation-split start word-start (point)
                                                 edge window width))))
        (if cut
            (list (1- cut) cut
                  ;; No faces here: a display string's faces merge onto
                  ;; the underlying text's, so a relative :height (like
                  ;; `shr-text's 1.1) would apply twice.
                  (concat (propertize (buffer-substring-no-properties (1- cut) cut)
                                      'cursor 1)
                          "-\n"))
          (let ((space-start (progn (goto-char word-start)
                                    (skip-chars-backward " \t" start)
                                    (point)))
                (space-end (progn (goto-char word-start)
                                  (skip-chars-forward " \t" end)
                                  (point))))
            (if (and (> space-start start) (< space-start space-end))
                (list space-start space-end "\n")
              ;; The display can wrap an overlong token on its own.
              (list edge edge nil))))))))

(defun rvb/text-layout--clear-hyphenation ()
  "Remove display breaks installed by the lightweight hyphenator."
  (save-restriction
    (widen)
    (remove-overlays (point-min) (point-max) 'category 'rvb/text-layout--hyphenation)))

(defun rvb/text-layout--hyphenate (window)
  "Wrap eligible lines with dictionary breaks at the width of WINDOW."
  (rvb/text-layout--clear-hyphenation)
  (let ((width (- (window-body-width window t)
                  (if (zerop (or (cadr (window-fringes window)) 0))
                      (frame-char-width (window-frame window)) 0)))
        (word-wrap nil)
        (truncate-lines nil)
        (truncate-partial-width-windows nil)
        breaks)
    (save-excursion
      (save-match-data
        (goto-char (point-min))
        (while (not (eobp))
          (let ((start (point)) (end (line-end-position)))
            (when (and (not (text-property-not-all start end 'display nil))
                       (not (and rvb/text-layout-skip-predicate
                                 (funcall rvb/text-layout-skip-predicate
                                          (buffer-substring start end)))))
              (while-let ((break (rvb/text-layout--hyphenation-line-break start end window width)))
                (when (nth 2 break)
                  (push break breaks))
                (setq start (cadr break))))
            (goto-char end)
            (forward-line 1)))))
    ;; Measure against the original buffer before adding any display strings.
    (pcase-dolist (`(,start ,end ,text) breaks)
      (let ((overlay (make-overlay start end)))
        (overlay-put overlay 'category 'rvb/text-layout--hyphenation)
        (overlay-put overlay 'display text)))))

(defvar rvb/hyphenate-mode)
(defvar rvb/justify-mode)
(defvar ekp-buffer-skip-predicate)
(defvar ekp-buffer-inline-faces)
(defvar ekp-inline-code-policy)
(defvar ekp-use-c-module)
(defvar ekp-c-module-loaded)
(defvar rvb/text-layout--native-checked nil)
(defvar-local rvb/text-layout--width nil)
(defvar-local rvb/text-layout--timer nil)
(defvar-local rvb/text-layout--updating nil)

(defun rvb/text-layout--setup-native ()
  "Load the local native module or offer to build it once per session."
  (when (and module-file-suffix ekp-use-c-module
             (not ekp-c-module-loaded)
             (not rvb/text-layout--native-checked))
    (setq rvb/text-layout--native-checked t)
    (condition-case err
        (progn
          (when (file-exists-p (ekp-c-module-file))
            (ekp-c-module-load))
          (when (and (not ekp-c-module-loaded)
                     (not noninteractive)
                     (executable-find "make")
                     (y-or-n-p "Build the native Emacs-KP module for faster justification? "))
            (ekp-c-module-build 'portable)))
      (error
       (message "Using Lisp for justification: %s" (error-message-string err))))))

(defun rvb/text-layout--window ()
  "Return the narrowest graphical window displaying the current buffer."
  (car (sort (seq-filter (lambda (window) (display-graphic-p (window-frame window)))
                         (get-buffer-window-list (current-buffer) nil t))
             :key (lambda (window) (window-body-width window t)))))

(defun rvb/text-layout--cancel ()
  (when (timerp rvb/text-layout--timer)
    (cancel-timer rvb/text-layout--timer))
  (setq rvb/text-layout--timer nil))

(defun rvb/text-layout-refresh ()
  "Refresh the current buffer's text layout, if enabled and displayed."
  (unless rvb/text-layout--updating
    (rvb/text-layout--cancel)
    (when (or rvb/justify-mode rvb/hyphenate-mode)
      (when-let* ((window (rvb/text-layout--window)))
        (let ((rvb/text-layout--updating t))
          (with-selected-window window
            (save-match-data
              (if rvb/justify-mode
                  (let ((ekp-buffer-skip-predicate
                         (or rvb/text-layout-skip-predicate ekp-buffer-skip-predicate))
                        (ekp-buffer-inline-faces
                         (append rvb/text-layout-inline-code-faces ekp-buffer-inline-faces))
                        (ekp-inline-code-policy
                         (if rvb/text-layout-inline-code-faces 'no-break ekp-inline-code-policy)))
                    (ekp-justify-buffer))
                (rvb/text-layout--hyphenate window)))
            (setq rvb/text-layout--width (window-body-width window t))))))))

(defun rvb/text-layout--schedule (&rest _)
  "Refresh the layout once edits or window changes have settled."
  (unless rvb/text-layout--updating
    (rvb/text-layout--cancel)
    (setq rvb/text-layout--timer
          (run-with-idle-timer
           0.1 nil
           (lambda (buffer)
             (when (buffer-live-p buffer)
               (with-current-buffer buffer
                 (setq rvb/text-layout--timer nil)
                 (rvb/text-layout-refresh))))
           (current-buffer)))))

(defun rvb/text-layout--window-change (_window)
  (when-let* ((window (rvb/text-layout--window)))
    (unless (equal (window-body-width window t) rvb/text-layout--width)
      (rvb/text-layout--schedule))))

(defun rvb/text-layout--unjustify ()
  (let ((rvb/text-layout--updating t))
    (save-restriction
      (widen)
      (ekp-unjustify-buffer))))

(defun rvb/text-layout--cleanup ()
  (rvb/text-layout--cancel)
  (setq rvb/text-layout--width nil)
  (rvb/text-layout--clear-hyphenation)
  (when rvb/justify-mode
    (rvb/text-layout--unjustify)))

(defun rvb/text-layout--sync ()
  "Keep reflow hooks installed only while a layout mode is enabled."
  (let ((active (or rvb/hyphenate-mode rvb/justify-mode)))
    (dolist (binding '((after-change-functions . rvb/text-layout--schedule)
                       (window-size-change-functions . rvb/text-layout--window-change)
                       (window-buffer-change-functions . rvb/text-layout--window-change)
                       (text-scale-mode-hook . rvb/text-layout-refresh)
                       (change-major-mode-hook . rvb/text-layout--cleanup)
                       (kill-buffer-hook . rvb/text-layout--cleanup)))
      (if active
          (add-hook (car binding) (cdr binding) 90 t)
        (remove-hook (car binding) (cdr binding) t)))
    (if active
        (rvb/text-layout-refresh)
      (rvb/text-layout--cleanup))))

;;;###autoload
(define-minor-mode rvb/hyphenate-mode
  "Wrap text greedily using a U.S. English hyphenation dictionary.
The layout applies in graphical windows.  Preserve existing newlines
and leave buffer text untouched."
  :lighter nil
  (cond
   ((not rvb/hyphenate-mode) (rvb/text-layout--clear-hyphenation))
   (rvb/justify-mode (rvb/justify-mode -1)))
  (rvb/text-layout--sync))

;;;###autoload
(define-minor-mode rvb/justify-mode
  "Use Knuth–Plass justification in the current buffer.
The layout applies in graphical windows.  While enabled, this takes
precedence over `rvb/hyphenate-mode'."
  :lighter " KP"
  (if rvb/justify-mode
      (progn
        (unless (require 'ekp (expand-file-name "ekp" rvb/text-layout--ekp-directory) t)
          (setq rvb/justify-mode nil)
          (user-error "Could not load the vendored Emacs-KP library"))
        (rvb/text-layout--setup-native)
        (rvb/text-layout--clear-hyphenation))
    (when (featurep 'ekp)
      (rvb/text-layout--unjustify)))
  (rvb/text-layout--sync))

(provide 'rvb-text-layout)
;;; rvb-text-layout.el ends here
