;;; meme.el --- meme interface -*- lexical-binding: t -*-
;; Copyright (C) 2016 Lars Magne Ingebrigtsen

;; Author: Lars Magne Ingebrigtsen <larsi@gnus.org>
;; Keywords: fun

;; meme.el is free software; you can redistribute it and/or modify it
;; under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 2, or (at your option)
;; any later version.

;; meme.el is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs; see the file COPYING.  If not, write to the
;; Free Software Foundation, Inc., 59 Temple Place - Suite 330,
;; Boston, MA 02111-1307, USA.

;;; Commentary:

;; Add the following to your .emacs to be able to use this package:

;; (setq load-path (cons (expand-file-name "~/src/meme") load-path))
;; (autoload 'meme "meme.el" "Create a meme from a collection" t)
;; (autoload 'meme-file "meme.el" "Create a meme from a file" t)

;; (meme-gif "/var/tmp/screenshots/Witness for the Prosecution/" "comp02")

;;; Code:

(require 'cl-lib)
(require 'eww)
(require 'svg)
(require 'widget)
(require 'wid-edit)

(defgroup meme nil
  "Meme-related options."
  :group 'multimedia)

(defcustom meme-dir (expand-file-name "images" (file-name-directory (locate-library "meme")))
  "The directory with meme files."
  :group 'meme
  :type 'directory)

(defcustom meme-width 600
  "The width of the meme images that are generated."
  :group 'meme
  :type 'natnum)

(defcustom meme-mp4-output-width 600
  "Resulting width of mp4 files."
  :group 'meme
  :type 'natnum)

(defcustom meme-font "impact"
  "Font to use."
  :group 'meme
  :type 'string)

(defcustom meme-preview-max-width 800
  "Maximum width in pixels for preview display.
The meme is generated at full size but displayed scaled down in the buffer.
Set to nil to display at full size."
  :group 'meme
  :type '(choice (const :tag "Full size" nil)
          (integer :tag "Max width in pixels")))

(defvar-local meme-svg nil
  "The SVG object for the current meme.")
(defvar-local meme-animation nil
  "Animation data for animated memes.")
(defvar meme-column)
(defvar meme--timer nil)

(defvar meme-trim-gif t
  "If non-nil, trim images before making gifs.")

;; Buffer-local state variables for meme settings
(defvar-local meme--current-file nil
  "The currently loaded image file.")
(defvar-local meme--image-height nil
  "The calculated height of the current SVG.")
(defvar-local meme--top-text ""
  "Top text for the meme.")
(defvar-local meme--top-margin 20
  "Top text margin.")
(defvar-local meme--top-size 60
  "Top text font size.")
(defvar-local meme--top-color "white"
  "Top text color.")
(defvar-local meme--top-align "middle"
  "Top text alignment (left, middle, right, or pixel offset).")
(defvar-local meme--top-family "impact"
  "Top text font family.")

(defvar-local meme--bottom-text ""
  "Bottom text for the meme.")
(defvar-local meme--bottom-margin 20
  "Bottom text margin.")
(defvar-local meme--bottom-size 60
  "Bottom text font size.")
(defvar-local meme--bottom-color "white"
  "Bottom text color.")
(defvar-local meme--bottom-align "middle"
  "Bottom text alignment (left, middle, right, or pixel offset).")
(defvar-local meme--bottom-family "impact"
  "Bottom text font family.")

;;; Widget-based interface

(defvar-local meme--top-widget nil
  "Widget for top text input.")
(defvar-local meme--bottom-widget nil
  "Widget for bottom text input.")

(defun meme--on-text-change (widget &rest _ignore)
  "Called when text in WIDGET changes. Refresh the preview."
  (let ((value (widget-value widget)))
    ;; Determine which widget changed and update the corresponding variable
    (cond
     ((eq widget meme--top-widget)
      (setq meme--top-text value))
     ((eq widget meme--bottom-widget)
      (setq meme--bottom-text value)))
    ;; Refresh the preview
    (meme--refresh-preview)))

(defun meme--display-controls ()
  "Display editable text controls above the image."
  (let ((inhibit-read-only t))
    (goto-char (point-min))
    (widget-insert (propertize "Meme Creator" 'face 'bold))
    (widget-insert " - Edit text and press ")
    (widget-insert (propertize "C-c C-c" 'face 'bold))
    (widget-insert " to save\n\n")
    
    (widget-insert (propertize "Top Text:    " 'face 'bold))
    (setq meme--top-widget
          (widget-create 'editable-field
                         :size 60
                         :format "%v"
                         :notify 'meme--on-text-change
                         :keymap meme-widget-field-keymap
                         :value meme--top-text))
    (widget-insert "\n")
    
    (widget-insert (propertize "Bottom Text: " 'face 'bold))
    (setq meme--bottom-widget
          (widget-create 'editable-field
                         :size 60
                         :format "%v"
                         :notify 'meme--on-text-change
                         :keymap meme-widget-field-keymap
                         :value meme--bottom-text))
    (widget-insert "\n\n")
    (widget-insert (propertize "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n" 
                               'face 'shadow))
    (widget-setup)))

(defun meme--display-gif-controls (num-files)
  "Display editable controls for GIF animation with NUM-FILES total frames."
  (let ((inhibit-read-only t))
    (goto-char (point-min))
    (widget-insert (propertize "Animated Meme Creator" 'face 'bold))
    (widget-insert " - Edit text and press ")
    (widget-insert (propertize "C-c C-c" 'face 'bold))
    (widget-insert " to save GIF\n\n")
    
    (widget-insert (propertize "Top Text:    " 'face 'bold))
    (setq meme--top-widget
          (widget-create 'editable-field
                         :size 60
                         :format "%v"
                         :notify 'meme--on-text-change
                         :keymap meme-widget-field-keymap
                         :value meme--top-text))
    (widget-insert "\n")
    
    (widget-insert (propertize "Bottom Text: " 'face 'bold))
    (setq meme--bottom-widget
          (widget-create 'editable-field
                         :size 60
                         :format "%v"
                         :notify 'meme--on-text-change
                         :keymap meme-widget-field-keymap
                         :value meme--bottom-text))
    (widget-insert "\n\n")
    
    (widget-insert (propertize "Animation Settings:\n" 'face 'bold))
    (widget-insert "Start: ")
    (setq meme--gif-start-widget
          (widget-create 'editable-field
                         :size 4
                         :format "%v"
                         :value "0"))
    (widget-insert "  End: ")
    (setq meme--gif-end-widget
          (widget-create 'editable-field
                         :size 4
                         :format "%v"
                         :value (format "%d" num-files)))
    (widget-insert "  Skip: ")
    (setq meme--gif-skip-widget
          (widget-create 'editable-field
                         :size 4
                         :format "%v"
                         :value "0"))
    (widget-insert "  Rate (fps): ")
    (setq meme--gif-rate-widget
          (widget-create 'editable-field
                         :size 4
                         :format "%v"
                         :value "25"))
    (widget-insert "  Mode: ")
    (setq meme--gif-mode-widget
          (widget-create 'editable-field
                         :size 8
                         :format "%v"
                         :value "restart"))
    (widget-insert "\n\n")
    (widget-insert (propertize "━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━\n" 
                               'face 'shadow))
    (widget-setup)))

(defun meme--redisplay ()
  "Redisplay the meme preview without recreating widgets."
  (when (and meme-svg (derived-mode-p 'meme-mode))
    (let* ((inhibit-read-only t)
           (top-props (list :text (list :value meme--top-text :name "top-text")
                            :margin (list :value (number-to-string meme--top-margin))
                            :size (list :value (number-to-string meme--top-size))
                            :color (list :value meme--top-color)
                            :align (list :value meme--top-align)
                            :family (list :value meme--top-family)))
           (bottom-props (list :text (list :value meme--bottom-text :name "bottom-text")
                               :margin (list :value (number-to-string meme--bottom-margin))
                               :size (list :value (number-to-string meme--bottom-size))
                               :color (list :value meme--bottom-color)
                               :align (list :value meme--bottom-align)
                               :family (list :value meme--bottom-family)))
           (height (or meme--image-height 800))
           (old-point (point)))
      ;; Update the SVG with text overlays
      (meme--update-meme meme-svg height top-props bottom-props t)
      ;; Find where the preview image starts (after the separator line)
      (save-excursion
        (goto-char (point-min))
        (when (search-forward "━━━━━━━━━" nil t)
          (forward-line 1)
          (let ((preview-start (point)))
            ;; Delete old preview
            (delete-region preview-start (point-max))
            ;; Insert new preview
            (let ((image (svg-image meme-svg)))
              (when meme-preview-max-width
                (setq image (create-image (plist-get (cdr image) :data)
                                          'svg t
                                          :max-width meme-preview-max-width)))
              (insert-image image))
            (insert "\n"))))
      ;; Restore point
      (goto-char (min old-point (point-max))))))

(defun meme--refresh-preview ()
  "Refresh the meme preview with current settings."
  (interactive)
  (meme--redisplay))

(defun meme-save (arg)
  "Save the current meme.
With no prefix argument, copy the meme to the clipboard.
With prefix argument (C-u), prompt to save to a file.
If this is an animated meme, always prompts to save as GIF/MP4/WEBP."
  (interactive "P")
  (cond
   ;; GIF file (not extracted frames)
   ((eq meme-animation 'gif-file)
    (call-interactively 'meme-save-gif-with-text))
   ;; Animated meme from directory
   (meme-animation
    (call-interactively 'meme-save-or-upload))
   ;; Static meme with prefix: save to file
   (arg
    (call-interactively 'meme-create-image))
   ;; Static meme without prefix: copy to clipboard
   (t
    (meme-copy-to-clipboard))))

(defun meme-save-gif-with-text (output-file)
  "Save the current GIF meme with text overlay to OUTPUT-FILE.
Uses ffmpeg to efficiently overlay text without extracting frames."
  (interactive "FOutput file: ")
  (unless (eq meme-animation 'gif-file)
    (error "Not a GIF-based meme"))
  
  (message "Adding text overlay to GIF...")
  
  ;; Build ffmpeg drawtext filters for top and bottom text
  (let* ((top-text (upcase meme--top-text))
         (bottom-text (upcase meme--bottom-text))
         (filters nil))
    
    ;; Add top text filter if text exists
    (when (not (string-empty-p top-text))
      (push (format "drawtext=text='%s':fontfile=/System/Library/Fonts/Supplemental/Impact.ttf:fontsize=%d:fontcolor=%s:borderw=2:bordercolor=black:x=(w-text_w)/2:y=%d"
                    (meme--escape-ffmpeg-text top-text)
                    meme--top-size
                    meme--top-color
                    meme--top-margin)
            filters))
    
    ;; Add bottom text filter if text exists
    (when (not (string-empty-p bottom-text))
      (push (format "drawtext=text='%s':fontfile=/System/Library/Fonts/Supplemental/Impact.ttf:fontsize=%d:fontcolor=%s:borderw=2:bordercolor=black:x=(w-text_w)/2:y=h-%d-text_h"
                    (meme--escape-ffmpeg-text bottom-text)
                    meme--bottom-size
                    meme--bottom-color
                    meme--bottom-margin)
            filters))
    
    (if (null filters)
        (progn
          ;; No text, just copy the file
          (copy-file meme--original-gif-file output-file t)
          (message "GIF saved to %s (no text overlay)" output-file))
      ;; Apply text overlay with ffmpeg
      (let* ((filter-chain (mapconcat 'identity (nreverse filters) ","))
             (result (call-process "ffmpeg" nil nil nil
                                   "-i" (expand-file-name meme--original-gif-file)
                                   "-vf" filter-chain
                                   "-loop" "0"  ; Loop forever
                                   "-y"  ; Overwrite output
                                   (expand-file-name output-file))))
        (if (= result 0)
            (message "GIF saved to %s" output-file)
          (error "Failed to create GIF with text overlay"))))))

(defun meme-copy-to-clipboard ()
  "Copy the current meme to the clipboard."
  (interactive)
  ;; Ensure the SVG has the latest text overlays applied
  (meme--refresh-preview)
  (let ((svg meme-svg)
        (temp-file (make-temp-file "meme-" nil ".png")))
    (unwind-protect
        (progn
          ;; First, convert SVG to PNG file
          (with-temp-buffer
            (svg-print svg)
            (let ((result (call-process-region (point-min) (point-max) "convert"
                                               nil nil nil "svg:-" (expand-file-name temp-file))))
              (unless (= result 0)
                (error "Failed to convert SVG to PNG"))))
          
          ;; Then copy PNG to clipboard
          (cond
           ((eq system-type 'darwin)
            ;; macOS - use osascript with TIFF picture type (works with PNG files)
            (let* ((abs-path (expand-file-name temp-file))
                   (script (format "set the clipboard to (read (POSIX file \"%s\") as TIFF picture)" abs-path))
                   (result (call-process "osascript" nil nil nil "-e" script)))
              (if (= result 0)
                  (message "Meme copied to clipboard")
                (error "Failed to copy to clipboard"))))
           
           ((executable-find "xclip")
            ;; Linux with xclip
            (let ((result (call-process "xclip" nil nil nil
                                        "-selection" "clipboard"
                                        "-t" "image/png"
                                        "-i" temp-file)))
              (if (= result 0)
                  (message "Meme copied to clipboard")
                (error "Failed to copy to clipboard"))))
           
           (t
            (message "Clipboard copy not supported on this system. Use C-u C-c C-c to save to file."))))
      ;; Always clean up temp file
      (when (file-exists-p temp-file)
        (delete-file temp-file)))))

;;; Main entry points

(defun meme ()
  "Create a meme image interactively in Emacs."
  (interactive)
  (let* ((files (directory-files meme-dir t "\\.jpg\\'"))
         (file (completing-read "Select meme image: "
                                (mapcar (lambda (f)
                                          (cons (file-name-nondirectory f) f))
                                        files)
                                nil t)))
    (when file
      ;; If user selected from the alist, get the full path
      (setq file (or (cdr (assoc file (mapcar (lambda (f)
                                                (cons (file-name-nondirectory f) f))
                                              files)))
                     file))
      ;; Kill old buffer if it exists to start fresh
      (when (get-buffer "*meme*")
        (kill-buffer "*meme*"))
      (switch-to-buffer (get-buffer-create "*meme*"))
      (meme-mode)
      (meme--setup-image file))))

(defun meme-file (file)
  "Create a meme from FILE.
If FILE is a URL, downloads it first.
If FILE is a GIF, creates an animated meme with text overlay."
  (interactive "fImage to memefy: ")
  ;; Handle URLs
  (when (string-match-p "^https?://" file)
    (setq file (meme--download-url file)))
  ;; Kill old buffer if it exists to start fresh
  (when (get-buffer "*meme*")
    (kill-buffer "*meme*"))
  (switch-to-buffer (get-buffer-create "*meme*"))
  (meme-mode)
  (if (string-match-p "\\.gif\\'" file)
      (meme--setup-gif-from-file file)
    (meme--setup-image file)))

(defun meme-url (url)
  "Create a meme from an image at URL."
  (interactive "sImage URL: ")
  (meme-file url))

(defun meme--download-url (url)
  "Download image from URL and return local file path.
Prompts user whether to save to meme directory or use temporary file."
  (let* ((filename (file-name-nondirectory (url-file-nondirectory url)))
         (save-permanently (y-or-n-p (format "Save %s to meme directory for future use? " filename)))
         (local-file (if save-permanently
                         (expand-file-name filename meme-dir)
                       (make-temp-file "meme-download-" nil 
                                       (concat "." (file-name-extension filename))))))
    (message "Downloading %s..." url)
    (url-copy-file url local-file t)
    (message "Downloaded to %s" local-file)
    local-file))

(defvar-local meme--gif-start-widget nil)
(defvar-local meme--gif-end-widget nil)
(defvar-local meme--gif-skip-widget nil)
(defvar-local meme--gif-rate-widget nil)
(defvar-local meme--gif-mode-widget nil)

(defun meme-gif (directory match &optional extra-overlay)
  "Create an animated meme GIF interactively in Emacs.
DIRECTORY is the source directory containing image files.
MATCH is a regexp to match image files.
EXTRA-OVERLAY is an optional function to add extra overlays to each frame."
  (interactive "DSource directory: \nsMatching files (regexp): ")
  ;; Kill old buffer if it exists to start fresh
  (when (get-buffer "*meme*")
    (kill-buffer "*meme*"))
  (switch-to-buffer (get-buffer-create "*meme*"))
  (meme-mode)
  (when meme--timer
    (cancel-timer meme--timer)
    (setq meme--timer nil))
  (let* ((inhibit-read-only t)
	 (files (directory-files directory nil match)))
    (when (null files)
      (error "No files matching %s in %s" match directory))
    ;; Set up the first frame
    (meme--setup-gif-image (expand-file-name (car files) directory)
                           directory files extra-overlay)))

(defcustom meme-trim-fuzz "10%"
  "Fuzz factor for trimming images when creating GIFs."
  :group 'meme
  :type 'string)

(defun meme--find-crop (files)
  (let ((crops nil))
    (dolist (file files)
      (with-temp-buffer
	(call-process
	 "convert" nil '(t nil) nil
	 "-trim" "-fuzz" meme-trim-fuzz
	 file "info:-")
	(let* ((data (seq-take
		      (nreverse
		       (seq-take (nreverse
				  (split-string (string-trim
						 (buffer-string))))
				 7))
		      2))
	       (left (string-to-number (nth 1 (split-string (cadr data)
							    "[+-]"))))
	       (top (string-to-number (nth 2 (split-string (cadr data)
							   "[+-]"))))
	       (width (string-to-number
		       (car (split-string (car data) "x"))))

	       (height (string-to-number
			(cadr (split-string (car data) "x")))))
	  (push (list width height left top) crops))))
    ;; We now have a number of crops -- pick the most likely
    ;; one.  Sort by width first.
    (setq crops (sort crops
		      (lambda (c1 c2)
			(< (car c1) (car c2)))))
    ;; Pick the ones with the median size.
    (let* ((m (nth (/ (length crops) 2) crops))
	   (median (* (car m) (cadr m))))
      (setq crops (seq-filter (lambda (c)
				(= (* (car c) (cadr c)) median))
			      crops)))
    ;; Pick the median offset.
    (setq crops (sort crops
		      (lambda (c1 c2)
			(< (nth 2 c1) (nth 2 c2)))))
    (nth (/ (length crops) 2) crops)))

(defun meme--insert-and-trim (file crop)
  (set-buffer-multibyte nil)
  (insert-file-contents file)
  (sleep-for 0.01)
  (when meme-trim-gif
    (call-process-region (point-min) (point-max) "convert" t (current-buffer)
			 nil
			 "-crop" (apply #'format "%dx%d+%d+%d" crop)
			 "jpg:-" "jpg:-")))

(defun meme--image-data (image itype crop)
  (with-temp-buffer
    (meme--insert-and-trim image crop)
    (base64-encode-region (point-min) (point-max) t)
    (goto-char (point-min))
    (insert "data:" itype ";base64,")
    (buffer-string)))

(defun meme--fix-point ()
  (let ((column (current-column)))
    (when (get-text-property (point) 'meme-intangible)
      (if (> column meme-column)
	  (forward-char 1)
	(backward-char 1))
      (setq column (current-column)))
    (setq meme-column column)))

(defun meme-quit ()
  "Quit the meme buffer and kill it."
  (interactive)
  ;; Clean up temp directory if we extracted frames from a GIF
  (when (bound-and-true-p meme--gif-temp-dir)
    (when (file-exists-p meme--gif-temp-dir)
      (delete-directory meme--gif-temp-dir t)))
  (kill-buffer (current-buffer)))

(defun meme-widget-blur ()
  "Move focus out of the widget to the buffer."
  (interactive)
  (goto-char (point-max)))

;; Custom keymap for widgets that overrides C-c C-c and C-c C-k
(defvar meme-widget-field-keymap
  (let ((map (copy-keymap widget-field-keymap)))
    (define-key map (kbd "C-c C-c") 'meme-save)
    (define-key map (kbd "C-c C-k") 'meme-quit)
    (define-key map (kbd "<escape>") 'meme-widget-blur)
    (define-key map (kbd "ESC") 'meme-widget-blur)
    map)
  "Keymap for meme widget fields, with custom C-c C-c and C-c C-k bindings.")

(defvar meme-mode-map
  (let ((map (make-sparse-keymap)))
    ;; Standard Emacs save binding
    (define-key map (kbd "C-c C-c") 'meme-save)
    ;; Standard Emacs abort binding
    (define-key map (kbd "C-c C-k") 'meme-quit)
    ;; Navigation
    (define-key map (kbd "q") 'meme-quit)
    map)
  "Keymap for meme-mode.")

(define-derived-mode meme-mode fundamental-mode "Meme"
  "Major mode for creating meme images.

Edit the top and bottom text fields above, and the preview will
update automatically as you type.

Press \\[meme-save] to save the meme to a file.
Press \\[quit-window] to quit.

Other settings (margin, size, color, alignment, font) can be
adjusted via M-x commands like `meme-set-top-margin'.

\\{meme-mode-map}")

(defun meme--insert-thumbnails ()
  (let* ((dir meme-dir)
	 (pixels (truncate (* 180 (image-compute-scaling-factor))))
	 (width (/ (- (nth 2 (window-pixel-edges))
		      (nth 0 (window-pixel-edges))
		      20)
		   pixels))
	 (inhibit-read-only t)
	 (i 0)
	 image-width image)
    (erase-buffer)
    (dolist (file (directory-files dir t ".jpg\\'"))
      (when (and (not (bolp))
		 (not (= image-width pixels)))
	(insert (propertize " " 'display
			    `(space :align-to (,(* (mod i width) pixels)))
			    'meme-intangible t)))
      (setq image (create-image file (meme--image-type) nil
				:max-width pixels
				:max-height pixels))
      (setq image-width (car (image-size image t)))
      (insert-image image " ")
      (add-text-properties (1- (point)) (point)
			   (list 'keymap meme--select-map
				 'file file))
      (when (zerop (mod (cl-incf i) width))
	(insert "\n")))
    (goto-char (point-min))))

(defun meme-select-image ()
  "Start creating a meme from the image under point."
  (interactive)
  (let ((file (get-text-property (point) 'file)))
    (unless file
      (error "No file under point"))
    (meme--setup-image file)))

(defun meme--text-input (name size &optional value)
  (let ((start (point)))
    (eww-form-text (dom-node 'input `((size . ,(format "%s" size))
				      (name . ,name)
				      (value . ,(or value "")))))
    (put-text-property start (point) 'keymap meme--submit-map)
    (get-text-property start 'eww-form)))

(defun meme--insert-inputs (name)
  (insert (format "%-7s" (capitalize name)))
  (let ((elem (list :text (meme--text-input (format "%s-text" name) 60))))
    (insert "\n       ")
    (plist-put elem :margin (meme--text-input
			     (format "%s-margin" name) 4 "20"))
    (plist-put elem :size (meme--text-input
			   (format "%s-size" name) 4 "60"))
    (plist-put elem :color (meme--text-input
			    (format "%s-color" name) 8 "white"))
    (plist-put elem :align (meme--text-input
			    (format "%s-align" name) 8 "middle"))
    (plist-put elem :family (meme--text-input
			     (format "%s-family" name) 10 meme-font))
    (insert "\n")
    elem))

(defun meme--image-type-for-svg (file)
  (concat
   "image/"
   (downcase
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (call-process "identify" nil t nil "-format" "%m" (expand-file-name file))
      (buffer-string)))))

(defun meme--setup-image (file)
  "Set up the meme buffer with FILE and initialize state."
  (let ((inhibit-read-only t))
    ;; Clean up any existing widgets
    (when (bound-and-true-p meme--top-widget)
      (ignore-errors (widget-delete meme--top-widget)))
    (when (bound-and-true-p meme--bottom-widget)
      (ignore-errors (widget-delete meme--bottom-widget)))
    ;; Remove any widget overlays
    (remove-overlays)
    (erase-buffer)
    (let* ((image-scaling-factor 1)
	   (image (create-image file (meme--image-type)))
	   (image-size (image-size image t))
	   (width meme-width)
	   (height (* (cdr image-size) (/ width (float (car image-size)))))
	   (svg (svg-create width height
			    :xmlns:xlink "http://www.w3.org/1999/xlink")))
      ;; Initialize buffer-local state variables with defaults
      (setq-local meme--current-file file)
      (setq-local meme--image-height height)
      (setq-local meme--top-text "")
      (setq-local meme--top-margin 20)
      (setq-local meme--top-size 60)
      (setq-local meme--top-color "white")
      (setq-local meme--top-align "middle")
      (setq-local meme--top-family meme-font)
      (setq-local meme--bottom-text "")
      (setq-local meme--bottom-margin 20)
      (setq-local meme--bottom-size 60)
      (setq-local meme--bottom-color "white")
      (setq-local meme--bottom-align "middle")
      (setq-local meme--bottom-family meme-font)
      ;; Embed the source image in the SVG
      (svg-embed svg file (meme--image-type-for-svg file) nil
		 :width width
		 :height (round height))
      ;; Store the SVG first so we can reference it
      (setq-local meme-svg svg)
      ;; Display controls first
      (meme--display-controls)
      ;; Then render the SVG preview
      (let ((image (svg-image svg)))
	(when meme-preview-max-width
          (setq image (create-image (plist-get (cdr image) :data)
                                    'svg t
                                    :max-width meme-preview-max-width)))
	(insert-image image))
      (insert "\n")
      (setq-local meme-animation nil)
      ;; Move cursor to the top text field
      (goto-char (point-min))
      (widget-forward 1))))

(defun meme--setup-gif-image (file directory files extra-overlay)
  "Set up the meme buffer for GIF animation.
FILE is the first frame, DIRECTORY is the source directory,
FILES is the list of frame filenames, EXTRA-OVERLAY is an optional overlay function."
  (let ((inhibit-read-only t))
    ;; Clean up any existing widgets
    (when (bound-and-true-p meme--top-widget)
      (ignore-errors (widget-delete meme--top-widget)))
    (when (bound-and-true-p meme--bottom-widget)
      (ignore-errors (widget-delete meme--bottom-widget)))
    (remove-overlays)
    (erase-buffer)
    (let* ((image-scaling-factor 1)
	   (image (create-image file (meme--image-type)))
	   (image-size (image-size image t))
	   (width meme-width)
	   (height (* (cdr image-size) (/ width (float (car image-size)))))
	   (svg (svg-create width height
			    :xmlns:xlink "http://www.w3.org/1999/xlink")))
      ;; Initialize buffer-local state variables
      (setq-local meme--current-file file)
      (setq-local meme--image-height height)
      (setq-local meme--top-text "")
      (setq-local meme--top-margin 20)
      (setq-local meme--top-size 60)
      (setq-local meme--top-color "white")
      (setq-local meme--top-align "middle")
      (setq-local meme--top-family meme-font)
      (setq-local meme--bottom-text "")
      (setq-local meme--bottom-margin 20)
      (setq-local meme--bottom-size 60)
      (setq-local meme--bottom-color "white")
      (setq-local meme--bottom-align "middle")
      (setq-local meme--bottom-family meme-font)
      
      ;; Embed the source image in the SVG
      (svg-embed svg file (meme--image-type-for-svg file) nil
		 :width width
		 :height (round height))
      
      ;; Store the SVG
      (setq-local meme-svg svg)
      
      ;; Set up animation data
      (let* ((crop (meme--find-crop
                    (mapcar (lambda (f) (expand-file-name f directory)) files)))
             (elem (list :start 0
                         :end (length files)
                         :skip 0
                         :rate 25
                         :mode "restart"
                         :crop crop
                         :files (mapcar (lambda (f)
                                          (meme--image-data 
                                           (expand-file-name f directory)
                                           "image/jpeg"
                                           crop))
                                        files)
                         :file-names (mapcar (lambda (f)
                                               (expand-file-name f directory))
                                             files)
                         :directory directory
                         :extra-overlay extra-overlay
                         :size image-size
                         :buffer (current-buffer)
                         :timestamp (float-time)
                         :index 0
                         :direction 'forward))
             (meme-data (list :top (list :text (list :value meme--top-text :name "top-text")
                                         :margin (list :value "20")
                                         :size (list :value "60")
                                         :color (list :value "white")
                                         :align (list :value "middle")
                                         :family (list :value meme-font))
                              :bottom (list :text (list :value meme--bottom-text :name "bottom-text")
                                            :margin (list :value "20")
                                            :size (list :value "60")
                                            :color (list :value "white")
                                            :align (list :value "middle")
                                            :family (list :value meme-font))
                              :height height)))
        (setq-local meme-animation (list meme-data elem)))
      
      ;; Display GIF controls
      (meme--display-gif-controls (length files))
      
      ;; Display the first frame
      (let ((image (svg-image svg)))
	(when meme-preview-max-width
          (setq image (create-image (plist-get (cdr image) :data)
                                    'svg t
                                    :max-width meme-preview-max-width)))
	(insert-image image))
      (insert "\n")
      
      ;; Start animation
      (meme--animate (car meme-animation) (cadr meme-animation))
      
      ;; Move cursor to the top text field
      (goto-char (point-min))
      (widget-forward 1))))

(defun meme--setup-gif-from-file (gif-file)
  "Set up the meme buffer for an animated GIF file.
Shows preview. Frames are only extracted when saving."
  (let ((inhibit-read-only t))
    ;; Clean up any existing widgets  
    (when (bound-and-true-p meme--top-widget)
      (ignore-errors (widget-delete meme--top-widget)))
    (when (bound-and-true-p meme--bottom-widget)
      (ignore-errors (widget-delete meme--bottom-widget)))
    (remove-overlays)
    (erase-buffer)
    
    ;; Get GIF info (number of frames, delay)
    (let* ((num-frames (string-to-number
                        (with-temp-buffer
                          (call-process "identify" nil t nil
                                        "-format" "%n\n" (expand-file-name gif-file))
                          (goto-char (point-min))
                          (buffer-substring-no-properties (point) (line-end-position)))))
           (delay (meme--get-gif-delay gif-file))
           (fps (if delay (/ 100.0 delay) 10)))
      
      ;; Initialize state
      (setq-local meme--current-file gif-file)
      (setq-local meme--top-text "")
      (setq-local meme--bottom-text "")
      (setq-local meme--top-margin 20)
      (setq-local meme--top-size 60)
      (setq-local meme--top-color "white")
      (setq-local meme--top-align "middle")
      (setq-local meme--top-family meme-font)
      (setq-local meme--bottom-margin 20)
      (setq-local meme--bottom-size 60)
      (setq-local meme--bottom-color "white")
      (setq-local meme--bottom-align "middle")
      (setq-local meme--bottom-family meme-font)
      
      ;; Store GIF info for export
      (setq-local meme--original-gif-file gif-file)
      (setq-local meme--gif-num-frames num-frames)
      (setq-local meme--gif-fps fps)
      (setq-local meme-animation 'gif-file)  ; Mark as GIF-based
      
      ;; Display controls (simple text widgets only, no animation options)
      (meme--display-controls)
      
      ;; Show the original GIF with animation enabled
      (let ((img (create-image (expand-file-name gif-file) nil nil
                               :max-width meme-preview-max-width)))
        (insert-image img)
        ;; Enable GIF animation
        (image-animate img nil t))  ; nil = default delay, t = loop forever
      (insert "\n")
      (insert (propertize "Preview shows original GIF. Text will be overlaid when you save.\n" 
                          'face 'italic))
      
      ;; Move cursor to top text field
      (goto-char (point-min))
      (widget-forward 1))))

(defun meme--escape-ffmpeg-text (text)
  "Escape TEXT for use in ffmpeg drawtext filter.
Escapes single quotes, colons, and backslashes."
  (replace-regexp-in-string
   "'" "\\\\'"
   (replace-regexp-in-string
    ":" "\\\\:"
    (replace-regexp-in-string "\\\\" "\\\\\\\\" text))))

(defun meme--get-gif-delay (gif-file)
  "Get the delay between frames in a GIF file (in 1/100th seconds).
Returns the delay of the first frame, or nil if it can't be determined."
  (with-temp-buffer
    (when (= 0 (call-process "identify" nil t nil
                             "-format" "%T\n"
                             (concat (expand-file-name gif-file) "[0]")))
      (goto-char (point-min))
      (let ((delay-str (buffer-substring-no-properties (point) (line-end-position))))
        (string-to-number delay-str)))))

(defun meme--value (elem name &optional number)
  (let ((value (plist-get (plist-get elem name) :value)))
    (if number
	(string-to-number value)
      value)))

(defun meme--update-meme (svg height top bottom &optional force)
  "Update the SVG with text from TOP and BOTTOM property lists.
If FORCE is non-nil, update regardless of buffer modification state."
  (when force
    (let* ((inhibit-read-only t)
	   (image-scaling-factor 1))
      (meme--update-text svg top
			 (+ (meme--value top :margin t)
			    (meme--value top :size t)
			    -10)
			 nil)
      (meme--update-text svg bottom
			 (- height (meme--value bottom :margin t))
			 t))))

(defun meme--update-text (svg data y-offset bottom)
  (let* ((elem (plist-get data :text))
	 (string (upcase (string-trim (meme--value data :text))))
	 (font-size (meme--value data :size t))
	 (family (meme--value data :family))
	 (bits (meme--fold-string string font-size family))
	 (align (meme--value data :align))
	 (i 0))
    (when (and bottom
	       (> (length bits) 1))
      (cl-decf y-offset (* font-size (1- (length bits)))))
    (dotimes (i 10)
      (dolist (version '("a" "b"))
	(svg-remove svg (format "%s-%d-%s" (plist-get elem :name) i version))))
    (dolist (bit bits)
      ;; The idea here is that we render the text twice: First with a
      ;; black stroke, and then with a totally see-through stroke.
      ;; This should remove strokes-on-top-of-fills on overlapping
      ;; characters.
      (dolist (type '(("a" 8 1) ("b" 1 0)))
	(svg-text svg bit
		  :font-size font-size
		  :stroke "black"
		  :stroke-opacity (nth 2 type)
		  :fill (meme--value data :color)
		  :font-family (meme--value data :family)
		  :font-stretch 'condensed
		  :stroke-width (cadr type)
		  :text-anchor (cond
				((or (equal align "left")
				     (string-match "^[0-9]+$" align))
				 "start")
				((equal align "right")
				 "end")
				(t
				 "middle"))
		  :x (cond
		      ((or (equal align "left")
			   (string-match "^[0-9]+$" align))
		       (if (equal align "left")
			   10
			 (string-to-number align)))
		      ((equal align "right")
		       390)
		      (t
		       (/ meme-width 2)))
		  :y (+ y-offset (* i font-size))
		  :id (format "%s-%d-%s" (plist-get elem :name) i (car type))))
      (cl-incf i))))

(defun meme--fold-string (string font-size family)
  (with-temp-buffer
    (insert string)
    (goto-char (point-min))
    (let ((prev (point)))
      (while (meme--next-point)
	(when (> (meme--text-width (buffer-substring (line-beginning-position)
						     (point))
				   font-size
				   family)
		 (* meme-width 0.9))
	  (unless (= prev (line-beginning-position))
	    (goto-char prev))
	  (delete-char -1)
	  (insert "\n"))
	(setq prev (point)))
      (split-string (buffer-string) "\n"))))

(defun meme--next-point ()
  (and (not (eobp))
       (or (search-forward " " (point-max) 'bound)
	   (eobp))))

(defun meme--text-width (string font-size family)
  (let ((fallback meme-font))
    (prog1
	(with-temp-buffer
	  (let ((face (make-face 'meme-face)))
	    (condition-case _error
		(progn
		  (set-face-font
		   face
		   (format "-*-%s-normal-normal-condensed-*-%s-*-*-*-*-0-iso10646-1"
			   (capitalize family)
			   font-size))
		  (setq fallback family))
	      (error
	       (set-face-font
		face
		(format "-*-%s-normal-normal-condensed-*-%s-*-*-*-*-0-iso10646-1"
			(capitalize fallback)
			font-size))))
	    (insert (propertize string 'face 'meme-face))
	    (let ((shr-use-fonts t))
	      (shr-pixel-column))))
      (setq meme-font fallback))))

(defun meme-save-or-upload (&optional exit)
  "Save the meme."
  (interactive "P")
  (cond
   (meme-animation
    (let ((out
	   (meme--save-animation
	    (if exit
		'mp4
	      (intern
	       (cadr
		(read-multiple-choice
		 "Format?"
		 '((?g "gif")
		   (?m "mp4")
		   (?w "webp"))))))
	    (read-file-name "Save to file: "))))
      (when exit
	(kill-buffer (current-buffer))
	(insert
	 (format "<video autoplay loop muted poster=%S><source src=%S type=\"video/mp4\"></video>\n\n"
		 (cdr out)
		 (car out))))))
   (t
    (call-interactively 'meme-create-image))))

(defun meme-create-image (file)
  "Write the meme in the current buffer to a file."
  (interactive "FFile name to write to: ")
  ;; Ensure the SVG has the latest text overlays applied
  (meme--refresh-preview)
  (let ((svg meme-svg))
    (with-temp-buffer
      (svg-print svg)
      (if (string-match "\\.svg\\'" file)
	  (write-region (point-min) (point-max) file)
	(call-process-region (point-min) (point-max) "convert"
			     nil nil nil "svg:-"
			     (file-truename file)))))
  (message "Meme saved to %s" file))

(defun meme--animate (meme-data data)
  (when (buffer-live-p (plist-get data :buffer))
    (with-current-buffer (plist-get data :buffer)
      (save-excursion
	(let* ((inhibit-read-only t)
	       (delay (- (float-time) (plist-get data :timestamp)))
	       (comp-delay (/ 1.0 (max (meme--value data :rate t) 1)))
	       (at-time (max 0.001 (- comp-delay (- delay comp-delay)))))
	  (goto-char (point-min))
	  (when (re-search-forward "^Length:" nil t)
	    (delete-region (match-beginning 0)
			   (progn (forward-line 1) (point))))
	  (goto-char (point-min))
	  (forward-line 5)
	  (insert (format
		   "Length: %d  Index: %d  Real-Delay: %.5f\n"
		   (length (plist-get data :files))
		   (plist-get data :index)
		   at-time))
	  (if (eq (plist-get data :direction) 'forward)
	      (progn
		(cl-incf (cl-getf data :index) (1+ (meme--value data :skip t)))
		(when (>= (plist-get data :index) (meme--value data :end t))
		  (if (not (equal (meme--value data :mode) "restart"))
		      (setf (cl-getf data :direction) 'backward
			    (cl-getf data :index) (1- (meme--value data :end t)))
		    (setf (cl-getf data :index) (meme--value data :start t)))))
	    (cl-decf (cl-getf data :index) (1+ (meme--value data :skip t)))
	    (when (<= (plist-get data :index) (meme--value data :start t))
	      (setf (cl-getf data :direction) 'forward
		    (cl-getf data :index) (1+ (meme--value data :start t)))))
	  (setf (cl-getf data :timestamp) (float-time))
	  (meme--update-image meme-data
			      (elt (cl-getf data :files) (cl-getf data :index))
			      (cl-getf data :size)
			      data)
	  (setq meme--timer
		(run-at-time
		 at-time
		 nil
		 (lambda ()
		   (meme--animate meme-data data)))))
	(goto-char (point))))))

(defun meme--update-image (meme-data base64 size data)
  (let ((inhibit-read-only t)
	(image (meme--make-animated-image meme-data base64 size
					  nil data)))
    (goto-char (point-min))
    (forward-line 6)
    (delete-region (point) (point-max))
    (insert "\n")
    (insert-image (create-image image 'svg t :scale 1))
    (set-buffer-modified-p nil)))

(defun meme--make-animated-image (meme-data base64 size &optional width data)
  (let* ((width (or width meme-width))
	 (height (* (cdr size) (/ width (float (car size)))))
	 (svg (svg-create width height)))
    (meme--update-meme svg
		       (plist-get meme-data :height)
		       (plist-get meme-data :top)
		       (plist-get meme-data :bottom)
		       t)
    (when-let ((extra (plist-get data :extra-overlay)))
      (funcall extra svg width height))
    (with-temp-buffer
      (svg-print svg)
      (goto-char (point-min))
      (search-forward "/xlink\">")
      ;; Use this instead of `svg-embed' for the image, because it's
      ;; much faster.
      (insert "<image xlink:href=\"")
      (insert base64)
      (insert (format "\" height=\"%s\" width=\"%s\"></image> "
		      height
		      width))
      (buffer-string))))

(defun meme--save-animation (format file)
  (let* ((files-name (make-temp-file "anim-"))
	 (temp-files (list files-name))
	 (img-files nil)
	 (prefix (concat (file-name-nondirectory files-name) "-"))
	 (meme-data (car meme-animation))
	 (findex 0)
	 (data (cadr meme-animation)))
    (with-temp-buffer
      (cl-loop for index from (meme--value data :start t) upto
	       (1- (meme--value data :end t)) by (1+ (meme--value data :skip t))
	       do (push (meme--write-animated-image
		         prefix (cl-incf findex)
		         meme-data data index
		         meme-mp4-output-width)
		        img-files))
      (unless (equal (meme--value data :mode) "restart")
	(cl-loop for index from (- (meme--value data :end t) 2)
	         downto (1+ (meme--value data :start t))
	         by (1+ (meme--value data :skip t))
	         do (push (meme--write-animated-image
			   prefix (cl-incf findex)
			   meme-data data index
			   meme-mp4-output-width)
		          img-files)))
      (write-region (point-min) (point-max) files-name nil 'silent))
    (setq file (format "%s.%s" file format))
    (when (file-exists-p file)
      (delete-file file))
    (cond
     ((eq format 'mp4)
      (call-process "ffmpeg" files-name (get-buffer-create "*convert*") nil
		    "-r" (meme--value data :rate)
		    "-f" "image2"
		    "-s" "1920x1080"
		    "-i" (concat (temporary-file-directory) prefix "%04d.png")
		    "-vcodec" "libx264"
		    "-crf" "25"
		    "-vf" "pad=ceil(iw/2)*2:ceil(ih/2)*2"
		    "-pix_fmt" "yuv420p"
		    (expand-file-name file)))
     ((or (eq format 'gif) (eq format 'webp))
      (call-process "convert" nil (get-buffer-create "*convert*") nil
		    "-dispose" "none"
		    ;; Our delay is in frames per second, but
		    ;; "convert"s is in 100ths of a second.
		    "-delay"
		    (format "%d" (* (/ 1.0 (max (meme--value data :rate t) 1))
				    100))
		    (format "@%s" files-name)
		    "-coalesce"
		    "-loop" "0"
		    (expand-file-name file))))
    (setq img-files (nreverse img-files))
    (mapc #'delete-file (append (cdr img-files) temp-files))
    (message "%s created" file)
    ;; Return a cons of the anim file and the first image (to be used
    ;; as a poster).
    (cons file (car img-files))))

(defun meme--write-animated-image (prefix findex meme-data data index
					  width)
  (let ((file (format "%s%s%04d.png" (temporary-file-directory) prefix findex)))
    (insert (format "'%s'\n" file))
    (sleep-for 0.01)
    (if (and (zerop (length (meme--value (plist-get meme-data :top) :text)))
	     (zerop (length (meme--value (plist-get meme-data :bottom) :text)))
	     (null (plist-get data :extra-overlay)))
	(if meme-trim-gif
	    (call-process "convert" nil nil nil
			  "-crop" (apply #'format "%dx%d+%d+%d"
					 (cl-getf data :crop))
			  (elt (cl-getf data :file-names) index) file)
	  (call-process "convert" nil nil nil
			(elt (cl-getf data :file-names) index) file))
      (with-temp-buffer
	(insert (meme--make-animated-image
		 meme-data (elt (cl-getf data :files) index)
		 (cl-getf data :size)
		 width data))
	(call-process-region (point-min) (point-max) "convert"
			     nil nil nil "svg:-"
			     file)))
    file))

(defun meme--image-type ()
  (if (or (and (fboundp 'image-transforms-p)
	       (image-transforms-p))
	  (not (fboundp 'imagemagick-types)))
      nil
    'imagemagick))

(provide 'meme)

;;; meme.el ends here
