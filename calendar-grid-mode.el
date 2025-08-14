;;; Commentary:
;; A mode for viewing multiple calendar text files in a grid layout
;; with syntax highlighting and easy navigation.

;;; Code:

(require 'cl-lib)

(defgroup calendar-grid nil
  "Calendar grid viewer."
  :group 'applications)

(defcustom calendar-grid-directory default-directory
  "Directory containing the calendar files."
  :type 'directory
  :group 'calendar-grid)

(defcustom calendar-grid-columns 4
  "Number of columns in the grid display."
  :type 'integer
  :group 'calendar-grid)

(defcustom calendar-grid-file-pattern "^[0-9]+\\.txt$"
  "Pattern to match calendar files."
  :type 'regexp
  :group 'calendar-grid)

(defcustom calendar-grid-max-lines 12
  "Maximum lines to display per file."
  :type 'integer
  :group 'calendar-grid)

(defvar calendar-grid-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") 'calendar-grid-open-file)
    (define-key map (kbd "o") 'calendar-grid-open-file)
    (define-key map (kbd "TAB") 'calendar-grid-next-file)
    (define-key map (kbd "<backtab>") 'calendar-grid-prev-file)
    (define-key map (kbd "n") 'calendar-grid-next-file)
    (define-key map (kbd "p") 'calendar-grid-prev-file)
    (define-key map (kbd "g") 'calendar-grid-refresh)
    (define-key map (kbd "q") 'quit-window)
    (define-key map (kbd "+") 'calendar-grid-increase-columns)
    (define-key map (kbd "-") 'calendar-grid-decrease-columns)
    (define-key map (kbd "h") 'calendar-grid-help)
    map)
  "Keymap for calendar-grid-mode.")

(defface calendar-grid-month-face
  '((t (:foreground "#61afef" :weight bold)))
  "Face for month names."
  :group 'calendar-grid)

(defface calendar-grid-weekday-face
  '((t (:foreground "#98c379" :weight bold)))
  "Face for weekday headers."
  :group 'calendar-grid)

(defface calendar-grid-week-face
  '((t (:foreground "#e06c75" :weight bold)))
  "Face for WEEK labels."
  :group 'calendar-grid)

(defface calendar-grid-number-face
  '((t (:foreground "#d19a66")))
  "Face for day numbers."
  :group 'calendar-grid)

(defface calendar-grid-note-face
  '((t (:foreground "#c678dd" :slant italic)))
  "Face for notes (lines starting with .)."
  :group 'calendar-grid)

(defface calendar-grid-filename-face
  '((t (:foreground "#56b6c2" :weight bold :underline t)))
  "Face for filenames."
  :group 'calendar-grid)

(defface calendar-grid-separator-face
  '((t (:foreground "#5c6370")))
  "Face for separators."
  :group 'calendar-grid)

(defvar calendar-grid-file-positions nil
  "Alist of (filename . (start . end)) positions.")

(define-derived-mode calendar-grid-mode special-mode "Calendar-Grid"
  "Major mode for viewing calendar files in a grid.
\\{calendar-grid-mode-map}"
  (setq buffer-read-only t)
  (setq truncate-lines t)
  (setq-local calendar-grid-file-positions nil))

(defun calendar-grid-get-files ()
  "Get list of calendar files from the directory."
  (let ((files (directory-files calendar-grid-directory t calendar-grid-file-pattern)))
    (sort files 'string<)))

(defun calendar-grid-read-file-content (file)
  "Read content from FILE, limiting to max lines."
  (with-temp-buffer
    (insert-file-contents file)
    (let ((lines (split-string (buffer-string) "\n")))
      (cl-subseq lines 0 (min (length lines) calendar-grid-max-lines)))))

(defun calendar-grid-fontify-line (line)
  "Apply font-lock to LINE."
  (cond
   ;; Month headers (e.g., "OCTOBER ------------")
   ((string-match "^\\([A-Z]+\\)\\s-*-+" line)
    (propertize line 'face 'calendar-grid-month-face))
   ;; Weekday headers
   ((string-match "^\\s-*\\(Mo\\|Tu\\|We\\|Th\\|Fr\\|Sa\\|Su\\)" line)
    (propertize line 'face 'calendar-grid-weekday-face))
   ;; Week headers
   ((string-match "^WEEK" line)
    (propertize line 'face 'calendar-grid-week-face))
   ;; Notes (lines starting with .)
   ((string-match "^\\." line)
    (propertize line 'face 'calendar-grid-note-face))
   ;; Lines with numbers (calendar days)
   ((string-match "[0-9]" line)
    (propertize line 'face 'calendar-grid-number-face))
   ;; Separator lines
   ((string-match "^-+" line)
    (propertize line 'face 'calendar-grid-separator-face))
   (t line)))

(defun calendar-grid-insert-file (file col-width)
  "Insert FILE content with COL-WIDTH."
  (let* ((filename (file-name-nondirectory file))
         (content (calendar-grid-read-file-content file))
         (start-pos (point)))

    ;; Insert filename header
    (insert (propertize (format "╔═ %s ═╗" filename)
                        'face 'calendar-grid-filename-face
                        'calendar-grid-file file))
    (insert "\n")

    ;; Insert file content
    (dolist (line content)
      (let* ((fontified-line (calendar-grid-fontify-line line))
             (padded-line (truncate-string-to-width
                          (concat "║ " fontified-line)
                          (- col-width 2) 0 ?\s)))
        (insert padded-line " ║")
        (put-text-property (line-beginning-position) (line-end-position)
                          'calendar-grid-file file)
        (insert "\n")))

    ;; Add bottom border
    (insert "╚" (make-string (- col-width 2) ?═) "╝")
    (put-text-property (line-beginning-position) (line-end-position)
                      'calendar-grid-file file)

    ;; Store file position
    (push (cons file (cons start-pos (point))) calendar-grid-file-positions)))

(defun calendar-grid-display ()
  "Display calendar files in a grid."
  (let* ((files (calendar-grid-get-files))
         (num-files (length files))
         (cols calendar-grid-columns)
         (col-width (max 25 (/ (window-width) cols)))  ; Minimum width of 25 for 20-char lines
         (rows (ceiling (/ (float num-files) cols))))

    (setq calendar-grid-file-positions nil)

    (dotimes (row rows)
      (let ((row-files (cl-subseq files
                                  (* row cols)
                                  (min (* (1+ row) cols) num-files)))
            (row-start (point)))

        ;; Process each file in the row
        (when row-files
          (let ((file-contents-list
                 (mapcar (lambda (f)
                          (cons f (calendar-grid-read-file-content f)))
                        row-files)))

            ;; Insert header row
            (dolist (file-data file-contents-list)
              (let* ((file (car file-data))
                     (filename (file-name-nondirectory file))
                     (header (propertize (format "╔═ %s ═╗" filename)
                                       'face 'calendar-grid-filename-face
                                       'calendar-grid-file file)))
                (insert (truncate-string-to-width header col-width 0 ?\s)))
              (when (not (eq file-data (car (last file-contents-list))))
                (insert " ")))
            (insert "\n")

            ;; Insert content rows
            (dotimes (line-num (+ calendar-grid-max-lines 1))
              (dolist (file-data file-contents-list)
                (let* ((file (car file-data))
                       (content (cdr file-data))
                       (line (if (< line-num (length content))
                                (nth line-num content)
                              ""))
                       (fontified-line (calendar-grid-fontify-line line))
                       (padded-line (truncate-string-to-width
                                   (concat "║ " fontified-line)
                                   (- col-width 2) 0 ?\s)))
                  (let ((start (point)))
                    (insert padded-line " ║")
                    (put-text-property start (point) 'calendar-grid-file file))
                  (when (not (eq file-data (car (last file-contents-list))))
                    (insert " "))))
              (insert "\n"))

            ;; Insert footer row
            (dolist (file-data file-contents-list)
              (let* ((file (car file-data))
                     (footer (concat "╚" (make-string (- col-width 2) ?═) "╝")))
                (let ((start (point)))
                  (insert (truncate-string-to-width footer col-width 0 ?\s))
                  (put-text-property start (point) 'calendar-grid-file file))
                (when (not (eq file-data (car (last file-contents-list))))
                  (insert " "))))
            (insert "\n\n")))))))

(defun calendar-grid-refresh ()
  "Refresh the calendar grid display."
  (interactive)
  (let ((inhibit-read-only t))
    (erase-buffer)
    (calendar-grid-display)
    (goto-char (point-min))))

(defun calendar-grid-open-file ()
  "Open the file at point."
  (interactive)
  (let ((file (get-text-property (point) 'calendar-grid-file)))
    (if file
        (find-file file)
      (message "No file at point"))))

(defun calendar-grid-next-file ()
  "Move to next file in the grid."
  (interactive)
  (let ((current-file (get-text-property (point) 'calendar-grid-file))
        (start (point)))
    (forward-char)
    (while (and (not (eobp))
                (equal (get-text-property (point) 'calendar-grid-file) current-file))
      (forward-char))
    (if (eobp)
        (progn
          (goto-char start)
          (message "Last file"))
      (when (not (get-text-property (point) 'calendar-grid-file))
        (forward-char)
        (while (and (not (eobp))
                    (not (get-text-property (point) 'calendar-grid-file)))
          (forward-char))))))

(defun calendar-grid-prev-file ()
  "Move to previous file in the grid."
  (interactive)
  (let ((current-file (get-text-property (point) 'calendar-grid-file)))
    (backward-char)
    (while (and (not (bobp))
                (or (equal (get-text-property (point) 'calendar-grid-file) current-file)
                    (not (get-text-property (point) 'calendar-grid-file))))
      (backward-char))
    (if (bobp)
        (message "First file")
      ;; Move to beginning of this file's region
      (while (and (not (bobp))
                  (equal (get-text-property (point) 'calendar-grid-file)
                        (get-text-property (1- (point)) 'calendar-grid-file)))
        (backward-char)))))

(defun calendar-grid-increase-columns ()
  "Increase number of columns."
  (interactive)
  (setq calendar-grid-columns (1+ calendar-grid-columns))
  (calendar-grid-refresh)
  (message "Columns: %d" calendar-grid-columns))

(defun calendar-grid-decrease-columns ()
  "Decrease number of columns."
  (interactive)
  (when (> calendar-grid-columns 1)
    (setq calendar-grid-columns (1- calendar-grid-columns))
    (calendar-grid-refresh)
    (message "Columns: %d" calendar-grid-columns)))

(defun calendar-grid-help ()
  "Show help for calendar-grid-mode."
  (interactive)
  (message "RET/o: open file | TAB/n: next | S-TAB/p: prev | +/-: columns | g: refresh | q: quit"))

;;;###autoload
(defun calendar-grid (&optional directory)
  "Open calendar grid view for DIRECTORY."
  (interactive "DCalendar directory: ")
  (when directory
    (setq calendar-grid-directory directory))
  (let ((buffer (get-buffer-create "*Calendar Grid*")))
    (with-current-buffer buffer
      (calendar-grid-mode)
      (calendar-grid-refresh))
    (switch-to-buffer buffer)))

(provide 'calendar-grid-mode)
;;; calendar-grid-mode.el ends here
