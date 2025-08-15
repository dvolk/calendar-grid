;; calendar-columns.el --- Display calendar files in columns -*- lexical-binding: t -*-

;;; Commentary:
;; A simple mode to display numbered text files (01.txt, 02.txt, etc.)
;; side by side in columns with color highlighting.

;;; Code:

(defgroup calendar-columns nil
  "Display calendar files in columns."
  :group 'applications)

(defcustom calendar-columns-count 4
  "Number of columns to display."
  :type 'integer
  :group 'calendar-columns)

(defcustom calendar-columns-width 20
  "Width of each column in characters."
  :type 'integer
  :group 'calendar-columns)

(defcustom calendar-columns-separator "   "
  "Separator between columns."
  :type 'string
  :group 'calendar-columns)

(defvar calendar-columns-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") 'calendar-columns-open-file)
    (define-key map (kbd "n") 'calendar-columns-next-file)
    (define-key map (kbd "p") 'calendar-columns-prev-file)
    (define-key map (kbd "q") 'quit-window)
    (define-key map (kbd "g") 'calendar-columns-refresh)
    (define-key map (kbd "+") 'calendar-columns-increase-columns)
    (define-key map (kbd "-") 'calendar-columns-decrease-columns)
    map)
  "Keymap for calendar-columns-mode.")

(defvar-local calendar-columns-directory nil
  "Directory containing the calendar files.")

(defvar-local calendar-columns-files nil
  "List of calendar files.")

(defvar-local calendar-columns-current-file 0
  "Index of currently selected file.")

(defvar-local calendar-columns-start-index 0
  "Index of first displayed file.")

(defface calendar-columns-month-face
  '((t (:foreground "cyan" :weight bold)))
  "Face for month headers."
  :group 'calendar-columns)

(defface calendar-columns-week-face
  '((t (:foreground "yellow")))
  "Face for week headers."
  :group 'calendar-columns)

(defface calendar-columns-holiday-face
  '((t (:foreground "green")))
  "Face for holidays and events."
  :group 'calendar-columns)

(defface calendar-columns-selected-face
  '((t (:background "gray30")))
  "Face for selected column."
  :group 'calendar-columns)

(define-derived-mode calendar-columns-mode special-mode "CalCols"
  "Major mode for viewing calendar files in columns.
\\{calendar-columns-mode-map}"
  (setq truncate-lines t)
  (setq buffer-read-only t)
  (setq cursor-type nil))

(defun calendar-columns-get-files (directory)
  "Get sorted list of numbered .txt files from DIRECTORY."
  (let ((files (directory-files directory t "^[0-9]+\\.txt$")))
    (sort files 'string<)))

(defun calendar-columns-read-file-lines (file)
  "Read FILE and return its lines as a list."
  (if (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (split-string (buffer-string) "\n" t))
    '()))

(defun calendar-columns-pad-line (line width)
  "Pad LINE to WIDTH characters."
  (let ((len (length line)))
    (if (< len width)
        (concat line (make-string (- width len) ?\s))
      (substring line 0 width))))

(defun calendar-columns-colorize-line (line)
  "Apply color to LINE based on content."
  (cond
   ((string-match "^[A-Z]+ -" line)
    (propertize line 'face 'calendar-columns-month-face))
   ((string-match "^WEEK [0-9]" line)
    (propertize line 'face 'calendar-columns-week-face))
   ((string-match "^\\." line)
    (propertize line 'face 'calendar-columns-holiday-face))
   (t line)))

(defun calendar-columns-display ()
  "Display the calendar files in columns."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (when calendar-columns-files
      (let* ((total-files (length calendar-columns-files))
             (end-index (min total-files
                           (+ calendar-columns-start-index calendar-columns-count)))
             (files-to-display (seq-subseq calendar-columns-files
                                          calendar-columns-start-index
                                          end-index))
             (file-contents (mapcar 'calendar-columns-read-file-lines files-to-display))
             (max-lines (apply 'max (mapcar 'length file-contents))))

        ;; top padding
        (insert "\n")
        ;; Display file contents
        (dotimes (line-num max-lines)
          (dotimes (file-num (length files-to-display))
            (let* ((file-index (+ calendar-columns-start-index file-num))
                   (lines (nth file-num file-contents))
                   (line (if (< line-num (length lines))
                            (nth line-num lines)
                          ""))
                   (colored-line (calendar-columns-colorize-line line))
                   (padded (calendar-columns-pad-line colored-line calendar-columns-width)))
              (when (= file-index calendar-columns-current-file)
                (add-face-text-property 0 (length padded) 'calendar-columns-selected-face t padded))
              (insert padded)
              (when (< file-num (1- (length files-to-display)))
                (insert calendar-columns-separator))))
          (insert "\n"))

        ;; Status line
        (insert "\n")
        (insert (format "File %d of %d | Press RET to edit, n/p to navigate, +/- to change columns, q to quit"
                       (1+ calendar-columns-current-file) total-files))))
    (goto-char (point-min))))

(defun calendar-columns-refresh ()
  "Refresh the display."
  (interactive)
  (setq calendar-columns-files (calendar-columns-get-files calendar-columns-directory))
  (calendar-columns-display))

(defun calendar-columns-next-file ()
  "Move to next file."
  (interactive)
  (when (< calendar-columns-current-file (1- (length calendar-columns-files)))
    (setq calendar-columns-current-file (1+ calendar-columns-current-file))
    (when (>= calendar-columns-current-file
             (+ calendar-columns-start-index calendar-columns-count))
      (setq calendar-columns-start-index (1+ calendar-columns-start-index)))
    (calendar-columns-display)))

(defun calendar-columns-prev-file ()
  "Move to previous file."
  (interactive)
  (when (> calendar-columns-current-file 0)
    (setq calendar-columns-current-file (1- calendar-columns-current-file))
    (when (< calendar-columns-current-file calendar-columns-start-index)
      (setq calendar-columns-start-index (1- calendar-columns-start-index)))
    (calendar-columns-display)))

(defun calendar-columns-open-file ()
  "Open the currently selected file for editing."
  (interactive)
  (when (and (>= calendar-columns-current-file 0)
             (< calendar-columns-current-file (length calendar-columns-files)))
    (find-file (nth calendar-columns-current-file calendar-columns-files))))

(defun calendar-columns-increase-columns ()
  "Increase the number of displayed columns."
  (interactive)
  (setq calendar-columns-count (1+ calendar-columns-count))
  (calendar-columns-display))

(defun calendar-columns-decrease-columns ()
  "Decrease the number of displayed columns."
  (interactive)
  (when (> calendar-columns-count 1)
    (setq calendar-columns-count (1- calendar-columns-count))
    (calendar-columns-display)))

;;;###autoload
(defun calendar-columns (directory)
  "Display calendar files from DIRECTORY in columns."
  (interactive "DDirectory: ")
  (let ((buffer (get-buffer-create "*Calendar Columns*")))
    (with-current-buffer buffer
      (calendar-columns-mode)
      (setq calendar-columns-directory directory)
      (setq calendar-columns-files (calendar-columns-get-files directory))
      (setq calendar-columns-current-file 0)
      (setq calendar-columns-start-index 0)
      (calendar-columns-display))
    (switch-to-buffer buffer)))

(provide 'calendar-columns)
;;; calendar-columns.el ends here
