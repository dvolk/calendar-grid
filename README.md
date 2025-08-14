## Config

;; Load the calendar grid mode
(load-file "~/path/to/calendar-grid-mode.el")

;; Optional: Set default directory for your calendar files
(setq calendar-grid-directory "~/path/to/your/calendar/files/")

;; Optional: Customize the number of columns (default is 3)
(setq calendar-grid-columns 4)

;; Optional: Create a global keybinding to launch it
(global-set-key (kbd "C-c c g") 'calendar-grid)
