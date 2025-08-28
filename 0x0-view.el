;;; 0x0-view.el --- Viewer for 0x0.st URLs inside emacs with mode detection -*- lexical-binding: t; -*-

;; Copyright (C) 2025

;; Author: Laluxx
;; Version: 0.3.0
;; Package-Requires: ((emacs "24.4") (guess-a-mode "0.1.0"))
;; Keywords: convenience, network, files
;; URL: https://github.com/laluxx/0x0-view

;;; Commentary:

;; TODO Reuse Windows and Buffers
;; This package provides viewing of paste/file sharing URLs by:
;; 1. Intercepting `browse-url' calls for configured domains/patterns
;; 2. Fetching content using curl
;; 3. Detecting if content is text or binary (images, etc.)
;; 4. For text content: displaying in a popup buffer with major-mode detection
;; 5. For binary content: falling back to default browser behavior
;; 6. Smart buffer and window reuse - one buffer per unique URL
;;
;; USAGE:
;; Enable automatic URL interception: (0x0-view-mode 1)
;; Interactive command: M-x 0x0-view (grabs URL at point or asks for one)

;;; Code:

(require 'guess-a-mode)
(require 'url-util)
(require 'thingatpt)

(defgroup 0x0-view nil
  "Smart viewer for paste/file sharing URLs."
  :group 'convenience
  :prefix "0x0-view-")

(defcustom 0x0-view-curl-timeout 10
  "Timeout in seconds for curl requests."
  :type 'integer
  :group '0x0-view)

(defcustom 0x0-view-max-file-size (* 1024 1024)
  "Maximum file size in bytes to fetch (default 1MB)."
  :type 'integer
  :group '0x0-view)

(defcustom 0x0-view-max-window-height-ratio 0.5
  "Maximum height of popup window as ratio of frame height."
  :type 'float
  :group '0x0-view)

(defcustom 0x0-view-reuse-window t
  "Whether to reuse the same window for all pastes.
If nil, each paste opens in a new window."
  :type 'boolean
  :group '0x0-view)

(defcustom 0x0-view-fallback-on-failure t
  "Whether to fall back to browser when fetching fails."
  :type 'boolean
  :group '0x0-view)

(defcustom 0x0-view-url-patterns
  '("^https?://\\(?:0x0\\.st\\|ttm\\.sh\\|x0\\.at\\)/"
    "^https?://paste\\.rs/"
    "^https?://gist\\.github\\.com/.+/raw/"
    "^https?://gitlab\\.com/.*/-/snippets/.+/raw"
    "^https?://pastebin\\.com/raw/"
    "^https?://hastebin\\.com/raw/"
    "^https?://paste\\.gg/p/.+/files/.+/raw"
    "^https?://ix\\.io/"
    "^https?://dpaste\\.com/.+/raw"
    "^https?://rentry\\.co/.+/raw"
    "^https?://privatebin\\..*/"
    "^https?://bpa\\.st/"
    "^https?://termbin\\.com/")
  "List of regex patterns for URLs to intercept."
  :type '(repeat string)
  :group '0x0-view)

(defvar 0x0-view--buffer-registry (make-hash-table :test 'equal)
  "Hash table mapping URLs to their buffer names.")

(defun 0x0-view--url-match-p (url)
  "Check if URL matches any configured pattern."
  (and (string-match-p "^https?://" url)
       (cl-some (lambda (pattern)
                  (string-match-p pattern url))
                0x0-view-url-patterns)))

(defun 0x0-view--get-url-at-point ()
  "Get URL at point, return nil if no valid URL found."
  (let ((url (thing-at-point 'url t)))
    (when (and url (string-match-p "^https?://" url))
      url)))

(defun 0x0-view--get-content-type (url)
  "Get content type of URL using curl head request."
  (with-temp-buffer
    (when (zerop (call-process "curl" nil t nil
                              "--silent" "--head" "--max-time"
                              (number-to-string 0x0-view-curl-timeout)
                              "--user-agent" "0x0-view.el"
                              url))
      (goto-char (point-min))
      (when (re-search-forward "^content-type:[[:space:]]*\\([^;\r\n]+\\)" nil t)
        (downcase (match-string 1))))))

(defun 0x0-view--is-text-content-p (content-type)
  "Check if CONTENT-TYPE represents text content."
  (and content-type
       (or (string-match-p "^text/" content-type)
           (string-match-p "application/.*\\(json\\|xml\\|javascript\\|yaml\\|csv\\)" content-type)
           (string-match-p "application/x-\\(shellscript\\|perl\\|python\\|ruby\\)" content-type)
           ;; Many paste sites don't set proper content-type, assume text for unknown
           (string-match-p "application/octet-stream" content-type))))

(defun 0x0-view--fetch-content (url)
  "Fetch content from URL using curl.
Returns (SUCCESS . CONTENT) where SUCCESS is t/nil and CONTENT is the fetched text."
  (with-temp-buffer
    (let* ((exit-code (call-process "curl" nil t nil
                                   "--silent" "--location" "--max-time" 
                                   (number-to-string 0x0-view-curl-timeout)
                                   "--max-filesize" (number-to-string 0x0-view-max-file-size)
                                   "--user-agent" "0x0-view.el"
                                   "--fail"
                                   url))
           (content (buffer-string)))
      (cons (zerop exit-code) content))))

(defun 0x0-view--extract-identifier-from-url (url)
  "Extract a meaningful identifier from URL for buffer naming."
  (let ((parsed-url (url-generic-parse-url url)))
    (if (url-filename parsed-url)
        (let ((filename (file-name-nondirectory (url-filename parsed-url))))
          (if (string-empty-p filename)
              (url-host parsed-url)
            filename))
      (url-host parsed-url))))

(defun 0x0-view--get-buffer-name (url)
  "Get buffer name for URL, creating unique name if needed."
  (let ((identifier (0x0-view--extract-identifier-from-url url)))
    (format "*0x0: %s*" identifier)))

(defun 0x0-view--find-existing-buffer (url)
  "Find existing buffer for URL, return nil if not found."
  (gethash url 0x0-view--buffer-registry))

(defun 0x0-view--register-buffer (url buffer-name)
  "Register buffer name for URL."
  (puthash url buffer-name 0x0-view--buffer-registry))

(defun 0x0-view--calculate-window-height (content)
  "Calculate appropriate window height for CONTENT."
  (let* ((lines (with-temp-buffer
                  (insert content)
                  (count-lines (point-min) (point-max))))
         (frame-height (frame-height))
         (max-height (floor (* frame-height 0x0-view-max-window-height-ratio)))
         (min-height 5))
    (max min-height (min lines max-height))))

(defun 0x0-view--get-or-create-window (buffer-name)
  "Get existing window for buffer or create new one.
Returns (WINDOW . IS-NEW) where IS-NEW indicates if window was created."
  (let ((buffer (get-buffer buffer-name)))
    (if buffer
        ;; Buffer exists, check for existing window
        (let ((existing-window (get-buffer-window buffer)))
          (if existing-window
              ;; Window exists, switch to it
              (cons existing-window nil)
            ;; Buffer exists but no window, create window
            (let ((window (if 0x0-view-reuse-window
                              ;; Try to reuse any existing 0x0 window
                              (cl-find-if (lambda (w)
                                            (string-match-p "^\\*0x0:" 
                                                          (buffer-name (window-buffer w))))
                                        (window-list))
                            nil)))
              (if window
                  ;; Reuse existing 0x0 window
                  (progn
                    (select-window window)
                    (switch-to-buffer buffer)
                    (cons window nil))
                ;; Create new window
                (let ((new-window (split-window-below)))
                  (select-window new-window)
                  (switch-to-buffer buffer)
                  (cons new-window t))))))
      ;; Buffer doesn't exist, create both buffer and window
      (let ((new-buffer (get-buffer-create buffer-name))
            (window (if 0x0-view-reuse-window
                        ;; Try to reuse any existing 0x0 window
                        (cl-find-if (lambda (w)
                                      (string-match-p "^\\*0x0:" 
                                                    (buffer-name (window-buffer w))))
                                  (window-list))
                      nil)))
        (if window
            ;; Reuse existing 0x0 window
            (progn
              (select-window window)
              (switch-to-buffer new-buffer)
              (cons window nil))
          ;; Create new window
          (let ((new-window (split-window-below)))
            (select-window new-window)
            (switch-to-buffer new-buffer)
            (cons new-window t)))))))

(defun 0x0-view--display-content (url content)
  "Display CONTENT from URL in buffer with smart window management."
  (let* ((buffer-name (0x0-view--get-buffer-name url))
         (existing-buffer (0x0-view--find-existing-buffer url))
         (final-buffer-name (or existing-buffer buffer-name))
         (window-info (0x0-view--get-or-create-window final-buffer-name))
         (window (car window-info))
         (is-new-window (cdr window-info)))
    
    ;; Register buffer for this URL
    (0x0-view--register-buffer url final-buffer-name)
    
    (with-current-buffer (window-buffer window)
      ;; Only update content if this is a new fetch or buffer is empty
      (when (or (zerop (buffer-size))
                (not existing-buffer))
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert content)
          (goto-char (point-min))
          
          ;; Apply intelligent mode detection
          (condition-case err
              (guess-a-mode)
            (error (message "Mode detection failed: %s" err)))
          
          ;; Make buffer read-only
          (setq buffer-read-only t)
          
          ;; Add header line with URL info
          (setq header-line-format
                (format "URL: %s | Mode: %s | Size: %d bytes"
                        url major-mode (buffer-size)))))
      
      ;; Resize window to fit content (only for new windows or when reusing)
      (when (or is-new-window 0x0-view-reuse-window)
        (let ((height (0x0-view--calculate-window-height content)))
          (window-resize window (- height (window-height window)))))
      
      (current-buffer))))

(defun 0x0-view--browse-url-advice (original-fun url &rest args)
  "Advice function to intercept configured URLs and display them intelligently."
  (if (0x0-view--url-match-p url)
      (let* ((content-type (0x0-view--get-content-type url))
             (is-text (0x0-view--is-text-content-p content-type)))
        
        (if is-text
            ;; Handle text content
            (let ((fetch-result (0x0-view--fetch-content url)))
              (if (car fetch-result)
                  (progn
                    (message "Displaying content from: %s" url)
                    (0x0-view--display-content url (cdr fetch-result)))
                (if 0x0-view-fallback-on-failure
                    (progn
                      (message "Failed to fetch content, opening in browser: %s" url)
                      (apply original-fun url args))
                  (user-error "Failed to fetch content from %s" url))))
          
          ;; Handle binary content - fall back to browser
          (progn
            (message "Binary content detected, opening in browser: %s" url)
            (apply original-fun url args))))
    
    ;; Not a matching URL, use original function
    (apply original-fun url args)))

(defun 0x0-view--setup-advice ()
  "Setup browse-url advice."
  (advice-add 'browse-url :around #'0x0-view--browse-url-advice))

(defun 0x0-view--remove-advice ()
  "Remove browse-url advice."
  (advice-remove 'browse-url #'0x0-view--browse-url-advice))

;;;###autoload
(defun 0x0-view (url)
  "View URL content with intelligent mode detection.
If URL is not provided, tries to get URL at point or prompts for one."
  (interactive 
   (list (or (0x0-view--get-url-at-point)
             (read-string "URL: "))))
  
  (unless url
    (user-error "No URL provided"))
  
  (unless (0x0-view--url-match-p url)
    (user-error "URL doesn't match any configured patterns: %s" url))
  
  (let* ((content-type (0x0-view--get-content-type url))
         (is-text (0x0-view--is-text-content-p content-type)))
    
    (if is-text
        (let ((fetch-result (0x0-view--fetch-content url)))
          (if (car fetch-result)
              (progn
                (message "Displaying content from: %s" url)
                (0x0-view--display-content url (cdr fetch-result)))
            (user-error "Failed to fetch content from %s" url)))
      (user-error "URL contains binary content, not text: %s" url))))

;;;###autoload
(defun 0x0-view-close ()
  "Close all 0x0 viewer windows and buffers."
  (interactive)
  (let ((closed-count 0))
    ;; Close all 0x0 buffers and their windows
    (dolist (buffer (buffer-list))
      (when (string-match-p "^\\*0x0:" (buffer-name buffer))
        (let ((window (get-buffer-window buffer)))
          (when window
            (delete-window window)))
        (kill-buffer buffer)
        (setq closed-count (1+ closed-count))))
    ;; Clear the registry
    (clrhash 0x0-view--buffer-registry)
    (message "Closed %d 0x0 viewer buffer%s" closed-count (if (= closed-count 1) "" "s"))))

;;;###autoload
(defun 0x0-view-close-current ()
  "Close the current 0x0 viewer buffer and window."
  (interactive)
  (when (string-match-p "^\\*0x0:" (buffer-name))
    (let ((buffer (current-buffer))
          (window (selected-window)))
      ;; Remove from registry
      (maphash (lambda (url buf-name)
                 (when (string= buf-name (buffer-name buffer))
                   (remhash url 0x0-view--buffer-registry)))
               0x0-view--buffer-registry)
      ;; Close window and buffer
      (delete-window window)
      (kill-buffer buffer)
      (message "Closed 0x0 viewer buffer"))))

;; Keybindings - must be defined before the minor mode
(defvar 0x0-view-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c 0 v") #'0x0-view)
    (define-key map (kbd "C-c 0 c") #'0x0-view-close)
    (define-key map (kbd "C-c 0 q") #'0x0-view-close-current)
    map)
  "Keymap for 0x0-view-mode.")

;;;###autoload
(define-minor-mode 0x0-view-mode
  "Toggle smart viewing of configured URLs.
When enabled, matching URLs will be fetched and displayed in Emacs
with intelligent mode detection instead of opening in browser."
  :global t
  :lighter " 0x0"
  :keymap 0x0-view-mode-map
  :group '0x0-view
  (if 0x0-view-mode
      (progn
        (0x0-view--setup-advice)
        (message "0x0 view mode enabled (%d patterns configured)"
                 (length 0x0-view-url-patterns)))
    (progn
      (0x0-view--remove-advice)
      (message "0x0 view mode disabled"))))

(provide '0x0-view)

;;; 0x0-view.el ends here
