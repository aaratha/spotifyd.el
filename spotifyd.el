;;; spotifyd.el --- Simple spotifyd wrapper -*- lexical-binding: t; -*-

;; Author: Aseem Ratha <aseemratha@gmail.com>
;; Version: 0.1
;; Package-Requires: ((emacs "31"))
;; Keywords: convenience, tools
;; URL: https://github.com/aaratha/spotifyd.el

;;; Commentary:

;; A short explanation of what the package does and how to use it.

;;; Code:

(require 'json)
(require 'cl-lib)
(require 'subr-x)
(require 'url)
(require 'url-parse)

(defgroup spotifyd nil
  "Simple Spotifyd integration."
  :group 'applications)

(defcustom spotifyd-binary-paths
  '("~/.local/bin/spotifyd"
    "~/.emacs.d/bin/spotifyd"
    "/usr/local/bin/spotifyd"
    "/usr/bin/spotifyd"
    "/opt/homebrew/bin/spotifyd" ;; Homebrew on Apple Silicon
    "/usr/local/opt/spotifyd/bin/spotifyd") ;; Homebrew on Intel mac
  "Possible locations for the spotifyd binary."
  :type '(repeat string)
  :group 'spotifyd)

(defcustom spotifyd-client-id ""
  "Spotify Web API client ID for PKCE auth."
  :type 'string
  :group 'spotifyd)

(defcustom spotifyd-redirect-uri "http://127.0.0.1:8888/callback"
  "Redirect URI registered with your Spotify app."
  :type 'string
  :group 'spotifyd)

(defcustom spotifyd-token-file
  (expand-file-name "spotifyd-token.json" user-emacs-directory)
  "File used to persist Spotify Web API tokens."
  :type 'file
  :group 'spotifyd)

(defcustom spotifyd-liked-tracks-limit 20
  "Number of liked tracks to display."
  :type 'integer
  :group 'spotifyd)

(defcustom spotifyd-preferred-device-id nil
  "Preferred Spotify device id to target for playback."
  :type '(choice (const :tag "None" nil) string)
  :group 'spotifyd)

(defun spotifyd--find-binary ()
  "Return the path to spotifyd, or nil if not found."
  (or (executable-find "spotifyd") ; check PATH first
      (seq-find #'file-exists-p spotifyd-binary-paths)))

(defvar spotifyd--process nil
  "Spotifyd process handle.")

(defvar spotifyd--access-token nil
  "Spotify Web API access token.")

(defvar spotifyd--refresh-token nil
  "Spotify Web API refresh token.")

(defvar spotifyd--token-expires-at nil
  "Time when the current access token expires.")

(defvar spotifyd--last-status nil
  "HTTP status code for the last Web API request.")

(defvar spotifyd--last-error nil
  "Error message for the last Web API request, when available.")

(defvar spotifyd--liked-cache nil
  "List of liked track URIs from the last selection.")

(defvar spotifyd--liked-index nil
  "Index of the currently selected liked track in `spotifyd--liked-cache'.")

(defvar spotifyd--pkce-verifier nil
  "PKCE code verifier for the current auth flow.")

(defvar spotifyd--auth-code nil
  "Authorization code returned from the local callback server.")

(defvar spotifyd--auth-server nil
  "Local callback server process for Spotify auth.")

(defconst spotifyd--auth-scope
  "user-library-read user-modify-playback-state user-read-playback-state"
  "Scopes requested for Web API access.")

(defun spotifyd--url-encode (s)
  "Percent-encode S for use in URLs."
  (url-hexify-string (encode-coding-string s 'utf-8)))

(defun spotifyd--random-url-safe (len)
  "Return a URL-safe random string of LEN characters."
  (let ((alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789-._~")
        (out (make-string len ?a))
        (i 0))
    (while (< i len)
      (setf (aref out i) (aref alphabet (random (length alphabet))))
      (setq i (1+ i)))
    out))

(defun spotifyd--sha256-base64url (s)
  "Return base64url(SHA256(S)) without padding."
  (let* ((raw (secure-hash 'sha256 s nil nil t))
         (b64 (base64-encode-string raw t)))
    (replace-regexp-in-string
     "=" ""
     (replace-regexp-in-string "\\+" "-" (replace-regexp-in-string "/" "_" b64)))))

(defun spotifyd--save-token ()
  "Persist tokens to `spotifyd-token-file'."
  (let ((data `((access_token . ,spotifyd--access-token)
                (refresh_token . ,spotifyd--refresh-token)
                (expires_at . ,spotifyd--token-expires-at))))
    (with-temp-buffer
      (insert (json-encode data))
      (write-region (point-min) (point-max) spotifyd-token-file nil 'silent))))

(defun spotifyd--load-token ()
  "Load tokens from `spotifyd-token-file' if present."
  (when (file-exists-p spotifyd-token-file)
    (with-temp-buffer
      (insert-file-contents spotifyd-token-file)
      (let* ((json-object-type 'alist)
             (data (json-read)))
        (setq spotifyd--access-token (alist-get 'access_token data))
        (setq spotifyd--refresh-token (alist-get 'refresh_token data))
        (setq spotifyd--token-expires-at (alist-get 'expires_at data))))))

(defun spotifyd--token-valid-p ()
  "Return non-nil if the access token exists and is not expired."
  (and spotifyd--access-token
       spotifyd--token-expires-at
       (> spotifyd--token-expires-at (float-time))))

(defun spotifyd--ensure-client-id ()
  "Ensure `spotifyd-client-id' is configured."
  (when (or (not spotifyd-client-id) (string-empty-p spotifyd-client-id))
    (user-error "Set spotifyd-client-id via customize or init file")))

(defun spotifyd--request (method url &optional data)
  "Perform a Web API request with METHOD to URL, optionally with DATA.
Return parsed JSON as an alist."
  (spotifyd--ensure-client-id)
  (when (or (not spotifyd--access-token) (not spotifyd--token-expires-at))
    (spotifyd--load-token))
  (unless (spotifyd--token-valid-p)
    (spotifyd-refresh-token))
  (let* ((payload (when data (encode-coding-string (json-encode data) 'utf-8)))
         (needs-empty-body (and (not payload) (member method '("PUT" "POST"))))
         (url-request-method method)
         (url-request-extra-headers
          `(("Authorization" . ,(concat "Bearer " spotifyd--access-token))
            ("Content-Type" . "application/json")
            ,@(when needs-empty-body '(("Content-Length" . "0")))))
         (url-request-data (or payload (and needs-empty-body ""))))
    (with-current-buffer (url-retrieve-synchronously url t t 10)
      (goto-char (point-min))
      (setq spotifyd--last-status nil)
      (setq spotifyd--last-error nil)
      (when (looking-at "HTTP/1\\.[01] \\([0-9]+\\)")
        (setq spotifyd--last-status (string-to-number (match-string 1))))
      (re-search-forward "^$" nil 'move)
      (let ((json-object-type 'alist)
            (json-array-type 'list)
            (json-false nil))
        (condition-case nil
            (let ((parsed (json-parse-buffer :object-type 'alist
                                             :array-type 'list
                                             :null-object nil
                                             :false-object nil)))
              (when (and (>= (or spotifyd--last-status 0) 400)
                         (alist-get 'error parsed))
                (let ((err (alist-get 'error parsed)))
                  (setq spotifyd--last-error (alist-get 'message err))))
              parsed)
          (error nil))))))

(defun spotifyd--report-status (action)
  "Report the last request status for ACTION in the minibuffer."
  (cond
   ((and spotifyd--last-status (>= spotifyd--last-status 200) (< spotifyd--last-status 300))
    (message "spotifyd: %s OK (%s)" action spotifyd--last-status))
   (spotifyd--last-status
    (message "spotifyd: %s failed (%s)%s"
             action
             spotifyd--last-status
             (if spotifyd--last-error (format " - %s" spotifyd--last-error) "")))
   (t
    (message "spotifyd: %s failed (no response)" action))))

(defun spotifyd-authenticate ()
  "Authenticate with Spotify using PKCE and store tokens.
Uses a local callback server based on `spotifyd-redirect-uri'."
  (interactive)
  (spotifyd--ensure-client-id)
  (setq spotifyd--pkce-verifier (spotifyd--random-url-safe 64))
  (let* ((challenge (spotifyd--sha256-base64url spotifyd--pkce-verifier))
         (auth-url (concat "https://accounts.spotify.com/authorize"
                           "?client_id=" (spotifyd--url-encode spotifyd-client-id)
                           "&response_type=code"
                           "&redirect_uri=" (spotifyd--url-encode spotifyd-redirect-uri)
                           "&scope=" (spotifyd--url-encode spotifyd--auth-scope)
                           "&code_challenge_method=S256"
                           "&code_challenge=" (spotifyd--url-encode challenge))))
    (spotifyd--start-auth-server)
    (browse-url auth-url)
    (let ((code (spotifyd--wait-for-auth-code 180)))
      (unless code
        (user-error "Timed out waiting for auth callback"))
      (spotifyd--exchange-code code))))

(defun spotifyd--start-auth-server ()
  "Start a local HTTP server for the auth callback."
  (let* ((u (url-generic-parse-url spotifyd-redirect-uri))
         (host (url-host u))
         (port (or (and (fboundp 'url-port) (url-port u))
                   (and (fboundp 'url-portspec) (url-portspec u))
                   80)))
    (unless host
      (user-error "spotifyd-redirect-uri must include a host"))
    (unless (member host '("127.0.0.1" "localhost"))
      (user-error "spotifyd-redirect-uri must use localhost or 127.0.0.1"))
    (when (process-live-p spotifyd--auth-server)
      (delete-process spotifyd--auth-server))
    (setq spotifyd--auth-code nil)
    (setq spotifyd--auth-server
          (make-network-process
           :name "spotifyd-auth-server"
           :buffer "*spotifyd-auth-server*"
           :family 'ipv4
           :host host
           :service port
           :server t
           :noquery t
           :filter #'spotifyd--auth-filter))))

(defun spotifyd--wait-for-auth-code (timeout)
  "Wait for the auth code for up to TIMEOUT seconds."
  (let ((start (float-time)))
    (while (and (not spotifyd--auth-code)
                (< (- (float-time) start) timeout))
      (accept-process-output nil 1))
    (when (process-live-p spotifyd--auth-server)
      (delete-process spotifyd--auth-server))
    spotifyd--auth-code))

(defun spotifyd--auth-filter (proc string)
  "Handle auth callback HTTP request for PROC with STRING."
  (when (string-match "\\`GET \\([^ ]+\\) " string)
    (let* ((target (match-string 1 string))
           (parts (split-string target "\\?"))
           (query (cadr parts))
           (params (when query (url-parse-query-string query)))
           (code (cadr (assoc "code" params)))
           (error-desc (cadr (assoc "error" params))))
      (cond
       (code
        (setq spotifyd--auth-code code)
        (process-send-string proc (spotifyd--http-response "Authentication complete. You can close this tab."))
        (delete-process proc))
       (error-desc
        (process-send-string proc (spotifyd--http-response (format "Authentication error: %s" error-desc)))
        (delete-process proc))))))

(defun spotifyd--http-response (body)
  "Return a simple HTTP response with BODY."
  (concat "HTTP/1.1 200 OK\r\n"
          "Content-Type: text/html\r\n"
          "Connection: close\r\n\r\n"
          "<html><body><p>" body "</p></body></html>"))

(defun spotifyd--exchange-code (code)
  "Exchange auth CODE for tokens."
  (let* ((url-request-method "POST")
         (url-request-extra-headers
          '(("Content-Type" . "application/x-www-form-urlencoded")))
         (url-request-data
          (concat "client_id=" (spotifyd--url-encode spotifyd-client-id)
                  "&grant_type=authorization_code"
                  "&code=" (spotifyd--url-encode code)
                  "&redirect_uri=" (spotifyd--url-encode spotifyd-redirect-uri)
                  "&code_verifier=" (spotifyd--url-encode spotifyd--pkce-verifier))))
    (with-current-buffer
        (url-retrieve-synchronously "https://accounts.spotify.com/api/token" t t 10)
      (goto-char (point-min))
      (re-search-forward "^$" nil 'move)
      (let* ((json-object-type 'alist)
             (data (json-parse-buffer :object-type 'alist))
             (expires-in (alist-get 'expires_in data)))
        (setq spotifyd--access-token (alist-get 'access_token data))
        (setq spotifyd--refresh-token (alist-get 'refresh_token data))
        (setq spotifyd--token-expires-at (+ (float-time) expires-in))
        (spotifyd--save-token)
        (message "spotifyd: authenticated.")))))

(defun spotifyd-refresh-token ()
  "Refresh the access token using the stored refresh token."
  (interactive)
  (spotifyd--load-token)
  (spotifyd--ensure-client-id)
  (unless spotifyd--refresh-token
    (user-error "No refresh token found; run spotifyd-authenticate"))
  (let* ((url-request-method "POST")
         (url-request-extra-headers
          '(("Content-Type" . "application/x-www-form-urlencoded")))
         (url-request-data
          (concat "client_id=" (spotifyd--url-encode spotifyd-client-id)
                  "&grant_type=refresh_token"
                  "&refresh_token=" (spotifyd--url-encode spotifyd--refresh-token))))
    (with-current-buffer
        (url-retrieve-synchronously "https://accounts.spotify.com/api/token" t t 10)
      (goto-char (point-min))
      (re-search-forward "^$" nil 'move)
      (let* ((json-object-type 'alist)
             (data (json-parse-buffer :object-type 'alist))
             (expires-in (alist-get 'expires_in data)))
        (setq spotifyd--access-token (alist-get 'access_token data))
        (setq spotifyd--token-expires-at (+ (float-time) expires-in))
        (spotifyd--save-token)
        (message "spotifyd: token refreshed.")))))

(defun spotifyd-play ()
  "Resume playback on the active Spotify Connect device."
  (interactive)
  (spotifyd--request "PUT" (spotifyd--maybe-device-url
                            "https://api.spotify.com/v1/me/player/play"))
  (spotifyd--report-status "play"))

(defun spotifyd-pause ()
  "Pause playback on the active Spotify Connect device."
  (interactive)
  (spotifyd--request "PUT" (spotifyd--maybe-device-url
                            "https://api.spotify.com/v1/me/player/pause"))
  (spotifyd--report-status "pause"))

(defun spotifyd-next ()
  "Skip to next track."
  (interactive)
  (spotifyd--request "POST" (spotifyd--maybe-device-url
                             "https://api.spotify.com/v1/me/player/next"))
  (spotifyd--report-status "next")
  (spotifyd--queue-next-liked 1))

(defun spotifyd-previous ()
  "Skip to previous track."
  (interactive)
  (spotifyd--request "POST" (spotifyd--maybe-device-url
                             "https://api.spotify.com/v1/me/player/previous"))
  (spotifyd--report-status "previous")
  (spotifyd--queue-next-liked -1))

(defun spotifyd-play-pause ()
  "Toggle between play and pause based on current player state."
  (interactive)
  (let* ((state (spotifyd--request "GET" "https://api.spotify.com/v1/me/player"))
         (is-playing (and state (alist-get 'is_playing state))))
    (if (null state)
        (message "spotifyd: no active player")
      (if is-playing
          (spotifyd-pause)
        (spotifyd-play)))))

(defun spotifyd-quit ()
  "Stop playback and kill spotifyd."
  (interactive)
  (ignore-errors (spotifyd-pause))
  (spotifyd-kill))

(defun spotifyd-devices ()
  "Select and transfer to an available Spotify Connect device.
With prefix arg, start playback immediately."
  (interactive)
  (let* ((data (spotifyd--request "GET" "https://api.spotify.com/v1/me/player/devices"))
         (devices (alist-get 'devices data))
         (choices (mapcar (lambda (dev)
                            (let ((name (alist-get 'name dev))
                                  (type (alist-get 'type dev))
                                  (id (alist-get 'id dev))
                                  (active (alist-get 'is_active dev)))
                              (cons (format "%s%s (%s)"
                                            (if active "* " "  ")
                                            name type)
                                    id)))
                          devices))
         (selection (completing-read "Device: " (mapcar #'car choices) nil t))
         (device-id (cdr (assoc selection choices))))
    (unless device-id
      (user-error "No device selected"))
    (spotifyd--request "PUT" "https://api.spotify.com/v1/me/player"
                       `((device_ids . [,device-id])
                         (play . ,(and current-prefix-arg t))))
    (setq spotifyd-preferred-device-id device-id)
    (spotifyd--report-status "transfer")
    (message "spotifyd: transferred playback.")))

(defun spotifyd--maybe-device-url (url)
  "Append preferred device id to URL if configured."
  (if (not spotifyd-preferred-device-id)
      url
    (concat url
            (if (string-match-p "\\?" url) "&" "?")
            "device_id=" (spotifyd--url-encode spotifyd-preferred-device-id))))

(defun spotifyd--queue-uri (uri)
  "Queue URI on the preferred device if configured."
  (spotifyd--request "POST"
                     (spotifyd--maybe-device-url
                      (concat "https://api.spotify.com/v1/me/player/queue?uri="
                              (spotifyd--url-encode uri)))))

(defun spotifyd--queue-next-liked (delta)
  "Advance the liked index by DELTA and queue the next liked song."
  (when (and spotifyd--liked-cache spotifyd--liked-index)
    (let* ((new-index (max 0 (min (1- (length spotifyd--liked-cache))
                                  (+ spotifyd--liked-index delta))))
           (queue-index (1+ new-index)))
      (setq spotifyd--liked-index new-index)
      (when (< queue-index (length spotifyd--liked-cache))
        (spotifyd--queue-uri (nth queue-index spotifyd--liked-cache))
        (message "spotifyd: queued next liked song")))))

(defun spotifyd-liked-songs ()
  "Select and play a liked song from the first page of results."
  (interactive)
  (let* ((limit (number-to-string spotifyd-liked-tracks-limit))
         (data (spotifyd--request
                "GET"
                (concat "https://api.spotify.com/v1/me/tracks?limit=" limit)))
         (items (alist-get 'items data))
         (choices (mapcar (lambda (item)
                            (let* ((track (alist-get 'track item))
                                   (name (alist-get 'name track))
                                   (artists (mapcar (lambda (a) (alist-get 'name a))
                                                    (alist-get 'artists track)))
                                   (uri (alist-get 'uri track)))
                              (cons (format "%s — %s" (string-join artists ", ") name)
                                    uri)))
                          items))
         (selection (completing-read "Liked track: " (mapcar #'car choices) nil t))
         (selected-index (cl-position selection choices :key #'car :test #'string=))
         (uri (cdr (assoc selection choices)))
         (uris (mapcar #'cdr choices)))
    (unless uri
      (user-error "No track selected"))
    (spotifyd--request "PUT" (spotifyd--maybe-device-url
                              "https://api.spotify.com/v1/me/player/play")
                       `((uris . [,uri])))
    (spotifyd--report-status "play selection")
    (setq spotifyd--liked-cache uris)
    (setq spotifyd--liked-index selected-index)
    (when selected-index
      (let ((queued 0))
        (dolist (pair (nthcdr (1+ selected-index) choices))
          (spotifyd--queue-uri (cdr pair))
          (setq queued (1+ queued)))
        (when (> queued 0)
          (message "spotifyd: queued %d liked tracks" queued))))))

(defun spotifyd-start ()
  "Start spotifyd, prompting the user if it is not installed."
  (interactive)
  (let ((binary (spotifyd--find-binary)))
    (if (not binary)
        (when (y-or-n-p "spotifyd not found. Install it via Homebrew or your package manager? ")
          (message "Please install spotifyd manually."))
      (unless (process-live-p spotifyd--process)
        (setq spotifyd--process
              (start-process "spotifyd" "*spotifyd*" binary))
        (message "spotifyd started.")))))

(defun spotifyd-stop ()
  "Stop spotifyd."
  (interactive)
  (when (process-live-p spotifyd--process)
    (kill-process spotifyd--process)
    (setq spotifyd--process nil)
    (message "spotifyd stopped.")))


(defun spotifyd-kill ()
  "Kill the spotifyd daemon."
  (interactive)
  (call-process "pkill" nil nil nil "spotifyd"))


(defun spotifyd-restart ()
  "Restart spotifyd."
  (interactive)
  (spotifyd-stop)
  (spotifyd-start))


(provide 'spotifyd)
;;; spotifyd.el ends here
