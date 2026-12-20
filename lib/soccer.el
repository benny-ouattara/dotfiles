;;; soccer.el --- Manage upcoming soccer fixtures -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2023 Ben O
;;
;; Author: Ben
;; Created: February 18, 2023
;; Version: 0.1.0
;; Keywords: soccer, football, fixtures
;; Homepage: https://github.com/benny-ouattara/dotfiles
;; Package-Requires: ((emacs "27.1") (dash "2.19") (s "1.12") (f "0.20"))
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;; Follow leagues and teams and list their upcoming fixtures, using the
;; API-Football v3 API through RapidAPI.
;;
;; The API key is read with auth-source: an entry whose host is the value of
;; `soccer-api-key' ("api.football.com" by default).
;;
;; Followed leagues and teams are kept in one list that outlives the season.
;; League and team listings are cached per season, since they change from one
;; season to the next.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'dash)
(require 's)
(require 'f)
(require 'json)
(require 'auth-source)
(require 'url)
(require 'url-http)

(defvar url-http-end-of-headers)
(defvar url-http-response-status)
(defvar doom-cache-dir)

;;;; Options

(defvar soccer-base-url "https://api-football-v1.p.rapidapi.com"
  "Base football API that provides past and realtime soccer data.")

(defvar soccer-season nil
  "Season to explore, as the year it starts in.
nil means the current season (August to July), worked out on each use so
that a long-running Emacs follows the change of season.")

(defvar soccer-tz "America/New_York"
  "Timezone for fixture dates and times.")

(defvar soccer-debug nil
  "Turn debugging on and off.")

(defvar soccer-request-timeout 20
  "Seconds to wait for the API before giving up.
Requests are synchronous, so this is how long Emacs can be blocked.")

(defvar soccer-fixtures-limit 25
  "Max number of upcoming fixtures to fetch.")

(defvar soccer-api-key "api.football.com"
  "Host of the auth-source entry that holds the API secret key.")

(defvar soccer-local-store-root
  (expand-file-name "soccer/" (if (boundp 'doom-cache-dir)
                                  doom-cache-dir
                                (locate-user-emacs-file "cache/")))
  "Directory holding the followed lists and the per-season caches.")

(defvar soccer-league-name-delimiter " - "
  "Delimiter between league name and league country.")

(defvar soccer-league-download-message
  "No leagues found locally, downloading will take a while. Would you like to proceed?"
  "Prompt to get user consent for download.")

;;;; Buffers

(defvar soccer-log-buffer "*soccer-log-buffer*"
  "Log buffer name.")

(defvar soccer-api-call-buffer "*api-call*"
  "API call log buffer name.")

(defvar soccer-api-log-template (concat (make-string 20 ?=)
                                        "API CALL: %s"
                                        (make-string 20 ?=))
  "API calls header template.")

(defvar soccer-leagues-buffer "*Soccer Leagues*"
  "Leagues buffer name.")

(defvar soccer-teams-buffer "*Soccer Teams*"
  "Teams buffer name.")

(defvar soccer-fixtures-buffer "*Soccer Fixtures*"
  "Fixtures buffer name.")

(defvar soccer-league-fixtures-buffer "*Soccer League Fixtures*"
  "League fixtures buffer name.")

(defvar soccer-favorite-fixtures-buffer "*Soccer Favorites*"
  "Favorite fixtures buffer name.")

;;;; Models

(cl-defstruct (soccer-team (:constructor soccer-team--create))
  "Represent a soccer team."
  id name code country founded logo)

(cl-defstruct (soccer-fixture (:constructor soccer-fixture--create))
  "Represent a soccer fixture."
  timestamp venue status league round home away home-goals away-goals)

(cl-defstruct (soccer-league (:constructor soccer-league--create))
  "Represent a soccer league."
  id name type logo country)

;;;; Season and paths

(defun soccer--season ()
  "Return the season to use: `soccer-season', or the current one."
  (or soccer-season
      (let ((now (decode-time)))
        (if (>= (decoded-time-month now) 8)
            (decoded-time-year now)
          (1- (decoded-time-year now))))))

(defun soccer--season-dir ()
  "Directory of the current season's cache."
  (expand-file-name (format "%d/" (soccer--season)) soccer-local-store-root))

(defun soccer--leagues-dir ()
  "Directory of the current season's league cache."
  (expand-file-name "leagues/" (soccer--season-dir)))

(defun soccer--teams-dir ()
  "Directory of the current season's team cache."
  (expand-file-name "teams/" (soccer--season-dir)))

(defun soccer--all-leagues-path ()
  "File where all leagues of the current season are stored."
  (expand-file-name "all.data" (soccer--leagues-dir)))

(defun soccer-league-filename (league-id)
  "File where the league LEAGUE-ID is stored."
  (expand-file-name (format "%d.data" league-id) (soccer--leagues-dir)))

(defun soccer-local-store-teams-all-path (league-id)
  "File where all teams of LEAGUE-ID are stored."
  (expand-file-name (format "%d-all.data" league-id) (soccer--teams-dir)))

(defun soccer-team-filename (team-id)
  "File where the team TEAM-ID is stored."
  (expand-file-name (format "%d.data" team-id) (soccer--teams-dir)))

(defun soccer--downloaded-leagues-path ()
  "File listing the leagues whose teams were already downloaded."
  (expand-file-name "downloaded-leagues.data" (soccer--teams-dir)))

(defun soccer--followed-leagues-path ()
  "File where followed leagues are stored, whatever the season."
  (expand-file-name "followed-leagues.data" soccer-local-store-root))

(defun soccer--followed-teams-path ()
  "File where followed teams are stored, whatever the season."
  (expand-file-name "followed-teams.data" soccer-local-store-root))

;;;; URLs

(defun soccer-leagues-list-url ()
  "Return the URL listing all leagues worldwide."
  (concat soccer-base-url "/v3/leagues"))

(defun soccer-teams-url (league-id)
  "Return the URL listing the teams of LEAGUE-ID for the season."
  (concat soccer-base-url (format "/v3/teams?league=%d&season=%d"
                                  league-id
                                  (soccer--season))))

(defun soccer-team-fixtures-url (team-id &optional limit)
  "Return the URL listing up to LIMIT upcoming fixtures of TEAM-ID."
  (concat soccer-base-url (format "/v3/fixtures?season=%d&team=%d&timezone=%s&next=%d"
                                  (soccer--season)
                                  team-id
                                  soccer-tz
                                  (or limit soccer-fixtures-limit))))

(defun soccer-rounds-url (league-id &optional current)
  "Return the URL listing the rounds of LEAGUE-ID.
CURRENT is the string \"true\" (the default) to get only the current
round, or \"false\" to get them all."
  (concat soccer-base-url (format "/v3/fixtures/rounds?league=%d&season=%d&current=%s"
                                  league-id
                                  (soccer--season)
                                  (or current "true"))))

(defun soccer-league-fixtures-url (league-id round)
  "Return the URL listing the fixtures of LEAGUE-ID at ROUND."
  (concat soccer-base-url (format "/v3/fixtures?league=%d&season=%d&round=%s"
                                  league-id
                                  (soccer--season)
                                  (url-hexify-string round))))

;;;; Storage

(defun soccer--write-to (filepath content)
  "Write the Lisp object CONTENT to FILEPATH, creating its directory."
  (make-directory (file-name-directory filepath) t)
  (let ((print-length nil)
        (print-level nil))
    (with-temp-buffer
      (prin1 content (current-buffer))
      (write-region nil nil filepath nil 'silent))))

(defun soccer-load-file (filename)
  "Return the Lisp object stored in FILENAME, or nil if there is none."
  (when (file-exists-p filename)
    (with-temp-buffer
      (insert-file-contents filename)
      (goto-char (point-min))
      (ignore-errors (read (current-buffer))))))

(defun soccer--log (content)
  "Log the string CONTENT to `soccer-log-buffer' when `soccer-debug' is set."
  (when soccer-debug
    (with-current-buffer (get-buffer-create soccer-log-buffer)
      (goto-char (point-max))
      (insert content)
      (newline))))

(defun soccer--migrate-followed (new-path old-relative)
  "Seed NEW-PATH from the newest per-season file at OLD-RELATIVE.
Followed lists used to live inside each season's directory, so they
disappeared when the season changed.  Copy the most recent one, once."
  (unless (file-exists-p new-path)
    (when (file-directory-p soccer-local-store-root)
      (when-let* ((seasons (-sort #'string> (-filter (lambda (name)
                                                       (string-match-p "\\`[0-9]+\\'" name))
                                                     (directory-files soccer-local-store-root))))
                  (old (-first #'file-exists-p
                               (--map (expand-file-name old-relative
                                                        (expand-file-name it soccer-local-store-root))
                                      seasons))))
        (make-directory (file-name-directory new-path) t)
        (copy-file old new-path)
        (soccer--log (format "Migrated %s to %s" old new-path))))))

(defun soccer--followed-leagues ()
  "Return the followed leagues as an alist of (LEAGUE-NAME . SOCCER-LEAGUE)."
  (soccer--migrate-followed (soccer--followed-leagues-path) "leagues/followed.data")
  (soccer-load-file (soccer--followed-leagues-path)))

(defun soccer--followed-teams ()
  "Return the followed teams as an alist of (TEAM-NAME . SOCCER-TEAM)."
  (soccer--migrate-followed (soccer--followed-teams-path) "teams/followed.data")
  (soccer-load-file (soccer--followed-teams-path)))

;;;; API

(defun soccer--api-secret ()
  "Return the API key, or signal a readable error when there is none."
  (let* ((entry (car (auth-source-search :host soccer-api-key :max 1)))
         (secret (plist-get entry :secret)))
    (unless secret
      (user-error "soccer.el: no auth-source entry for host %s" soccer-api-key))
    (if (functionp secret) (funcall secret) secret)))

(defun soccer-fetch-url (url)
  "Fetch URL and return its JSON body as an alist.
Signal an error, and so cache nothing, when the request times out, the
server answers with an error status, or the API reports errors in an
otherwise successful response (bad key, quota used up, wrong parameters).
Log the full response when `soccer-debug' is non-nil."
  (let* ((url-request-method "GET")
         (url-user-agent "soccer.el")
         (url-request-extra-headers
          `(("X-Rapidapi-Key" . ,(soccer--api-secret))
            ("X-Rapidapi-Host" . ,(url-host (url-generic-parse-url soccer-base-url)))))
         (response-buffer (url-retrieve-synchronously
                           url 'silent 'inhibit-cookies soccer-request-timeout)))
    (unless response-buffer
      (error "soccer.el: no answer from the API within %d seconds"
             soccer-request-timeout))
    (when soccer-debug
      (with-current-buffer (get-buffer-create soccer-api-call-buffer)
        (goto-char (point-max))
        (insert (format soccer-api-log-template url))
        (insert-buffer-substring response-buffer)
        (newline)))
    (unwind-protect
        (with-current-buffer response-buffer
          (let ((status url-http-response-status)
                (json (progn
                        (goto-char (or url-http-end-of-headers (point-min)))
                        (ignore-errors (json-read)))))
            (unless (and status (<= 200 status 299))
              (error "soccer.el: API answered %s: %s"
                     (or status "no status")
                     (or (alist-get 'message json) "no details")))
            (let ((errors (alist-get 'errors json)))
              (when (and errors (> (length errors) 0))
                (error "soccer.el: API error: %S" errors)))
            json))
      (kill-buffer response-buffer))))

(defun soccer-parse-teams (payload)
  "Parse the teams out of PAYLOAD, the alist of a teams API response."
  (let ((raw-teams (append (alist-get 'response payload) nil)))
    (cl-loop for raw-team in raw-teams
             collect (let ((team (alist-get 'team raw-team)))
                       (soccer-team--create :id (alist-get 'id team)
                                            :name (alist-get 'name team)
                                            :code (alist-get 'code team)
                                            :country (alist-get 'country team)
                                            :founded (alist-get 'founded team)
                                            :logo (alist-get 'logo team))))))

(defun soccer-fetch-teams (league-id)
  "Return the teams of LEAGUE-ID as an alist of (TEAM-NAME . SOCCER-TEAM).
Read them from the season's cache when present; otherwise fetch and cache
them.  An empty answer is not cached."
  (let ((path (soccer-local-store-teams-all-path league-id)))
    (or (soccer-load-file path)
        (let* ((teams (soccer-parse-teams (soccer-fetch-url (soccer-teams-url league-id))))
               (pairs (--map (cons (soccer-team-name it) it) teams)))
          (soccer--log (format "Team cache miss for league %d, remote call made" league-id))
          (when pairs
            (soccer--write-to path pairs)
            (dolist (pair pairs)
              (soccer--write-to (soccer-team-filename (soccer-team-id (cdr pair)))
                                pair)))
          pairs))))

(defun soccer--parse-fixtures (json)
  "Parse fixture structs from the API response JSON."
  (let ((response (append (alist-get 'response json) nil)))
    (cl-loop for r in response
             collect (let* ((fixture (alist-get 'fixture r))
                            (teams (alist-get 'teams r))
                            (goals (alist-get 'goals r))
                            (league (alist-get 'league r)))
                       (soccer-fixture--create
                        :timestamp (alist-get 'timestamp fixture)
                        :venue (alist-get 'name (alist-get 'venue fixture))
                        :status (alist-get 'long (alist-get 'status fixture))
                        :league (alist-get 'name league)
                        :round (alist-get 'round league)
                        :home (alist-get 'name (alist-get 'home teams))
                        :away (alist-get 'name (alist-get 'away teams))
                        :home-goals (alist-get 'home goals)
                        :away-goals (alist-get 'away goals))))))

(defun soccer-fetch-fixtures (team-id &optional limit)
  "Fetch up to LIMIT upcoming fixtures of TEAM-ID.
Fixtures are never cached: they change daily, sometimes hourly."
  (soccer--parse-fixtures (soccer-fetch-url (soccer-team-fixtures-url team-id limit))))

(defun soccer-fetch-current-round (league-id)
  "Fetch the current round of LEAGUE-ID, or nil when there is none."
  (let ((rounds (alist-get 'response
                           (soccer-fetch-url (soccer-rounds-url league-id "true")))))
    (when (> (length rounds) 0)
      (elt rounds 0))))

(defun soccer-fetch-current-league-fixtures (league-id)
  "Fetch the fixtures of the current round of LEAGUE-ID."
  (let ((round (soccer-fetch-current-round league-id)))
    (unless round
      (user-error "soccer.el: league %d has no current round (off-season?)"
                  league-id))
    (soccer--parse-fixtures
     (soccer-fetch-url (soccer-league-fixtures-url league-id round)))))

(defun soccer-downloaded-leagues-p ()
  "Non-nil when this season's league list is stored locally."
  (soccer-load-file (soccer--all-leagues-path)))

(defun soccer--parse-leagues (payload)
  "Parse PAYLOAD, a leagues API response, into (LEAGUE-NAME . SOCCER-LEAGUE)."
  (cl-loop for response in (append (alist-get 'response payload) nil)
           collect (let* ((league (alist-get 'league response))
                          (country (alist-get 'name (alist-get 'country response)))
                          (parsed (soccer-league--create
                                   :id (alist-get 'id league)
                                   :name (alist-get 'name league)
                                   :type (alist-get 'type league)
                                   :country country
                                   :logo (alist-get 'logo league))))
                     (cons (concat (soccer-league-name parsed)
                                   soccer-league-name-delimiter
                                   (or country ""))
                           parsed))))

(defun soccer--fetch-all-leagues ()
  "Return all leagues worldwide as an alist of (LEAGUE-NAME . SOCCER-LEAGUE).
Read them from the season's cache when present; otherwise fetch and cache
them.  An empty answer is not cached."
  (or (soccer-downloaded-leagues-p)
      (let ((pairs (soccer--parse-leagues
                    (soccer-fetch-url (soccer-leagues-list-url)))))
        (soccer--log "No leagues in datastore, fetched from remote.")
        (when pairs
          (soccer--write-to (soccer--all-leagues-path) pairs)
          (dolist (pair pairs)
            (soccer--write-to (soccer-league-filename (soccer-league-id (cdr pair)))
                              pair)))
        pairs)))

(defun soccer--fetch-all-teams ()
  "Return the teams of every followed league, as (TEAM-NAME . SOCCER-TEAM)."
  (let* ((followed-leagues (soccer--followed-leagues))
         (downloaded-leagues (soccer-load-file (soccer--downloaded-leagues-path)))
         (result nil))
    (dolist (followed followed-leagues)
      (let ((teams (soccer-fetch-teams (soccer-league-id (cdr followed)))))
        (when (and teams (not (assoc (car followed) downloaded-leagues)))
          (push followed downloaded-leagues)
          (soccer--write-to (soccer--downloaded-leagues-path) downloaded-leagues))
        (setq result (append teams result))))
    result))

(defun soccer--by-timestamp (fixtures)
  "Return FIXTURES sorted from the earliest to the latest."
  (-sort (lambda (x y)
           (< (or (soccer-fixture-timestamp x) 0)
              (or (soccer-fixture-timestamp y) 0)))
         fixtures))

(defun soccer--fetch-favorite-fixtures (limit)
  "Fetch up to LIMIT upcoming fixtures for each followed team."
  (soccer--by-timestamp
   (-mapcat (lambda (team)
              (-take limit (soccer--by-timestamp
                            (soccer-fetch-fixtures (soccer-team-id team) limit))))
            (-map #'cdr (soccer--followed-teams)))))

;;;; Following

(defun soccer--download-and-follow-league (league-name)
  "Add LEAGUE-NAME to the followed leagues."
  (interactive (list (completing-read "Follow league: "
                                      (mapcar #'car (soccer--fetch-all-leagues)))))
  (let ((current-leagues (soccer--followed-leagues))
        (indexed-league (assoc league-name (soccer--fetch-all-leagues))))
    (when (and indexed-league (not (assoc league-name current-leagues)))
      (soccer--write-to (soccer--followed-leagues-path)
                        (cons indexed-league current-leagues))
      (message "Following %s" league-name))))

;;;###autoload
(defun soccer-follow-league ()
  "Follow a league, asking first if the league list has to be downloaded."
  (interactive)
  (when (or (soccer-downloaded-leagues-p)
            (yes-or-no-p soccer-league-download-message))
    (call-interactively #'soccer--download-and-follow-league)))

;;;###autoload
(defun soccer-unfollow-league (league-name)
  "Stop following LEAGUE-NAME."
  (interactive (list (completing-read "Unfollow league: "
                                      (-map #'car (soccer--followed-leagues)))))
  (let ((current-leagues (soccer--followed-leagues)))
    (when (assoc league-name current-leagues)
      (soccer--write-to (soccer--followed-leagues-path)
                        (--remove (equal (car it) league-name) current-leagues))
      (message "Unfollowed %s" league-name))))

;;;###autoload
(defun soccer-follow-team (team-name)
  "Add TEAM-NAME, a team of a followed league, to the followed teams."
  (interactive (list (completing-read "Follow team: "
                                      (mapcar #'car (soccer--fetch-all-teams)))))
  (let ((current-teams (soccer--followed-teams))
        (indexed-team (assoc team-name (soccer--fetch-all-teams))))
    (when (and indexed-team (not (assoc team-name current-teams)))
      (soccer--write-to (soccer--followed-teams-path)
                        (cons indexed-team current-teams))
      (message "Following %s" team-name))))

;;;###autoload
(defun soccer-unfollow-team (team-name)
  "Stop following TEAM-NAME."
  (interactive (list (completing-read "Unfollow team: "
                                      (-map #'car (soccer--followed-teams)))))
  (let ((current-teams (soccer--followed-teams)))
    (when (assoc team-name current-teams)
      (soccer--write-to (soccer--followed-teams-path)
                        (--remove (equal (car it) team-name) current-teams))
      (message "Unfollowed %s" team-name))))

;;;; Tables

(defun soccer--entry-earlier-p (a b)
  "Non-nil when the fixture of table entry A is before that of entry B.
The Date and Time columns show text such as \"Fri, Dec 18\", which does not
sort as a date, so they sort on the fixture itself."
  (< (or (soccer-fixture-timestamp (car a)) 0)
     (or (soccer-fixture-timestamp (car b)) 0)))

(defun soccer--fixture-to-entry (fixture &optional with-score)
  "Convert FIXTURE to a tabulated-list entry.
Include a score column when WITH-SCORE is non-nil."
  (let* ((time (soccer-fixture-timestamp fixture))
         (cols (list (s-truncate 22 (or (soccer-fixture-league fixture) ""))
                     (format-time-string "%a, %b %d" time soccer-tz)
                     (format-time-string "%I:%M %p" time soccer-tz)
                     (s-truncate 22 (or (soccer-fixture-home fixture) ""))
                     (s-truncate 22 (or (soccer-fixture-away fixture) ""))
                     (s-truncate 17 (or (soccer-fixture-status fixture) "")))))
    (when with-score
      (setq cols (append cols (list (format "%s - %s"
                                            (or (soccer-fixture-home-goals fixture) "")
                                            (or (soccer-fixture-away-goals fixture) ""))))))
    (list fixture (apply #'vector (append cols (list (or (soccer-fixture-round fixture) "")))))))

(defun soccer--show (buffer mode fill)
  "Display BUFFER in MODE after calling FILL to set its table entries."
  (with-current-buffer buffer
    (funcall mode)
    (funcall fill)
    (tabulated-list-print))
  (display-buffer buffer))

(defun soccer-favorite-fixtures--entries (limit)
  "Set the table entries to the next LIMIT fixtures of each followed team."
  (setq tabulated-list-entries
        (--map (soccer--fixture-to-entry it t)
               (soccer--fetch-favorite-fixtures limit))))

(defun soccer-league-fixtures--entries (league-id)
  "Set the table entries to the current round's fixtures of LEAGUE-ID."
  (setq tabulated-list-entries
        (--map (soccer--fixture-to-entry it t)
               (soccer--by-timestamp
                (soccer-fetch-current-league-fixtures league-id)))))

(defun soccer-fixtures--entries (team-id)
  "Set the table entries to the upcoming fixtures of TEAM-ID, earliest first."
  (setq tabulated-list-entries
        (--map (soccer--fixture-to-entry it nil)
               (soccer--by-timestamp (soccer-fetch-fixtures team-id)))))

;;;###autoload
(define-derived-mode soccer-favorite-fixture-mode tabulated-list-mode "SoccerFavorite"
  "Mode to view fixtures together with their score."
  (setq tabulated-list-format (vector '("League" 22 t)
                                      '("Date" 12 soccer--entry-earlier-p)
                                      '("Time" 10 soccer--entry-earlier-p)
                                      '("Home" 22 t)
                                      '("Away" 22 t)
                                      '("Status" 17 t)
                                      '("Score" 15 t)
                                      '("Round" 0 t)))
  (tabulated-list-init-header))

;;;###autoload
(define-derived-mode soccer-fixture-mode tabulated-list-mode "SoccerFixture"
  "Mode to view upcoming fixtures of a team."
  (setq tabulated-list-format (vector '("League" 22 t)
                                      '("Date" 12 soccer--entry-earlier-p)
                                      '("Time" 10 soccer--entry-earlier-p)
                                      '("Home" 22 t)
                                      '("Away" 22 t)
                                      '("Status" 17 t)
                                      '("Round" 0 t)))
  (tabulated-list-init-header))

;;;###autoload
(defun list-soccer-fixtures (limit &optional buff)
  "List the next LIMIT fixtures of each followed team (one by default).
Show them in BUFF, or in `soccer-favorite-fixtures-buffer'."
  (interactive "p")
  (soccer--show (or buff (get-buffer-create soccer-favorite-fixtures-buffer))
                #'soccer-favorite-fixture-mode
                (lambda () (soccer-favorite-fixtures--entries limit))))

(defun soccer--read-league-id ()
  "Read a league name with completion and return its id."
  (let* ((leagues (soccer--fetch-all-leagues))
         (name (completing-read "Choose league: " (mapcar #'car leagues) nil t)))
    (soccer-league-id (cdr (assoc name leagues)))))

;;;###autoload
(defun list-league-fixtures (league-id &optional buff)
  "List the fixtures of the current round of LEAGUE-ID.
Show them in BUFF, or in `soccer-league-fixtures-buffer'."
  (interactive (list (soccer--read-league-id)))
  (soccer--show (or buff (get-buffer-create soccer-league-fixtures-buffer))
                #'soccer-favorite-fixture-mode
                (lambda () (soccer-league-fixtures--entries league-id))))

(defun soccer-leagues-visit-teams (button)
  "Show the teams of the league that BUTTON stands for."
  (list-soccer-teams (soccer-league-id (button-get button 'league))))

(defun soccer-leagues--entries ()
  "Set the table entries to the followed leagues."
  (setq tabulated-list-entries
        (--map (list it (vector `(,(soccer-league-name it)
                                  face link
                                  action soccer-leagues-visit-teams
                                  help-echo ,(format-message "View `%s' teams"
                                                             (soccer-league-name it))
                                  follow-link t
                                  league ,it)
                                (or (soccer-league-type it) "")
                                (or (soccer-league-country it) "")))
               (-map #'cdr (soccer--followed-leagues)))))

;;;###autoload
(define-derived-mode soccer-league-mode tabulated-list-mode "SoccerLeague"
  "Mode to view the followed leagues.
Follow and unfollow leagues with `soccer-follow-league' and
`soccer-unfollow-league'."
  (setq tabulated-list-format (vector '("Name" 45 t)
                                      '("Type" 35 t)
                                      '("Country" 0 t)))
  (add-hook 'tabulated-list-revert-hook #'soccer-leagues--entries nil t)
  (tabulated-list-init-header))

;;;###autoload
(defun list-soccer-leagues (&optional buff)
  "List the followed leagues; selecting one lists its teams.
Show them in BUFF, or in `soccer-leagues-buffer'."
  (interactive)
  (soccer--show (or buff (get-buffer-create soccer-leagues-buffer))
                #'soccer-league-mode
                #'soccer-leagues--entries))

(defun soccer-teams-visit-fixtures (button)
  "Show the upcoming fixtures of the team that BUTTON stands for.
The number of fixtures is capped by `soccer-fixtures-limit'."
  (list-soccer-team-fixtures (soccer-team-id (button-get button 'team))))

(defun soccer-teams--entries (league-id)
  "Set the table entries to the teams of LEAGUE-ID."
  (setq tabulated-list-entries
        (--map (list it (vector `(,(soccer-team-name it)
                                  face link
                                  action soccer-teams-visit-fixtures
                                  help-echo ,(format-message "View `%s' team fixtures"
                                                             (soccer-team-name it))
                                  follow-link t
                                  team ,it)
                                (or (soccer-team-code it) "N/A")
                                (or (soccer-team-country it) "N/A")
                                (if (soccer-team-founded it)
                                    (int-to-string (soccer-team-founded it))
                                  "N/A")))
               (-map #'cdr (soccer-fetch-teams league-id)))))

;;;###autoload
(define-derived-mode soccer-team-mode tabulated-list-mode "SoccerTeam"
  "Mode to view teams within a league."
  (setq tabulated-list-format (vector '("Name" 25 t)
                                      '("Code" 15 t)
                                      '("Country" 15 t)
                                      '("Founded" 0 t)))
  (tabulated-list-init-header))

;;;###autoload
(defun list-soccer-teams (league-id &optional buff)
  "List the teams playing in LEAGUE-ID; selecting one lists its fixtures.
Interactively, read the league from the minibuffer.  Show the teams in
BUFF, or in `soccer-teams-buffer'."
  (interactive (list (soccer--read-league-id)))
  (soccer--show (or buff (get-buffer-create soccer-teams-buffer))
                #'soccer-team-mode
                (lambda () (soccer-teams--entries league-id))))

;;;###autoload
(defun list-soccer-team-fixtures (team-id &optional buff)
  "List the upcoming fixtures of TEAM-ID.
Interactively, read a team of the followed leagues from the minibuffer.
Show the fixtures in BUFF, or in `soccer-fixtures-buffer'."
  (interactive (list (let* ((teams (soccer--fetch-all-teams))
                            (name (completing-read "Team: " (-map #'car teams) nil t)))
                       (soccer-team-id (cdr (assoc name teams))))))
  (soccer--show (or buff (get-buffer-create soccer-fixtures-buffer))
                #'soccer-fixture-mode
                (lambda () (soccer-fixtures--entries team-id))))

(provide 'soccer)
;;; soccer.el ends here
