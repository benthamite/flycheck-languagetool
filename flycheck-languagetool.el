;;; flycheck-languagetool.el --- Flycheck support for LanguageTool  -*- lexical-binding: t; -*-

;; Copyright (C) 2021-2026  Shen, Jen-Chieh; Peter Oliver
;; Created date 2021-04-02 23:22:44

;; Author: Shen, Jen-Chieh <jcs090218@gmail.com>
;;         Peter Oliver <git@mavit.org.uk>
;; URL: https://github.com/emacs-languagetool/flycheck-languagetool
;; Version: 0.4.2
;; Package-Requires: ((emacs "27.1") (flycheck "0.14"))
;; Keywords: convenience grammar check

;; This file is NOT part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:
;;
;; Flycheck support for LanguageTool.
;;

;;; Code:

(require 'diff-mode)
(require 'flycheck)
(eval-when-compile (require 'subr-x))

(defgroup flycheck-languagetool nil
  "Flycheck support for LanguageTool."
  :prefix "flycheck-languagetool-"
  :group 'flycheck
  :link '(url-link :tag "Github" "https://github.com/emacs-languagetool/flycheck-languagetool"))

(defcustom flycheck-languagetool-active-modes
  '(text-mode latex-mode org-mode markdown-mode message-mode)
  "List of major mode that work with LanguageTool."
  :type 'list
  :group 'flycheck-languagetool)

(defcustom flycheck-languagetool-url nil
  "The URL for the LanguageTool API we should connect to."
  :type '(choice (const :tag "Auto" nil)
                 (string :tag "URL"))
  :package-version '(flycheck-languagetool . "0.3.0")
  :group 'flycheck-languagetool)

(defcustom flycheck-languagetool-server-command ()
  "Custom command to start LanguageTool server.
If non-nil, this list of strings replaces the standard java cli command."
  :type '(repeat string)
  :group 'flycheck-languagetool)

(defcustom flycheck-languagetool-server-jar nil
  "The path of languagetool-server.jar.

The server will be automatically started if specified.  Set to
nil if you’re going to connect to a remote LanguageTool server,
or plan to start a local server some other way."
  :type '(choice (const :tag "Off" nil)
                 (file :tag "Filename" :must-match t))
  :package-version '(flycheck-languagetool . "0.3.0")
  :link '(url-link :tag "LanguageTool embedded HTTP Server"
                   "https://dev.languagetool.org/http-server.html")
  :group 'flycheck-languagetool)

(defcustom flycheck-languagetool-server-port 8081
  "The port on which an automatically started LanguageTool server should listen."
  :type 'integer
  :package-version '(flycheck-languagetool . "0.3.0")
  :link '(url-link :tag "LanguageTool embedded HTTP Server"
                   "https://dev.languagetool.org/http-server.html")
  :group 'flycheck-languagetool)

(defcustom flycheck-languagetool-server-args ()
  "Extra arguments to pass when starting the LanguageTool server."
  :type '(repeat string)
  :link '(url-link :tag "LanguageTool embedded HTTP Server"
                   "https://dev.languagetool.org/http-server.html")
  :group 'flycheck-languagetool)

(defcustom flycheck-languagetool-language "en-US"
  "The language code of the text to check."
  :type '(string :tag "Language")
  :safe #'stringp
  :group 'flycheck-languagetool)
(make-variable-buffer-local 'flycheck-languagetool-language)

(defcustom flycheck-languagetool-check-params ()
  "Extra parameters to pass with LanguageTool check requests."
  :type '(alist :key-type string :value-type string)
  :options '("level"
             "enabledOnly"
             "disabledCategories"
             "enabledCategories"
             "disabledRules"
             "enabledRules"
             "preferredVariants"
             "motherTongue"
             "dicts"
             "apiKey"
             "username")
  :link '(url-link
          :tag "LanguageTool API"
          "https://languagetool.org/http-api/swagger-ui/#!/default/post_check")
  :group 'flycheck-languagetool)

(defcustom flycheck-languagetool-max-buffer-size 200000
  "Largest buffer, in characters, that LanguageTool checks.
Flycheck does not run the checker in a buffer whose `buffer-size'
exceeds this, since LanguageTool can return many thousands of
matches for a large buffer.  Nil means no limit."
  :type '(choice (const :tag "No limit" nil)
                 (integer :tag "Characters"))
  :safe (lambda (value) (or (null value) (natnump value)))
  :group 'flycheck-languagetool)

(defvar flycheck-languagetool--started-server nil
  "Have we attempted to start the LanguageTool server?
Reset when a server that started successfully exits, so that the next
check starts a new one.")

(defvar flycheck-languagetool--spelling-rules
  '("HUNSPELL_RULE"
    "HUNSPELL_RULE_AR"
    "MORFOLOGIK_RULE_AST"
    "MORFOLOGIK_RULE_BE_BY"
    "MORFOLOGIK_RULE_BR_FR"
    "MORFOLOGIK_RULE_CA_ES"
    "MORFOLOGIK_RULE_DE_DE"
    "MORFOLOGIK_RULE_EL_GR"
    "MORFOLOGIK_RULE_EN"
    "MORFOLOGIK_RULE_EN_AU"
    "MORFOLOGIK_RULE_EN_CA"
    "MORFOLOGIK_RULE_EN_GB"
    "MORFOLOGIK_RULE_EN_NZ"
    "MORFOLOGIK_RULE_EN_US"
    "MORFOLOGIK_RULE_EN_ZA"
    "MORFOLOGIK_RULE_ES"
    "MORFOLOGIK_RULE_GA_IE"
    "MORFOLOGIK_RULE_IT_IT"
    "MORFOLOGIK_RULE_LT_LT"
    "MORFOLOGIK_RULE_ML_IN"
    "MORFOLOGIK_RULE_NL_NL"
    "MORFOLOGIK_RULE_PL_PL"
    "MORFOLOGIK_RULE_RO_RO"
    "MORFOLOGIK_RULE_RU_RU"
    "MORFOLOGIK_RULE_RU_RU_YO"
    "MORFOLOGIK_RULE_SK_SK"
    "MORFOLOGIK_RULE_SL_SI"
    "MORFOLOGIK_RULE_SR_EKAVIAN"
    "MORFOLOGIK_RULE_SR_JEKAVIAN"
    "MORFOLOGIK_RULE_TL"
    "MORFOLOGIK_RULE_UK_UA"
    "SYMSPELL_RULE")
  "LanguageTool rules for checking of spelling.
These rules will be disabled if Emacs’ `flyspell-mode' or
`jinx-mode' is active.")

(defface flycheck-languagetool-suggestion-face
  '((t (:inherit diff-changed)))
  "Flycheck face for LanguageTool suggestions."
  :group 'flycheck-languagetool)

(defcustom flycheck-languagetool-suggestion-limit 12
  "The maximum number of correction suggestions to show per warning.
Any suggestions beyond this count will be ignored."
  :type '(integer :tag "Count")
  :safe (lambda (n)
          (and (integerp n)
               (< n 256))) ;; This number is somewhat picked out of the
                           ;; air, but large values can hurt
                           ;; performance.
  :group 'flycheck-languagetool)

;;
;; (@* "External" )
;;

(defvar url-http-end-of-headers)
(defvar url-request-method)
(defvar url-request-extra-headers)
(defvar url-request-data)

;;
;; (@* "Util" )
;;

(defun flycheck-languagetool--column-at-pos (&optional pt)
  "Return column at PT."
  (unless pt (setq pt (point)))
  (save-excursion (goto-char pt) (current-column)))

;;
;; (@* "Core" )
;;

(defun flycheck-languagetool--check-all (results)
  "Map RESULTS from LanguageTool to positions of errors in the buffer.
Matches whose offsets fall outside the current buffer bounds are
silently skipped, since the buffer may have been modified while
the LanguageTool request was in flight."
  (let* ((spans (flycheck-languagetool--match-spans
                 (cdr (assoc 'matches results))))
         (lines (flycheck-languagetool--line-numbers
                 (mapcar #'cadr spans)))
         check-list)
    (dolist (span spans)
      (let* ((match (nth 0 span))
             (pt-beg (nth 1 span))
             (pt-end (nth 2 span))
             (ln (pop lines))
             (type 'warning)
             (id (cdr (assoc 'id (assoc 'rule match))))
             (subid (cdr (assoc 'subId (assoc 'rule match))))
             (replacements (cdr (assoc 'replacements match)))
             (desc
              (apply #'concat
                     (cdr (assoc 'message match))
                     (when replacements
                       (list
                        " Suggestions: "
                        (mapconcat
                         (lambda (replacement)
                           (let ((suggestion
                                  (cdr (assoc 'value replacement))))
                             (put-text-property
                              0
                              (length suggestion)
                              'face
                              'flycheck-languagetool-suggestion-face
                              suggestion)
                             suggestion))
                         (seq-take replacements
                                   flycheck-languagetool-suggestion-limit)
                         ", ")
                        (if (> (length replacements)
                               flycheck-languagetool-suggestion-limit)
                            "…"
                          ".")))))
             (col-start (flycheck-languagetool--column-at-pos pt-beg))
             (col-end (flycheck-languagetool--column-at-pos pt-end)))
        (push (list ln col-start type desc
                    :end-column col-end
                    :id (cons id subid))
              check-list)))
    check-list))

(defun flycheck-languagetool--match-spans (matches)
  "Return (MATCH BEG END) for each of MATCHES inside the accessible buffer.
BEG and END are the buffer positions of the text that MATCH covers.
Matches that extend outside the accessible portion of the buffer are
left out, and the rest keep their order."
  (let (spans)
    (dolist (match matches)
      (let* ((pt-beg (+ (point-min) (cdr (assoc 'offset match))))
             (pt-end (+ pt-beg (cdr (assoc 'length match)))))
        (when (and (<= (point-min) pt-beg) (<= pt-end (point-max)))
          (push (list match pt-beg pt-end) spans))))
    (nreverse spans)))

(defun flycheck-languagetool--line-numbers (positions)
  "Return the line numbers of POSITIONS, in the order given.
Lines are counted in the widened buffer, as `line-number-at-pos' does
after `widen'.  POSITIONS need not be sorted.  They are visited in
increasing order and lines are counted from the previous one, so the
cost grows with the buffer size plus the number of POSITIONS rather
than with their product."
  (let ((indexed (let ((index -1))
                   (mapcar (lambda (pos) (cons pos (setq index (1+ index))))
                           positions)))
        (lines (make-vector (length positions) nil))
        (line 1))
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (dolist (entry (sort indexed #'car-less-than-car))
          (while (search-forward "\n" (car entry) t)
            (setq line (1+ line)))
          (aset lines (cdr entry) line))))
    (append lines nil)))

(defun flycheck-languagetool--read-results (status source-buffer callback)
  "Callback for results from LanguageTool API.

STATUS is passed from `url-retrieve'.
SOURCE-BUFFER is the buffer currently being checked.
CALLBACK is passed from Flycheck."
  (let ((err (plist-get status :error)))
    (cond
     ((not (buffer-live-p source-buffer))
      (flycheck-languagetool--release-response)
      (funcall callback 'interrupted nil))
     (err
      (unwind-protect
          (with-current-buffer source-buffer
            (funcall callback 'errored (error-message-string err)))
        (flycheck-languagetool--release-response)))
     (t
      (set-buffer-multibyte t)
      (goto-char url-http-end-of-headers)
      (let ((results (car (flycheck-parse-json
                           (buffer-substring (point) (point-max))))))
        (flycheck-languagetool--release-response)
        (with-current-buffer source-buffer
          (condition-case err
              (funcall
               callback 'finished
               (flycheck-increment-error-columns
                (mapcar
                 (lambda (x)
                   (apply #'flycheck-error-new-at
                          `(,@x :checker languagetool)))
                 (flycheck-languagetool--check-all results))))
            (error
             (funcall callback 'errored (error-message-string err))))))))))

(defun flycheck-languagetool--release-response ()
  "Kill the current response buffer once the running sentinel returns.
Killing it deletes its connection, and that runs the sentinels of other
connections that have closed.  Done inside a sentinel, responses that
end together would nest until `max-lisp-eval-depth' is exceeded."
  (run-at-time 0 nil #'flycheck-languagetool--kill-response (current-buffer)))

(defun flycheck-languagetool--kill-response (buffer)
  "Kill response BUFFER if it is still live.
Detach its connection's sentinel first: deleting the connection would
run it again and report the same response twice."
  (when (buffer-live-p buffer)
    (when-let* ((process (get-buffer-process buffer)))
      (set-process-sentinel process #'ignore))
    (kill-buffer buffer)))

(defun flycheck-languagetool--server-sentinel (process event)
  "Let the next check restart the server if PROCESS dies after starting.
A server that never reported a successful start is not restarted, so
a broken command is tried only once.  EVENT is passed on to
`internal-default-process-sentinel'."
  (internal-default-process-sentinel process event)
  (when (and (memq (process-status process) '(exit signal))
             (process-get process 'flycheck-languagetool-ready))
    (setq flycheck-languagetool--started-server nil)))

(defun flycheck-languagetool--start-server ()
  "Start the LanguageTool server if we didn’t already."
  (unless (process-live-p (get-process "languagetool-server"))
    (let* ((cmd (or flycheck-languagetool-server-command
                    (list "java" "-cp" (expand-file-name flycheck-languagetool-server-jar)
                          "org.languagetool.server.HTTPServer"
                          "--port" (format "%s" flycheck-languagetool-server-port))))
           (buffer (get-buffer-create " *LanguageTool server*"))
           (process
            (progn
              ;; Output from a previous server would satisfy the
              ;; startup check below before this one is listening.
              (with-current-buffer buffer (erase-buffer))
              (apply #'start-process
                     "languagetool-server"
                     buffer
                     (append cmd flycheck-languagetool-server-args)))))
      (set-process-query-on-exit-flag process nil)
      (set-process-sentinel process #'flycheck-languagetool--server-sentinel)
      (while
          (with-current-buffer buffer
            (goto-char (point-min))
            (if (re-search-forward " Server started$" nil t)
                (progn (process-put process 'flycheck-languagetool-ready t)
                       nil)
              (accept-process-output process 1)
              (process-live-p process)))))))

(defun flycheck-languagetool--start (_checker callback)
  "Flycheck start function for _CHECKER `languagetool', invoking CALLBACK."
  (when (or flycheck-languagetool-server-command
            flycheck-languagetool-server-jar)
    (unless flycheck-languagetool--started-server
      (setq flycheck-languagetool--started-server t)
      (flycheck-languagetool--start-server)))

  (let* ((url-request-method "POST")
         (url-request-extra-headers
          '(("Content-Type" . "application/x-www-form-urlencoded")))
         (disabled-rules
          (flatten-tree (list
                         (cdr (assoc "disabledRules"
                                     flycheck-languagetool-check-params))
                         (when (or (bound-and-true-p flyspell-mode)
                                   (bound-and-true-p jinx-mode))
                           flycheck-languagetool--spelling-rules))))
         (other-params (assoc-delete-all "disabledRules"
                                         (copy-alist flycheck-languagetool-check-params)))
         (url-request-data
          (mapconcat
           (lambda (param)
             (concat (url-hexify-string (car param)) "="
                     (url-hexify-string (cdr param))))
           (append other-params
                   `(("language" . ,flycheck-languagetool-language)
                     ("text" . ,(buffer-substring-no-properties
                                 (point-min) (point-max))))
                   (when disabled-rules
                     (list (cons "disabledRules"
                                 (string-join disabled-rules ",")))))
           "&")))
    (url-retrieve
     (concat (or flycheck-languagetool-url
                 (format "http://localhost:%s"
                         flycheck-languagetool-server-port))
             "/v2/check")
     #'flycheck-languagetool--read-results
     (list (current-buffer) callback)
     t)))

(defun flycheck-languagetool--error-explainer (err)
  "Link to a detailed explanation of ERR on the LanguageTool website."
  (let* ((error-id (flycheck-error-id err))
         (id (car error-id))
         (subid (cdr error-id))
         (url (apply #'format
                     "https://community.languagetool.org/rule/show/%s?lang=%s"
                     (mapcar #'url-hexify-string
                             (list id flycheck-languagetool-language)))))
    (when subid
      (setq url (concat url
                        (format "&subId=%s" (url-hexify-string subid)))))
    `(url . ,url)))

(defun flycheck-languagetool--enabled ()
  "Can the Flycheck LanguageTool checker be enabled?"
  (cond (flycheck-languagetool-url
         (not (string= "" flycheck-languagetool-url)))
        (flycheck-languagetool-server-command
         (and (listp flycheck-languagetool-server-command)
              (executable-find (car flycheck-languagetool-server-command))))
        (flycheck-languagetool-server-jar
         (and (not (string= "" flycheck-languagetool-server-jar))
              (file-exists-p flycheck-languagetool-server-jar)
              (executable-find "java")))))

(defun flycheck-languagetool--within-size-limit ()
  "Is the buffer within `flycheck-languagetool-max-buffer-size'?"
  (or (null flycheck-languagetool-max-buffer-size)
      (<= (buffer-size) flycheck-languagetool-max-buffer-size)))

(defun flycheck-languagetool--verify (_checker)
  "Verify proper configuration of Flycheck _CHECKER `languagetool'."
  (list
   (flycheck-verification-result-new
    ;; We could improve this test by also checking that we can
    ;; successfully make requests to the URL.
    :label "LanguageTool API URL"
    :message (if flycheck-languagetool-url
                 (if (not (string= "" flycheck-languagetool-url))
                     flycheck-languagetool-url "Blank")
               "Not configured")
    :face (if flycheck-languagetool-url
              (if (not (string= "" flycheck-languagetool-url))
                  'success '(bold error))
            '(bold warning)))
   (flycheck-verification-result-new
    :label "LanguageTool server command"
    :message
    (if flycheck-languagetool-server-command
        (format (if (and (executable-find
                          (car flycheck-languagetool-server-command)))
                    "Found at %s" "Configured as %s but missing")
                (car flycheck-languagetool-server-command))
      "Not configured")
    :face (if flycheck-languagetool-server-command
              (if (and (listp flycheck-languagetool-server-command)
                       (executable-find
                        (car flycheck-languagetool-server-command)))
                  'success '(bold error))
            '(bold warning)))
   (flycheck-verification-result-new
    :label "LanguageTool server JAR"
    :message
    (if flycheck-languagetool-server-jar
        (format (if (and (not (string= "" flycheck-languagetool-server-jar))
                         (file-exists-p flycheck-languagetool-server-jar))
                    "Found at %s" "Missing from %s")
                flycheck-languagetool-server-jar)
      "Not configured")
    :face (if flycheck-languagetool-server-jar
              (if (and (not (string= "" flycheck-languagetool-server-jar))
                       (file-exists-p flycheck-languagetool-server-jar))
                  'success '(bold error))
            '(bold warning)))
   (flycheck-verification-result-new
    :label "Java executable"
    :message (or (executable-find "java") "Not found")
    :face (if (executable-find "java") 'success '(bold warning)))))

(flycheck-define-generic-checker 'languagetool
  "LanguageTool flycheck definition."
  :start #'flycheck-languagetool--start
  :enabled #'flycheck-languagetool--enabled
  :verify #'flycheck-languagetool--verify
  :error-explainer #'flycheck-languagetool--error-explainer
  :predicate #'flycheck-languagetool--within-size-limit
  :modes flycheck-languagetool-active-modes
  :next-checkers '(proselint))

;;;###autoload
(defun flycheck-languagetool-setup ()
  "Setup flycheck-package."
  (interactive)
  (add-to-list 'flycheck-checkers 'languagetool))

(provide 'flycheck-languagetool)
;;; flycheck-languagetool.el ends here
