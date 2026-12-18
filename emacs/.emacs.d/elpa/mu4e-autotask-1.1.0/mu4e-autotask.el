;;; mu4e-autotask.el --- Email automation for mu4e -*- lexical-binding: t -*-
;; jscpd:ignore-start

;; Copyright (C) 2026 Laurynas Biveinis

;; Author: Laurynas Biveinis <laurynas.biveinis@gmail.com>
;; Assisted-by: Claude Code:claude-opus-4-8
;; Assisted-by: Claude Code:claude-fable-5
;; Assisted-by: Claude Code:claude-opus-5-5
;; Package-Version: 1.1.0
;; Package-Revision: 1.1.0-0-g2f6f12e03ad8
;; URL: https://github.com/laurynas-biveinis/mu4e-autotask
;; Package-Requires: ((emacs "29.1"))
;; Keywords: mail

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
;; jscpd:ignore-end

;;; Commentary:

;; Rule-based email automation for mu4e.  Configure `mu4e-autotask-rules' with a
;; list of rules that match an incoming message by sender and/or subject and run
;; an action function on it, then call `mu4e-autotask-initialize' to expose the
;; dispatcher as a mu4e view action.
;;
;; The package also provides building blocks for action functions: helpers to
;; read a message's raw text, MIME-part bodies, and attachments; an
;; `mu4e-autotask-email-template' struct and `mu4e-autotask-send-email' for
;; composing and sending templated outgoing mail; and
;; `mu4e-autotask-create-org-gcal-event' for posting an event to Google Calendar
;; via org-gcal.
;;
;; Calendar invitations (messages mu flags `calendar') that no rule matches
;; are handled by a built-in RSVP flow when `mu4e-autotask-handle-icalendar'
;; is non-nil: prompt for accept / tentative / decline, send the iTIP reply
;; to the organizer, and optionally record the event in a Google Calendar via
;; org-gcal (see `mu4e-autotask-icalendar-event-target-function').
;;
;; mu4e 1.12.5 or later is a runtime requirement; it ships with mu and is not an
;; ELPA package, so it is not listed in Package-Requires.

;;; Code:

(require 'cl-lib)
(require 'seq)
;; gnus-icalendar is a required built-in for the RSVP flow, unlike the
;; optional third-party org-gcal which is loaded on demand: it is always
;; present in the supported Emacs, and `gnus-icalendar-with-decoded-handle'
;; is a macro that needs compile-time availability, so a deferred require
;; would buy nothing and complicate byte-compilation.
(require 'gnus-icalendar)
(require 'org-element)
(require 'mm-decode)
(require 'mml)
(require 'message)
(require 'mu4e-contacts)
(require 'mu4e-helpers)
(require 'mu4e-message)
(require 'mu4e-context)
(require 'mu4e-compose)
;; `mu4e-view' provides `mu4e-view-actions' and pulls in `mu4e-view-mime-parts'.
;; Depend on it rather than the internal `mu4e-mime-parts' file, which older mu4e
;; versions do not ship.
(require 'mu4e-view)

;;; Customization

(defgroup mu4e-autotask nil
  "Email automation for mu4e."
  :group 'mu4e
  :prefix "mu4e-autotask-")

(defcustom mu4e-autotask-rules nil
  "List of email automation rules.
Each rule is a property list with the following properties:
  :sender-exact  - Exact sender email address to match.
  :sender-match  - Regexp to match against the sender email address.
  :subject-exact - Exact subject text to match.
  :subject-match - Regexp to match against the email subject.
  :action-fn     - Function called with the message when the rule matches.

Only one of :sender-exact or :sender-match may be specified per rule, and only
one of :subject-exact or :subject-match.  A rule with no subject criteria
matches any subject; a rule with no sender criteria never matches.  The list is
processed in order; having more than one rule match the same message is an
error.  Every rule must supply an :action-fn."
  :type
  '(repeat
    (plist
     :options
     ((:sender-exact string)
      (:sender-match string)
      (:subject-exact string)
      (:subject-match string)
      (:action-fn function))))
  :group 'mu4e-autotask)

(defcustom mu4e-autotask-handle-icalendar t
  "Whether to handle calendar invitations not matched by any rule.
When non-nil, dispatching a message that mu flagged `calendar' and that no
rule in `mu4e-autotask-rules' matched runs the built-in invitation handler:
prompt for accept / tentative / decline, compose the iTIP reply to the
meeting organizer, and confirm before sending."
  :type 'boolean
  :group 'mu4e-autotask)

(defcustom mu4e-autotask-icalendar-event-target-function nil
  "Function mapping an invitation message to its Google Calendar target.
Called with the mu4e message plist; returns a cons (ORG-FILE . CALENDAR-ID):
the org-gcal file the event entry is appended to and the Google calendar id
\(the calendar's email-address form) it is posted to, or nil to skip event
creation for that message.  When the variable itself is nil, the built-in
invitation handler only sends the RSVP reply and never records events.
Recording goes through `mu4e-autotask-create-org-gcal-event', which see, and
requires org-gcal, which is loaded on first use and is not a declared package
dependency.  If the function returns a target, an error is signaled and the RSVP
is not sent when accepting, also tentatively, an invitation with a recurrence
rule (RRULE), as org-gcal cannot create recurring events, or one whose title,
location or description holds text that `mu4e-autotask-create-org-gcal-event'
refuses as unsafe, and when org-gcal is not installed.  Any other refusal from
`mu4e-autotask-create-org-gcal-event', such as for a malformed target or an Org
capture into the file in progress, is shown as a warning after the RSVP has been
sent.  Declined invitations never create events, and the function is not called
for them.

For example:

  (setq mu4e-autotask-icalendar-event-target-function
        (lambda (msg)
          (if (string-prefix-p \"/work/\"
                               (mu4e-message-field msg :maildir))
              \\='(\"~/org/gcal-work.org\" . \"me@work.example.com\")
            \\='(\"~/org/gcal-personal.org\" . \"me@gmail.com\"))))"
  :type '(choice (const :tag "Do not record events" nil) function)
  :group 'mu4e-autotask)

(defcustom mu4e-autotask-pre-action-hook nil
  "Hook run at the start of `mu4e-autotask-dispatch', before any rule action.
A function on this hook that signals an error aborts the dispatch.  For example,
add `org-autotask-require-org-clock' to require an active Org clock before any
automation runs."
  :type 'hook
  :group 'mu4e-autotask)

(defcustom mu4e-autotask-open-file-command "open"
  "Shell command used to open a file in its default application.
The file path is appended as a single shell-quoted argument.  The default,
\"open\", is the macOS opener."
  :type 'string
  :group 'mu4e-autotask)

(defcustom mu4e-autotask-open-delete-delay 1
  "Seconds to wait before deleting a temporary attachment after opening it.
`mu4e-autotask-open-all-attachments' hands each saved attachment to an external
opener that reads it asynchronously, then deletes the file after this delay.
Increase it if a slow-launching viewer or a large attachment is not done reading
before the file is removed."
  :type 'number
  :group 'mu4e-autotask)

;;; Rule matching and dispatch

(defun mu4e-autotask--validate-rule (rule)
  "Signal a `user-error' if RULE is malformed.
A rule may set at most one of `:sender-exact' / `:sender-match' and at most one
of `:subject-exact' / `:subject-match', and must supply a function as its
`:action-fn'."
  (when (and (plist-get rule :sender-exact)
             (plist-get rule :sender-match))
    (user-error "Both :sender-exact and :sender-match set in rule: %s"
                rule))
  (when (and (plist-get rule :subject-exact)
             (plist-get rule :subject-match))
    (user-error
     "Both :subject-exact and :subject-match set in rule: %s"
     rule))
  (unless (functionp (plist-get rule :action-fn))
    (user-error "Missing or invalid :action-fn in rule: %s" rule)))

(defun mu4e-autotask--sender-matches-rule (rule sender)
  "Return non-nil if SENDER matches the sender criteria of RULE.
RULE is a plist containing either `:sender-exact' or `:sender-match'."
  (let ((sender-exact (plist-get rule :sender-exact))
        (sender-match (plist-get rule :sender-match)))
    (or (and sender-exact (string= sender-exact sender))
        (and sender-match (string-match-p sender-match sender) t))))

(defun mu4e-autotask--subject-matches-rule (rule subject)
  "Return non-nil if SUBJECT matches the subject criteria of RULE.
RULE is a plist containing either `:subject-exact' or `:subject-match'."
  (let ((subject-exact (plist-get rule :subject-exact))
        (subject-match (plist-get rule :subject-match)))
    (or (and (not subject-exact) (not subject-match))
        (and subject-exact (string= subject-exact subject))
        (and subject-match (string-match-p subject-match subject)))))

;;;###autoload
(defun mu4e-autotask-dispatch (msg)
  "Run the matching `mu4e-autotask-rules' automation for mu4e MSG.
`mu4e-autotask-pre-action-hook' runs first; a member that signals an error
aborts the dispatch.  Signal a `user-error', without running any action, if
more than one rule matches.  Signal a `user-error' first if any rule in
`mu4e-autotask-rules' sets conflicting match criteria, regardless of whether it
would match MSG.  When no rule matches, MSG carries the mu `calendar' flag,
and `mu4e-autotask-handle-icalendar' is non-nil, run the built-in calendar
invitation handler instead.
Call this from a `mu4e-view-mode' or `mu4e-headers-mode' buffer, as the
`mu4e-view-actions' entry does: the calendar invitation handler replies via
`mu4e-compose-reply-to', which needs the message at point."
  (mapc #'mu4e-autotask--validate-rule mu4e-autotask-rules)
  (run-hooks 'mu4e-autotask-pre-action-hook)
  (let ((sender
         (mu4e-contact-email (car (mu4e-message-field msg :from))))
        (subject (mu4e-message-field msg :subject)))
    ;; From is a mandatory header (RFC 5322); a message without a parseable
    ;; sender is malformed, not ordinary input, so assert the invariant rather
    ;; than raise a `user-error'.  A missing Subject, by contrast, is normal and
    ;; `mu4e-message-field' already maps it to the empty string.
    (cl-assert (stringp sender))
    (let ((matches
           (seq-filter
            (lambda (rule)
              (and
               (mu4e-autotask--sender-matches-rule rule sender)
               (mu4e-autotask--subject-matches-rule rule subject)))
            mu4e-autotask-rules)))
      (cond
       ((null matches)
        (if (and mu4e-autotask-handle-icalendar
                 (memq 'calendar (mu4e-message-field msg :flags)))
            (mu4e-autotask--icalendar-rsvp msg)
          (message "No automation rule matched for this message")))
       ((cdr matches)
        (user-error
         "More than one rule matches this message, fix `mu4e-autotask-rules'"))
       (t
        (funcall (plist-get (car matches) :action-fn) msg))))))

;;;###autoload
(defun mu4e-autotask-initialize ()
  "Register the automation dispatcher as a mu4e view action.
Adds an \"Execute automation\" entry to `mu4e-view-actions'."
  (add-to-list
   'mu4e-view-actions '("Execute automation" . mu4e-autotask-dispatch)
   t))

;;; Reading the current message

(defun mu4e-autotask--attachment-like-p (part)
  "Return non-nil if mu4e MIME PART is an attachment, not an inline body part."
  (plist-get part :attachment-like))

(defun mu4e-autotask--attachment-parts ()
  "Return the attachment parts of the current mu4e message.
Filters `mu4e-view-mime-parts' to the parts mu4e marks as attachment-like,
excluding inline body parts (those for which mu4e invents a filename and leaves
`:attachment-like' nil).  Every returned part has a non-nil string `:filename',
so callers may match against it with `string-suffix-p' without a nil guard."
  (seq-filter
   #'mu4e-autotask--attachment-like-p (mu4e-view-mime-parts)))

(defun mu4e-autotask-raw-message (msg)
  "Return the raw contents of mu4e message MSG as a unibyte string.
Read the file literally, without coding-system decoding or end-of-line
conversion, so the returned bytes match the message as stored on disk."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally (mu4e-message-readable-path msg))
    (buffer-string)))

(defun mu4e-autotask--msg-part-handle (mime-type)
  "Return the MIME handle of the first current message part with MIME-TYPE.
Signal a `user-error' if the message has no part of MIME-TYPE."
  (plist-get
   (or (seq-find
        (lambda (part)
          (string= mime-type (plist-get part :mime-type)))
        (mu4e-view-mime-parts))
       (user-error "No %s part in this message" mime-type))
   :handle))

(defun mu4e-autotask-msg-content (mime-type)
  "Return the body of the first current message part with MIME-TYPE.
Its transfer encoding is undone but its charset is not: the value is a unibyte
string of the part's bytes.  Signal a `user-error' if the message has no part
of MIME-TYPE."
  (mm-get-part (mu4e-autotask--msg-part-handle mime-type)))

(defun mu4e-autotask-html-content ()
  "Return the text/html body of the current mu4e message.
See `mu4e-autotask-msg-content' for its encoding."
  (mu4e-autotask-msg-content "text/html"))

(defun mu4e-autotask-text-content ()
  "Return the text/plain body of the current mu4e message.
See `mu4e-autotask-msg-content' for its encoding."
  (mu4e-autotask-msg-content "text/plain"))

(defun mu4e-autotask--char-ref-replacement (ref)
  "Return the text that the HTML character reference REF stands for.
The match data must describe REF as matched in
`mu4e-autotask--decode-char-refs'.  A numeric reference to NUL, a surrogate or
a code point above U+10FFFF yields U+FFFD, as in HTML.  Unlike HTML, one to
U+0080-U+009F is never remapped to a Windows-1252 character.  An unsupported
named reference yields REF itself."
  (let ((decimal (match-string 1 ref))
        (hex (match-string 2 ref)))
    (if (or decimal hex)
        (let ((code
               (if decimal
                   (string-to-number decimal)
                 (string-to-number hex 16))))
          (string
           (if (or (zerop code)
                   (> code #x10FFFF)
                   (<= #xD800 code #xDFFF))
               #xFFFD
             code)))
      (pcase (match-string 3 ref)
        ((or "amp" "AMP") "&")
        ((or "lt" "LT") "<")
        ((or "gt" "GT") ">")
        ((or "quot" "QUOT") "\"")
        ("apos" "'")
        (_ ref)))))

(defun mu4e-autotask--decode-char-refs (string)
  "Decode, in a single pass, the HTML character references in STRING.
Only those that `mu4e-autotask-browse-url-matching' documents are decoded.
Unlike HTML, a reference without `;' is never decoded."
  (replace-regexp-in-string
   "&\\(?:#\\([0-9]+\\)\\|#[xX]\\([0-9A-Fa-f]+\\)\\|\\([A-Za-z0-9]+\\)\\);"
   #'mu4e-autotask--char-ref-replacement
   string
   t
   t))

(defun mu4e-autotask--browse-captured-url
    (regexp content description group soft-breaks)
  "Browse the URL captured by REGEXP in CONTENT, and return it.
REGEXP, CONTENT, DESCRIPTION and GROUP are as for
`mu4e-autotask-browse-url-matching'.  Non-nil SOFT-BREAKS also removes
quoted-printable soft line breaks from the capture, which is correct only for
CONTENT still in that transfer encoding."
  (save-match-data
    ;; Bind `case-fold-search' so URL matching does not depend on the calling
    ;; buffer's value.
    (let*
        ((case-fold-search nil)
         ;; Bind the raw capture first: a non-participating GROUP yields nil,
         ;; which must short-circuit before `replace-regexp-in-string' (which
         ;; rejects nil).
         (raw
          (and (string-match regexp content)
               (match-string (or group 1) content)))
         ;; Strip quoted-printable soft breaks before `url' strips bare CR/LF,
         ;; which would otherwise orphan the soft break's `='.
         (unfolded
          (if (and raw soft-breaks)
              (replace-regexp-in-string "=\r?\n" "" raw)
            raw))
         ;; The first CR/LF strip repairs a fold even inside a reference.  The
         ;; last strip follows decoding, as in a browser: it also removes
         ;; decoded tab, CR and LF, and a raw tab still splits a reference.
         (url
          (and unfolded
               (replace-regexp-in-string
                "[\t\r\n]" ""
                (mu4e-autotask--decode-char-refs
                 (replace-regexp-in-string "[\r\n]" "" unfolded))))))
      (if (and url (not (string-empty-p url)))
          (progn
            (message "Opening %s" url)
            (browse-url url)
            url)
        (message "Could not find the %s" (or description "URL"))
        nil))))

(defun mu4e-autotask-browse-url-matching
    (regexp content &optional description group)
  "Browse the URL captured by REGEXP in CONTENT, and return it.
Match REGEXP against CONTENT and pass capture GROUP (default 1) to `browse-url'.
In the captured URL, after the match, quoted-printable soft line breaks (a
trailing = before a newline) and any remaining bare CR/LF are removed;
`;'-terminated decimal and hexadecimal HTML character references, the named
references `&amp;', `&lt;', `&gt;', `&quot;' and `&apos;', and the uppercase
`&AMP;', `&LT;', `&GT;' and `&QUOT;' are decoded; then every tab, CR and LF,
decoded ones included, is removed, as a browser does.  REGEXP can therefore
span the folded lines of a raw message body only when its own URL character
class admits the newline \(e.g. `[^>]'); the cleanup then repairs the captured
fold.  Unlike HTML, a reference without `;' is never decoded, and one to
U+0080-U+009F is never remapped to a Windows-1252 character.  Matching is
case-sensitive regardless of the ambient `case-fold-search'.  Message
\"Opening <url>\" on success.  When REGEXP does not match, or its capture group
is empty or becomes empty after the cleanup, message about the missing
DESCRIPTION (default \"URL\") and return nil."
  (mu4e-autotask--browse-captured-url
   regexp content description group t))

(defun mu4e-autotask-browse-html-url-matching
    (regexp &optional description group)
  "Browse and return the URL captured by REGEXP in the current HTML body.
The body is decoded from its transfer encoding and its Content-Type charset, as
remapped by `mm-charset-override-alist', or as UTF-8 if that charset is absent,
us-ascii or unknown; a charset declared only inside the HTML is not consulted.
REGEXP can therefore contain non-ASCII text, but it matches the HTML source, so
text written there as character references must be matched as such.
DESCRIPTION and GROUP are as for `mu4e-autotask-browse-url-matching', which
this otherwise follows with the body as CONTENT, except that it removes no
quoted-printable soft line breaks, as the decoded body has none left.  Signal a
`user-error' if the message has no text/html part."
  (save-match-data
    (let*
        ((handle (mu4e-autotask--msg-part-handle "text/html"))
         ;; ALLOW-OVERRIDE applies `mm-charset-override-alist', as mu4e's
         ;; default Gnus view does.
         (coding
          (mm-charset-to-coding-system
           (mail-content-type-get
            (mm-handle-type handle) 'charset)
           nil t t)))
      (mu4e-autotask--browse-captured-url
       regexp
       ;; UTF-8 is a superset of ASCII, so it also decodes a mislabelled
       ;; us-ascii or unknown-charset body the way mu4e's HTML view shows it.
       (decode-coding-string
        (mm-get-part handle)
        (if (or (null coding)
                (eq (coding-system-base coding) 'us-ascii))
            'utf-8
          coding))
       description group nil))))

(defun mu4e-autotask-when-body-matches
    (msg regexp action &optional skip-message)
  "Call ACTION with MSG when REGEXP matches the raw message of MSG.
Match REGEXP against `mu4e-autotask-raw-message' of MSG (headers and body).  On
a match, call ACTION with MSG and return its value.  Otherwise message
SKIP-MESSAGE, when it is non-nil, and return nil without calling ACTION.
Matching is case-sensitive.

This guards an action function that should run only for a subset of the messages
its rule matches: a sender that sends several kinds of notification under one
subject, told apart only by a marker somewhere in the raw message."
  ;; Bind `case-fold-search' for a case-sensitive, caller-independent match.
  (let ((case-fold-search nil))
    (if (string-match-p regexp (mu4e-autotask-raw-message msg))
        (funcall action msg)
      (when skip-message
        (message "%s" skip-message))
      nil)))

(defun mu4e-autotask--part-filename-has-suffix-p (part suffix)
  "Return non-nil if the `:filename' of mu4e MIME PART ends with SUFFIX.
The comparison ignores case."
  (string-suffix-p suffix (plist-get part :filename) t))

(defun mu4e-autotask--csv-part-p (part)
  "Return non-nil if mu4e MIME PART has a .csv file name."
  (mu4e-autotask--part-filename-has-suffix-p part ".csv"))

(defun mu4e-autotask--pdf-part-p (part)
  "Return non-nil if mu4e MIME PART has a .pdf file name."
  (mu4e-autotask--part-filename-has-suffix-p part ".pdf"))

(defun mu4e-autotask-csv-part ()
  "Return the first .csv attachment part of the current message.
Only attachment parts are considered, not inline body parts.  Signal a
`user-error' if there is none."
  (or (seq-find
       #'mu4e-autotask--csv-part-p (mu4e-autotask--attachment-parts))
      (user-error "The expected .CSV attachment not found")))

(defun mu4e-autotask-pdf-part ()
  "Return the first .pdf attachment part of the current message, or nil.
Only attachment parts are considered, not inline body parts."
  (seq-find
   #'mu4e-autotask--pdf-part-p (mu4e-autotask--attachment-parts)))

(defun mu4e-autotask-save-part-file (part)
  "Save mu4e message PART to a file and return its path."
  (let ((file-path
         (mu4e-join-paths
          (plist-get part :target-dir) (plist-get part :filename))))
    (mm-save-part-to-file (plist-get part :handle) file-path)
    file-path))

(defun mu4e-autotask-save-csv-part ()
  "Save the first .csv part of the current message and return its path."
  (mu4e-autotask-save-part-file (mu4e-autotask-csv-part)))

(defun mu4e-autotask-for-each-attachment (fn)
  "Call FN with the handle and target path of each attachment of the message.
Only attachment parts are visited, not inline body parts."
  (dolist (part (mu4e-autotask--attachment-parts))
    (funcall fn
             (plist-get part :handle)
             (mu4e-join-paths
              (plist-get part :target-dir)
              (plist-get part :filename)))))

(defun mu4e-autotask--open-file (file)
  "Open FILE in its default application.
Use the program named by `mu4e-autotask-open-file-command'."
  (shell-command
   (concat
    mu4e-autotask-open-file-command " " (shell-quote-argument file))))

(defun mu4e-autotask--delete-file-after-delay (path delay)
  "Delete the file at PATH after DELAY seconds."
  (run-with-timer delay nil #'delete-file path nil))

(defun mu4e-autotask-open-all-attachments (suffix)
  "Save and open every attachment of the message whose name ends with SUFFIX."
  (mu4e-autotask-for-each-attachment
   (lambda (handle path)
     (when (string-suffix-p suffix path t)
       (mm-save-part-to-file handle path)
       (mu4e-autotask--open-file path)
       ;; Delay deletion so the async opener can read the file first; if the
       ;; tunable delay still races, replace it with lsof polling.
       (mu4e-autotask--delete-file-after-delay
        path mu4e-autotask-open-delete-delay)))))

(defun mu4e-autotask--save-part-if-jpg (handle path)
  "Save attachment HANDLE to PATH when PATH names a .jpg file."
  (when (string-suffix-p ".jpg" path t)
    (mm-save-part-to-file handle path)))

(defun mu4e-autotask-download-all-jpgs ()
  "Save every .jpg attachment of the current mu4e message."
  (mu4e-autotask-for-each-attachment
   #'mu4e-autotask--save-part-if-jpg))

;;; Sending templated mail

(cl-defstruct
 (mu4e-autotask-email-template (:copier nil))
 "An email template to be filled out and sent."
 (context
  ""
  :read-only t
  :type string
  :documentation "The mu4e context to use.")
 (to "" :read-only t :type string :documentation "To: field.")
 (subject
  ""
  :read-only t
  :type string
  :documentation "Subject: field.")
 (body "" :read-only t :type string :documentation "Email body."))

;;;###autoload
(defun mu4e-autotask-do-send-email (to success-fn)
  "Ask to send the message in the current compose buffer, to TO.
The \"To:\" field of the email must already be filled out; TO is used only for
the confirmation prompt.  Call SUCCESS-FN only after the message is sent; on a
declined send, discard the compose buffer and signal a `user-error'.  An error
or quit SUCCESS-FN signals is downgraded to a warning: the message is already
sent at that point, so the failure of a follow-up action must not present as a
failed send.  SUCCESS-FN runs at most once.  It can run after this function
has exited non-locally, when the message is resent from the compose buffer
after a failed send, so it must not depend on the caller's dynamic extent.

This is the building block behind `mu4e-autotask-send-email', exposed for action
functions that compose a message themselves (e.g. a forward or reply) and then
want the same confirm-and-send behavior."
  (let ((subject (message-field-value "Subject")))
    (if (y-or-n-p
         (format "Send email to %s with subject %s? " to subject))
        (progn
          ;; Leave the buffer-local hook in place: a failed send leaves the
          ;; compose buffer live, and resending from it must still run
          ;; SUCCESS-FN.  A sent one is only buried, unless
          ;; `message-kill-buffer-on-exit' is set, and resending from it
          ;; must not run SUCCESS-FN again.
          (let ((ran nil))
            (add-hook
             'message-sent-hook
             (lambda ()
               (unless ran
                 (setq ran t)
                 ;; `message-sent-hook' runs after the send but before the
                 ;; send machinery's cleanup; an escaping error or quit
                 ;; would leave the sent message in a re-sendable compose
                 ;; buffer.
                 (condition-case err
                     (funcall success-fn)
                   ((error quit)
                    (display-warning
                     'mu4e-autotask
                     (format
                      "Message sent, but the follow-up action failed: %s"
                      (error-message-string err))
                     :error)))))
             nil
             t))
          (message-send-and-exit))
      ;; The body and attachments leave the compose buffer modified; declining
      ;; the send means discarding it, so kill unconditionally rather than
      ;; prompting a second "kill anyway?" confirmation.
      (let ((message-kill-buffer-query nil))
        (message-kill-buffer))
      (user-error "Cancelled"))))

(defun mu4e-autotask--goto-body-after-secure-tag ()
  "Move point to the start of the message body, past a <#secure> tag there.
mu4e puts the tag that its crypto policy asks for at the top of a composed
message's body, and mml signs or encrypts only what follows the tag."
  (message-goto-body)
  (when (looking-at "<#secure[^\n]*>\n")
    (goto-char (match-end 0))))

;;;###autoload
(defun mu4e-autotask-send-email (template attachments success-fn)
  "Compose and send mail from TEMPLATE, call SUCCESS-FN once it is sent.
TEMPLATE is a `mu4e-autotask-email-template'.  ATTACHMENTS is a list of file
paths to attach.  The template's body goes first in the message body, after any
<#secure> tag at its top, and ends its line; the attachments follow it.
`mu4e-contexts' is nil while the message is composed, so a hook run then, such
as `mu4e-compose-pre-hook' or `mu4e-compose-mode-hook', signals an error if it
switches context; `mu4e-context-current' still returns the template's context in
it.  The confirmation, a declined send and SUCCESS-FN, including when it can
run, work as `mu4e-autotask-do-send-email' describes."
  (mu4e-context-switch
   'force (mu4e-autotask-email-template-context template))
  (let ((to (mu4e-autotask-email-template-to template)))
    ;; mu4e would switch a new draft to a context that matches its nil
    ;; parent, or that `mu4e-compose-context-policy' picks or asks for,
    ;; and would take its draft and Fcc folders from a matching one.
    ;; Hiding the contexts stops both, where binding
    ;; `mu4e-compose-context-policy' to nil would stop only the policy's
    ;; pick or prompt, not a matching context's switch nor its folders.
    ;; The send gets them back: the send hook of newer mu4e, such as
    ;; 1.14.4, switches to the draft's context.
    (let ((mu4e-contexts nil))
      (mu4e-compose-new
       to (mu4e-autotask-email-template-subject template)))
    (mu4e-autotask--goto-body-after-secure-tag)
    (insert (mu4e-autotask-email-template-body template))
    (unless (bolp)
      (insert "\n"))
    (dolist (attachment attachments)
      (mml-attach-file attachment))
    (mu4e-autotask-do-send-email to success-fn)))

;;; Google Calendar events via org-gcal

(declare-function org-gcal-post-at-point "org-gcal")
;; Value-less declarations: org-gcal is a soft dependency loaded at use time.
;; Loading it binds these; the test sandbox, which stubs org-gcal instead of
;; loading it, let-binds them.
(defvar org-gcal-drawer-name)
(defvar org-gcal-calendar-id-property)

(defun mu4e-autotask--trailing-run-start (text chars)
  "Return where the run of CHARS that ends TEXT starts.
CHARS is a list of characters.  Return the length of TEXT if it does not end
in one of them."
  ;; Scan back by hand: a search anchored at the end, such as "\n+\\'", would
  ;; retry at every character of an interior run, in time quadratic in its
  ;; length.
  (let ((end (length text)))
    (while (and (> end 0) (memq (aref text (1- end)) chars))
      (setq end (1- end)))
    end))

(defun mu4e-autotask--trim-blanks (line)
  "Return LINE without leading and trailing blanks, or nil if it is all blank."
  (when-let* ((start (string-match-p "[^ \t]" line)))
    (substring line
               start
               (mu4e-autotask--trailing-run-start line '(?\s ?\t)))))

(defun mu4e-autotask--join-lines (text)
  "Return the lines of TEXT trimmed of blanks and joined with \", \".
Empty lines are dropped, so a line break at either end adds no comma.
Return nil if TEXT is nil or all its lines are empty."
  (when-let* ((lines
               (and text
                    (delq
                     nil
                     (mapcar
                      #'mu4e-autotask--trim-blanks
                      (split-string text "[\r\n]+" t))))))
    (mapconcat #'identity lines ", ")))

(defun mu4e-autotask--sanitize-drawer-line (line)
  "Return LINE made safe for an org-gcal drawer, or nil to drop it.
Drop a line that would close the drawer early; escape a column-zero heading
star with org-gcal's ✱ convention, which its drawer reader converts back to
*, so descriptions round-trip losslessly."
  ;; Org closes drawers case-insensitively regardless of user
  ;; configuration, so the `:END:' match must not depend on the ambient
  ;; `case-fold-search'.
  (let ((case-fold-search t))
    (cond
     ((string-match-p "^[ \t]*:END:[ \t]*$" line)
      nil)
     ((string-prefix-p "*" line)
      (concat "✱" (substring line 1)))
     (t
      line))))

(defun mu4e-autotask--sanitize-drawer-text (text)
  "Return TEXT safe to insert inside an org-gcal drawer."
  ;; A trailing newline, also one left by dropping the lines after it,
  ;; would leave a blank line before the drawer's `:END:' with the caller's
  ;; own newline; trim it.  Interior blank lines are intentional and kept.
  (let ((kept
         (mapconcat #'identity
                    (delq
                     nil
                     (mapcar
                      #'mu4e-autotask--sanitize-drawer-line
                      (split-string text "\n")))
                    "\n")))
    (substring kept
               0
               (mu4e-autotask--trailing-run-start kept '(?\n)))))

(defun mu4e-autotask--line-matching (regexp &rest texts)
  "Return the first line of TEXTS that REGEXP matches, or nil.
TEXTS are searched in order, skipping nil ones.  Matching each line on its
own, rather than with a pattern such as \"^.*X.*\", keeps a very long line
from overflowing the regexp stack."
  (seq-some
   (lambda (text)
     (and text
          (seq-find
           (apply-partially #'string-match-p regexp)
           (string-lines text))))
   texts))

(defun mu4e-autotask--file-setting-line
    (title timestamp location description)
  "Return event text that resembles Emacs or Org file settings, or nil.
TITLE, TIMESTAMP, LOCATION and DESCRIPTION are the text an event's Org entry
is written from; LOCATION and DESCRIPTION may be nil.  Org reads some keyword
lines, such as \"#+ARCHIVE:\" and \"#+PROPERTY:\", anywhere in a file as
settings for the whole file; any DESCRIPTION line whose first non-blank
characters are \"#+\" counts.  Emacs reads file-local variables from
\"Local Variables:\", in any letter case and after any prefix, near the end of a
file, and from \"-*-\" on its first line, which the heading made from TITLE is
in an empty file.  The heading, the location property line and the timestamp
line cannot start with \"#+\".  Return TITLE if it holds \"-*-\", else a line at
fault."
  (let ((case-fold-search t))
    (or (and (string-search "-*-" title) title)
        (mu4e-autotask--line-matching "^[ \t]*#\\+" description)
        (mu4e-autotask--line-matching "Local Variables:"
                                      title
                                      location
                                      timestamp
                                      description))))

(defun mu4e-autotask--kept-drawer-end-line-p (line)
  "Return non-nil if LINE holds \":END:\" and is kept in an org-gcal drawer.
Letter case is matched as `case-fold-search' says."
  (and (string-match-p ":END:" line)
       (mu4e-autotask--sanitize-drawer-line line)))

(defun mu4e-autotask--drawer-end-line
    (title timestamp location description)
  "Return event text that org-gcal could misread as a drawer end, or nil.
TITLE, TIMESTAMP, LOCATION and DESCRIPTION are the text an event's Org entry
is written from; LOCATION and DESCRIPTION may be nil.  org-gcal posts the
drawer text from the timestamp line up to the first \":END:\" as the
description, even mid-line, so one in TIMESTAMP replaces the description with
timestamp text, and one in DESCRIPTION cuts it there, in the event and in the
drawer org-gcal rewrites after a successful post.  That rewrite ends the
property drawer at the first \":END:\" after a \":PROPERTIES:\", searching
from the heading, which unlinks the entry from its event if it comes too
early.  Both searches follow the event buffer's `case-fold-search', which
ignores letter case by default.  In TITLE only an \":END:\" after a
\":PROPERTIES:\" comes too early, but any counts, so as not to depend on the
order of that search.  So return the first line of TITLE, LOCATION or TIMESTAMP
holding \":END:\", or of DESCRIPTION other than one of only \":END:\", which is
dropped from the entry.  An \":END:\" that forms only when org-gcal removes HTML
tags from the description it writes back, under
`org-gcal-strip-html-descriptions', is not caught."
  (let ((case-fold-search t))
    (or (mu4e-autotask--line-matching ":END:"
                                      title
                                      location
                                      timestamp)
        (and description
             (seq-find
              #'mu4e-autotask--kept-drawer-end-line-p
              (string-lines description))))))

(defun mu4e-autotask--unsafe-text-refusal
    (title timestamp location description)
  "Return why event text is unsafe to record, or nil.
TITLE, TIMESTAMP, LOCATION and DESCRIPTION are the text an event's Org entry
is written from; LOCATION and DESCRIPTION may be nil.  Each check is a
function of the four, returning the text at fault, or a regexp matched
against their lines.  The message quotes the first text at fault, cut to 200
columns ending in \"...\" if longer."
  (seq-some
   (pcase-lambda (`(,check . ,refusal))
     (when-let* ((text
                  (if (stringp check)
                      (mu4e-autotask--line-matching check
                                                    title
                                                    location
                                                    timestamp
                                                    description)
                    (funcall check
                             title
                             timestamp
                             location
                             description))))
       (format refusal
               (truncate-string-to-width text 200 nil nil "..."))))
   '((mu4e-autotask--file-setting-line
      . "Event text must not set file-wide settings: %S")
     (mu4e-autotask--drawer-end-line
      .
      "Event text must not hold an :END: that org-gcal misreads: %S")
     ;; Org's agenda evaluates a line starting with "%%(" or "&%%(", and a
     ;; "<%%(...)>" timestamp anywhere in an entry, as Lisp without asking.
     ("%%(" . "Event text must not hold an Org diary sexp: %S")
     ;; Emacs reads a file holding a NUL as binary, without decoding its text,
     ;; and can read an otherwise 7-bit one holding an ESC as ISO-2022; refuse
     ;; all ASCII control characters but tab, line feed and carriage return.
     ("[\0-\010\013\014\016-\037\177]"
      .
      "Event text must not hold a control character: %S")
     ;; Saving a character UTF-8 cannot encode, a raw byte or another one
     ;; beyond Unicode, asks for a coding system; for raw bytes, the raw-text
     ;; default makes the next visit decode the whole file as Latin-1.
     ("[^\0-\U0010FFFF]"
      .
      "Event text must not hold raw bytes or non-Unicode characters: %S"))))

(defun mu4e-autotask--org-gcal-available-p ()
  "Return non-nil when org-gcal can be used to record an event.
Load it on demand, letting a load failure propagate: NOERROR covers org-gcal
being absent, but once it is findable a broken install signals from inside
the load, and that error names the missing dependency, which the caller\='s
generic message cannot.  The `fboundp' fallback covers environments where the
function exists without the package \(e.g. a test stub)."
  (or (require 'org-gcal nil t) (fboundp 'org-gcal-post-at-point)))

(defun mu4e-autotask--require-org-gcal ()
  "Load org-gcal, signaling a `user-error' when it is absent.
A broken org-gcal install signals its own load error instead, naming the
dependency at fault."
  (unless (mu4e-autotask--org-gcal-available-p)
    (user-error "Recording the event requires org-gcal")))

(defun mu4e-autotask--event-buffer (org-file)
  "Return the buffer visiting ORG-FILE, to append an event entry to.
Signal a `user-error' if ORG-FILE does not open in Org mode, killing the
buffer if it was visited only for that check."
  (let* ((existing (buffer-list))
         (buffer (find-file-noselect org-file)))
    (unless (with-current-buffer buffer
              (derived-mode-p 'org-mode))
      (unless (memq buffer existing)
        (kill-buffer buffer))
      (user-error "Event Org file does not open in Org mode: %S"
                  org-file))
    buffer))

(defun mu4e-autotask--single-active-timestamp-p (timestamp)
  "Return non-nil if TIMESTAMP is one active Org timestamp or range alone.
Parse it as org-gcal does.  A repeater makes it nil, as org-gcal would post
only the first occurrence.  So does a square bracket, as org-gcal posts a
drawer timestamp line that does not end in `>' as part of the description.
So does a parse error, which Org 9.6's parser signals for some malformed
timestamps instead of returning nil."
  (and
   (stringp timestamp)
   (not (string-match-p "[][]" timestamp))
   (with-temp-buffer
     (insert timestamp)
     (goto-char (point-min))
     ;; Org's parser matches a repeater unit by `case-fold-search', t
     ;; by default; do not let a caller's binding decide.
     (let ((case-fold-search t))
       (when-let* ((parsed
                    (ignore-errors
                      (org-element-timestamp-parser))))
         (and
          (memq
           (org-element-property :type parsed) '(active active-range))
          (equal
           (org-element-property :raw-value parsed)
           ;; The parse is multibyte; a unibyte TIMESTAMP holding a
           ;; raw byte must still compare equal to it.
           (string-to-multibyte timestamp))
          (not (org-element-property :repeater-type parsed))))))))

;;;###autoload
(cl-defun
 mu4e-autotask-create-org-gcal-event
 (target title timestamp &key location description)
 "Post an event with TITLE and TIMESTAMP to TARGET via org-gcal.
TARGET is a cons (ORG-FILE . CALENDAR-ID) of strings: ORG-FILE names a file that
opens in Org mode, not a directory, and CALENDAR-ID is non-empty, without
whitespace or control characters.  TIMESTAMP is a single active Org timestamp or
time range without a repeater, as org-gcal posts one non-recurring event.  It is
checked only as Org's timestamp parser reads it, as org-gcal does, so not
whether its dates and times exist or whether a range ends after it starts.  Text
in it that the parser skips, such as a time not written as H:MM, does not change
the event time.  LOCATION is the event location and DESCRIPTION its body text.

Trim the lines of TITLE and LOCATION of blanks and join them with a comma and a
space, skipping empty ones; a TITLE of only blanks and line breaks is malformed.
Drop each DESCRIPTION line that is only `:END:', in any letter case and with
optional surrounding blanks, as it would end the drawer holding the description.
Unsafe text is malformed.  Text is unsafe if Emacs or Org would read it, or text
like it, as settings for the whole file: \"-*-\" in TITLE; \"Local Variables:\"
in any letter case in TITLE, LOCATION, TIMESTAMP or DESCRIPTION; and a
DESCRIPTION line whose first non-blank characters are \"#+\".  It is also unsafe
if org-gcal would read it as the end of a drawer, in any letter case: \":END:\"
in TITLE, TIMESTAMP or LOCATION, or in DESCRIPTION other than on a line of its
own.  So is \"%%(\" anywhere in TITLE, LOCATION, TIMESTAMP or DESCRIPTION, which
Org's agenda can evaluate as a diary sexp, running its Lisp without asking.
So is an ASCII control character other than a tab, line feed or carriage return
in TITLE, LOCATION, TIMESTAMP or DESCRIPTION: a NUL makes Emacs read the whole
file as binary, and an ESC can make it decode the file as ISO-2022.  So are raw
undecoded bytes and other characters outside Unicode there, which make Emacs ask
for a coding system when saving the file.  These rules apply to the text as
given.  With `org-gcal-strip-html-descriptions' on for CALENDAR-ID, after
posting the event org-gcal rewrites the description from Google's copy converted
from HTML to plain text, which can form unsafe text, such as \":END:\" from
\":<b>END</b>:\", \"Local Variables:\" from \"Local&nbsp;Variables:\", or a
diary sexp from \"%<b>%</b>(\", which Org's agenda can evaluate.  org-gcal posts
a line-initial ✱ in DESCRIPTION as *.  TITLE becomes an Org heading, so org-gcal
leaves a leading TODO keyword, priority cookie or COMMENT, and trailing tags,
out of the posted title.

Append the entry to ORG-FILE's buffer and leave it unsaved, as org-gcal leaves
its own edits to the entry: saving it would also save the user's unrelated edits
there.  org-gcal then posts it asynchronously: this returns once the request is
sent, org-gcal reports a failed post itself, and it adds the event's ID to the
entry when the post succeeds.  Signal a `user-error', before writing anything,
if an argument value is malformed, if org-gcal is unavailable, or while an Org
capture into ORG-FILE is in progress: aborting the capture deletes the region it
captures into, which would take in an entry appended at its end.  Errors from
org-gcal itself, such as failing to get an access token, can still follow the
write."
 (unless (and (consp target)
              (stringp (car target))
              (stringp (cdr target)))
   (user-error
    "Event target must be a cons of strings (ORG-FILE . CALENDAR-ID): %S"
    target))
 (when (or (string-empty-p (car target))
           (directory-name-p (car target))
           (file-directory-p (car target)))
   (user-error
    "Event Org file must be non-empty and name a file, not a directory: %S"
    (car target)))
 (unless (string-match-p "\\`[[:graph:]]+\\'" (cdr target))
   (user-error (concat
                "Event calendar ID must be non-empty, "
                "without whitespace or control characters: %S")
               (cdr target)))
 (let ((joined-title
        (or (and (stringp title) (mu4e-autotask--join-lines title))
            (user-error
             "Event title must be a string with a non-blank line: %S"
             title))))
   (unless (mu4e-autotask--single-active-timestamp-p timestamp)
     (user-error
      "Event time must be one active Org timestamp or range, no repeater: %S"
      timestamp))
   (unless (string-or-null-p location)
     (user-error "Event location must be a string: %S" location))
   (unless (string-or-null-p description)
     (user-error "Event description must be a string: %S"
                 description))
   (when-let* ((refusal
                (mu4e-autotask--unsafe-text-refusal
                 title timestamp location description)))
     (user-error "%s" refusal))
   ;; Load org-gcal before writing: its drawer and property name
   ;; customizations must be in effect for the entry text.
   (mu4e-autotask--require-org-gcal)
   (when-let* ((visiting (find-buffer-visiting (car target)))
               ((seq-some
                 (lambda (buffer)
                   (and (eq (buffer-base-buffer buffer) visiting)
                        (with-current-buffer buffer
                          (bound-and-true-p org-capture-mode))))
                 (buffer-list))))
     (user-error
      "%s has an org-capture in progress; not recording the event"
      (car target)))
   (with-current-buffer (mu4e-autotask--event-buffer (car target))
     ;; The user may already visit this buffer narrowed and with point
     ;; anywhere; append at the buffer's true end and restore their view.
     ;; The widen must cover `org-gcal-post-at-point', which reads the
     ;; entry at point.
     (save-excursion
       (save-restriction
         (widen)
         (goto-char (point-max))
         (unless (bolp)
           (insert "\n"))
         (insert
          "* "
          joined-title
          "\n"
          ":PROPERTIES:\n"
          ":"
          org-gcal-calendar-id-property
          ": "
          (cdr target)
          "\n")
         (when-let* ((joined-location
                      (mu4e-autotask--join-lines location)))
           (insert ":LOCATION: " joined-location "\n"))
         (insert
          ":END:\n" ":" org-gcal-drawer-name ":\n" timestamp "\n")
         ;; Test the sanitized text, not the raw description: a description
         ;; of only newlines is non-empty yet sanitizes to "", which must
         ;; not be inserted as a blank line before the drawer's `:END:'.
         (when description
           (let ((sanitized
                  (mu4e-autotask--sanitize-drawer-text description)))
             ;; org-gcal drops the timestamp line and up to two newlines
             ;; after it when posting, expecting the blank line its own
             ;; writer puts there; without one it drops a leading blank
             ;; description line.
             (unless (string-empty-p sanitized)
               (insert "\n" sanitized "\n"))))
         (insert ":END:\n")
         (org-gcal-post-at-point))))))

;;; iCalendar RSVP

(defun mu4e-autotask--find-mime-handle (handle mime-type)
  "Return the first leaf of the MIME HANDLE tree with MIME-TYPE, or nil.
A handle whose car is a string is a multipart; recurse into its children."
  (if (stringp (car handle))
      (seq-some
       (lambda (child)
         (mu4e-autotask--find-mime-handle child mime-type))
       (cdr handle))
    (when (string= mime-type (mm-handle-media-type handle))
      handle)))

(defun mu4e-autotask--dissect-message (msg)
  "Return the MIME handle tree of mu4e message MSG read from its file."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally (mu4e-message-readable-path msg))
    (mm-dissect-buffer t)))

(defmacro mu4e-autotask--with-mime-handle (spec &rest body)
  "Bind a fresh MIME handle from a message file and run BODY.
SPEC is (VAR MSG MIME-TYPE): bind VAR to the first MIME-TYPE leaf of MSG's
dissected message file.  Dissecting the file anew keeps the handle live
regardless of any stale cached view state.  All dissected parts are destroyed
when BODY exits, so VAR must not escape BODY.  Signal a `user-error' when the
message has no MIME-TYPE part."
  (declare (indent 1) (debug ((symbolp form form) body)))
  (let ((dissected (make-symbol "dissected"))
        (mtype (make-symbol "mime-type"))
        (var (nth 0 spec))
        (msg (nth 1 spec))
        (mime-type (nth 2 spec)))
    `(let ((,dissected (mu4e-autotask--dissect-message ,msg))
           (,mtype ,mime-type))
       (unwind-protect
           (let ((,var
                  (or (mu4e-autotask--find-mime-handle
                       ,dissected ,mtype)
                      (user-error "No %s part in this message"
                                  ,mtype))))
             ,@body)
         (mm-destroy-parts ,dissected)))))

(defun mu4e-autotask--icalendar-read-status ()
  "Prompt for the RSVP status of a calendar invitation.
Return one of the symbols `accepted', `tentative' or `declined'; signal a
`user-error' when quit is chosen."
  (pcase (car
          (read-multiple-choice
           "RSVP to this invitation? "
           '((?a "accept")
             (?t "tentative")
             (?d "decline")
             (?q "quit"))))
    (?a 'accepted)
    (?t 'tentative)
    (?d 'declined)
    (_ (user-error "RSVP cancelled"))))

(defun mu4e-autotask--icalendar-organizer (msg event)
  "Return the organizer email address of EVENT from invitation MSG.
Fall back to the Reply-To and From addresses of MSG; signal a `user-error'
when no address is found."
  (let ((organizer (gnus-icalendar-event:organizer event)))
    (or (and organizer (not (zerop (length organizer))) organizer)
        (mu4e-contact-email (car (mu4e-message-field msg :reply-to)))
        (mu4e-contact-email (car (mu4e-message-field msg :from)))
        (user-error "Cannot find the meeting organizer"))))

(defun mu4e-autotask--icalendar-fill-reply-buffer (reply)
  "Return a fresh buffer holding the iTIP REPLY text.
Each RSVP gets its own buffer rather than sharing gnus-icalendar's: the
draft attaches the buffer by name and mml reads it only at send time, so a
shared buffer would let a draft surviving past the flow mail a later
invitation's reply.  Fold lines longer than 75 octets in the UTF-8 wire
encoding, per RFC 5545 section 3.1, splitting only between characters.
REPLY is decoded text: `gnus-icalendar-with-decoded-handle' already applied
the part's charset."
  (with-current-buffer (generate-new-buffer " *mu4e-autotask-rsvp*")
    (insert reply)
    (goto-char (point-min))
    ;; RFC 5545 limits the physical line, so a continuation's leading fold
    ;; space counts toward its 75 octets.  `string-bytes' of a one-character
    ;; string equals the character's UTF-8 width, the encoding the part is
    ;; attached in.
    (while (not (eobp))
      (let ((octets 0))
        (while-let (((not (eolp)))
                    (width (string-bytes (string (char-after))))
                    ((<= (+ octets width) 75)))
          (cl-incf octets width)
          (forward-char))
        (if (eolp)
            (forward-line 1)
          (insert "\n ")
          (forward-line 0))))
    (current-buffer)))

(defun mu4e-autotask--icalendar-build-reply (handle event status)
  "Return the iTIP STATUS reply text to the invitation EVENT, or nil.
HANDLE is the text/calendar MIME handle EVENT was parsed from.  Emacs 31's
reply builder calls `string-match' on SUMMARY although it is optional, so
when EVENT has none, supply an empty one in the decoded copy of HANDLE and
strip it from the reply."
  (let ((gnus-icalendar-additional-identities
         (mu4e-personal-addresses 'no-regexp))
        (summary-missing (null (gnus-icalendar-event:summary event))))
    (gnus-icalendar-with-decoded-handle
     handle
     (when summary-missing
       (goto-char (point-min))
       (let ((case-fold-search t))
         (re-search-forward "^BEGIN:VEVENT\r?\n"))
       (insert "SUMMARY:\n"))
     (when-let* ((built
                  (gnus-icalendar-event-reply-from-buffer
                   (current-buffer)
                   status
                   (gnus-icalendar-identities))))
       (if summary-missing
           ;; Builders render the placeholder as "SUMMARY:" (Emacs 31) or
           ;; "SUMMARY:<Status>: " (older).
           (replace-regexp-in-string "^SUMMARY:.*\n" "" built t t)
         built)))))

;; This intentionally parallels mu4e's own `mu4e-icalendar-reply' rather
;; than delegating to it: loading mu4e-icalendar installs global advice on
;; `gnus-icalendar-reply'; its gnus-icalendar org-capture/diary side effects
;; would record the event before the send is confirmed, conflicting with the
;; org-gcal recording here; and it neither returns the organizer nor leaves
;; the compose buffer current as `mu4e-autotask-do-send-email' requires.
(defun mu4e-autotask--icalendar-compose-rsvp (msg handle event status)
  "Compose the iTIP STATUS reply to the invitation EVENT from MSG.
HANDLE is the text/calendar MIME handle the reply is built from.  Leave the
compose buffer current and return the organizer address the reply goes to."
  (let* ((reply
          (mu4e-autotask--icalendar-build-reply handle event status))
         (organizer (mu4e-autotask--icalendar-organizer msg event))
         (message-signature nil)
         (message-cite-function #'mu4e-message-cite-nothing))
    (unless reply
      (user-error "Cannot build the iTIP reply for this invitation"))
    (let ((reply-buffer
           (mu4e-autotask--icalendar-fill-reply-buffer reply))
          (hook-installed nil))
      ;; Until the kill-buffer-hook below ties REPLY-BUFFER's lifetime to
      ;; the draft, an error from `mu4e-compose-reply-to' or the mml calls
      ;; would orphan it; kill it on such a non-local exit.
      (unwind-protect
          (progn
            ;; mu4e bug: `mu4e--view-add-mime-icons' assumes every
            ;; `gnus-data' text property holds an MM handle, but the
            ;; gnus-icalendar RSVP buttons store (HANDLE STATUS EVENT)
            ;; there, so the citation render inside the reply compose
            ;; crashes on any text/calendar message.  The icons are
            ;; cosmetic; skip the pass.
            (if (fboundp 'mu4e--view-add-mime-icons)
                (cl-letf (((symbol-function
                            'mu4e--view-add-mime-icons)
                           #'ignore))
                  (mu4e-compose-reply-to organizer))
              (mu4e-compose-reply-to organizer))
            (mu4e-autotask--goto-body-after-secure-tag)
            (mml-insert-multipart "alternative")
            (mml-insert-empty-tag 'part 'type "text/plain")
            ;; A charset inside the type string is not mml's charset: mml
            ;; would encode the part in one it picks and append that too.
            (mml-insert-empty-tag
             'part
             'type
             "text/calendar; method=REPLY"
             'charset
             "utf-8"
             'buffer
             (buffer-name reply-buffer))
            ;; mml reads the attached buffer at send time, so the reply
            ;; buffer must live exactly as long as the draft; kill them
            ;; together.
            (add-hook 'kill-buffer-hook
                      (lambda ()
                        (when (buffer-live-p reply-buffer)
                          (kill-buffer reply-buffer)))
                      nil t)
            (setq hook-installed t))
        (unless hook-installed
          (when (buffer-live-p reply-buffer)
            (kill-buffer reply-buffer)))))
    organizer))

(defun mu4e-autotask--icalendar-rsvp (msg)
  "Run the built-in RSVP flow for the calendar invitation in MSG."
  (mu4e-autotask--with-mime-handle (handle msg "text/calendar")
    (let ((event
           (gnus-icalendar-event-from-handle
            handle (mu4e-personal-addresses 'no-regexp))))
      (unless (and event (gnus-icalendar-event-request-p event))
        (user-error "Not a calendar meeting request"))
      ;; gnus-icalendar derives the reply attendee's CN from the
      ;; `user-full-name' variable; an empty name yields an empty CN, which
      ;; Emacs 31's stricter icalendar validation rejects when building the
      ;; reply.  Require the name up front so the failure is an actionable
      ;; message rather than an obscure validation error after prompting.
      (unless (and user-full-name
                   (not (string-blank-p user-full-name)))
        (user-error
         "Sending a calendar RSVP requires setting `user-full-name'"))
      ;; Capture the event fields as plain strings: HANDLE, and the EVENT
      ;; derived from it, belong to the enclosing macro, so the send success
      ;; function must not close over them.
      (let*
          ((status (mu4e-autotask--icalendar-read-status))
           ;; SUMMARY is optional in RFC 5545.
           (title
            (or (mu4e-autotask--join-lines
                 (gnus-icalendar-event:summary event))
                (mu4e-autotask--join-lines
                 (mu4e-message-field msg :subject))
                "(no title)"))
           (time (gnus-icalendar-event:org-timestamp event))
           (description (gnus-icalendar-event:description event))
           (location (gnus-icalendar-event:location event))
           ;; Capture the target function in effect when the user answered
           ;; the prompt: the send success function below must not re-read
           ;; the variable, which could change before the hook fires.
           (target-fn mu4e-autotask-icalendar-event-target-function)
           (recording (and target-fn (not (eq status 'declined))))
           (refusal
            (and
             recording
             (cond
              ;; org-gcal posts no recurrence, so it would record only
              ;; the first occurrence.
              ((gnus-icalendar-event:recurring-p event)
               "Cannot record a recurring event with org-gcal")
              ((mu4e-autotask--unsafe-text-refusal
                title time location description))
              ((not (mu4e-autotask--org-gcal-available-p))
               "Recording the event requires org-gcal")))))
        ;; An RSVP must not go out only for the recording to fail.  But the
        ;; target function may decline this message (returning nil), in which
        ;; case nothing would be recorded.  Signaling an error rather than
        ;; offering to send the RSVP without recording is a deliberate design
        ;; decision: with a target, an accepted invitation is meant to be
        ;; recorded, and one that cannot be is to be answered another way.
        (when (and refusal (funcall target-fn msg))
          (user-error "%s" refusal))
        (mu4e-autotask-do-send-email
         (mu4e-autotask--icalendar-compose-rsvp
          msg handle event status)
         (lambda ()
           ;; Resolve the target only after the send is confirmed: the target
           ;; function may have side effects, so a cancelled send must not run
           ;; it, nor a refusal rerun it after it returned nil above.
           (when-let* ((target
                        (and recording
                             (not refusal)
                             (funcall target-fn msg))))
             (mu4e-autotask-create-org-gcal-event
              target
              title
              time
              :description description
              :location location))))))))

(provide 'mu4e-autotask)
;;; mu4e-autotask.el ends here
