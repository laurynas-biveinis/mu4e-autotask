;;; mu4e-autotask.el --- Email automation for mu4e -*- lexical-binding: t -*-
;; jscpd:ignore-start

;; Copyright (C) 2026 Laurynas Biveinis

;; Author: Laurynas Biveinis <laurynas.biveinis@gmail.com>
;; Assisted-by: Claude Code:claude-opus-4-8
;; Assisted-by: Claude Code:claude-fable-5
;; Assisted-by: Claude Code:claude-opus-5-5
;; Assisted-by: Claude Code:claude-opus-5-6
;; Assisted-by: Codex:gpt-6
;; Version: 1.1.1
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
;; optional third-party org-gcal which is loaded on demand.
(require 'gnus-icalendar)
;; New in Emacs 31, whose iCalendar parser loads it only when first used.
(require 'icalendar-recur nil t)
(require 'gnus-art)
(require 'org)
(require 'org-element)
(require 'mm-decode)
(require 'mm-archive)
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
When non-nil, dispatching a message that mu flagged `calendar' and that no rule
in `mu4e-autotask-rules' matched runs the built-in invitation handler: prompt
for accept / tentative / decline, compose the iTIP reply to the meeting
organizer, and confirm before sending.  An invitation whose message file
`mu4e-autotask-msg-content' would refuse as unsupported, such as one with an
encrypted or opaque-signed S/MIME part, is refused before the prompt without
being decrypted.  So is one whose start or end is unreadable, whose DURATION is
not positive or is overlong, which gives the start or end of the event twice,
which mixes dates with times, or which has a TZID on a date or UTC time.  The
handler rejoins UTF-8 characters split across lines.  On Emacs 31, an invitation
with bytes it still cannot decode is refused before the prompt.  The handler
switches to the reply's mu4e context, asking for one before the prompt if
`mu4e-compose-context-policy' says to.  Hooks run while the reply is composed
see `mu4e-contexts' as nil; `mu4e-context-current' still returns the reply's
context in them.  The reply answers as the address it is sent From; when the
invitation lists you only under other of your addresses, the handler asks about
each whether to send it From that address rather than as a new attendee.  No
RSVP is sent if the invitation's organizer, the event or occurrence it is for or
whether it lists you cannot be read, if Gnus would leave your answer out of it,
or if it would answer only one of several events in the invitation."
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
is not sent when accepting, also tentatively, an invitation to a recurring
event, which org-gcal cannot create, one whose time zone Emacs cannot read, one
that ends before it starts, or one whose title, location or description holds
text that `mu4e-autotask-create-org-gcal-event' refuses as unsafe, and when
org-gcal is missing or fails to load.  A nil return lifts these refusals.  An
event with neither DTEND nor DURATION is recorded as lasting one day if it is
all-day or starts at local midnight, and as ending when it starts otherwise.
Any other refusal from `mu4e-autotask-create-org-gcal-event', such as for a
malformed target or an Org capture into the file in progress, is shown as a
warning after the RSVP has been sent.  Declined invitations never create events,
and the function is not called for them.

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
  (when (and (plist-get rule :sender-exact) (plist-get rule :sender-match))
    (user-error "Both :sender-exact and :sender-match set in rule: %s" rule))
  (when (and (plist-get rule :subject-exact) (plist-get rule :subject-match))
    (user-error "Both :subject-exact and :subject-match set in rule: %s" rule))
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
  (let ((sender (mu4e-contact-email (car (mu4e-message-field msg :from))))
        (subject (mu4e-message-field msg :subject)))
    ;; From is a mandatory header (RFC 5322); a message without a parseable
    ;; sender is malformed, not ordinary input, so assert the invariant rather
    ;; than raise a `user-error'.  A missing Subject, by contrast, is normal and
    ;; `mu4e-message-field' already maps it to the empty string.
    (cl-assert (stringp sender))
    (let ((matches
           (seq-filter
            (lambda (rule)
              (and (mu4e-autotask--sender-matches-rule rule sender)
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

(defun mu4e-autotask--check-encodings (handles)
  "Signal a `user-error' unless this package decodes each part of HANDLES.
HANDLES is a MIME handle tree, as `mu4e-autotask--mime-leaves' takes.  A part is
checked by the transfer encoding Gnus recorded for it, not by its header as
written, so a value Gnus reads as none or as an RFC 2045 encoding is accepted
and decoded as Gnus reads it.  Examples are \"nil\" in any letter case and a
single-part message's top-level header written as an RFC 2047 encoded word,
which mu4e's view decodes before dissecting.  An attached message/rfc822 part is
also refused if any line of it, as stored, declares a transfer encoding that RFC
2045 does not define, as `mu4e-autotask--refuse-unsupported-encodings' checks."
  ;; mu4e lists handles that Gnus's dissection of the view also holds.
  (dolist (handle (seq-uniq (mu4e-autotask--mime-leaves handles) #'eq))
    ;; Gnus records a part without the header, or with the value nil, as nil.
    (when-let* ((encoding (mm-handle-encoding handle)))
      (mu4e-autotask--check-transfer-encoding (symbol-name encoding)))
    ;; Gnus dissects an attached message only to show it inline.  Read its
    ;; lines as stored, as a message file's are.
    (when (equal (mm-handle-media-type handle) "message/rfc822")
      (with-current-buffer (mm-handle-buffer handle)
        (mu4e-autotask--refuse-unsupported-encodings)))))

(defun mu4e-autotask--view-mime-parts ()
  "Return `mu4e-view-mime-parts' after checking the viewed message's encodings.
Signal a `user-error' if a part of the message, or a line of an attached
message, declares a transfer encoding that RFC 2045 does not define, as
`mu4e-autotask--check-encodings' reads it.  When mu4e lists any part, check
those and every part of the variable `gnus-article-mime-handles', Gnus's
dissection of the viewed message, which also holds parts mu4e does not list,
such as the non-root parts of a multipart/related."
  (let ((parts (mu4e-view-mime-parts)))
    ;; Outside a view no part is listed, and `gnus-article-mime-handles' does
    ;; not describe the message.  The listed parts are checked too because
    ;; mu4e's xwidget renderer leaves that variable unset.
    (when parts
      (mu4e-autotask--check-encodings
       (cons
        gnus-article-mime-handles
        (mapcar (lambda (part) (plist-get part :handle)) parts))))
    parts))

(defun mu4e-autotask--check-part-content (handle)
  "Signal a `user-error' if MIME HANDLE does not hold its own content.
Such a part is a message/external-body one, which only refers to its content."
  (when (equal (mm-handle-media-type handle) "message/external-body")
    (user-error "Unsupported Content-Type: message/external-body")))

(defun mu4e-autotask--attachment-parts ()
  "Return the attachment parts of the current mu4e message.
Filters `mu4e-autotask--view-mime-parts' to the parts mu4e marks as
attachment-like, excluding inline body parts (those for which mu4e invents a
filename and leaves `:attachment-like' nil).  Every returned part has a non-nil
string `:filename', so callers may match against it with `string-suffix-p'
without a nil guard.  Signal a `user-error' if any of them does not hold its own
content, as `mu4e-autotask--check-part-content' defines."
  (let ((parts
         (seq-filter
          #'mu4e-autotask--attachment-like-p (mu4e-autotask--view-mime-parts))))
    (dolist (part parts parts)
      (mu4e-autotask--check-part-content (plist-get part :handle)))))

(defun mu4e-autotask-raw-message (msg)
  "Return the raw contents of mu4e message MSG as a unibyte string.
Read the file literally, without coding-system decoding or end-of-line
conversion, so the returned bytes match the message as stored on disk.
Body parts keep their Content-Transfer-Encoding, such as quoted-printable
or base64; `mu4e-autotask-msg-content' returns a part of the current
message with it undone."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally (mu4e-message-readable-path msg))
    (buffer-string)))

(defun mu4e-autotask--mime-leaves (handles)
  "Return the leaf handles of the MIME HANDLES tree, in order.
HANDLES is a leaf, whose car is its buffer, a multipart, whose car is its type,
or a list of such handles, as `mm-merge-handles' returns for a message with an
attached message shown inline."
  (if (bufferp (car handles))
      (list handles)
    (mapcan
     (lambda (handle)
       (unless (stringp handle)
         (mu4e-autotask--mime-leaves handle)))
     handles)))

(defconst mu4e-autotask--smime-types
  '("application/pkcs7-mime" "application/x-pkcs7-mime")
  "The MIME types of S/MIME parts that enclose their content.
A clear-signed message's detached signature part is not one: the content it
signs is an ordinary part.")

(defconst mu4e-autotask--transfer-encodings
  '("7bit" "8bit" "binary" "quoted-printable" "base64")
  "The transfer encodings that RFC 2045 defines, which this package decodes.")

(defun mu4e-autotask--check-transfer-encoding (encoding)
  "Signal a `user-error' unless this package decodes transfer ENCODING.
ENCODING is a Content-Transfer-Encoding value, a string in any letter case."
  (unless (member (downcase encoding) mu4e-autotask--transfer-encodings)
    (user-error "Unsupported Content-Transfer-Encoding: %s" encoding)))

(defun mu4e-autotask--refuse-unsupported-encodings ()
  "Signal a `user-error' if the current buffer declares an unsupported encoding.
That is a Content-Transfer-Encoding that RFC 2045 does not define, on any line
of the buffer, in a part header or not."
  (dolist (encoding (mail-fetch-field "content-transfer-encoding" nil nil t))
    (mu4e-autotask--check-transfer-encoding (mail-header-strip-cte encoding))))

(defun mu4e-autotask--refuse-unsupported-parts ()
  "Signal a `user-error' if the message in the current buffer is unsupported.
This package supports neither S/MIME parts that enclose their content nor
transfer encodings that RFC 2045 does not define.  The message is unsupported
if any line of it, in a part header or not, declares a Content-Type in
`mu4e-autotask--smime-types', an application/octet-stream Content-Type with an
`smime-type' parameter, or a Content-Transfer-Encoding that RFC 2045 does not
define.  Checking every line, including one quoted in a body or an attached
message, needs no MIME parsing and covers every part header Gnus reads."
  (mu4e-autotask--refuse-unsupported-encodings)
  (dolist (type (mail-fetch-field "content-type" nil nil t))
    (let ((ctl (mail-header-parse-content-type type)))
      (when (member (car ctl) mu4e-autotask--smime-types)
        (user-error "Unsupported Content-Type: %s" (car ctl)))
      ;; The parameter marks S/MIME data sent as a generic attachment.
      (when (and (equal (car ctl) "application/octet-stream")
                 (assq 'smime-type (cdr ctl)))
        (user-error "Unsupported S/MIME part")))))

(defun mu4e-autotask--dissect-message (msg)
  "Return the MIME handle tree of mu4e message MSG read from its file.
Remove the file's CRs first, as mu4e's view does: Gnus finds the header/body
separator and multipart boundaries only on LF-terminated lines.  Signal a
`user-error' if the message is unsupported, as
`mu4e-autotask--refuse-unsupported-parts' defines.  Do not decrypt or verify
any part, or unpack an archive part."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally (mu4e-message-readable-path msg))
    (article-remove-cr)
    (mu4e-autotask--refuse-unsupported-parts)
    ;; Dissect only the part headers checked above: decrypting would
    ;; dissect new ones, and decrypting or verifying may prompt.  Unpacking
    ;; an archive would run an external decoder and add the extracted files
    ;; as parts the check never saw.  Keep an open view's `cid:' lookups on
    ;; its own live handles.
    (let ((mm-decrypt-option 'never)
          (mm-verify-option 'never)
          (mm-archive-decoders nil)
          (mm-content-id-alist nil))
      (mm-dissect-buffer t))))

(defmacro mu4e-autotask--with-dissected-message (spec &rest body)
  "Bind the MIME handle tree of a message file and run BODY.
SPEC is (VAR MSG): bind VAR to the dissected file of MSG.  All dissected parts
are destroyed when BODY exits, so no handle in VAR may be used after BODY."
  (declare (indent 1) (debug ((symbolp form) body)))
  `(let ((,(car spec) (mu4e-autotask--dissect-message ,(cadr spec))))
     (unwind-protect
         (progn
           ,@body)
       (mm-destroy-parts ,(car spec)))))

(defmacro mu4e-autotask--with-mime-handle (spec &rest body)
  "Bind a fresh MIME handle from a message file and run BODY.
SPEC is (VAR MSG MIME-TYPE): bind VAR to the first MIME-TYPE leaf of MSG's
dissected message file.  Dissecting the file anew keeps the handle live
regardless of any stale cached view state.  VAR is valid only within BODY, as
for `mu4e-autotask--with-dissected-message'.  Signal a `user-error' when the
message has no MIME-TYPE part."
  (declare (indent 1) (debug ((symbolp form form) body)))
  (let ((dissected (make-symbol "dissected"))
        (mtype (make-symbol "mime-type"))
        (var (nth 0 spec))
        (msg (nth 1 spec))
        (mime-type (nth 2 spec)))
    `(mu4e-autotask--with-dissected-message (,dissected ,msg)
       (let* ((,mtype ,mime-type)
              (,var
               (or (seq-find
                    (lambda (handle)
                      (string= ,mtype (mm-handle-media-type handle)))
                    (mu4e-autotask--mime-leaves ,dissected))
                   (user-error "No %s part in this message" ,mtype))))
         ,@body))))

(defun mu4e-autotask--msg-part-handle (mime-type)
  "Return the MIME handle of the first current message part with MIME-TYPE.
Signal a `user-error' if the message has no part of MIME-TYPE or has a part in a
transfer encoding that RFC 2045 does not define, as
`mu4e-autotask--check-encodings' reads it."
  (plist-get
   (or (seq-find
        (lambda (part)
          (string= mime-type (plist-get part :mime-type)))
        (mu4e-autotask--view-mime-parts))
       (user-error "No %s part in this message" mime-type))
   :handle))

(defun mu4e-autotask-msg-content (mime-type)
  "Return the body of the first current message part with MIME-TYPE.
Its transfer encoding is undone but its charset is not: the value is a unibyte
string in the part's charset.  As in mu4e's view, CRs are removed from the
message before transfer decoding: each line's trailing CRs are deleted and any
remaining CR becomes a newline.  Signal a `user-error' if the message has no
part of MIME-TYPE or has a part in a transfer encoding that RFC 2045 does not
define.  When the message is read from its file, also signal one if any line of
the file, even in a body or an attached message, declares such an encoding, an
S/MIME application/pkcs7-mime or application/x-pkcs7-mime part, or an
application/octet-stream part with an `smime-type' parameter.  The message is
read from its file when `mu4e-view-mime-parts' lists no part: outside a mu4e
view, as in the headers buffer, and in a view of a single-part message whose
Content-Type is absent or is text/plain without a `format' parameter.  A
message read from its file is not decrypted.  A view part's transfer encoding
is checked as Gnus reads it there, so one it reads as none, such as \"nil\", is
decoded unchanged, not refused.  In an attached message, every line declaring
an encoding is checked, as in the file."
  (if (mu4e-view-mime-parts)
      (mm-get-part (mu4e-autotask--msg-part-handle mime-type))
    ;; mu4e lists no part for a single-part message whose Content-Type is
    ;; absent or is text/plain without a `format' parameter.
    (let ((msg (mu4e-message-at-point)))
      (mu4e-autotask--with-mime-handle (handle msg mime-type)
        (mm-get-part handle)))))

(defun mu4e-autotask-html-content ()
  "Return the text/html body of the current mu4e message.
See `mu4e-autotask-msg-content' for its encoding and the errors it signals."
  (mu4e-autotask-msg-content "text/html"))

(defun mu4e-autotask-text-content ()
  "Return the text/plain body of the current mu4e message.
See `mu4e-autotask-msg-content' for its encoding and the errors it signals."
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
           (if (or (zerop code) (> code #x10FFFF) (<= #xD800 code #xDFFF))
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

(defun mu4e-autotask--trim (text chars)
  "Return TEXT without leading and trailing CHARS, or nil if nothing is left.
CHARS is a list of characters."
  (when-let* ((start
               (cl-position-if-not (lambda (char) (memq char chars)) text)))
    (substring text start (mu4e-autotask--trailing-run-start text chars))))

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
    (let* ((case-fold-search nil)
           ;; Bind the raw capture first: a non-participating GROUP yields nil,
           ;; which must short-circuit before `replace-regexp-in-string' (which
           ;; rejects nil).
           (raw
            (and (string-match regexp content)
                 (match-string (or group 1) content)))
           ;; Strip quoted-printable soft breaks before stripping bare CR/LF,
           ;; which would otherwise orphan the soft break's `='.
           (unfolded
            (if (and raw soft-breaks)
                (replace-regexp-in-string "=\r?\n" "" raw)
              raw))
           ;; The first CR/LF strip repairs a fold even inside a reference.  The
           ;; last strip follows decoding, as in a browser: it also removes
           ;; decoded tab, CR and LF, and a raw tab still splits a reference.
           (decoded
            (and unfolded
                 (replace-regexp-in-string
                  "[\t\r\n]" ""
                  (mu4e-autotask--decode-char-refs
                   (replace-regexp-in-string "[\r\n]" "" unfolded)))))
           (url
            (and decoded
                 (mu4e-autotask--trim decoded (number-sequence 0 ?\s)))))
      (if url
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
`&AMP;', `&LT;', `&GT;' and `&QUOT;' are decoded.  As in a browser, all tabs,
CRs and LFs are then removed and spaces and C0 control characters
\(U+0000-U+001F) are trimmed from both ends.  REGEXP can span the folded lines
of a raw message body only when its URL character class admits the newline
\(e.g. `[^>]').  The cleanup then repairs the fold.  Unlike HTML, a reference
without `;' is never decoded, and one to U+0080-U+009F is never remapped to a
Windows-1252 character.  Matching is case-sensitive regardless of the ambient
`case-fold-search'.  Message \"Opening <url>\" on success.  When REGEXP does not
match, or its capture group is empty or becomes empty after cleanup, message
about the missing DESCRIPTION (default \"URL\") and return nil.

In unencoded or already decoded text, soft-break removal drops a literal
`=' before a captured newline.  No other quoted-printable escapes are
decoded.  In a quoted-printable body, REGEXP must match `=3D' for `=', and
the browsed URL retains `=3D'.

To match the transfer-decoded body, use
`mu4e-autotask-browse-html-url-matching' for HTML.  For plain text, pass the
result of `mu4e-autotask-text-content' as CONTENT and exclude newlines from
the URL capture."
  (mu4e-autotask--browse-captured-url regexp content description group t))

(defun mu4e-autotask--part-coding (handle &optional require-charset)
  "Return the coding system to decode the text of MIME HANDLE with.
It is that of the Content-Type charset, as remapped by
`mm-charset-override-alist', or UTF-8 if that charset is absent, us-ascii or
unknown.  If REQUIRE-CHARSET is non-nil, return nil for an absent or unknown
charset."
  ;; ALLOW-OVERRIDE applies `mm-charset-override-alist', as mu4e's default
  ;; Gnus view does to text and HTML.
  (let ((coding
         (mm-charset-to-coding-system
          (mail-content-type-get (mm-handle-type handle) 'charset) nil t t)))
    ;; UTF-8 is a superset of ASCII, so it also decodes a mislabelled us-ascii
    ;; or unknown-charset part the way that view shows text and HTML.
    (cond
     ((null coding)
      (unless require-charset
        'utf-8))
     ((eq (coding-system-base coding) 'us-ascii)
      'utf-8)
     (t
      coding))))

(defun mu4e-autotask--part-text (handle)
  "Return MIME HANDLE's text, decoded from its transfer encoding and charset.
Use the coding system of `mu4e-autotask--part-coding'."
  (decode-coding-string
   (mm-get-part handle) (mu4e-autotask--part-coding handle)))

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
`user-error' if the message has no text/html part or has a part in a transfer
encoding that RFC 2045 does not define, as Gnus reads it in mu4e's view, or an
attached message with a line declaring one."
  (save-match-data
    (mu4e-autotask--browse-captured-url
     regexp
     (mu4e-autotask--part-text (mu4e-autotask--msg-part-handle "text/html"))
     description
     group
     nil)))

(defun mu4e-autotask--decoded-text-part-matches-p (msg regexp)
  "Return non-nil if REGEXP matches a decoded text part of MSG.
Match the text of each text part, as `mu4e-autotask--part-text' decodes it, to
complement a match against `mu4e-autotask-raw-message' of MSG.  Signal a
`user-error' when MSG is unsupported, as
`mu4e-autotask--refuse-unsupported-parts' defines."
  ;; Keep Gnus's diagnostics on malformed encodings out of the echo area.
  (let ((inhibit-message t))
    (mu4e-autotask--with-dissected-message (dissected msg)
      (seq-find
       (lambda (handle)
         (and (string-prefix-p "text/" (mm-handle-media-type handle))
              (string-match-p regexp (mu4e-autotask--part-text handle))))
       (mu4e-autotask--mime-leaves dissected)))))

(defun mu4e-autotask-when-body-matches
    (msg regexp action &optional skip-message)
  "Call ACTION with MSG when REGEXP matches the headers or body of MSG.
Match REGEXP against `mu4e-autotask-raw-message' of MSG and, failing that,
against the text of each text part, decoded from its transfer encoding and
charset.  Matching is case-sensitive.  On a match, call ACTION with MSG and
return its value.  Otherwise message SKIP-MESSAGE, when it is non-nil, and
return nil without calling ACTION.  When the raw match misses, signal a
`user-error' if any line of MSG, even in a body or an attached message, declares
an S/MIME application/pkcs7-mime or application/x-pkcs7-mime part, an
application/octet-stream part with an `smime-type' parameter, or a transfer
encoding that RFC 2045 does not define.

REGEXP can contain non-ASCII text, which matches in text parts; headers are
matched only as stored.  A text part is decoded as the HTML body is for
`mu4e-autotask-browse-html-url-matching', so a charset declared only inside
HTML is not consulted, and an HTML part is matched as its source: text written
there as character references must be matched as such.  Only raw bytes are
matched in an encrypted part, which is not decrypted, and in an attached
message (message/rfc822), such as a forwarded message.

This guards an action function that should run only for a subset of the messages
its rule matches: a sender that sends several kinds of notification under one
subject, told apart only by a marker somewhere in the message."
  ;; Bind `case-fold-search' for a case-sensitive, caller-independent match.
  (let ((case-fold-search nil))
    (if (or (string-match-p regexp (mu4e-autotask-raw-message msg))
            (mu4e-autotask--decoded-text-part-matches-p msg regexp))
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
`user-error' if there is none or the message has a part in a transfer encoding
that RFC 2045 does not define, as Gnus reads it in mu4e's view, or an attached
message with a line declaring one.  Also signal one if an attachment is a
message/external-body part, which does not hold its own content."
  (or (seq-find #'mu4e-autotask--csv-part-p (mu4e-autotask--attachment-parts))
      (user-error "The expected .CSV attachment not found")))

(defun mu4e-autotask-pdf-part ()
  "Return the first .pdf attachment part of the current message, or nil.
Only attachment parts are considered, not inline body parts.  Signal a
`user-error' if the message has a part in a transfer encoding that RFC 2045
does not define, as Gnus reads it in mu4e's view, or an attached message with a
line declaring one.  Also signal one if an attachment is a message/external-body
part, which does not hold its own content."
  (seq-find #'mu4e-autotask--pdf-part-p (mu4e-autotask--attachment-parts)))

;; mu4e has `mu4e-uniquify-save-file-name-function' only from 1.12.8 on, and as
;; of 1.14.4 its default turns a taken LICENSE into LICENSE(1)nil.
(defun mu4e-autotask--unused-path (path)
  "Return PATH, or a numbered variation of it if that name is taken."
  (let ((unused path)
        (number 0))
    ;; `file-exists-p' returns nil for a symlink to a missing file.
    (while (or (file-exists-p unused) (file-symlink-p unused))
      (cl-incf number)
      (setq unused
            (format "%s(%d)%s"
                    (file-name-sans-extension path)
                    number
                    (file-name-extension path t))))
    unused))

(defun mu4e-autotask-save-handle-to-file (handle path)
  "Save MIME HANDLE to PATH and return the path written.
If PATH exists, keep it and write to a numbered variation of it instead, such
as report(1).pdf for report.pdf.

Save as `mm-save-part-to-file' does, with two exceptions based on the
Content-Type charset as remapped by `mm-charset-override-alist'.  For UTF-16
text, preserve the transfer-decoded bytes, skipping CR LF conversion in
base64 text and meta tag insertion in HTML.  For HTML labelled as us-ascii
or UTF-8 that is valid UTF-8, use UTF-8 in any charset meta tag added.  In
all cases, mu4e's view has already removed the CRs that base64 or
quoted-printable does not encode, as `mu4e-autotask-msg-content' describes.

Signal a `user-error' if HANDLE has a transfer encoding that RFC 2045 does
not define, as Gnus reads it in mu4e's view, is an attached message with a
line declaring one, or is a message/external-body part, which does not hold
its own content."
  (mu4e-autotask--check-encodings handle)
  (mu4e-autotask--check-part-content handle)
  (let* ((unused (mu4e-autotask--unused-path path))
         (type (mm-handle-media-type handle))
         (save-type
          (when-let* (((string-prefix-p "text/" type))
                      (coding (mu4e-autotask--part-coding handle t)))
            (cond
             ;; CR LF conversion and ASCII meta tags can corrupt UTF-16.
             ((eq (coding-system-type coding) 'utf-16)
              '("application/octet-stream"))
             ;; Browsers read us-ascii as Windows-1252, so relabel only
             ;; valid UTF-8.  Check the base because even UTF-7 has coding
             ;; system type utf-8.
             ((and (equal type "text/html")
                   (memq
                    (coding-system-base coding)
                    '(utf-8 utf-8-auto utf-8-with-signature))
                   (not
                    (string-match-p
                     "[\200-\377]" (mu4e-autotask--part-text handle))))
              '("text/html" (charset . "utf-8")))))))
    (mm-save-part-to-file
     (if save-type
         (mm-make-handle
          (mm-handle-buffer handle) save-type (mm-handle-encoding handle))
       handle)
     unused)
    unused))

(defun mu4e-autotask--part-path (part)
  "Return the target path of mu4e message PART."
  (mu4e-join-paths (plist-get part :target-dir) (plist-get part :filename)))

(defun mu4e-autotask-save-part-file (part)
  "Save mu4e message PART to a file and return its path.
Save and signal errors as `mu4e-autotask-save-handle-to-file' does."
  (mu4e-autotask-save-handle-to-file
   (plist-get part :handle) (mu4e-autotask--part-path part)))

(defun mu4e-autotask-save-csv-part ()
  "Save the first .csv part of the current message and return its path.
Signal a `user-error' as `mu4e-autotask-csv-part' does."
  (mu4e-autotask-save-part-file (mu4e-autotask-csv-part)))

(defun mu4e-autotask-for-each-attachment (fn)
  "Call FN with the handle and target path of each attachment of the message.
Pass `mu4e-autotask-save-handle-to-file' as FN to save all attachments.
Only attachment parts are visited, not inline body parts.  Signal a
`user-error' before calling FN if the message has a part in a transfer encoding
that RFC 2045 does not define, as Gnus reads it in mu4e's view, or an attached
message with a line declaring one.  Also signal one, before calling FN, if an
attachment is a message/external-body part, which does not hold its own
content."
  (dolist (part (mu4e-autotask--attachment-parts))
    (funcall fn (plist-get part :handle) (mu4e-autotask--part-path part))))

(defun mu4e-autotask--open-file (file)
  "Open FILE in its default application.
Use the program named by `mu4e-autotask-open-file-command'."
  (shell-command
   (concat mu4e-autotask-open-file-command " " (shell-quote-argument file))))

(defun mu4e-autotask--delete-file-after-delay (path delay)
  "Delete the file at PATH after DELAY seconds."
  (run-with-timer delay nil #'delete-file path nil))

(defun mu4e-autotask-open-all-attachments (suffix)
  "Save and open every attachment of the message whose name ends with SUFFIX.
Signal a `user-error' as `mu4e-autotask-for-each-attachment' does."
  (mu4e-autotask-for-each-attachment
   (lambda (handle path)
     (when (string-suffix-p suffix path t)
       (let ((file (mu4e-autotask-save-handle-to-file handle path)))
         (mu4e-autotask--open-file file)
         ;; Delay deletion so the async opener can read the file first; if the
         ;; tunable delay still races, replace it with lsof polling.
         (mu4e-autotask--delete-file-after-delay
          file mu4e-autotask-open-delete-delay))))))

(defun mu4e-autotask--save-part-if-jpg (handle path)
  "Save attachment HANDLE to PATH when PATH names a .jpg file."
  (when (string-suffix-p ".jpg" path t)
    (mu4e-autotask-save-handle-to-file handle path)))

(defun mu4e-autotask-download-all-jpgs ()
  "Save every .jpg attachment of the current mu4e message.
Signal a `user-error' as `mu4e-autotask-for-each-attachment' does."
  (mu4e-autotask-for-each-attachment #'mu4e-autotask--save-part-if-jpg))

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
 (subject "" :read-only t :type string :documentation "Subject: field.")
 (body "" :read-only t :type string :documentation "Email body."))

;;;###autoload
(defun mu4e-autotask-do-send-email (to success-fn)
  "Ask to send the message in the current compose buffer, to TO.
The \"To:\" field of the email must already be filled out; TO is used only for
the confirmation prompt.  Call SUCCESS-FN only after the message is sent; on a
declined send, discard the compose buffer and signal a `user-error'.  If
SUCCESS-FN signals an error or quit, queue a warning for display after mu4e
restores the window layout.  The message has already been sent.
SUCCESS-FN runs at most once.  It can run after this function
has exited non-locally, when the message is resent from the compose buffer
after a failed send, so it must not depend on the caller's dynamic extent.

This is the building block behind `mu4e-autotask-send-email', exposed for action
functions that compose a message themselves (e.g. a forward or reply) and then
want the same confirm-and-send behavior."
  (let ((subject (message-field-value "Subject")))
    (if (y-or-n-p (format "Send email to %s with subject %s? " to subject))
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
                    (delay-warning
                     'mu4e-autotask
                     (format "Message sent, but the follow-up action failed: %s"
                             (error-message-string err))
                     :error)))))
             nil
             t))
          (message-send-and-exit))
      (mu4e-autotask--discard-draft)
      (user-error "Cancelled"))))

(defun mu4e-autotask--discard-draft ()
  "Kill the current compose buffer without asking."
  ;; Callers have already decided the draft goes, so a modified one must not
  ;; make `message-kill-buffer' ask "kill anyway?".
  (let ((message-kill-buffer-query nil))
    (message-kill-buffer)))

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
paths to attach.  Relative paths use the caller's `default-directory'.
The template's body goes first in the message body, after any <#secure> tag
at its top, and ends its line; the attachments follow it.
`mu4e-contexts' is nil while the message is composed, so a hook run then, such
as `mu4e-compose-pre-hook' or `mu4e-compose-mode-hook', signals an error if it
switches context; `mu4e-context-current' still returns the template's context in
it.  The confirmation, a declined send and SUCCESS-FN, including when it can
run, work as `mu4e-autotask-do-send-email' describes."
  (setq attachments (mapcar #'expand-file-name attachments))
  (mu4e-context-switch 'force (mu4e-autotask-email-template-context template))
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
      (mu4e-compose-new to (mu4e-autotask-email-template-subject template)))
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

(defun mu4e-autotask--trim-blanks (line)
  "Return LINE without leading and trailing blanks, or nil if it is all blank."
  (mu4e-autotask--trim line '(?\s ?\t)))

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

(defun mu4e-autotask--insert-event-heading (title)
  "Insert TITLE as a top-level heading, escaping Org syntax."
  (insert "* ")
  (let ((start (point))
        (case-fold-search nil))
    (insert title)
    (save-excursion
      (goto-char start)
      ;; Org's agenda skip functions accept any word boundary after a keyword,
      ;; unlike its headline parser.  In a search view, "'" is a boundary, too.
      (when (or (looking-at-p (rx "COMMENT" (or (in " \t") eol)))
                (looking-at-p
                 (rx (regexp org-todo-regexp) (or (in " '") eol word-end))))
        (insert "\u200b"))
      ;; Org dims the whole heading for :ARCHIVE: even outside tags.  Org
      ;; versions differ in which cookies they read as priorities and where,
      ;; but all cookies start with "[#".
      (dolist (token (list (concat ":" org-archive-tag ":") "[#"))
        (goto-char start)
        (while (search-forward token nil t)
          (backward-char)
          (insert "\u200b")))))
  ;; Org versions differ in what may precede trailing tags, but all tags end
  ;; in a colon.
  (when (eq (char-before) ?:)
    (insert "\u200b"))
  (insert "\n"))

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
    (substring kept 0 (mu4e-autotask--trailing-run-start kept '(?\n)))))

(defun mu4e-autotask--line-matching (regexp &rest texts)
  "Return the first line of TEXTS that REGEXP matches, or nil.
TEXTS are searched in order, skipping nil ones.  Matching each line on its
own, rather than with a pattern such as \"^.*X.*\", keeps a very long line
from overflowing the regexp stack."
  (seq-some
   (lambda (text)
     (and text
          (seq-find
           (apply-partially #'string-match-p regexp) (string-lines text))))
   texts))

(defun mu4e-autotask--file-setting-line (title timestamp location description)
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

(defun mu4e-autotask--drawer-end-line (title timestamp location description)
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
    (or (mu4e-autotask--line-matching ":END:" title location timestamp)
        (and description
             (seq-find
              #'mu4e-autotask--kept-drawer-end-line-p
              (string-lines description))))))

(defun mu4e-autotask--unsafe-text-refusal (title timestamp location description)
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
                    (funcall check title timestamp location description))))
       (format refusal (truncate-string-to-width text 200 nil nil "..."))))
   '((mu4e-autotask--file-setting-line
      . "Event text must not set file-wide settings: %S")
     (mu4e-autotask--drawer-end-line
      . "Event text must not hold an :END: that org-gcal misreads: %S")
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

(defun mu4e-autotask--require-org-gcal ()
  "Load org-gcal, signaling a `user-error' when it is not on `load-path'.
Once it is, a missing dependency signals its own load error naming the
library at fault."
  ;; A test stub can provide the posting function without the package.
  (unless (or (require 'org-gcal nil t) (fboundp 'org-gcal-post-at-point))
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
      (user-error "Event Org file does not open in Org mode: %S" org-file))
    buffer))

(defun mu4e-autotask--single-active-timestamp-p (timestamp)
  "Return non-nil if TIMESTAMP is one active Org timestamp or range alone.
Parse it as org-gcal does.  A repeater makes it nil, as org-gcal would post
only the first occurrence.  So does a square bracket, as org-gcal posts a
drawer timestamp line that does not end in `>' as part of the description.
So does a parse error, which Org 9.6's parser signals for some malformed
timestamps instead of returning nil."
  (and (stringp timestamp)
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
             (and (memq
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
a line-initial ✱ in DESCRIPTION as *.  In TITLE, zero-width spaces (U+200B)
escape text that Org can read as heading syntax: a leading TODO keyword or
COMMENT, any \"[#\", which can start a priority, any :ARCHIVE: and a final colon,
which can end tags.  Both the Org heading and the posted title include them.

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
 (unless (and (consp target) (stringp (car target)) (stringp (cdr target)))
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
            (user-error "Event title must be a string with a non-blank line: %S"
                        title))))
   (unless (mu4e-autotask--single-active-timestamp-p timestamp)
     (user-error
      "Event time must be one active Org timestamp or range, no repeater: %S"
      timestamp))
   (unless (string-or-null-p location)
     (user-error "Event location must be a string: %S" location))
   (unless (string-or-null-p description)
     (user-error "Event description must be a string: %S" description))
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
     (user-error "%s has an org-capture in progress; not recording the event"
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
         (mu4e-autotask--insert-event-heading joined-title)
         (insert
          ":PROPERTIES:\n"
          ":"
          org-gcal-calendar-id-property
          ": "
          (cdr target)
          "\n")
         (when-let* ((joined-location (mu4e-autotask--join-lines location)))
           (insert ":LOCATION: " joined-location "\n"))
         (insert ":END:\n" ":" org-gcal-drawer-name ":\n" timestamp "\n")
         ;; Test the sanitized text, not the raw description: a description
         ;; of only newlines is non-empty yet sanitizes to "", which must
         ;; not be inserted as a blank line before the drawer's `:END:'.
         (when description
           (let ((sanitized (mu4e-autotask--sanitize-drawer-text description)))
             ;; org-gcal drops the timestamp line and up to two newlines
             ;; after it when posting, expecting the blank line its own
             ;; writer puts there; without one it drops a leading blank
             ;; description line.
             (unless (string-empty-p sanitized)
               (insert "\n" sanitized "\n"))))
         (insert ":END:\n")
         (org-gcal-post-at-point))))))

;;; iCalendar RSVP

(defun mu4e-autotask--icalendar-read-status ()
  "Prompt for the RSVP status of a calendar invitation.
Return one of the symbols `accepted', `tentative' or `declined'; signal a
`user-error' when quit is chosen."
  (pcase (car
          (read-multiple-choice
           "RSVP to this invitation? "
           '((?a "accept") (?t "tentative") (?d "decline") (?q "quit"))))
    (?a 'accepted)
    (?t 'tentative)
    (?d 'declined)
    (_ (user-error "RSVP cancelled"))))

(defun mu4e-autotask--icalendar-organizer (msg event handle)
  "Return the organizer email address of EVENT from invitation MSG.
Fall back to the Reply-To and From addresses of MSG if the invitation in HANDLE,
from which EVENT was parsed, names no organizer.  Signal a `user-error' when it
names several, its organizer was not read as one email address or no address is
found."
  (let* ((organizer (or (gnus-icalendar-event:organizer event) ""))
         (lines
          ;; One with only a name or SENT-BY is an organizer, too.
          (seq-difference (mu4e-autotask--icalendar-event-lines handle
                                                                "ORGANIZER")
                          '("ORGANIZER:" "ORGANIZER:mailto:")
                          #'string-equal-ignore-case))
         (line (car lines)))
    (unless (if line
                (and (null (cdr lines))
                     (mu4e-autotask--icalendar-email-address-p organizer)
                     (mu4e-autotask--icalendar-address-read-p line organizer))
              (string-empty-p organizer))
      (user-error "Cannot read who organizes the meeting"))
    (or (and line organizer)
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
REPLY is decoded text.  `mu4e-autotask--icalendar-insert' already applied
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

(defun mu4e-autotask--icalendar-next-component (name)
  "Move past the next component NAME in the current buffer.
The buffer holds unfolded iCalendar text.  Return where the component begins, or
nil if there is none.  Signal a `user-error' if a BEGIN or END line is malformed
or missing, as the parsers would then take other lines for the component."
  (let ((case-fold-search t)
        (regexp "^\\(?:BEGIN\\|END\\)[^[:alnum:]\n].*\\(?:%s\\).*"))
    (when (re-search-forward (format regexp name) nil t)
      (let ((begin (match-beginning 0)))
        (unless (and (string-equal-ignore-case
                      (match-string 0) (concat "BEGIN:" name))
                     ;; A nested component does not extend past its event.
                     (re-search-forward (format regexp
                                                (concat name "\\|VEVENT"))
                                        nil t)
                     (string-equal-ignore-case
                      (match-string 0) (concat "END:" name)))
          (user-error "Malformed %s in calendar invitation" name))
        begin))))

(defmacro mu4e-autotask--icalendar-ast-p ()
  "Whether Gnus reads invitations with the Emacs 31 iCalendar parser."
  ;; Expand to t on Emacs 31, to compile no call to the older parser, which it
  ;; declares obsolete.  Bytecode from an older Emacs must still choose at run
  ;; time, as it may be loaded after an Emacs upgrade.  Name each function, as
  ;; package-lint reports calls to those that the file does not check for.
  (let ((check
         '(and (fboundp 'icalendar-parse)
               (fboundp 'icalendar-ast-node-adopt-children)
               (fboundp 'icalendar-ast-node-children-of)
               (fboundp 'icalendar-ast-node-first-child-of)
               (fboundp 'icalendar-ast-node-set-value)
               (fboundp 'icalendar-ast-node-value)
               (fboundp 'icalendar-make-ast-node)
               (fboundp 'icalendar-make-value-node-of)
               (fboundp 'icalendar-component-dtend)
               (fboundp 'icalendar-component-dtstart)
               (fboundp 'icalendar-date-time-variant)
               (fboundp 'icalendar-date/time-add-duration)
               (fboundp 'icalendar-date-to-date-time)
               (fboundp 'icalendar-property-tzid)
               (fboundp 'icalendar-recur-tz-for))))
    (or (eval check t) check)))

(defun mu4e-autotask--icalendar-insert (handle)
  "Insert HANDLE's invitation in the empty current buffer and decode it.
Use the coding system of `mu4e-autotask--part-coding', but rejoin split UTF-8
characters before decoding, as RFC 5545 section 3.1 requires.  Drop a leading
byte order mark.  Signal a `user-error' on Emacs 31 if any bytes remain
undecoded."
  (let ((coding (mu4e-autotask--part-coding handle))
        (fold "\r?\n[ \t]"))
    (mm-insert-part handle)
    ;; A UTF-8 continuation byte cannot start a character.  Leave other
    ;; folds for the parser and the user's pre-unfolding hook.
    (when (eq (coding-system-type coding) 'utf-8)
      (save-excursion
        (while (re-search-forward fold nil t)
          (let ((start (match-beginning 0)))
            ;; Repeating a group in the regexp would overflow the regexp stack
            ;; on a long run of folds.
            (while (looking-at fold)
              (goto-char (match-end 0)))
            (when (looking-at-p "[\200-\277]")
              (delete-region start (point)))))))
    (decode-coding-region (point-min) (point-max) coding)
    (goto-char (point-min))
    (when (eq (char-after) #xFEFF)
      (delete-char 1))
    ;; Emacs 31's `icalendar-unfold-region' computes byte positions before
    ;; switching to unibyte, which shrinks each raw byte from two bytes to one.
    (when (and (mu4e-autotask--icalendar-ast-p)
               (re-search-forward "[\200-\377]" nil t))
      (user-error "Cannot decode the calendar invitation as %s" coding))))

(defmacro mu4e-autotask--with-invitation (handle &rest body)
  "Run BODY in a temporary buffer with the decoded invitation from HANDLE."
  (declare (indent 1) (debug (form body)))
  `(with-temp-buffer
     (mu4e-autotask--icalendar-insert ,handle)
     ,@body))

(defun mu4e-autotask--icalendar-text (handle)
  "Return the unfolded text of HANDLE's invitation without nested components.
These are alarms and those of RFC 9073, whose properties are not the event's."
  (mu4e-autotask--with-invitation handle
    (let ((case-fold-search t)
          ;; Emacs 31 reads the text as the user's hooks leave it, except that
          ;; it parses the event without the pre-unfolding one if no line is
          ;; folded.  Older versions do not run them and may lack the functions
          ;; that an init file shared with Emacs 31 puts there.
          (run-hooks-p (mu4e-autotask--icalendar-ast-p)))
      (when run-hooks-p
        (run-hooks 'icalendar-pre-unfolding-hook))
      (let ((text
             (replace-regexp-in-string "\r?\n[ \t]\\|\r$" "" (buffer-string))))
        (erase-buffer)
        (insert text))
      (when run-hooks-p
        (run-hooks 'icalendar-pre-parsing-hook))
      (dolist (name '("VALARM" "VLOCATION" "VRESOURCE" "PARTICIPANT"))
        (goto-char (point-min))
        (while-let ((begin (mu4e-autotask--icalendar-next-component name)))
          (forward-line 1)
          (delete-region begin (point))))
      (buffer-string))))

(defun mu4e-autotask--icalendar-events (handle)
  "Return the text of each event of the invitation in HANDLE.
It is as `mu4e-autotask--icalendar-text' returns it."
  (with-temp-buffer
    (insert (mu4e-autotask--icalendar-text handle))
    (goto-char (point-min))
    (let ((events nil))
      (while-let ((begin (mu4e-autotask--icalendar-next-component "VEVENT")))
        (push (buffer-substring begin (point)) events))
      (nreverse events))))

(defun mu4e-autotask--icalendar-lines (text &rest names)
  "Return the property lines NAMES of the unfolded iCalendar TEXT.
Take them from the text, as the parsers drop or misread a property without
telling.  A line only has to start with the whole name, as they also drop one
without a delimiter right after it.  Signal a `user-error' if one is cut short,
except an ATTENDEE, who may be somebody else: it then ends in a newline, so that
no address matches it."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (let ((case-fold-search t)
          (regexp
           (concat "^" (regexp-opt names t) "\\(?:[^[:alnum:]\n-].*\\)?$"))
          (lines nil))
      (while (re-search-forward regexp nil t)
        (let ((line (match-string 0)))
          ;; The parsers drop a continuation line that lost its leading blank.
          ;; One cut off at or inside "mailto:" looks like a property.
          (when (or (looking-at-p "\n+m?a?i?l?t?o:")
                    (not (looking-at-p "\n+[[:alnum:]_-]+ *[;:]\\|\n*\\'")))
            (unless (member "ATTENDEE" names)
              (user-error "Calendar invitation has a line cut short"))
            (setq line (concat line "\n")))
          (push line lines)))
      (nreverse lines))))

(defun mu4e-autotask--icalendar-event-lines (handle &rest names)
  "Return the property lines NAMES of the first event in HANDLE.
They are as `mu4e-autotask--icalendar-lines' returns them."
  (apply #'mu4e-autotask--icalendar-lines
         (or (car (mu4e-autotask--icalendar-events handle)) "")
         names))

(defun mu4e-autotask--icalendar-value (line)
  "Return the value of the iCalendar property LINE.
Return nil if it has none or a quote in its parameters is not closed."
  ;; A quoted parameter may hold a colon.
  (when (string-match "\\`[^\":]*\\(?:\"[^\"]*\"[^\":]*\\)*:" line)
    (substring line (match-end 0))))

(defun mu4e-autotask--icalendar-address-value (line)
  "Return the value of the ATTENDEE or ORGANIZER LINE.
The parsers take an unclosed quote in its parameters for text."
  (or (mu4e-autotask--icalendar-value line) (string-trim-left line "[^:]*:")))

(defun mu4e-autotask--icalendar-naming-lines (lines)
  "Return those of the ATTENDEE LINES that name somebody.
Leave out only those without an EMAIL parameter whose value is empty or a bare
\"mailto:\"."
  (seq-remove
   (lambda (line)
     (and (member
           (mu4e-autotask--icalendar-value (downcase line)) '("" "mailto:"))
          (not (mu4e-autotask--icalendar-other-email line))))
   lines))

(defun mu4e-autotask--icalendar-email-address-p (address)
  "Return non-nil if ADDRESS is one plain email address.
Percent-encoding, a query, a list, or a comment or quotes around it make it
something else, and so does a slash in front, which \"mailto://\" leaves."
  (string-match-p
   (rx
    string-start
    (in alnum "!#$&*+=^_`{|}~.-")
    (* (in alnum "!#$&'*+/=^_`{|}~.-"))
    "@"
    alnum
    (opt (* (in alnum "_.-")) alnum)
    string-end)
   address))

(defun mu4e-autotask--icalendar-address-read-p (line address)
  "Return non-nil if ADDRESS, as the parser read it, is the one in LINE.
It is an email address after \"mailto:\", without which Emacs 31 drops it, or a
URI that names somebody by other means.  The parsers may take another part of a
malformed line for it, or a part of a later line.  Gnus only strips \"mailto:\",
on Emacs 29 and 30 with all that is before the last one."
  (let ((case-fold-search t)
        (value (mu4e-autotask--icalendar-address-value line)))
    (if (mu4e-autotask--icalendar-email-address-p address)
        (string-equal-ignore-case value (concat "mailto:" address))
      (and
       ;; Another scheme before an email address may be the rest of an unquoted
       ;; name, and a colon or semicolon may start another address.
       (string-match-p
        (rx
         string-start
         (or (seq "sip" (opt "s") ":" (+ (not (in blank "<>\"%?,:;"))))
             (seq
              (in "a-z")
              (* (in "a-z0-9+.-"))
              ":"
              (* "/")
              (+ (not (in blank "<>\"%?,@/")))
              (opt "/" (* (not (in blank "<>\"%?,:;"))))))
         string-end)
        address)
       (equal (string-trim-left value "mailto:") address)))))

(defun mu4e-autotask--icalendar-parameter-regexp (name)
  "Return a regexp matching the iCalendar parameter NAME up to its value.
It allows blanks around NAME, with which the parsers skip the parameter without
telling."
  (concat ";[[:blank:]]*" name "[[:blank:]]*="))

(defun mu4e-autotask--icalendar-other-email (line)
  "Return the EMAIL parameter of LINE unless it is its address.
RFC 7986 has it identify an ATTENDEE or ORGANIZER whose address recipients would
not recognize.  Gnus ignores it."
  (let ((case-fold-search t)
        (start (mu4e-autotask--icalendar-parameter-regexp "EMAIL")))
    ;; The parsers take an unclosed quote for text.  Take several EMAILs
    ;; together, so that they are not one plain address.
    (when (string-match
           (concat
            start "\\(\\(?:.*" start "\\)?\\(?:\"[^\"]*\"\\|[^;:]\\)+\\)")
           line)
      (let ((email (string-replace "\"" "" (match-string 1 line))))
        (unless (or (string-empty-p email)
                    (string-suffix-p (concat ":mailto:" email) line t))
          email)))))

(defun mu4e-autotask--icalendar-own-p (email address)
  "Return non-nil if EMAIL is one plain address, and the user's.
The user's addresses are ADDRESS, from which the reply goes out, the variable
`user-mail-address' and mu4e's personal and alternative addresses."
  (and (mu4e-autotask--icalendar-email-address-p email)
       (or (member-ignore-case email (list address user-mail-address))
           (mu4e-personal-or-alternative-address-p email))))

(defun mu4e-autotask--icalendar-attendee-read-p (line attendee address)
  "Return non-nil if ATTENDEE, as the parser read it, is whom LINE names.
An EMAIL parameter, which Gnus ignores, must be one plain address that is not
the user's.  ADDRESS is as for `mu4e-autotask--icalendar-own-p'."
  (and (mu4e-autotask--icalendar-address-read-p line attendee)
       (let ((other (mu4e-autotask--icalendar-other-email line)))
         (or (not other)
             (and (mu4e-autotask--icalendar-email-address-p other)
                  (not (mu4e-autotask--icalendar-own-p other address)))))))

(defun mu4e-autotask--icalendar-check-uid (handle reply)
  "Signal a `user-error' if REPLY names another event than HANDLE is for.
The Emacs 31 parser misreads an escaped backslash before \"n\", drops the text
up to a tab and, after a parameter, takes text in the value for another one.
Gnus then prints the UID from what was parsed, without parameters and with each
backslash, comma and semicolon escaped, so ignore these differences."
  (cl-flet
   ((value
     (line)
     (replace-regexp-in-string
      "\\\\\\([\\,;]\\)" "\\1" (mu4e-autotask--icalendar-value line))))
   (let ((line (car (mu4e-autotask--icalendar-event-lines handle "UID")))
         (built (mu4e-autotask--icalendar-lines reply "UID")))
     (unless (and (length= built 1) (equal (value (car built)) (value line)))
       (user-error "Cannot read which event the invitation is for")))))

(defun mu4e-autotask--icalendar-time-p (line)
  "Return non-nil if the iCalendar property LINE ends in a date or date-time.
One that does not exist is none, as Emacs 29 and 30 move it to another day or
hour.  Neither is one with a UTC designator in lowercase, as the parsers ignore
it and keep the time."
  (let ((case-fold-search nil))
    (and (string-match
          (rx
           ":" (group (= 4 digit)) (group (= 2 digit)) (group (= 2 digit))
           (opt
            (in "Tt")
            (or (seq (in "01") digit) (seq "2" (in "0-3")))
            (in "0-5")
            digit
            ;; A leap second is valid.
            (or (seq (in "0-5") digit) "60")
            (opt "Z"))
           string-end)
          line)
         (calendar-date-is-valid-p
          (mapcar
           (lambda (group)
             (string-to-number (match-string group line)))
           '(2 3 1))))))

(defun mu4e-autotask--icalendar-check-event (handle event)
  "Signal a `user-error' if no reply can name the event or occurrence in HANDLE.
Also signal one if HANDLE names several, of which Gnus on Emacs 31 answers the
first, or holds several events, unless the first is their series.  EVENT is the
Gnus event parsed from HANDLE.  This needs no reply, unlike
`mu4e-autotask--icalendar-check-uid' and
`mu4e-autotask--icalendar-check-occurrence'."
  (let* ((events (mu4e-autotask--icalendar-events handle))
         (uids
          (mapcar
           (lambda (text)
             (mu4e-autotask--icalendar-value
              (or (car (mu4e-autotask--icalendar-lines text "UID")) "")))
           events)))
    ;; A reply names its event only by the UID.
    (when
        (or
         ;; For a line cut inside a parameter, the Emacs 29 and 30 parsers take
         ;; the value from the next one.
         (member (car uids) '(nil ""))
         (cdr (mu4e-autotask--icalendar-lines (car events) "UID"))
         (string-blank-p (or (gnus-icalendar-event:uid event) "")))
      (user-error "Cannot read which event the invitation is for"))
    (let* ((lines (mu4e-autotask--icalendar-lines (car events) "RECURRENCE-ID"))
           (line (car lines)))
      ;; Emacs 29 and 30 copy the line to the reply even if it is cut inside a
      ;; parameter, so comparing the two would not tell.
      (when (or (cdr lines)
                (and line (not (mu4e-autotask--icalendar-time-p line))))
        (user-error "Cannot read which occurrence the invitation is for"))
      ;; Gnus answers only the first event, which covers the others only if it
      ;; is their series.
      (when (and (cdr uids)
                 (or line
                     (not (mu4e-autotask--icalendar-recurring-p handle))
                     (remove (car uids) uids)))
        (user-error "Cannot answer an invitation to several events at once")))))

(defun mu4e-autotask--icalendar-recurring-p (handle)
  "Return non-nil if the first event in HANDLE stands for several occurrences.
Gnus reads only RRULE.  A RANGE extends RECURRENCE-ID to all later occurrences,
or to all earlier ones in old invitations."
  (or (mu4e-autotask--icalendar-event-lines handle "RRULE" "RDATE")
      (let ((case-fold-search t))
        (seq-some
         (lambda (line)
           (string-match-p
            (mu4e-autotask--icalendar-parameter-regexp "RANGE") line))
         (mu4e-autotask--icalendar-event-lines handle "RECURRENCE-ID")))))

(defun mu4e-autotask--icalendar-check-answer (reply status address)
  "Signal a `user-error' unless REPLY gives STATUS as the answer of ADDRESS.
Gnus on Emacs 31 leaves the answer out if the parser found no PARTSTAT that it
knows, and on Emacs 29 and 30 drops the address after a PARTSTAT that is the
last parameter.  Another attendee may have the same status."
  (let ((case-fold-search t))
    (unless (string-match-p
             (format "^ATTENDEE;\\(?:.*;\\)?PARTSTAT=%s\\(?:;.*\\)?:mailto:%s$"
                     status (regexp-quote address))
             reply)
      (user-error "Cannot put your answer into the RSVP"))))

(defun mu4e-autotask--icalendar-check-occurrence (handle reply)
  "Signal a `user-error' if REPLY does not name the occurrence HANDLE is for.
The Emacs 31 parser can drop the property or a parameter such as the time zone.
Gnus then prints names in uppercase and quotes only where needed, so ignore case
and quotes."
  (when-let* ((line
               (car
                (mu4e-autotask--icalendar-event-lines handle "RECURRENCE-ID"))))
    (let ((built (mu4e-autotask--icalendar-lines reply "RECURRENCE-ID")))
      (unless (and (length= built 1)
                   (string-equal-ignore-case
                    (string-replace
                     "\"" "" (car built))
                    (string-replace "\"" "" line)))
        (user-error "Cannot read which occurrence the invitation is for")))))

(declare-function icalendar-ast-node-adopt-children "icalendar-ast")
(declare-function icalendar-ast-node-children-of "icalendar-ast")
(declare-function icalendar-ast-node-first-child-of "icalendar-ast")
(declare-function icalendar-ast-node-set-value "icalendar-ast")
(declare-function icalendar-ast-node-value "icalendar-ast")
(declare-function icalendar-make-ast-node "icalendar-ast")
(declare-function icalendar-make-value-node-of "icalendar-ast")
(declare-function icalendar-component-dtend "icalendar-utils")
(declare-function icalendar-component-dtstart "icalendar-utils")
(declare-function icalendar-date-time-variant "icalendar-utils")
(declare-function icalendar-date/time-add-duration "icalendar-utils")
(declare-function icalendar-date-to-date-time "icalendar-utils")
(declare-function icalendar-property-tzid "icalendar-utils")
(declare-function icalendar-recur-tz-for "icalendar-recur")
(declare-function icalendar-parse "icalendar-parser")

(defun mu4e-autotask--icalendar-parse ()
  "Return the calendar in the current buffer as Gnus's parser reads it.
Return nil or signal an error if it cannot."
  (if (mu4e-autotask--icalendar-ast-p)
      (icalendar-parse)
    (with-current-buffer (icalendar--get-unfolded-buffer (current-buffer))
      (goto-char (point-min))
      (icalendar--read-element nil nil))))

(defun mu4e-autotask--icalendar-zoned-p (line)
  "Return non-nil if the iCalendar property LINE has a time zone."
  (let ((case-fold-search t))
    (string-match-p (mu4e-autotask--icalendar-parameter-regexp "TZID") line)))

(defun mu4e-autotask--icalendar-zone-dropped-p (handle)
  "Return non-nil if the parser drops the time zone of the event in HANDLE.
It keeps the time, which is then taken for a local one.  All versions do so for
a zone without a matching VTIMEZONE and for blanks around the parameter name,
Emacs 31 also for a quoted zone and before the first onset in a VTIMEZONE, and
Emacs 29 and 30 also for a parameter name in lowercase and a VTIMEZONE that they
cannot convert."
  (when-let* ((zoned
               (seq-filter
                (lambda (name)
                  (seq-some
                   #'mu4e-autotask--icalendar-zoned-p
                   (mu4e-autotask--icalendar-event-lines handle name)))
                '("DTSTART" "DTEND"))))
    (mu4e-autotask--with-invitation handle
      (let* ((case-fold-search t)
             (cal (mu4e-autotask--icalendar-parse))
             (zone-of
              (if (mu4e-autotask--icalendar-ast-p)
                  (let ((event
                         (icalendar-ast-node-first-child-of
                          'icalendar-vevent cal)))
                    (lambda (name)
                      (decoded-time-zone
                       (if (equal name "DTSTART")
                           (icalendar-component-dtstart event)
                         (icalendar-component-dtend event)))))
                (let ((event (car (icalendar--all-events cal)))
                      (zones (icalendar--convert-all-timezones cal)))
                  (lambda (name)
                    (icalendar--find-time-zone
                     (icalendar--get-event-property-attributes
                      event (intern name))
                     zones))))))
        (not (seq-every-p zone-of zoned))))))

(defun mu4e-autotask--icalendar-refuse-time (verb)
  "Signal a `user-error' for an event with an unusable start or end.
VERB is \"starts\" or \"ends\"."
  (user-error "Cannot read when the calendar event %s" verb))

(defun mu4e-autotask--icalendar-derive-end (start duration datep zone)
  "Return the decoded end of an event without DTEND, for the Emacs 31 parser.
START is its decoded start, a midnight if DATEP says that DTSTART is a date.
DURATION is the parsed DURATION, a number of weeks or a decoded time, or nil.
ZONE is the VTIMEZONE node of START, or nil."
  (let ((end
         (icalendar-date/time-add-duration
          start
          (or duration
              (make-decoded-time
               :day
               (if datep
                   1
                 0)))
          zone)))
    (if zone
        end
      ;; Without a VTIMEZONE it clears the zone, also that of a UTC time.
      (icalendar-date-time-variant end :zone (decoded-time-zone start)))))

(defun mu4e-autotask--icalendar-set-time (event type time)
  "Set the property TYPE of EVENT, an Emacs 31 syntax node, to decoded TIME."
  (let ((node (icalendar-ast-node-first-child-of type event)))
    (unless node
      (setq node (icalendar-make-ast-node type nil))
      (icalendar-ast-node-adopt-children event node))
    (icalendar-ast-node-set-value
     node (icalendar-make-value-node-of 'icalendar-date-time time))))

(defun mu4e-autotask--icalendar-complete-ast (cal end-given)
  "Give the first event of CAL, an Emacs 31 syntax tree, both its times.
Gnus needs a date-time for each, so turn a date into its midnight.  END-GIVEN
says whether the event has a DTEND or DURATION, which the parser drops if it
cannot read it.  Return CAL, or nil if it has no event with a DTSTART."
  (when-let* ((event (icalendar-ast-node-first-child-of 'icalendar-vevent cal))
              (dtstart (icalendar-component-dtstart event)))
    (let* ((datep (length= dtstart 3))
           (start
            (if datep
                (icalendar-date-to-date-time dtstart)
              dtstart))
           (dtend (icalendar-component-dtend event))
           (duration
            (icalendar-ast-node-first-child-of 'icalendar-duration event)))
      (when (and end-given (not dtend) (not duration))
        (mu4e-autotask--icalendar-refuse-time "ends"))
      (mu4e-autotask--icalendar-set-time
       event 'icalendar-dtend
       (cond
        ((not dtend)
         (mu4e-autotask--icalendar-derive-end
          start
          (and duration
               (icalendar-ast-node-value (icalendar-ast-node-value duration)))
          datep
          (icalendar-recur-tz-for
           (icalendar-property-tzid
            (icalendar-ast-node-first-child-of 'icalendar-dtstart event))
           (icalendar-ast-node-children-of 'icalendar-vtimezone cal))))
        ((length= dtend 3)
         (icalendar-date-to-date-time dtend))
        (t
         dtend)))
      (mu4e-autotask--icalendar-set-time event 'icalendar-dtstart start)
      cal)))

(defun mu4e-autotask--icalendar-complete-legacy (cal start-line end-line)
  "Give the first event of CAL, as Emacs 29 and 30 read it, a DTEND.
START-LINE is its DTSTART property line, and END-LINE its DTEND or DURATION one
or nil.  These versions overlook a property whose name is not in uppercase, and
after an empty or malformed parameter take the value from a later line.  Return
CAL, or nil if it has no event with a DTSTART."
  (unless (mu4e-autotask--icalendar-ast-p)
    (when-let* ((event (car (icalendar--all-events cal)))
                (start (icalendar--get-event-property event 'DTSTART)))
      (cl-flet
       ((read-p
         (value line) (equal value (and line (string-trim-left line ".*:")))))
       (unless (read-p start start-line)
         (mu4e-autotask--icalendar-refuse-time "starts"))
       (unless (read-p
                (or (icalendar--get-event-property event 'DTEND)
                    (icalendar--get-event-property event 'DURATION))
                end-line)
         (mu4e-autotask--icalendar-refuse-time "ends")))
      (unless (icalendar--get-event-property event 'DTEND)
        (let* ((property (icalendar--get-event-property event 'DURATION))
               (duration
                (and property
                     ;; The decoder does not take the sign.
                     (icalendar--decode-isoduration
                      (string-replace "+" "" property))))
               (days
                (cond
                 (duration
                  (decoded-time-day duration))
                 ((length= start 8)
                  1)
                 (t
                  0)))
               (zone
                (icalendar--find-time-zone
                 (icalendar--get-event-property-attributes event 'DTSTART)
                 (icalendar--convert-all-timezones cal)))
               (moved (icalendar--decode-isodatetime start days zone))
               (end
                (time-add
                 (encode-time moved)
                 (if duration
                     (decoded-time-period (take 3 duration))
                   0))))
          (push (list 'DTEND nil (format-time-string "%Y%m%dT%H%M%SZ" end t))
                (caddr event))))
      cal)))

(defconst mu4e-autotask--icalendar-duration-regexp
  (rx
   string-start "DURATION" (* nonl) ":" (opt "+")
   (group
    "P"
    ;; Emacs 31 adds a duration day by day, so a huge one would hang it.
    (or (seq (** 1 5 digit) (in "DW"))
        (seq
         (opt (** 1 5 digit) "D") "T"
         (or (seq
              (** 1 7 digit)
              "H"
              (opt (** 1 8 digit) "M")
              (opt (** 1 8 digit) "S"))
             (seq (** 1 8 digit) "M" (opt (** 1 8 digit) "S"))
             (seq (** 1 8 digit) "S")))))
   string-end)
  "Regexp matching an unfolded DURATION line, neither negative nor overlong.
Group 1 is the duration without its sign.")

(defun mu4e-autotask--icalendar-date-p (line)
  "Return non-nil if the iCalendar property LINE has or is marked as a date."
  (let ((case-fold-search t))
    (string-match-p
     (concat
      (mu4e-autotask--icalendar-parameter-regexp "VALUE")
      "[[:blank:]]*DATE[[:blank:]]*[;:]\\|:[0-9]\\{8\\}\\'")
     line)))

(defun mu4e-autotask--icalendar-check-date (line)
  "Signal a `user-error' if the date or time in property LINE is contradictory."
  (let ((case-fold-search t))
    (when (string-match
           (rx
            ":" (= 8 digit) (group (opt "T" (= 6 digit) (opt "Z"))) string-end)
           line)
      (let ((time (upcase (match-string 1 line)))
            (datep (mu4e-autotask--icalendar-date-p line)))
        ;; RFC 5545 section 3.2.19 forbids this, and Gnus would move the date or
        ;; time on some Emacs versions.
        (when (and (or datep (string-suffix-p "Z" time))
                   (mu4e-autotask--icalendar-zoned-p line))
          (user-error "Calendar event has a time zone on a date or UTC time"))
        ;; Emacs 31 ignores the time, which does no harm at midnight.
        (when (and datep (not (member time '("" "T000000"))))
          (user-error "Calendar event has a time marked as a date"))))))

(defun mu4e-autotask--icalendar-usable-end-p (start end)
  "Return non-nil if the property line END can end an event with line START.
END is a DTEND or DURATION.  START is nil if the event has no DTSTART."
  (let ((case-fold-search t)
        (datep (and start (mu4e-autotask--icalendar-date-p start))))
    (if (string-prefix-p "DURATION" end t)
        (when (string-match mu4e-autotask--icalendar-duration-regexp end)
          (let ((duration (match-string 1 end)))
            (and (string-match-p "[1-9]" duration)
                 (not (and datep (string-match-p "T.*[1-9]" duration))))))
      (and (mu4e-autotask--icalendar-time-p end)
           (eq (null datep) (null (mu4e-autotask--icalendar-date-p end)))))))

(defun mu4e-autotask--icalendar-check-times (handle)
  "Signal a `user-error' if the first event in HANDLE has unusable times.
Return the property line of its start and that of its end, a DTEND or DURATION,
as (START . END), each nil if missing."
  (mapc
   #'mu4e-autotask--icalendar-check-date
   (mu4e-autotask--icalendar-event-lines handle
                                         "DTSTART"
                                         "DTEND"
                                         "RECURRENCE-ID"))
  (let* ((starts (mu4e-autotask--icalendar-event-lines handle "DTSTART"))
         (start (car starts))
         (ends (mu4e-autotask--icalendar-event-lines handle "DTEND" "DURATION"))
         (end (car ends)))
    (when (or (cdr starts)
              (and start (not (mu4e-autotask--icalendar-time-p start))))
      (mu4e-autotask--icalendar-refuse-time "starts"))
    (when (or (cdr ends)
              (and end (not (mu4e-autotask--icalendar-usable-end-p start end))))
      (mu4e-autotask--icalendar-refuse-time "ends"))
    (cons start end)))

(defun mu4e-autotask--icalendar-event (handle ids)
  "Return the Gnus event for the invitation in HANDLE.
Return nil if it has no event with a DTSTART.  IDS is as for
`gnus-icalendar-event-from-buffer', but may also hold functions called with an
attendee's address.  That function itself signals an error or returns a wrong
end for an all-day event or one without DTEND."
  (pcase-let ((`(,start . ,end) (mu4e-autotask--icalendar-check-times handle)))
    (or
     (mu4e-autotask--with-invitation handle
       ;; Gnus on Emacs 29 and 30 strips "MAILTO:" by `case-fold-search'.  Bind
       ;; it in this buffer, as binding a local value in the draft would not
       ;; reach it.
       (when-let* ((case-fold-search t)
                   (tree (mu4e-autotask--icalendar-parse))
                   (cal
                    (if (mu4e-autotask--icalendar-ast-p)
                        (mu4e-autotask--icalendar-complete-ast tree end)
                      (mu4e-autotask--icalendar-complete-legacy
                       tree start end))))
         (gnus-icalendar-event-from-ical cal ids)))
     ;; The parser may drop a start that is well-formed as text.
     (and start (mu4e-autotask--icalendar-refuse-time "starts")))))

(defun mu4e-autotask--icalendar-listed (handle address)
  "Return how the invitation in HANDLE lists the user, as (LISTED . UNREAD).
LISTED holds the user's addresses among the attendees of the first event, and
UNREAD is non-nil if one of the attendees was not read.  ADDRESS is as for
`mu4e-autotask--icalendar-own-p'."
  (let* ((lines
          (mu4e-autotask--icalendar-naming-lines
           (mu4e-autotask--icalendar-event-lines handle "ATTENDEE")))
         (unread lines)
         (listed nil))
    ;; A matcher that never matches visits every attendee, in the order of
    ;; LINES.
    (mu4e-autotask--icalendar-event
     handle
     (list
      (lambda (attendee)
        (when (and unread
                   (mu4e-autotask--icalendar-attendee-read-p
                    (car unread) attendee address))
          (pop unread))
        (when (and (mu4e-autotask--icalendar-own-p attendee address)
                   (seq-some
                    (lambda (line)
                      (mu4e-autotask--icalendar-address-read-p line attendee))
                    lines))
          (push attendee listed))
        nil)))
    (cons (nreverse listed) unread)))

(defun mu4e-autotask--icalendar-check-unlisted (handle address listed unread)
  "Signal a `user-error' if the invitation in HANDLE may still list the user.
That is as an attendee who was not read or whose EMAIL parameter is the user's
or not one plain address, or in a later event, which the reply does not answer.
The user declined to answer as those in LISTED.  LISTED and UNREAD are as
`mu4e-autotask--icalendar-listed' returns them for ADDRESS."
  (when unread
    (user-error "Cannot read whether the invitation lists you"))
  (when (seq-some
         (lambda (line)
           (let* ((case-fold-search t)
                  (attendee
                   (string-trim (mu4e-autotask--icalendar-address-value line)
                                "mailto:")))
             (not
              (and (mu4e-autotask--icalendar-attendee-read-p
                    line attendee address)
                   (or (not (mu4e-autotask--icalendar-own-p attendee address))
                       (member-ignore-case attendee listed))))))
         (mu4e-autotask--icalendar-naming-lines
          (mapcan
           (lambda (text) (mu4e-autotask--icalendar-lines text "ATTENDEE"))
           (cdr (mu4e-autotask--icalendar-events handle)))))
    (user-error "Cannot answer an invitation to several events at once")))

(defun mu4e-autotask--icalendar-reply-from (handle)
  "Return the From of the current draft replying to the invitation in HANDLE.
Return it as (ADDRESS . NAME), as `mu4e-autotask--icalendar-draft-from' does.
When the invitation lists the user only under other addresses than From, ask
about each in turn whether to send the reply From it; set From to the first one
agreed, with From's name, and if none is, keep From, which the reply adds as an
attendee.  Instead of adding From, signal a `user-error' as
`mu4e-autotask--icalendar-check-unlisted' does.  For the user's addresses, see
`mu4e-autotask--icalendar-own-p'."
  (pcase-let* ((from (mu4e-autotask--icalendar-draft-from))
               (address (car from))
               (`(,listed . ,unread)
                (mu4e-autotask--icalendar-listed handle address)))
    (if (member-ignore-case address listed)
        from
      ;; An unanchored alternative-address regexp may list another's address as
      ;; the user's, so ask about each, and declining all answers as From.
      (if-let* ((chosen
                 (seq-find
                  (lambda (candidate)
                    (y-or-n-p
                     (format
                      (concat
                       "The invitation lists you as %s, not %s; send the RSVP "
                       "From %s rather than as a new attendee? ")
                      candidate address candidate)))
                  listed)))
          (progn
            ;; As `message-use-alternative-email-as-from' rewrites From.
            (message-replace-header
             "From" (message-make-from (cdr from) chosen))
            (mu4e-autotask--icalendar-draft-from))
        (mu4e-autotask--icalendar-check-unlisted handle address listed unread)
        from))))

(defun mu4e-autotask--icalendar-prepare-legacy-reply (handle)
  "Remove nested components from the current buffer, the decoded copy of HANDLE.
On Emacs 29 and 30, Gnus copies DURATION and UID even inside one."
  (unless (mu4e-autotask--icalendar-ast-p)
    (let ((text (mu4e-autotask--icalendar-text handle)))
      (erase-buffer)
      (insert text))))

(defun mu4e-autotask--icalendar-without-comment (reply)
  "Return the unfolded iTIP REPLY text without its event's COMMENT.
Leave time zone comments alone."
  (with-temp-buffer
    (insert reply)
    (goto-char (point-min))
    (when-let* ((begin (mu4e-autotask--icalendar-next-component "VEVENT")))
      (flush-lines "^COMMENT[;:]" begin (point)))
    (buffer-string)))

(defun mu4e-autotask--icalendar-build-reply (handle event status from)
  "Return the iTIP STATUS reply text to the invitation EVENT, or nil.
HANDLE is the text/calendar MIME handle EVENT was parsed from.  FROM is the
reply's From (ADDRESS . NAME), as `mu4e-autotask--icalendar-draft-from' returns
it; the reply answers as that identity.  Signal a `user-error' as
`mu4e-autotask--icalendar-check-uid',
`mu4e-autotask--icalendar-check-occurrence' and
`mu4e-autotask--icalendar-check-answer' do.  Emacs 31's reply builder calls
`string-match' on SUMMARY although it is optional, so when EVENT has none,
supply an empty one in the decoded copy of HANDLE and strip it from the reply.
Strip the event's COMMENT, too: Emacs 31's reply builder copies the organizer's
as the attendee's."
  (let* ((summary-missing (null (gnus-icalendar-event:summary event)))
         ;; Emacs 31 matches an identity against each attendee's address
         ;; without "mailto:" and answers only for the first match, so match all
         ;; of it: a misread one may end in ":mailto:" and the user's.  Emacs 29
         ;; and 30 match against the whole ATTENDEE line.  Both take a string as
         ;; a regexp, and 29 and 30 take no function.  The user's address in
         ;; another URI scheme is not the user.
         (ids
          (list
           (concat
            (if (mu4e-autotask--icalendar-ast-p)
                "\\`"
              ":mailto:")
            (regexp-quote (car from)) "\\'")))
         ;; An invitation that does not list the user gets an attendee built
         ;; from these.
         (user-mail-address (car from))
         (user-full-name
          (if (string-blank-p (or (cdr from) ""))
              user-full-name
            (cdr from))))
    (mu4e-autotask--with-invitation handle
      (mu4e-autotask--icalendar-prepare-legacy-reply handle)
      ;; gnus-icalendar matches attendee addresses under `case-fold-search';
      ;; match them regardless of case, as `mu4e-autotask--icalendar-reply-from'
      ;; compares them.  Bind it in this buffer, as in
      ;; `mu4e-autotask--icalendar-event'.
      (let ((case-fold-search t))
        (when summary-missing
          (goto-char (point-min))
          (re-search-forward "^BEGIN:VEVENT\r?\n")
          (insert "SUMMARY:\n"))
        (when-let* ((built
                     (gnus-icalendar-event-reply-from-buffer
                      (current-buffer) status ids)))
          (mu4e-autotask--icalendar-check-uid handle built)
          (mu4e-autotask--icalendar-check-occurrence handle built)
          (mu4e-autotask--icalendar-check-answer built status (car from))
          (mu4e-autotask--icalendar-without-comment
           (if summary-missing
               ;; Builders render the placeholder as "SUMMARY:" (Emacs 31) or
               ;; "SUMMARY:<Status>: " (older).
               (replace-regexp-in-string "^SUMMARY:.*\n" "" built t t)
             built)))))))

;; mu4e 1.14 copies the parent's parts of these types into a reply; the RSVP
;; binds it to nil so it carries none of the invitation's parts.  Declared
;; because mu4e before 1.14 lacks it, yet the binding must be dynamic.
(defvar mu4e-compose-reply-include-mime-types)

(defun mu4e-autotask--icalendar-draft-from ()
  "Return the current draft's From address and name as (ADDRESS . NAME).
NAME is nil when From has none, or when its non-ASCII mailbox defeats parsing
the encoded header.  Signal a `user-error' when From has no address."
  (let* ((field (message-field-value "From"))
         (address (and field (mail-strip-quoted-names field))))
    (unless (and address (string-search "@" address))
      (user-error "The RSVP draft has no From address"))
    (cons
     address
     ;; The parser takes the encoded form message sends, and drops non-ASCII
     ;; characters of a decoded one; encoding a non-ASCII mailbox breaks the
     ;; parse.
     (when-let* ((encoded-name
                  (ignore-errors
                    (cdr
                     (mail-header-parse-address
                      (mail-encode-encoded-word-string field t))))))
       (mail-decode-encoded-word-string encoded-name)))))

;; This intentionally parallels mu4e's own `mu4e-icalendar-reply' rather
;; than delegating to it: loading mu4e-icalendar installs global advice on
;; `gnus-icalendar-reply'; its gnus-icalendar org-capture/diary side effects
;; would record the event before the send is confirmed, conflicting with the
;; org-gcal recording here; and it does not leave the compose buffer current
;; as `mu4e-autotask-do-send-email' requires.
(defun mu4e-autotask--icalendar-compose-rsvp (organizer handle event status)
  "Compose the iTIP STATUS reply to the invitation EVENT.
ORGANIZER is the address the reply goes to and HANDLE the text/calendar MIME
handle it is built from.  Leave the compose buffer current.  Signal a
`user-error' as `mu4e-autotask--icalendar-reply-from' and
`mu4e-autotask--icalendar-build-reply' do, or when no reply can be built; on a
failure after composing, discard the draft."
  (let* ((message-signature nil)
         (message-cite-function #'mu4e-message-cite-nothing)
         (mu4e-compose-reply-include-mime-types nil)
         ;; The context is already picked.  Composing, mu4e would ask for one
         ;; again or switch, setting its variables into the bindings above;
         ;; hide the contexts as `mu4e-autotask-send-email' does.
         (mu4e-contexts nil))
    ;; mu4e renders the invitation for a citation and then discards it.  Leave
    ;; out the calendar, which Gnus cannot read again if it is all-day or has
    ;; no DTEND.  The second variable covers a multipart/alternative, whose
    ;; preferred part Gnus displays without consulting the first.
    (let* ((calendar (rx string-start "text/calendar" string-end))
           (gnus-ignored-mime-types (cons calendar gnus-ignored-mime-types))
           (mm-inline-override-types (cons calendar mm-inline-override-types)))
      (mu4e-compose-reply-to organizer))
    (let ((draft (current-buffer))
          (reply-buffer nil)
          (hook-installed nil))
      ;; Until the kill-buffer-hook below ties REPLY-BUFFER's lifetime to the
      ;; draft, a failure would leave a draft without the reply, or orphan
      ;; REPLY-BUFFER; discard both on such a non-local exit.
      (unwind-protect
          (let ((reply
                 ;; mu4e may send the reply From a personal address other
                 ;; than `user-mail-address', the one the invitation was sent
                 ;; to.
                 (mu4e-autotask--icalendar-build-reply
                  handle
                  event
                  status
                  (mu4e-autotask--icalendar-reply-from handle))))
            (unless reply
              (user-error "Cannot build the iTIP reply for this invitation"))
            (setq reply-buffer
                  (mu4e-autotask--icalendar-fill-reply-buffer reply))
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
            (kill-buffer reply-buffer))
          (when (buffer-live-p draft)
            (with-current-buffer draft
              (mu4e-autotask--discard-draft))))))))

(defun mu4e-autotask--icalendar-reply-context (msg)
  "Return the mu4e context a reply to MSG would be composed in, or nil.
Do not switch to it, but ask for it if `mu4e-compose-context-policy' says to.
Signal a `user-error' when the variable `user-full-name' is blank in that
context."
  ;; Pick the context now, as mu4e would only while composing, so the name
  ;; checked is the one the reply is sent with.
  (let* ((context (mu4e-context-determine msg mu4e-compose-context-policy))
         ;; Without FORCE, switching to the current context sets nothing.
         (name
          (if (and context (not (eq context (mu4e-context-current))))
              (alist-get 'user-full-name (mu4e-context-vars context)
                         user-full-name)
            user-full-name)))
    ;; An attendee gnus-icalendar adds is named by `user-full-name', which
    ;; composing binds to the From name, falling back to this one; an empty CN
    ;; fails Emacs 31's icalendar validation.  From is known only after
    ;; composing, so require this name here, before the prompt.
    (unless (and name (not (string-blank-p name)))
      (user-error "Sending a calendar RSVP requires setting `user-full-name'"))
    context))

(defun mu4e-autotask--icalendar-rsvp (msg)
  "Run the built-in RSVP flow for the calendar invitation in MSG."
  (mu4e-autotask--with-mime-handle (handle msg "text/calendar")
    (let ((event
           (mu4e-autotask--icalendar-event
            handle (mu4e-personal-addresses 'no-regexp))))
      (unless (and event (gnus-icalendar-event-request-p event))
        (user-error "Not a calendar meeting request"))
      (mu4e-autotask--icalendar-check-event handle event)
      ;; Capture the event fields as plain strings: HANDLE, and the EVENT
      ;; derived from it, belong to the enclosing macro, so the send success
      ;; function must not close over them.
      (let* ((organizer (mu4e-autotask--icalendar-organizer msg event handle))
             (context (mu4e-autotask--icalendar-reply-context msg))
             (status (mu4e-autotask--icalendar-read-status))
             ;; SUMMARY is optional in RFC 5545.
             (title
              (or (mu4e-autotask--join-lines
                   (gnus-icalendar-event:summary event))
                  (mu4e-autotask--join-lines (mu4e-message-field msg :subject))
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
               (condition-case err
                   (or
                    ;; org-gcal posts no recurrence, so it would record only
                    ;; the first occurrence.
                    (when (mu4e-autotask--icalendar-recurring-p handle)
                      '(user-error
                        "Cannot record a recurring event with org-gcal"))
                    (when (mu4e-autotask--icalendar-zone-dropped-p handle)
                      '(user-error
                        "Cannot read the time zone of the calendar event"))
                    (when (time-less-p
                           (gnus-icalendar-event:end-time event)
                           (gnus-icalendar-event:start-time event))
                      '(user-error
                        "Cannot record an event that ends before it starts"))
                    (when-let* ((reason
                                 (mu4e-autotask--unsafe-text-refusal
                                  title time location description)))
                      (list 'user-error reason))
                    (ignore (mu4e-autotask--require-org-gcal)))
                 (error
                  err)))))
        ;; An RSVP must not go out only for the recording to fail.  But the
        ;; target function may decline this message (returning nil), in which
        ;; case nothing would be recorded.  Signaling an error rather than
        ;; offering to send the RSVP without recording is a deliberate design
        ;; decision: with a target, an accepted invitation is meant to be
        ;; recorded, and one that cannot be is to be answered another way.
        (when (and refusal (funcall target-fn msg))
          (signal (car refusal) (cdr refusal)))
        ;; Switch only now, so leaving before composing keeps the current
        ;; context.
        (when context
          (mu4e-context-switch nil (mu4e-context-name context)))
        (mu4e-autotask--icalendar-compose-rsvp organizer handle event status)
        (mu4e-autotask-do-send-email
         organizer
         (lambda ()
           ;; Resolve the target only after the send is confirmed: the target
           ;; function may have side effects, so a cancelled send must not run
           ;; it, nor a refusal rerun it after it returned nil above.
           (when-let* ((target
                        (and recording (not refusal) (funcall target-fn msg))))
             (mu4e-autotask-create-org-gcal-event
              target
              title
              time
              :description description
              :location location))))))))

(provide 'mu4e-autotask)
;;; mu4e-autotask.el ends here
