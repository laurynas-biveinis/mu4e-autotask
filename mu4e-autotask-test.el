;;; mu4e-autotask-test.el --- Tests for mu4e-autotask -*- lexical-binding: t -*-
;; jscpd:ignore-start

;; Copyright (C) 2026 Laurynas Biveinis

;; Author: Laurynas Biveinis <laurynas.biveinis@gmail.com>
;; Assisted-by: Claude Code:claude-opus-4-8
;; Assisted-by: Claude Code:claude-fable-5
;; Assisted-by: Claude Code:claude-opus-5-5
;; Assisted-by: Claude Code:claude-opus-5-6
;; Assisted-by: Codex:gpt-6
;; URL: https://github.com/laurynas-biveinis/mu4e-autotask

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

;; ERT test suite for mu4e-autotask.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'mm-decode)
(require 'mm-uu)
(require 'mailcap)
(require 'qp)
(require 'org-agenda)
(require 'org-capture)
(require 'mu4e-autotask)
(require 'mu4e-draft)

;;; Test helpers

(defvar mu4e-autotask-test--buffers nil
  "Buffers created during a test, killed on cleanup.")

(defmacro mu4e-autotask-test--with-cleanup (&rest body)
  "Run BODY, then kill the buffers recorded in `mu4e-autotask-test--buffers'."
  (declare (indent 0))
  `(let ((mu4e-autotask-test--buffers nil))
     (unwind-protect
         (progn
           ,@body)
       (dolist (buf mu4e-autotask-test--buffers)
         (when (buffer-live-p buf)
           (kill-buffer buf))))))

(defun mu4e-autotask-test--handle (content &optional mime-type encoding charset)
  "Return a MIME handle whose body, as transferred, is CONTENT.
CONTENT must be ASCII or a unibyte string, as `mm-get-part' reads the body as
bytes: `encode-coding-string' non-ASCII text first.
MIME-TYPE is the handle's declared content-type, defaulting to \"text/plain\".
ENCODING is its Content-Transfer-Encoding symbol (e.g. `quoted-printable'), or
nil for none; `mm-get-part' decodes CONTENT through it.  CHARSET, when non-nil,
is the content-type's charset parameter (e.g. \"utf-8\").
The backing buffer is recorded in `mu4e-autotask-test--buffers' for cleanup."
  (cl-assert
   (or (not (multibyte-string-p content))
       (string-match-p "\\`[[:ascii:]]*\\'" content))
   nil "Non-ASCII multibyte CONTENT: %S" content)
  (let ((buf (generate-new-buffer " *mu4e-autotask-test*")))
    (push buf mu4e-autotask-test--buffers)
    (with-current-buffer buf
      (insert content))
    (mm-make-handle
     buf
     (cons
      (or mime-type "text/plain") (and charset (list (cons 'charset charset))))
     encoding)))

(defvar mu4e-autotask-test--called nil
  "Message passed to `mu4e-autotask-test--record-call', or nil if it never ran.
A dispatch test binds this to nil, registers `mu4e-autotask-test--record-call'
as a rule's `:action-fn', then asserts both whether the action ran and which
message it received.")

(defun mu4e-autotask-test--record-call (msg)
  "Record MSG as the dispatch action that ran, in `mu4e-autotask-test--called'."
  (setq mu4e-autotask-test--called msg))

(defvar mu4e-autotask-test--browsed 'unset
  "URL passed to the `browse-url' stub, or `unset' if never called.
A `mu4e-autotask-browse-url-matching' test binds this to `unset', stubs in the
recorder for `browse-url', then asserts the URL that would have been visited (or
that it stayed `unset' when no URL matched).")

(defun mu4e-autotask-test--record-browse (url &rest _)
  "Record URL as the stubbed `browse-url' target.
Store it in `mu4e-autotask-test--browsed'."
  (setq mu4e-autotask-test--browsed url))

(defun mu4e-autotask-test--abort-hook ()
  "Signal a `user-error', standing in for a pre-action hook member that aborts."
  (user-error "No clock"))

(defvar mu4e-autotask-test--parts nil
  "MIME parts that `mu4e-autotask-test--mime-parts' returns while stubbed in.")

(defun mu4e-autotask-test--mime-parts ()
  "Return `mu4e-autotask-test--parts'.
Stand-in for `mu4e-view-mime-parts' that `mu4e-autotask-test--with-mime-parts'
installs."
  mu4e-autotask-test--parts)

(defmacro mu4e-autotask-test--with-mime-parts (parts &rest body)
  "Run BODY with `mu4e-view-mime-parts' stubbed to return PARTS."
  (declare (indent 1) (debug t))
  `(let ((mu4e-autotask-test--parts ,parts))
     (cl-letf (((symbol-function 'mu4e-view-mime-parts)
                #'mu4e-autotask-test--mime-parts))
       ,@body)))

(defvar mu4e-autotask-test--saved nil
  "Reversed list of (HANDLE . PATH) conses recorded while saving attachments.")

(defun mu4e-autotask-test--record-save (handle path)
  "Record saving attachment HANDLE to PATH in `mu4e-autotask-test--saved'.
The conses accumulate newest-first; reverse the list before asserting on it.
Serves both as the FN given to `mu4e-autotask-for-each-attachment' and as a
`mm-save-part-to-file' stand-in."
  (push (cons handle path) mu4e-autotask-test--saved))

(defun mu4e-autotask-test--invite-ics
    (method &optional description omit-organizer)
  "Return iCalendar text with METHOD for calendar invitation fixtures.
DESCRIPTION overrides the event description and may contain backslash-n
escapes per RFC 5545.  With OMIT-ORGANIZER, leave out the ORGANIZER property."
  (concat
   "BEGIN:VCALENDAR\n"
   "METHOD:"
   method
   "\n"
   "PRODID:Test\n"
   "VERSION:2.0\n"
   "BEGIN:VEVENT\n"
   (if omit-organizer
       ""
     "ORGANIZER:MAILTO:org@example.com\n")
   "DTSTART:20260611T150000Z\n"
   "DTEND:20260611T153000Z\n"
   "SUMMARY:Team meeting\n"
   "LOCATION:Room 5\n"
   "DESCRIPTION:"
   (or description "Agenda")
   "\n"
   "ATTENDEE;RSVP=TRUE;PARTSTAT=NEEDS-ACTION;CN=Me:MAILTO:me@example.com\n"
   "UID:test-uid-1\n"
   "END:VEVENT\n"
   "END:VCALENDAR\n"))

(defvar mu4e-autotask-test--files nil
  "Temp files created during a test, deleted with their buffers on cleanup.")

(defun mu4e-autotask-test--temp-file (&optional suffix)
  "Create an empty temp file with SUFFIX, register it for cleanup, return it."
  (let ((file (make-temp-file "mu4e-autotask-test" nil suffix)))
    (push file mu4e-autotask-test--files)
    file))

(defmacro mu4e-autotask-test--with-message-file (spec &rest body)
  "Bind a temp message file and run BODY.
SPEC is (VAR CONTENTS): bind VAR to a new temp file holding CONTENTS, written
without conversion so that its bytes and line endings reach the file unchanged.
Delete the file when BODY exits."
  (declare (indent 1) (debug ((symbolp form) body)))
  (let ((var (nth 0 spec)))
    `(let ((,var (make-temp-file "mu4e-autotask-test")))
       (unwind-protect
           (progn
             (let ((contents ,(nth 1 spec))
                   (coding-system-for-write 'no-conversion))
               (cl-assert
                (stringp contents) nil "CONTENTS is not a string: %S" contents)
               (write-region contents nil ,var nil 'silent))
             ,@body)
         (delete-file ,var)))))

(defconst mu4e-autotask-test--message-headers
  (concat
   "From: Org <org@example.com>\n"
   "To: me@example.com\n"
   "Subject: Meeting\n"
   "MIME-Version: 1.0\n")
  "The leading headers shared by the fixture invitation messages.")

(defun mu4e-autotask-test--invite-headers (method &optional charset encoding)
  "Return the headers of a single-part invitation message with METHOD.
Its text/calendar part declares CHARSET, utf-8 if nil, and the
Content-Transfer-Encoding ENCODING, a symbol, if non-nil."
  (concat
   mu4e-autotask-test--message-headers
   (format "Content-Type: text/calendar; method=%s; charset=%s\n"
           method
           (or charset "utf-8"))
   (if encoding
       (format "Content-Transfer-Encoding: %s\n" encoding)
     "")
   "\n"))

(defun mu4e-autotask-test--write-invite
    (method &optional description omit-organizer charset)
  "Write a single-part text/calendar message with METHOD and DESCRIPTION.
The message is written as UTF-8, any raw bytes in DESCRIPTION verbatim, and its
part declares CHARSET, utf-8 if nil.  With OMIT-ORGANIZER, leave out the event's
ORGANIZER property.  Return the message file path, registered for cleanup."
  (let ((file (mu4e-autotask-test--temp-file))
        (coding-system-for-write 'utf-8-unix))
    (with-temp-file file
      (insert
       (mu4e-autotask-test--invite-headers method charset)
       (mu4e-autotask-test--invite-ics method description omit-organizer)))
    file))

(defun mu4e-autotask-test--write-transformed-request (regexp rep)
  "Write a REQUEST invitation with REGEXP in its iCalendar text replaced.
REP is the replacement.  Return the message file path, registered for
cleanup."
  (let ((file (mu4e-autotask-test--temp-file)))
    (with-temp-file file
      (insert
       (mu4e-autotask-test--invite-headers "REQUEST")
       (replace-regexp-in-string
        regexp rep (mu4e-autotask-test--invite-ics "REQUEST"))))
    file))

(defun mu4e-autotask-test--invite-msg (file &optional subject)
  "Return a calendar-flagged fake mu4e message plist for FILE.
SUBJECT is its Subject, Meeting if nil."
  `(:path
    ,file
    :from ((:email "org@example.com"))
    :subject ,(or subject "Meeting")
    :flags (seen calendar)))

(defun mu4e-autotask-test--request-msg
    (&optional description omit-organizer charset)
  "Write a METHOD:REQUEST invitation and return its fake mu4e message.
DESCRIPTION, OMIT-ORGANIZER and CHARSET are passed on to
`mu4e-autotask-test--write-invite'."
  (mu4e-autotask-test--invite-msg
   (mu4e-autotask-test--write-invite "REQUEST"
                                     description omit-organizer charset)))

(defun mu4e-autotask-test--personal-addresses (&rest _)
  "Return the test identity, standing in for `mu4e-personal-addresses'."
  '("me@example.com"))

(defun mu4e-autotask-test--make-draft (to)
  "Create a `message-mode' draft buffer addressed to TO and leave it current.
Return the buffer.  Mirrors the real `mu4e-compose-reply-to', which leaves a
new draft buffer current, From the user.
The buffer is recorded in `mu4e-autotask-test--buffers' for cleanup."
  (let ((buf (generate-new-buffer " *draft*")))
    (push buf mu4e-autotask-test--buffers)
    (set-buffer buf)
    (insert
     "From: "
     (message-make-from)
     "\n"
     "To: "
     to
     "\n"
     "Subject: Re: Meeting\n"
     mail-header-separator
     "\n")
    (message-mode)
    buf))

(defvar mu4e-autotask-test--draft-to nil
  "Address passed to `mu4e-autotask-test--reply-to', or nil if it never ran.")

(defun mu4e-autotask-test--reply-to (to)
  "Stand-in for `mu4e-compose-reply-to': create and record a draft to TO."
  (setq mu4e-autotask-test--draft-to to)
  (mu4e-autotask-test--make-draft to))

(defvar mu4e-autotask-test--prompted nil
  "Non-nil once a `mu4e-autotask-test--choose-' RSVP prompt stand-in ran.")

(defvar mu4e-autotask-test--sent nil
  "What the send stand-in that ran recorded, nil before one ran.
Each `message-send-and-exit' stand-in's docstring says what it records.")

(defvar mu4e-autotask-test--posted nil
  "Entry text captured by `mu4e-autotask-test--record-post', or nil.")

(defvar mu4e-autotask-test--target-calls 0
  "How many times an event target stand-in ran.")

(defun mu4e-autotask-test--choose-accept (&rest _)
  "Stand-in for `read-multiple-choice': record the prompt, accept."
  (setq mu4e-autotask-test--prompted t)
  '(?a "accept"))

(defun mu4e-autotask-test--choose-tentative (&rest _)
  "Stand-in for `read-multiple-choice': record the prompt, tentative."
  (setq mu4e-autotask-test--prompted t)
  '(?t "tentative"))

(defun mu4e-autotask-test--choose-decline (&rest _)
  "Stand-in for `read-multiple-choice': record the prompt, decline."
  (setq mu4e-autotask-test--prompted t)
  '(?d "decline"))

(defun mu4e-autotask-test--choose-quit (&rest _)
  "Stand-in for `read-multiple-choice': record the prompt, quit."
  (setq mu4e-autotask-test--prompted t)
  '(?q "quit"))

(defconst mu4e-autotask-test--from-question "The invitation lists you as "
  "How the RSVP's question whether to send it From a listed address starts.")

(defun mu4e-autotask-test--confirm-send (prompt)
  "Stand-in for `y-or-n-p': confirm the send.
Fail on the RSVP's question about its From address, PROMPT starting with
`mu4e-autotask-test--from-question', which only tests answering it expect."
  (should-not (string-prefix-p mu4e-autotask-test--from-question prompt))
  t)

(defun mu4e-autotask-test--refuse-send (_prompt)
  "Stand-in for `y-or-n-p': refuse the send."
  nil)

(defun mu4e-autotask-test--message-subject (_field)
  "Stand-in for `message-field-value': return the fixture subject."
  "Subj")

(defun mu4e-autotask-test--unexpected-prompt (_prompt)
  "Stand-in for a prompt that must never be reached."
  (error "Unexpected prompt"))

(defun mu4e-autotask-test--failing-success-fn ()
  "Send success function that signals an error."
  (error "Recording failed"))

(defun mu4e-autotask-test--quitting-success-fn ()
  "Send success function that signals a quit."
  (signal 'quit nil))

(defun mu4e-autotask-test--send-recording-content ()
  "Stand-in for `message-send-and-exit': record the outgoing draft text."
  (setq mu4e-autotask-test--sent (buffer-string)))

(defun mu4e-autotask-test--send-recording-mml ()
  "Stand-in for `message-send-and-exit': record the draft body's MML parse.
mml parses only the body, as `message-encode-message-body' narrows to it."
  (setq mu4e-autotask-test--sent
        (save-excursion
          (save-restriction
            (message-goto-body)
            (narrow-to-region (point) (point-max))
            (mml-parse)))))

(defconst mu4e-autotask-test--secure-method "pgpmime"
  "The mml security method the test drafts are signed or encrypted with.
The stand-ins pass it rather than leave the session's `mml-secure-method'
in force, so that the assertions can expect it.")

(defun mu4e-autotask-test--mml-child-p (item)
  "Return non-nil if ITEM of an MML parse element is a child element.
The element's other items are its attributes, conses of a symbol and a
string or number."
  (consp (cdr item)))

(defun mu4e-autotask-test--mml-part-summary (part)
  "Return the file name of the MML attachment PART, or else its contents."
  (or (cdr (assq 'filename part)) (cdr (assq 'contents part))))

(defun mu4e-autotask-test--secured-parts (parsed)
  "Return the parts of the single element of the MML parse PARSED.
Each is as `mu4e-autotask-test--mml-part-summary' gives it: the element's
own contents when it is one part, or its child parts' when it is a
multipart."
  (let ((element (car parsed)))
    (if (eq (car element) 'part)
        (list (mu4e-autotask-test--mml-part-summary element))
      (mapcar
       #'mu4e-autotask-test--mml-part-summary
       (seq-filter #'mu4e-autotask-test--mml-child-p (cdr element))))))

(defun mu4e-autotask-test--should-secure-all (parsed mode)
  "Assert that the MML parse PARSED is a single element secured by MODE.
MODE is `sign' or `encrypt'.  That element is what mml makes of mu4e's
<#secure> tag when every part follows it."
  (should (= (length parsed) 1))
  (should
   (equal (cdr (assq mode (cdar parsed))) mu4e-autotask-test--secure-method)))

(defun mu4e-autotask-test--case-label (format-string &rest args)
  "Return FORMAT-STRING formatted with ARGS, for an `ert-info' label.
Line breaks and other control characters in ARGS that FORMAT-STRING formats
with %S print escaped, so that a failure's label shows them as such."
  (let ((print-escape-newlines t)
        (print-escape-control-characters t))
    (apply #'format format-string args)))

(defvar mu4e-autotask-test--draft-secure nil
  "The mml command securing the stand-ins' drafts, or nil to leave them be.
It stands for the one mu4e's crypto policy calls.")

(defun mu4e-autotask-test--finish-draft ()
  "Finish composing the current draft as mu4e does.
mu4e puts the <#secure> tag of its crypto policy, the one
`mu4e-autotask-test--draft-secure' inserts here, at the top of the body,
then enters `mu4e-compose-mode', whose hooks run with the tag in place."
  (when mu4e-autotask-test--draft-secure
    (funcall mu4e-autotask-test--draft-secure
             mu4e-autotask-test--secure-method))
  (run-hooks 'mu4e-compose-mode-hook))

(defun mu4e-autotask-test--greeting-hook ()
  "`mu4e-compose-mode-hook' member that greets atop the body, as a user's may."
  (message-goto-body)
  (insert "GREETING\n"))

(defun mu4e-autotask-test--run-sent-hooks ()
  "Stand-in for `message-send-and-exit': run the sent hooks, record nothing.
Run the current buffer's `message-sent-hook' without the session's global
members, which a local hook list runs through its t."
  (cl-letf (((default-value 'message-sent-hook) nil))
    (run-hooks 'message-sent-hook)))

(defun mu4e-autotask-test--send-running-hooks ()
  "Stand-in for `message-send-and-exit': record the send, run the sent hooks.
Run them as `mu4e-autotask-test--run-sent-hooks' does."
  (setq mu4e-autotask-test--sent t)
  (mu4e-autotask-test--run-sent-hooks))

(defun mu4e-autotask-test--record-post (&rest _)
  "Stand-in for `org-gcal-post-at-point': capture the entry buffer text."
  (setq mu4e-autotask-test--posted
        (buffer-substring-no-properties (point-min) (point-max))))

(defun mu4e-autotask-test--target-for (org-file)
  "Return an event target function mapping any message to ORG-FILE.
The calendar id is the fixture constant cal@example.com."
  (lambda (_msg) (cons org-file "cal@example.com")))

(defun mu4e-autotask-test--malformed-target-row (row)
  "Return ROW (LABEL TARGET FAULT) with FAULT replaced by its refusal.
FAULT is `shape', `name' or `id'; the refusal is the message refusing
TARGET, naming the part at fault."
  (pcase-let ((`(,label ,target ,fault) row))
    (list
     label target
     (pcase-exhaustive fault
       ('shape
        (format (concat
                 "Event target must be a cons of strings "
                 "(ORG-FILE . CALENDAR-ID): %S")
                target))
       ('name
        (format (concat
                 "Event Org file must be non-empty "
                 "and name a file, not a directory: %S")
                (car target)))
       ('id
        (format (concat
                 "Event calendar ID must be non-empty, "
                 "without whitespace or control characters: %S")
                (cdr target)))))))

(defun mu4e-autotask-test--malformed-targets (file)
  "Return (LABEL TARGET REFUSAL) rows of malformed event targets.
Each misuses or replaces the org FILE.  REFUSAL is the message refusing
TARGET, naming the part at fault."
  (let ((directory (directory-file-name temporary-file-directory)))
    (mapcar
     #'mu4e-autotask-test--malformed-target-row
     `(("List target" (,file "cal@example.com") shape)
       ("String target" "cal@example.com" shape)
       ("Non-string file" (10 . "cal@example.com") shape)
       ("Empty file" ("" . "cal@example.com") name)
       ("Directory" (,directory . "cal@example.com") name)
       ("Directory name of a file"
        (,(file-name-as-directory file) . "cal@example.com")
        name)
       ("Line break in calendar ID" (,file . "cal@example.com\n:END:") id)
       ("Carriage return in calendar ID" (,file . "cal@example.com\r") id)
       ("Empty calendar ID" (,file . "") id)
       ("Blank in calendar ID" (,file . "cal @example.com") id)
       ("Tab in calendar ID" (,file . "cal\t@example.com") id)
       ("Leading blank in calendar ID" (,file . " cal@example.com") id)
       ("Trailing tab in calendar ID" (,file . "cal@example.com\t") id)
       ("No-break space in calendar ID" (,file . "cal\u00a0@example.com") id)
       ("NUL in calendar ID" (,file . "cal\0@example.com") id)))))

(defconst mu4e-autotask-test--text-mode-cookie "-*- mode: text -*-\n"
  "File text that opens in Text mode, whatever the file name.")

(defun mu4e-autotask-test--unexpected-warning (&rest args)
  "Fail if `display-warning' is called with ARGS during a send."
  (ert-fail (list "Warning displayed before send cleanup" args)))

(defmacro mu4e-autotask-test--queued-warnings (&rest body)
  "Return the warnings BODY queued and fail on any immediate warning."
  (declare (indent 0) (debug t))
  `(let ((delayed-warnings-list nil))
     (cl-letf (((symbol-function 'display-warning)
                #'mu4e-autotask-test--unexpected-warning))
       ,@body)
     delayed-warnings-list))

(defun mu4e-autotask-test--follow-up-warnings (failure)
  "Return the expected `delayed-warnings-list' for follow-up FAILURE."
  `((mu4e-autotask
     ,(concat "Message sent, but the follow-up action failed: " failure)
     :error nil)))

(defun mu4e-autotask-test--non-org-refusal (org-file)
  "Return the message refusing to record into non-Org ORG-FILE."
  (format "Event Org file does not open in Org mode: %S" org-file))

(defun mu4e-autotask-test--missing-directory ()
  "Return the name of a directory that does not exist.
An empty file name expands to `default-directory'; binding it to this keeps
the refusal of that name from depending on the directory."
  (file-name-as-directory
   (make-temp-name (expand-file-name "missing-" temporary-file-directory))))

(defun mu4e-autotask-test--mm-buffer-p (buffer)
  "Return non-nil if BUFFER is an mm-decode part content buffer."
  (string-prefix-p " *mm*" (buffer-name buffer)))

(defun mu4e-autotask-test--new-mm-buffers (buffers-before)
  "Return the mm-decode part content buffers that are not in BUFFERS-BEFORE.
Comparing with a snapshot ignores part buffers that other code, such as an open
mu4e view, holds."
  (seq-filter
   #'mu4e-autotask-test--mm-buffer-p
   (seq-difference (buffer-list) buffers-before)))

(defun mu4e-autotask-test--rsvp-reply-buffer-p (buffer)
  "Return non-nil if BUFFER is a per-RSVP iTIP reply buffer."
  (string-prefix-p " *mu4e-autotask-rsvp*" (buffer-name buffer)))

(defvar mu4e-autotask-test--missing-library "org-gcal"
  "Library missing when loading org-gcal, either itself or a dependency.")

(defun mu4e-autotask-test--require-without-org-gcal
    (real-require feature &optional filename noerror)
  "Call REAL-REQUIRE on FEATURE, FILENAME and NOERROR except for org-gcal.
For org-gcal, signal `file-missing' for `mu4e-autotask-test--missing-library'.
NOERROR covers only org-gcal itself."
  (cond
   ((not (eq feature 'org-gcal))
    (funcall real-require feature filename noerror))
   ((and noerror (equal mu4e-autotask-test--missing-library "org-gcal"))
    nil)
   (t
    (signal 'file-missing
            (list
             "Cannot open load file"
             "No such file or directory"
             mu4e-autotask-test--missing-library)))))

(defun mu4e-autotask-test--reply-buffer ()
  "Return the single live per-RSVP reply buffer; fail unless exactly one."
  (let ((buffers
         (cl-remove-if-not
          #'mu4e-autotask-test--rsvp-reply-buffer-p (buffer-list))))
    (should (equal (length buffers) 1))
    (car buffers)))

(defun mu4e-autotask-test--should-leave-no-rsvp-buffers ()
  "Assert no RSVP draft or per-RSVP reply buffer is live.
The drafts are the buffers in `mu4e-autotask-test--buffers', so the test must
record no other buffer there, such as a MIME handle's."
  (should-not (seq-some #'buffer-live-p mu4e-autotask-test--buffers))
  (should-not
   (seq-some #'mu4e-autotask-test--rsvp-reply-buffer-p (buffer-list))))

(defmacro mu4e-autotask-test--should-refuse (reason &rest body)
  "Assert BODY signals a `user-error' for REASON and sends or leaves no RSVP.
Call it inside `mu4e-autotask-test--with-rsvp'."
  (declare (indent 1) (debug t))
  `(progn
     (should
      (equal
       (should-error
        (progn
          ,@body)
        :type 'user-error)
       (list 'user-error ,reason)))
     (should-not mu4e-autotask-test--sent)
     (mu4e-autotask-test--should-leave-no-rsvp-buffers)))

(defconst mu4e-autotask-test--recorded-event-re
  (concat
   "\\`\\* Team meeting\n"
   ":PROPERTIES:\n"
   ":calendar-id: cal@example\\.com\n"
   ":LOCATION: Room 5\n"
   ":END:\n"
   ":org-gcal:\n"
   "<2026-06-1[0-9] [0-9:]+-[0-9:]+>\n"
   "\n"
   "Agenda\n"
   ":END:\n\\'")
  "Anchored regex matching the whole recorded entry of the default fixture.
The timestamp hour is left open because the fixture's UTC times render in
the local time zone.")

(defun mu4e-autotask-test--dispatch-rsvp (msg choice send &optional confirm)
  "Dispatch MSG through the RSVP flow with the standard stand-ins installed.
CHOICE stands in for `read-multiple-choice', SEND for `message-send-and-exit'
and CONFIRM, if non-nil, for `y-or-n-p'.  Without CONFIRM the send confirmation
is auto-accepted.  `org-gcal-post-at-point' records the entry into
`mu4e-autotask-test--posted'."
  (cl-letf (((symbol-function 'read-multiple-choice) choice)
            ((symbol-function 'y-or-n-p)
             (or confirm #'mu4e-autotask-test--confirm-send))
            ((symbol-function 'message-send-and-exit) send)
            ((symbol-function 'org-gcal-post-at-point)
             #'mu4e-autotask-test--record-post))
    (mu4e-autotask-dispatch msg)))

(defun mu4e-autotask-test--nonexistent-target (_msg)
  "Event target stand-in naming a file that must never be written.
Counts its calls in `mu4e-autotask-test--target-calls'."
  (cl-incf mu4e-autotask-test--target-calls)
  '("/nonexistent.org" . "cal@example.com"))

(defun mu4e-autotask-test--nil-target (_msg)
  "Event target stand-in declining every message.
Counts its calls in `mu4e-autotask-test--target-calls'."
  (cl-incf mu4e-autotask-test--target-calls)
  nil)

;; Value-less declarations: `mu4e-autotask-test--with-rsvp' hides any
;; installed org-gcal, so it binds its name customizations to their org-gcal
;; defaults.
(defvar org-gcal-drawer-name)
(defvar org-gcal-calendar-id-property)

(defun mu4e-autotask-test--free-temp-buffer-name ()
  "Rename the buffer ERT runs the test in, so the package can use its name.
With \" *temp*\" taken, `with-temp-buffer' adds a random number to it.  Parsing
an unreadable property on Emacs 31 fails if that makes 9 or 10 characters."
  ;; https://github.com/laurynas-biveinis/mu4e-autotask/issues/87
  (when-let* ((buffer (get-buffer " *temp*")))
    (with-current-buffer buffer
      (rename-buffer " *mu4e-autotask-test-ert*" t))))

(defmacro mu4e-autotask-test--with-rsvp (&rest body)
  "Run BODY with the invariant RSVP mocks installed, then clean up.
Installs `mu4e-autotask-test--reply-to' for `mu4e-compose-reply-to' and
`mu4e-autotask-test--personal-addresses' for `mu4e-personal-addresses', and
resets the dispatch-path customizations to their defaults so the RSVP flow runs
regardless of the ambient session: `mu4e-autotask-rules' and
`mu4e-autotask-pre-action-hook' to nil, `mu4e-autotask-handle-icalendar' to t,
`mu4e-autotask-icalendar-event-target-function' to nil, and `mu4e-contexts' and
`message-alternative-emails' to nil.  Binds the variable `user-mail-address' to
the address the invitations list, so RSVPs are sent From it, the variable
`user-full-name' non-empty, which the RSVP flow requires, and the org-gcal
drawer and property names to their org-gcal defaults.  Calls
`mu4e-autotask-test--free-temp-buffer-name'.  Installs
`mu4e-autotask-test--require-without-org-gcal' for `require', so tests stub
`org-gcal-post-at-point' without an installed org-gcal loading over the stub.
On exit kills every draft buffer and any per-RSVP reply buffers, and deletes the
files in `mu4e-autotask-test--files' along with any buffers visiting them,
unsaved changes discarded."
  (declare (indent 0) (debug t))
  `(let ((mu4e-autotask-test--draft-to nil)
         (mu4e-autotask-test--files nil)
         (mu4e-autotask-test--prompted nil)
         (mu4e-autotask-test--sent nil)
         (mu4e-autotask-test--posted nil)
         (mu4e-autotask-test--target-calls 0)
         (mu4e-autotask-rules nil)
         (mu4e-autotask-pre-action-hook nil)
         (mu4e-autotask-handle-icalendar t)
         (mu4e-autotask-icalendar-event-target-function nil)
         (mu4e-contexts nil)
         (message-alternative-emails nil)
         (user-mail-address "me@example.com")
         ;; The RSVP flow requires a non-empty `user-full-name': gnus-icalendar
         ;; derives the reply attendee's CN from it.  Bind it so the flow runs
         ;; regardless of the ambient session (the CI runner leaves it empty).
         (user-full-name "Test User")
         (org-gcal-drawer-name "org-gcal")
         (org-gcal-calendar-id-property "calendar-id"))
     (mu4e-autotask-test--free-temp-buffer-name)
     (unwind-protect
         (cl-letf (((symbol-function 'mu4e-compose-reply-to)
                    #'mu4e-autotask-test--reply-to)
                   ((symbol-function 'mu4e-personal-addresses)
                    #'mu4e-autotask-test--personal-addresses)
                   ((symbol-function 'require)
                    (apply-partially
                     #'mu4e-autotask-test--require-without-org-gcal
                     (symbol-function 'require))))
           (mu4e-autotask-test--with-cleanup
             ,@body))
       (dolist (buf (buffer-list))
         (when (mu4e-autotask-test--rsvp-reply-buffer-p buf)
           (kill-buffer buf)))
       (dolist (file mu4e-autotask-test--files)
         (when-let* ((buf (find-buffer-visiting file)))
           ;; Recording leaves the buffer unsaved, which would make
           ;; `kill-buffer' prompt.
           (with-current-buffer buf
             (set-buffer-modified-p nil))
           (kill-buffer buf))
         (delete-file file)))))

(defmacro mu4e-autotask-test--without-default-case-fold (&rest body)
  "Run BODY with a nil default `case-fold-search' and RSVP drafts folding case.
The drafts get a local value because without one, a `let' of `case-fold-search'
made in the draft would bind the default and so reach Gnus's temporary buffers,
hiding a binding missing there.  Run inside `mu4e-autotask-test--with-rsvp'."
  (declare (indent 0) (debug t))
  `(cl-letf (((default-value 'case-fold-search) nil)
             ((symbol-function 'mu4e-compose-reply-to)
              (lambda (to)
                (mu4e-autotask-test--reply-to to)
                (setq-local case-fold-search t))))
     ,@body))

(defun mu4e-autotask-test--dispatch-record (msg rules)
  "Dispatch MSG under RULES with the call recorder installed.
Bind `mu4e-autotask-test--called' to nil and `mu4e-autotask-rules' to RULES
around the dispatch, then return the message `mu4e-autotask-test--record-call'
captured, or nil if no action ran."
  (let ((mu4e-autotask-test--called nil)
        (mu4e-autotask-rules rules))
    (mu4e-autotask-dispatch msg)
    mu4e-autotask-test--called))

(defun mu4e-autotask-test--should-record (msg rules)
  "Assert dispatching MSG under RULES runs the recorder with MSG itself."
  (should (equal (mu4e-autotask-test--dispatch-record msg rules) msg)))

(defun mu4e-autotask-test--quoted-printable-msg (ics &optional charset)
  "Return a fake REQUEST message with ICS as a quoted-printable part.
The part declares CHARSET, utf-8 if nil.  The encoding keeps the CRs of ICS,
which reading the message file removes, and writes its raw bytes as ASCII."
  (mu4e-autotask-test--raw-invite-msg
   (concat
    (mu4e-autotask-test--invite-headers "REQUEST" charset 'quoted-printable)
    (quoted-printable-encode-string ics))))

(defun mu4e-autotask-test--transformed-msg (regexp rep)
  "Return a fake REQUEST message whose iCalendar REGEXP is replaced by REP."
  (mu4e-autotask-test--invite-msg
   (mu4e-autotask-test--write-transformed-request regexp rep)))

(defun mu4e-autotask-test--no-summary-ics (&rest replacements)
  "Return REQUEST iCalendar text without SUMMARY.
The SUMMARY line is removed first; then each of REPLACEMENTS, a (FROM . TO)
pair, is applied in order with `string-replace', so a pair can put back a
SUMMARY line without a value."
  (let ((ics
         (string-replace
          "SUMMARY:Team meeting\n"
          ""
          (mu4e-autotask-test--invite-ics "REQUEST"))))
    (dolist (replacement replacements)
      (setq ics (string-replace (car replacement) (cdr replacement) ics)))
    ics))

(defun mu4e-autotask-test--no-summary-msg (&optional subject &rest replacements)
  "Return a fake REQUEST message with Subject SUBJECT and no SUMMARY.
SUBJECT is Meeting if nil.  REPLACEMENTS apply to its iCalendar text as in
`mu4e-autotask-test--no-summary-ics'."
  (mu4e-autotask-test--raw-invite-msg (concat
                                       (mu4e-autotask-test--invite-headers
                                        "REQUEST")
                                       (apply
                                        #'mu4e-autotask-test--no-summary-ics
                                        replacements))
                                      subject))

(defun mu4e-autotask-test--recurring-msg ()
  "Return a fake REQUEST message for an event repeating weekly on Thu and Fri.
Thursday is the weekday of the DTSTART in `mu4e-autotask-test--invite-ics', so
DTSTART is the rule's first occurrence."
  (mu4e-autotask-test--transformed-msg
   "^DTEND:.*\n" "\\&RRULE:FREQ=WEEKLY;BYDAY=TH,FR\n"))

(defun mu4e-autotask-test--no-organizer-msg (&optional reply-to)
  "Return a fake REQUEST message with no ORGANIZER, from sender@example.com.
With REPLY-TO, include it as the message's Reply-To address."
  (let ((file (mu4e-autotask-test--write-invite "REQUEST" nil t)))
    `(:path
      ,file
      :from ((:email "sender@example.com"))
      ,@(when reply-to
          `(:reply-to ((:email ,reply-to))))
      :subject "Meeting"
      :flags (seen calendar))))

(defun mu4e-autotask-test--raw-invite-msg (body &optional subject)
  "Write BODY as a calendar-flagged message file and return its fake message.
SUBJECT is its Subject, Meeting if nil."
  (let ((file (mu4e-autotask-test--temp-file)))
    (with-temp-file file
      (insert body))
    (mu4e-autotask-test--invite-msg file subject)))

(defun mu4e-autotask-test--whole-text (buffer)
  "Return the text of BUFFER, whatever its narrowing."
  (with-current-buffer buffer
    (save-restriction
      (widen)
      (buffer-string))))

(defun mu4e-autotask-test--should-leave-unsaved (org-file on-disk)
  "Assert ORG-FILE's buffer has unsaved changes and the file holds ON-DISK."
  (should
   (with-current-buffer (find-buffer-visiting org-file)
     (buffer-modified-p)))
  (should
   (equal
    (with-temp-buffer
      (insert-file-contents org-file)
      (buffer-string))
    on-disk)))

(defun mu4e-autotask-test--accept-warnings (msg)
  "Accept MSG through the RSVP flow and return the warnings it queued."
  (mu4e-autotask-test--queued-warnings
    (mu4e-autotask-test--dispatch-rsvp
     msg
     #'mu4e-autotask-test--choose-accept
     #'mu4e-autotask-test--send-running-hooks)))

(defmacro mu4e-autotask-test--with-target-file (spec &rest body)
  "Run BODY in `mu4e-autotask-test--with-rsvp' with an event target file.
SPEC is (MSG-VAR FILE-VAR CONTENTS): bind MSG-VAR to the default REQUEST
message and FILE-VAR to a temp org file holding CONTENTS, which the event
target function maps every message to."
  (declare (indent 1) (debug ((symbolp symbolp form) body)))
  `(mu4e-autotask-test--with-rsvp
     (let* ((,(nth 0 spec) (mu4e-autotask-test--request-msg))
            (,(nth 1 spec) (mu4e-autotask-test--temp-file ".org"))
            (mu4e-autotask-icalendar-event-target-function
             (mu4e-autotask-test--target-for ,(nth 1 spec))))
       (with-temp-file ,(nth 1 spec)
         (insert ,(nth 2 spec)))
       ,@body)))

(defmacro mu4e-autotask-test--with-event-file (file-var &rest body)
  "Run BODY in `mu4e-autotask-test--with-rsvp' with posts recorded.
Bind FILE-VAR to a new empty temp org file for an event target.
`org-gcal-post-at-point' records the entry into
`mu4e-autotask-test--posted'."
  (declare (indent 1) (debug (symbolp body)))
  `(mu4e-autotask-test--with-rsvp
     (let ((,file-var (mu4e-autotask-test--temp-file ".org")))
       (cl-letf (((symbol-function 'org-gcal-post-at-point)
                  #'mu4e-autotask-test--record-post))
         ,@body))))

(defun mu4e-autotask-test--accept-records (msg &optional choice)
  "Accept MSG through the RSVP flow, recording the event into a temp org file.
CHOICE overrides the RSVP selection, defaulting to acceptance.  Return the org
file path; the recorded entry text is in `mu4e-autotask-test--posted'."
  (let* ((org-file (mu4e-autotask-test--temp-file ".org"))
         (mu4e-autotask-icalendar-event-target-function
          (mu4e-autotask-test--target-for org-file)))
    (mu4e-autotask-test--dispatch-rsvp
     msg
     (or choice
         #'mu4e-autotask-test--choose-accept)
     #'mu4e-autotask-test--send-running-hooks)
    org-file))

(defmacro mu4e-autotask-test--promptly (&rest body)
  "Run BODY and assert that it took less than 4 seconds.
On the long runs the timing tests use, the bound is far above BODY's time when
this package handles them in linear time, and far below it when in quadratic
time.  Garbage collection does not count: the iCalendar parser of Emacs 29 and
30 leaves garbage quadratic in the number of lines, slow to collect on 29."
  (declare (indent 0) (debug t))
  (let ((start (make-symbol "start")))
    `(let ((,start (- (float-time) gc-elapsed)))
       ,@body
       (should (< (- (float-time) gc-elapsed ,start) 4.0)))))

(defun mu4e-autotask-test--accept-records-promptly (msg)
  "Accept MSG as `mu4e-autotask-test--accept-records' does, within 4 seconds.
The whole flow is timed, with org-gcal's post stubbed out."
  (mu4e-autotask-test--promptly
    (mu4e-autotask-test--accept-records msg)))

(defun mu4e-autotask-test--accept-recording-content (msg)
  "Accept MSG through the RSVP flow, recording the sent draft as text.
The sent draft text is in `mu4e-autotask-test--sent'."
  (mu4e-autotask-test--dispatch-rsvp
   msg
   #'mu4e-autotask-test--choose-accept
   #'mu4e-autotask-test--send-recording-content))

(defun mu4e-autotask-test--unfolded-reply ()
  "Assert the per-RSVP reply buffer is correctly folded; return its unfolded text.
Every physical line must fit RFC 5545's 75-octet limit and each continuation
must carry exactly one fold space.  Return the buffer text with the folds
removed."
  (with-current-buffer (mu4e-autotask-test--reply-buffer)
    (dolist (line (split-string (buffer-string) "\n"))
      (should (<= (length (encode-coding-string line 'utf-8)) 75)))
    (should-not (string-match-p "\n  " (buffer-string)))
    (replace-regexp-in-string "\n " "" (buffer-string))))

(defun mu4e-autotask-test--saved-attachments (parts)
  "Run `mu4e-autotask-for-each-attachment' over PARTS, recording saves.
Return the (HANDLE . PATH) conses in the order the attachments were visited."
  (let ((mu4e-autotask-test--saved nil))
    (mu4e-autotask-test--with-mime-parts parts
      (mu4e-autotask-for-each-attachment #'mu4e-autotask-test--record-save))
    (nreverse mu4e-autotask-test--saved)))

(defmacro mu4e-autotask-test--with-confirmed-send (send-fn &rest body)
  "Run BODY with the send confirmed and done by SEND-FN.
SEND-FN stands in for `message-send-and-exit', and the confirmation reads the
Subject as `mu4e-autotask-test--message-subject' gives it."
  (declare (indent 1) (debug t))
  `(cl-letf (((symbol-function 'message-field-value)
              #'mu4e-autotask-test--message-subject)
             ((symbol-function 'y-or-n-p) #'mu4e-autotask-test--confirm-send)
             ((symbol-function 'message-send-and-exit) ,send-fn))
     ,@body))

(defun mu4e-autotask-test--send-confirmed (send-fn success-fn)
  "Confirm and send the current buffer via `mu4e-autotask-do-send-email'.
SEND-FN stands in for `message-send-and-exit'; SUCCESS-FN is passed on."
  (mu4e-autotask-test--with-confirmed-send send-fn
    (mu4e-autotask-do-send-email "to@x" success-fn)))

(defun mu4e-autotask-test--send-warnings (success-fn)
  "Confirm a send with SUCCESS-FN and return the warnings it queued."
  (mu4e-autotask-test--queued-warnings
    (with-temp-buffer
      (mu4e-autotask-test--send-confirmed
       #'mu4e-autotask-test--run-sent-hooks success-fn))))

(defmacro mu4e-autotask-test--with-browse-report (&rest body)
  "Run BODY with `browse-url' and `message' stubbed for URL-matching tests.
Bind `mu4e-autotask-test--browsed' to `unset' and the lexical variable
`reported' to nil; `browse-url' records the visited URL into the former and
`message' captures the formatted report into the latter."
  (declare (indent 0) (debug t))
  `(let ((mu4e-autotask-test--browsed 'unset)
         (reported nil))
     (cl-letf (((symbol-function 'browse-url)
                #'mu4e-autotask-test--record-browse)
               ((symbol-function 'message)
                (lambda (fmt &rest args)
                  (setq reported (apply #'format fmt args)))))
       ,@body)))

(defun mu4e-autotask-test--should-browse-whole (content expected)
  "Assert that browsing all of single-line CONTENT visits and returns EXPECTED."
  (mu4e-autotask-test--with-browse-report
    (should
     (equal (mu4e-autotask-browse-url-matching "\\(.+\\)" content) expected))
    (should (equal mu4e-autotask-test--browsed expected))
    (should (equal reported (concat "Opening " expected)))))

(defun mu4e-autotask-test--part (content &optional mime-type encoding charset)
  "Return a MIME part whose body, as transferred, is CONTENT.
The part carries the handle `mu4e-autotask-test--handle' returns for CONTENT,
MIME-TYPE, ENCODING and CHARSET, and the same MIME type."
  (let ((type (or mime-type "text/plain")))
    (list
     :mime-type type
     :handle (mu4e-autotask-test--handle content type encoding charset))))

(defun mu4e-autotask-test--unsupported-encoding-part (&optional mime-type)
  "Return an inline part in a transfer encoding RFC 2045 does not define.
Its MIME type is MIME-TYPE, defaulting to application/octet-stream."
  (mu4e-autotask-test--part "begin 644 x\n`\nend\n"
                            (or mime-type "application/octet-stream")
                            'x-uuencode))

(defun mu4e-autotask-test--multipart-part ()
  "Return a multipart part as mu4e 1.12 lists it.
mu4e 1.12 lists a multipart child of a multipart/alternative with its multipart
handle.  The handle has two children, so its third element is a child handle."
  (list
   :mime-type "multipart/related"
   :handle
   (list
    "multipart/related"
    (mu4e-autotask-test--handle "a")
    (mu4e-autotask-test--handle "b"))))

(defconst mu4e-autotask-test--unsupported-encoding-error
  '(user-error "Unsupported Content-Transfer-Encoding: x-uuencode")
  "The error for `mu4e-autotask-test--unsupported-encoding-part'.")

(defun mu4e-autotask-test--browse-html (parts &rest args)
  "Call `mu4e-autotask-browse-html-url-matching' with ARGS over message PARTS.
Return a list of its value, the URL passed to `browse-url' (or `unset') and the
reported message."
  (mu4e-autotask-test--with-mime-parts parts
    (mu4e-autotask-test--with-browse-report
      (list
       (apply #'mu4e-autotask-browse-html-url-matching args)
       mu4e-autotask-test--browsed
       reported))))

(defun mu4e-autotask-test--browse-pay-link (content &optional charset)
  "Browse the link labelled \"Apmokėti\" in quoted-printable HTML CONTENT.
CHARSET is the part's declared charset, or nil for none.  Return what
`mu4e-autotask-test--browse-html' returns."
  (mu4e-autotask-test--browse-html (list
                                    (mu4e-autotask-test--part
                                     content
                                     "text/html" 'quoted-printable charset))
                                   "href=\"\\([^\"]+\\)\">Apmokėti<"))

(defun mu4e-autotask-test--opened (url)
  "Return what `mu4e-autotask-test--browse-html' returns after opening URL."
  (list url url (concat "Opening " url)))

(defmacro mu4e-autotask-test--without-org-gcal (&rest body)
  "Run BODY with org-gcal absent and the accept/confirm/send stand-ins installed.
`org-gcal-post-at-point' is undefined, while the RSVP prompt accepts, the send
confirmation is accepted, and the send runs the sent hooks.  Use it inside
`mu4e-autotask-test--with-rsvp', which makes `require' treat org-gcal as not
installed."
  (declare (indent 0) (debug t))
  `(cl-letf (((symbol-function 'org-gcal-post-at-point) nil)
             ((symbol-function 'read-multiple-choice)
              #'mu4e-autotask-test--choose-accept)
             ((symbol-function 'y-or-n-p) #'mu4e-autotask-test--confirm-send)
             ((symbol-function 'message-send-and-exit)
              #'mu4e-autotask-test--send-running-hooks))
     ,@body))

;;; Dispatch

(ert-deftest mu4e-autotask-test-dispatch-single-match ()
  "A single matching rule runs its action with the message."
  (mu4e-autotask-test--should-record
   '(:from ((:email "a@b.com")) :subject "Hello")
   '((:sender-exact "a@b.com" :action-fn mu4e-autotask-test--record-call))))

(ert-deftest mu4e-autotask-test-dispatch-sender-with-name ()
  "Dispatch extracts the sender email regardless of contact plist key order.
mu4e documents `:from' contacts as (:name NAME :email EMAIL), so the email must
be read by key, not by position."
  (mu4e-autotask-test--should-record
   '(:from ((:name "Some One" :email "a@b.com")) :subject "Hello")
   '((:sender-exact "a@b.com" :action-fn mu4e-autotask-test--record-call))))

(ert-deftest mu4e-autotask-test-dispatch-no-match ()
  "No matching rule leaves all actions unrun."
  (should-not
   (mu4e-autotask-test--dispatch-record
    '(:from ((:email "x@y.com")) :subject "Hi")
    '((:sender-exact "a@b.com" :action-fn mu4e-autotask-test--record-call)))))

(ert-deftest mu4e-autotask-test-dispatch-sender-match-fires ()
  "A `:sender-match' rule fires when its regexp matches the sender."
  (should
   (mu4e-autotask-test--dispatch-record
    '(:from ((:email "a@b.com")) :subject "Hi")
    '((:sender-match "@b\\.com$" :action-fn mu4e-autotask-test--record-call)))))

(ert-deftest mu4e-autotask-test-dispatch-sender-match-no-match ()
  "A `:sender-match' rule whose regexp does not match leaves the action unrun."
  (should-not
   (mu4e-autotask-test--dispatch-record
    '(:from ((:email "a@c.com")) :subject "Hi")
    '((:sender-match "@b\\.com$" :action-fn mu4e-autotask-test--record-call)))))

(ert-deftest mu4e-autotask-test-dispatch-no-sender-criteria-never-matches ()
  "A rule with no sender criteria never fires, even when its subject matches."
  (should-not
   (mu4e-autotask-test--dispatch-record
    '(:from ((:email "a@b.com")) :subject "Hi")
    '((:subject-exact "Hi" :action-fn mu4e-autotask-test--record-call)))))

(ert-deftest mu4e-autotask-test-dispatch-subject-exact-fires ()
  "A `:subject-exact' rule fires on an identical subject."
  (should
   (mu4e-autotask-test--dispatch-record
    '(:from ((:email "a@b.com")) :subject "Hi")
    '((:sender-exact
       "a@b.com"
       :subject-exact "Hi"
       :action-fn mu4e-autotask-test--record-call)))))

(ert-deftest mu4e-autotask-test-dispatch-subject-match-no-match ()
  "A `:subject-match' rule whose regexp does not match leaves the action unrun."
  (should-not
   (mu4e-autotask-test--dispatch-record
    '(:from ((:email "a@b.com")) :subject "hello")
    '((:sender-exact
       "a@b.com"
       :subject-match "^Re: "
       :action-fn mu4e-autotask-test--record-call)))))

(ert-deftest mu4e-autotask-test-dispatch-two-matches-error ()
  "More than one matching rule signals a `user-error' before any action runs."
  (let ((mu4e-autotask-test--called nil)
        (msg '(:from ((:email "a@b.com")) :subject "Hello"))
        (mu4e-autotask-rules
         '((:sender-exact "a@b.com" :action-fn mu4e-autotask-test--record-call)
           (:sender-match
            "@b\\.com$"
            :action-fn mu4e-autotask-test--record-call))))
    (should-error (mu4e-autotask-dispatch msg) :type 'user-error)
    (should-not mu4e-autotask-test--called)))

(ert-deftest mu4e-autotask-test-dispatch-sender-both-set-errors ()
  "Dispatch rejects a rule that sets both `:sender-exact' and `:sender-match'."
  (let ((msg '(:from ((:email "a@b.com")) :subject "Hi"))
        (mu4e-autotask-rules
         '((:sender-exact "a@b.com" :sender-match "@b" :action-fn ignore))))
    (should-error (mu4e-autotask-dispatch msg) :type 'user-error)))

(ert-deftest mu4e-autotask-test-dispatch-subject-both-set-errors ()
  "Dispatch rejects a both-subject-keys rule even if its sender does not match.
Validation must not depend on the rule being selected by the message sender."
  (let ((msg '(:from ((:email "x@y.com")) :subject "Hi"))
        (mu4e-autotask-rules
         '((:sender-exact
            "a@b.com"
            :subject-exact "Hi"
            :subject-match "H"
            :action-fn ignore))))
    (should-error (mu4e-autotask-dispatch msg) :type 'user-error)))

(ert-deftest mu4e-autotask-test-dispatch-missing-action-fn-errors ()
  "Dispatch rejects a rule that lacks an `:action-fn'."
  (let ((msg '(:from ((:email "a@b.com")) :subject "Hi"))
        (mu4e-autotask-rules '((:sender-exact "a@b.com"))))
    (should-error (mu4e-autotask-dispatch msg) :type 'user-error)))

(ert-deftest mu4e-autotask-test-dispatch-non-function-action-fn-errors ()
  "Dispatch rejects a rule whose `:action-fn' is not a function."
  (let ((msg '(:from ((:email "a@b.com")) :subject "Hi"))
        (mu4e-autotask-rules
         '((:sender-exact "a@b.com" :action-fn "not-a-function"))))
    (should-error (mu4e-autotask-dispatch msg) :type 'user-error)))

(ert-deftest mu4e-autotask-test-dispatch-both-criteria-subject-mismatch ()
  "A both-criteria rule does not fire on a sender-only match.
The sender matches but the subject does not."
  (should-not
   (mu4e-autotask-test--dispatch-record
    '(:from ((:email "a@b.com")) :subject "Y")
    '((:sender-exact
       "a@b.com"
       :subject-exact "X"
       :action-fn mu4e-autotask-test--record-call)))))

(ert-deftest mu4e-autotask-test-dispatch-both-criteria-sender-mismatch ()
  "A both-criteria rule does not fire on a subject-only match.
The subject matches but the sender does not."
  (should-not
   (mu4e-autotask-test--dispatch-record
    '(:from ((:email "c@d.com")) :subject "X")
    '((:sender-exact
       "a@b.com"
       :subject-exact "X"
       :action-fn mu4e-autotask-test--record-call)))))

(ert-deftest mu4e-autotask-test-dispatch-pre-action-hook-runs-first ()
  "The pre-action hook runs before any rule action."
  (let* ((order nil)
         (msg '(:from ((:email "a@b.com")) :subject "Hello"))
         (mu4e-autotask-pre-action-hook (list (lambda () (push 'hook order))))
         (mu4e-autotask-rules
          `((:sender-exact
             "a@b.com"
             :action-fn
             ,(lambda (_m) (push 'action order))))))
    (mu4e-autotask-dispatch msg)
    (should (equal order '(action hook)))))

(ert-deftest mu4e-autotask-test-dispatch-pre-action-hook-aborts ()
  "A signaling pre-action hook member aborts before any action."
  (let ((mu4e-autotask-test--called nil)
        (msg '(:from ((:email "a@b.com")) :subject "Hello"))
        (mu4e-autotask-pre-action-hook '(mu4e-autotask-test--abort-hook))
        (mu4e-autotask-rules
         '((:sender-exact
            "a@b.com"
            :action-fn mu4e-autotask-test--record-call))))
    (should-error (mu4e-autotask-dispatch msg) :type 'user-error)
    (should-not mu4e-autotask-test--called)))

(ert-deftest mu4e-autotask-test-dispatch-subject-match-no-subject ()
  "A non-empty `:subject-match' rule never fires on a subjectless message."
  (should-not
   (mu4e-autotask-test--dispatch-record
    '(:from ((:email "a@b.com")))
    '((:sender-exact
       "a@b.com"
       :subject-match "x"
       :action-fn mu4e-autotask-test--record-call)))))

(ert-deftest mu4e-autotask-test-dispatch-empty-subject-rule-matches ()
  "An empty-subject rule fires on a message that has no Subject header.
A missing subject is treated as the empty string, so `:subject-exact \"\"'
matches it."
  (should
   (mu4e-autotask-test--dispatch-record
    '(:from ((:email "a@b.com")))
    '((:sender-exact
       "a@b.com"
       :subject-exact ""
       :action-fn mu4e-autotask-test--record-call)))))

(ert-deftest mu4e-autotask-test-dispatch-preserves-match-data ()
  "Subject matching during dispatch does not clobber global match data."
  (string-match "bar" "xxbar")
  (let ((mu4e-autotask-rules
         '((:sender-exact "a@b.com" :subject-match "foo" :action-fn ignore)))
        (msg '(:from ((:email "a@b.com")) :subject "foofoo")))
    (mu4e-autotask-dispatch msg)
    (should (equal (match-beginning 0) 2))))

(ert-deftest mu4e-autotask-test-initialize ()
  "`mu4e-autotask-initialize' registers the dispatcher view action once."
  (let ((mu4e-view-actions nil))
    (mu4e-autotask-initialize)
    (should
     (member
      '("Execute automation" . mu4e-autotask-dispatch) mu4e-view-actions))
    (mu4e-autotask-initialize)
    (should
     (equal
      1
      (cl-count
       '("Execute automation" . mu4e-autotask-dispatch)
       mu4e-view-actions
       :test #'equal)))))

;;; Google Calendar events via org-gcal

(ert-deftest mu4e-autotask-test-create-org-gcal-event-with-location ()
  "An action can post a time range and a location without a description."
  (mu4e-autotask-test--with-event-file file
    (mu4e-autotask-create-org-gcal-event
     (cons file "cal@example.com")
     "Appointment"
     "<2026-12-11 Fri 13:00-14:00>"
     :location "10 Example Street")
    (should
     (equal
      (string-lines mu4e-autotask-test--posted)
      '("* Appointment"
        ":PROPERTIES:"
        ":calendar-id: cal@example.com"
        ":LOCATION: 10 Example Street"
        ":END:"
        ":org-gcal:"
        "<2026-12-11 Fri 13:00-14:00>"
        ":END:")))))

(ert-deftest
    mu4e-autotask-test-create-org-gcal-event-keeps-tab-and-carriage-return
    ()
  "Tabs and CRs, unlike other ASCII control characters, are posted."
  (mu4e-autotask-test--with-event-file file
    (mu4e-autotask-create-org-gcal-event
     (cons file "cal@example.com")
     "Appointment\tnotes"
     "<2026-12-11 Fri 13:00-14:00>"
     :location "Room\t5"
     :description "Agenda\tnotes\r")
    (should
     (equal
      (string-lines mu4e-autotask-test--posted)
      '("* Appointment\tnotes"
        ":PROPERTIES:"
        ":calendar-id: cal@example.com"
        ":LOCATION: Room\t5"
        ":END:"
        ":org-gcal:"
        "<2026-12-11 Fri 13:00-14:00>"
        ""
        "Agenda\tnotes\r"
        ":END:")))))

(ert-deftest mu4e-autotask-test-create-org-gcal-event-priority-case ()
  "A lowercase priority stays literal when reopened with case folding."
  (mu4e-autotask-test--with-event-file file
    (cl-letf (((default-value 'case-fold-search) nil))
      (mu4e-autotask-create-org-gcal-event
       (cons file "cal@example.com")
       "[#a] COMMENT Meeting"
       "<2026-12-11 Fri 13:00-14:00>"))
    (with-temp-buffer
      (insert mu4e-autotask-test--posted)
      (org-mode)
      (goto-char (point-min))
      (let* ((case-fold-search t)
             (heading (org-element-at-point)))
        (should (equal (org-get-heading t t t t) "[\u200b#a] COMMENT Meeting"))
        (should-not (org-element-property :priority heading))
        (should-not (org-element-property :commentedp heading))))))

(ert-deftest mu4e-autotask-test-create-org-gcal-event-checks-long-lines ()
  "Text checks pass a safe line of a million characters, which is posted.
A pattern that loops over a line before its marker overflows the regexp
stack on such a line."
  (let ((long (make-string 1000000 ?x)))
    (pcase-dolist (`(,label ,line ,title . ,options)
                   `(("Long description line" ,long "Review" :description ,long)
                     ("Long location line"
                      ,(concat ":LOCATION: " long)
                      "Review"
                      :location ,long)
                     ("Long title line"
                      ,(concat "* Review " long)
                      ,(concat "Review " long))))
      (ert-info
       (label)
       (mu4e-autotask-test--with-event-file file
         (apply #'mu4e-autotask-create-org-gcal-event
                (cons file "cal@example.com")
                title
                "<2026-12-12 Sat 09:00-10:00>"
                options)
         (should
          (string-prefix-p (concat "* " title "\n") mu4e-autotask-test--posted))
         (should (member line (string-lines mu4e-autotask-test--posted))))))))

(ert-deftest mu4e-autotask-test-create-org-gcal-event-drops-padded-end-lines ()
  "Description lines of only a padded :END:, in any letter case, are dropped."
  (mu4e-autotask-test--with-event-file file
    (mu4e-autotask-create-org-gcal-event
     (cons file "cal@example.com")
     "Review"
     "<2026-12-12 Sat 09:00-10:00>"
     :description "Line1\n  :END:\n:END: \n\t:end:\t\nLine2")
    (should
     (equal
      (string-lines mu4e-autotask-test--posted)
      '("* Review"
        ":PROPERTIES:"
        ":calendar-id: cal@example.com"
        ":END:"
        ":org-gcal:"
        "<2026-12-12 Sat 09:00-10:00>"
        ""
        "Line1"
        "Line2"
        ":END:")))))

(ert-deftest mu4e-autotask-test-create-org-gcal-event-timestamp-shapes ()
  "An action can post a lone date or time, or a range of two timestamps.
Those without day names are gnus-icalendar's literal output: a lone date for an
all-day event, and for a multi-day one a range whose ends carry a time except
where the event starts or ends at midnight."
  (dolist (timestamp
           '("<2026-12-11>"
             "<2026-12-11>--<2026-12-13>"
             ;; org-gcal posts these two with a different interval
             ;; than the invitation's: #32 and #33.
             "<2026-12-11 13:00>--<2026-12-12>"
             "<2026-12-11>--<2026-12-12 14:00>"
             "<2026-12-11 13:00>--<2026-12-12 14:00>"
             "<2026-12-11 Fri 13:00>"
             "<2026-12-11 Fri 13:00>--<2026-12-12 Sat 14:00>"))
    (ert-info
     (timestamp)
     (mu4e-autotask-test--with-event-file file
       (mu4e-autotask-create-org-gcal-event
        (cons file "cal@example.com") "Conference" timestamp)
       (should
        (equal (nth 5 (string-lines mu4e-autotask-test--posted)) timestamp))))))

(ert-deftest mu4e-autotask-test-create-org-gcal-event-flattens-title-newlines ()
  "An action's event title has its lines trimmed and joined with \", \".
Empty lines are dropped, so line breaks at either end add no comma."
  (mu4e-autotask-test--with-event-file file
    (mu4e-autotask-create-org-gcal-event
     (cons file "cal@example.com")
     "\n  Appointment \r\nfollow-up\nRoom 4\n  "
     "<2026-12-11 Fri 13:00-14:00>")
    (should
     (equal
      (car (string-lines mu4e-autotask-test--posted))
      "* Appointment, follow-up, Room 4"))))

(ert-deftest mu4e-autotask-test-create-org-gcal-event-unknown-keyword-errors ()
  "A misspelled keyword to the event helper signals an error and posts nothing."
  (mu4e-autotask-test--with-event-file file
    (should
     (equal
      (cdr
       (should-error
        (mu4e-autotask-create-org-gcal-event
         (cons file "cal@example.com")
         "Appointment"
         "<2026-12-11 Fri 13:00-14:00>"
         :locaton "10 Example Street")))
      '("Keyword argument :locaton not one of (:location :description)")))
    (should-not mu4e-autotask-test--posted)))

(ert-deftest
    mu4e-autotask-test-create-org-gcal-event-malformed-arguments-refused
    ()
  "Malformed event helper arguments signal a `user-error' before any write.
The message names the argument at fault, the target file is not visited
and nothing is posted.  This holds with case folding off."
  (mu4e-autotask-test--with-event-file file
    (let* ((range "<2026-12-11 Fri 13:00-14:00>")
           (valid-target (cons file "cal@example.com"))
           (keyword-line "\t#+property: ARCHIVE /tmp/x::")
           (local-variables-line "/* Local Variables: */")
           (local-variables-timestamp "<2026-12-11 Local Variables:>")
           (file-setting "Event text must not set file-wide settings: %S")
           (drawer-end
            "Event text must not hold an :END: that org-gcal misreads: %S")
           (diary-sexp "Event text must not hold an Org diary sexp: %S")
           (control "Event text must not hold a control character: %S")
           (non-unicode
            "Event text must not hold raw bytes or non-Unicode characters: %S")
           (raw-title (decode-coding-string "Sync\377notes" 'utf-8))
           (raw-description-line
            (decode-coding-string "Bring\377 notes" 'utf-8)))
      (pcase-dolist
          (`(,label ,refusal ,target ,title ,timestamp . ,options)
           (append
            (mapcar
             (pcase-lambda (`(,label ,target ,refusal))
               (list label refusal target "Appointment" range))
             (mu4e-autotask-test--malformed-targets file))
            (mapcar
             (pcase-lambda (`(,label ,title))
               (list
                label
                (format "Event title must be a string with a non-blank line: %S"
                        title)
                valid-target title range))
             '(("Nil title" nil)
               ("Non-string title" 10)
               ("Empty title" "")
               ("Blank title" " \n ")))
            (mapcar
             (pcase-lambda (`(,label ,timestamp))
               (list
                label
                (format (concat
                         "Event time must be one active Org timestamp "
                         "or range, no repeater: %S")
                        timestamp)
                valid-target "Appointment" timestamp))
             `(("Nil timestamp" nil)
               ("Not a timestamp" "tomorrow")
               ("Inactive timestamp" "[2026-12-11 Fri 13:00]")
               ("Text after the timestamp" ,(concat range " x"))
               ("Two timestamps"
                "<2026-12-11 Fri 13:00-14:00>\n<2026-12-12 Sat 13:00-14:00>")
               ("Repeater" "<2026-12-11 Fri 13:00-14:00 +1w>")
               ("Upper-case repeater unit" "<2026-12-11 Fri 13:00-14:00 +1W>")
               ("Trailing blank" ,(concat range " "))
               ("Bracket-closed" "<2026-12-11 Fri 13:00]")
               ("Inactive range end" "<2026-12-11 Fri>--[2026-12-12 Sat]")
               ("Bracket-closed range start"
                "<2026-12-11 Fri]--<2026-12-12 Sat>")
               ("Diary timestamp" "<%%(diary-float t 4 2)>")
               ("Repeater with a one-digit day" "<2026-12-1 Fri +1w>")))
            `(("Non-string location"
               "Event location must be a string: 10"
               ,valid-target
               "Appointment"
               ,range
               :location 10)
              ("Non-string description"
               "Event description must be a string: 10"
               ,valid-target
               "Appointment"
               ,range
               :description 10))
            (mapcar
             (pcase-lambda (`(,label
                              ,refusal ,text ,title ,timestamp . ,options))
               `(,label
                 ,(format refusal text)
                 ,valid-target
                 ,title
                 ,timestamp
                 ,@options))
             `(("File variables title"
                ,file-setting
                "Sync -*- mode: text -*-"
                "Sync -*- mode: text -*-"
                ,range)
               ("Tab-indented Org keyword line in description"
                ,file-setting
                ,keyword-line
                "Appointment"
                ,range
                :description ,(concat "Agenda\n" keyword-line))
               ("Local variables line in location"
                ,file-setting
                ,local-variables-line
                "Appointment"
                ,range
                :location ,(concat "Room 5\n" local-variables-line))
               ("Local variables in timestamp"
                ,file-setting
                ,local-variables-timestamp
                "Appointment"
                ,local-variables-timestamp)
               ("End marker in location"
                ,drawer-end
                "Room :END: 5"
                "Appointment"
                ,range
                :location "Room :END: 5")
               ("Lower-case end marker on a location line"
                ,drawer-end
                ":end:"
                "Appointment"
                ,range
                :location "Room 5\n:end:")
               ("End marker in timestamp"
                ,drawer-end
                "<2026-12-11 Fri 13:00-14:00 :END:>"
                "Appointment"
                "<2026-12-11 Fri 13:00-14:00 :END:>")
               ("Lower-case end marker in timestamp"
                ,drawer-end
                "<2026-12-11 Fri 13:00 :end:>"
                "Appointment"
                "<2026-12-11 Fri 13:00 :end:>")
               ("End marker in title"
                ,drawer-end
                "Sync :END: notes"
                "Sync :END: notes"
                ,range)
               ("Lower-case end marker on a title line"
                ,drawer-end
                ":end:"
                "Sync\n:end:"
                ,range)
               ("Diary sexp line in description"
                ,diary-sexp
                "%%(ignore)"
                "Appointment"
                ,range
                :description "Agenda\n%%(ignore)")
               ("Diary sexp timestamp in title"
                ,diary-sexp
                "Sync <%%(ignore)>"
                "Sync <%%(ignore)>"
                ,range)
               ("Diary sexp timestamp in location"
                ,diary-sexp
                "Room <%%(ignore)>"
                "Appointment"
                ,range
                :location "Room <%%(ignore)>")
               ("Diary sexp in timestamp"
                ,diary-sexp
                "<2026-12-11 %%(ignore)>"
                "Appointment"
                "<2026-12-11 %%(ignore)>")
               ("Diary sexp ending a long description line"
                ,diary-sexp
                ,(concat (make-string 197 ?x) "...")
                "Appointment"
                ,range
                :description ,(concat (make-string 300 ?x) "%%(ignore)"))
               ("NUL in title" ,control "Sync\0notes" "Sync\0notes" ,range)
               ("Escape in location"
                ,control
                "Room\e 5"
                "Appointment"
                ,range
                :location "Room 4\nRoom\e 5")
               ("Delete in timestamp"
                ,control
                "<2026-12-11 \177>"
                "Appointment"
                "<2026-12-11 \177>")
               ("Form feed in description"
                ,control
                "Bring\f notes"
                "Appointment"
                ,range
                :description "Agenda\nBring\f notes")
               ("Backspace in title"
                ,control
                "Sync\bnotes"
                "Sync\bnotes"
                ,range)
               ("Vertical tab in location"
                ,control
                "Room\v 5"
                "Appointment"
                ,range
                :location "Room 4\nRoom\v 5")
               ("Shift out in description"
                ,control
                "Bring\016 notes"
                "Appointment"
                ,range
                :description "Agenda\nBring\016 notes")
               ("Unit separator in title"
                ,control
                "Sync\037notes"
                "Sync\037notes"
                ,range)
               ("Raw byte in title" ,non-unicode ,raw-title ,raw-title ,range)
               ("Raw byte in location"
                ,non-unicode
                "Room\377 5"
                "Appointment"
                ,range
                :location "Room 4\nRoom\377 5")
               ("Unibyte raw byte in timestamp"
                ,non-unicode
                "<2026-12-11 \377>"
                "Appointment"
                "<2026-12-11 \377>")
               ("Raw byte in timestamp"
                ,non-unicode
                ,(decode-coding-string "<2026-12-11 \377>" 'utf-8)
                "Appointment"
                ,(decode-coding-string "<2026-12-11 \377>" 'utf-8))
               ("Raw byte in description"
                ,non-unicode
                ,raw-description-line
                "Appointment"
                ,range
                :description ,(concat "Agenda\n" raw-description-line))
               ("Lowest raw byte in location"
                ,non-unicode
                ,(decode-coding-string "Room\200 5" 'utf-8)
                "Appointment"
                ,range
                :location ,(decode-coding-string "Room\200 5" 'utf-8))
               ("Lowest non-Unicode character in title"
                ,non-unicode
                ,(string ?S #x110000)
                ,(string ?S #x110000)
                ,range)
               ("Non-Unicode character in timestamp"
                ,non-unicode
                ,(concat "<2026-12-11 " (string #x200000) ">")
                "Appointment"
                ,(concat "<2026-12-11 " (string #x200000) ">"))
               ("Non-Unicode character in description"
                ,non-unicode
                ,(concat "Bring" (string #x200000) " notes")
                "Appointment"
                ,range
                :description ,(concat "Agenda\nBring" (string #x200000) " notes"))
               ("Highest non-Unicode character short of raw bytes in location"
                ,non-unicode
                ,(concat "Room" (string #x3fff7f) " 5")
                "Appointment"
                ,range
                :location ,(concat "Room 4\nRoom" (string #x3fff7f) " 5"))
               ("End marker leading a description line"
                ,drawer-end
                "  :END: see agenda"
                "Appointment"
                ,range
                :description "Agenda\n  :END: see agenda")
               ("Inline end marker in description"
                ,drawer-end
                "Bring the :end: marker"
                "Appointment"
                ,range
                :description "Agenda\n:END:\nBring the :end: marker")
               ("Inline end marker on a starred description line"
                ,drawer-end
                "* Bring the :END: marker"
                "Appointment"
                ,range
                :description "Agenda\n* Bring the :END: marker")))))
        (ert-info
         (label)
         (should
          (equal
           (cdr
            (should-error
             (let ((case-fold-search nil)
                   (default-directory (mu4e-autotask-test--missing-directory)))
               (apply #'mu4e-autotask-create-org-gcal-event
                      target
                      title
                      timestamp
                      options))
             :type 'user-error))
           (list refusal)))
         (should-not (find-buffer-visiting file))
         (should-not mu4e-autotask-test--posted))))))

(ert-deftest mu4e-autotask-test-create-org-gcal-event-non-org-file-refused ()
  "A target file that does not open in Org mode is refused before any write.
No buffer is left visiting the file."
  (mu4e-autotask-test--with-event-file file
    (write-region mu4e-autotask-test--text-mode-cookie nil file)
    (should
     (equal
      (cdr
       (should-error
        (mu4e-autotask-create-org-gcal-event
         (cons file "cal@example.com")
         "Appointment"
         "<2026-12-11 Fri 13:00-14:00>")
        :type 'user-error))
      (list (mu4e-autotask-test--non-org-refusal file))))
    (should-not mu4e-autotask-test--posted)
    (should-not (find-buffer-visiting file))
    (should
     (equal
      (with-temp-buffer
        (insert-file-contents file)
        (buffer-string))
      mu4e-autotask-test--text-mode-cookie))))

(ert-deftest mu4e-autotask-test-create-org-gcal-event-without-org-gcal-refused
    ()
  "Without org-gcal the event helper signals a `user-error' before any write."
  (mu4e-autotask-test--with-rsvp
    (let ((file (mu4e-autotask-test--temp-file ".org")))
      (mu4e-autotask-test--without-org-gcal
        (should
         (equal
          (cdr
           (should-error
            (mu4e-autotask-create-org-gcal-event
             (cons file "cal@example.com")
             "Appointment"
             "<2026-12-11 Fri 13:00-14:00>")
            :type 'user-error))
          '("Recording the event requires org-gcal"))))
      (should-not (find-buffer-visiting file)))))

;;; iCalendar RSVP

(ert-deftest mu4e-autotask-test-icalendar-gate-prompts-and-quit-bails ()
  "A calendar-flagged message with no matching rule reaches the RSVP prompt.
Quitting the prompt signals a `user-error'."
  (mu4e-autotask-test--with-rsvp
    (let ((msg (mu4e-autotask-test--request-msg)))
      (should-error
       (mu4e-autotask-test--dispatch-rsvp
        msg #'mu4e-autotask-test--choose-quit #'ignore)
       :type 'user-error)
      (should mu4e-autotask-test--prompted)
      (should-not mu4e-autotask-test--posted))))

(ert-deftest mu4e-autotask-test-icalendar-non-request-bails-before-prompt ()
  "A calendar-flagged message that is not a meeting request never prompts."
  (mu4e-autotask-test--with-rsvp
    (let ((msg
           (mu4e-autotask-test--invite-msg
            (mu4e-autotask-test--write-invite "REPLY"))))
      (should-error
       (mu4e-autotask-test--dispatch-rsvp
        msg #'mu4e-autotask-test--choose-accept #'ignore)
       :type 'user-error)
      (should-not mu4e-autotask-test--prompted)
      (should-not mu4e-autotask-test--posted))))

(ert-deftest mu4e-autotask-test-icalendar-empty-user-full-name-refused ()
  "An empty variable `user-full-name' refuses the RSVP before prompting.
gnus-icalendar derives the reply attendee's CN from it; an empty CN is
invalid, so the flow must error rather than compose a broken reply."
  (mu4e-autotask-test--with-rsvp
    (let ((user-full-name "")
          (msg (mu4e-autotask-test--request-msg)))
      (should-error
       (mu4e-autotask-test--dispatch-rsvp
        msg #'mu4e-autotask-test--choose-accept #'ignore)
       :type 'user-error)
      (should-not mu4e-autotask-test--prompted))))

(defun mu4e-autotask-test--alarm-msg (begin endings)
  "Return a repeating-alarm request with BEGIN and component ENDINGS."
  (mu4e-autotask-test--raw-invite-msg
   (concat
    (mu4e-autotask-test--invite-headers "REQUEST")
    (string-replace
     "END:VEVENT"
     (concat
      begin
      "\nACTION:DISPLAY\nDESCRIPTION:Reminder\n"
      "TRIGGER:-PT15M\nREPEAT:2\nDURATION:PT5M\n"
      endings)
     (mu4e-autotask-test--invite-ics "REQUEST")))))

(ert-deftest mu4e-autotask-test-icalendar-repeating-alarm ()
  "An alarm's repeat interval must not become the event duration in a reply."
  (pcase-dolist (`(,begin ,end)
                 '(("BEGIN:VALARM" "END:VALARM")
                   ("BEGIN:VAL\n ARM" "END:VALARM")
                   ("BEGIN:VALARM" "END:VAL\n ARM")
                   ("BEGIN:valarm" "END:VALARM")
                   ("BEGIN:VALARM" "END:valarm")))
    (mu4e-autotask-test--with-rsvp
      (mu4e-autotask-test--without-default-case-fold
        (mu4e-autotask-test--accept-recording-content
         (mu4e-autotask-test--alarm-msg begin (concat end "\nEND:VEVENT"))))
      (let ((reply (mu4e-autotask-test--unfolded-reply)))
        (should (string-match-p "^DTEND:20260611T153000Z$" reply))
        (should-not (string-match-p "^DURATION[;:]" reply))))))

(ert-deftest mu4e-autotask-test-icalendar-malformed-alarm ()
  "An invitation with an alarm without a readable begin or end is refused.
Do not take the end of another event or alarm for a missing one."
  (pcase-dolist (`(,begin ,endings)
                 '(("BEGIN:VALARM" "END:VEVENT\nEND:VALARM")
                   ("BEGIN:VALARM"
                    "BEGIN:VALARM
ACTION:DISPLAY
DESCRIPTION:Reminder
TRIGGER:-PT5M
END:VALARM
END:VEVENT")
                   ("BEGIN:VALARM " "END:VALARM\nEND:VEVENT")
                   (" BEGIN:VALARM" "END:VALARM\nEND:VEVENT")
                   ("BEGIN:VALARM " "END:VALARM \nEND:VEVENT")))
    (ert-info
     ((format "%S %S" begin endings))
     (mu4e-autotask-test--with-rsvp
       (mu4e-autotask-test--should-refuse-to-prompt
        (mu4e-autotask-test--alarm-msg begin endings)
        "Malformed VALARM in calendar invitation")))))

(ert-deftest mu4e-autotask-test-icalendar-accept-sends-reply-to-organizer ()
  "Accepting an invitation composes an iTIP REPLY to the organizer and sends."
  (mu4e-autotask-test--with-rsvp
    (let ((msg (mu4e-autotask-test--request-msg)))
      (mu4e-autotask-test--accept-recording-content msg)
      (should (equal mu4e-autotask-test--draft-to "org@example.com"))
      (should
       (string-match-p "text/calendar; method=REPLY" mu4e-autotask-test--sent))
      (with-current-buffer (mu4e-autotask-test--reply-buffer)
        (should (string-match-p "METHOD:REPLY" (buffer-string)))
        (should (string-match-p "PARTSTAT=ACCEPTED" (buffer-string)))))))

(ert-deftest mu4e-autotask-test-icalendar-reply-omits-invitation-comment ()
  "An RSVP must not attribute the organizer's comments to the attendee."
  (dolist (comment
           `("COMMENT:Bring notes"
             "comment:Bring notes"
             "COMM\n ENT;LANGUAGE=en:Bring\n  notes\nCOMMENT:Second"
             ;; "Bring" comes after the first fold of the reply line.
             ,(concat "COMMENT:" (make-string 100 ?x) " Bring")))
    (ert-info
     (comment)
     (mu4e-autotask-test--with-rsvp
       (mu4e-autotask-test--accept-recording-content
        (mu4e-autotask-test--request-msg (concat "Agenda\n" comment)))
       (let ((reply (mu4e-autotask-test--unfolded-reply)))
         (should (string-match-p "PARTSTAT=ACCEPTED" reply))
         (should-not (string-match-p "^COMMENT[;:]" reply))
         (should-not (string-search "Bring" reply)))))))

(ert-deftest mu4e-autotask-test-icalendar-accept-records-org-gcal-event ()
  "Accepting with a target function records the event after the send.
The entry is appended to the target file's buffer."
  (mu4e-autotask-test--with-rsvp
    (let* ((msg (mu4e-autotask-test--request-msg))
           (org-file (mu4e-autotask-test--accept-records msg))
           (posted mu4e-autotask-test--posted))
      (should posted)
      (should (string-match-p mu4e-autotask-test--recorded-event-re posted))
      (should
       (equal
        posted
        (with-current-buffer (find-buffer-visiting org-file)
          (buffer-string))))
      (mu4e-autotask-test--should-leave-unsaved org-file ""))))

(defun mu4e-autotask-test--accept-with-citation (msg)
  "Accept MSG with mu4e's citation renderer in the draft stub."
  (let ((gnus-ignored-mime-types nil)
        (mm-inline-override-types nil))
    (cl-letf (((symbol-function 'mu4e-compose-reply-to)
               (lambda (to)
                 (should (equal "" (mu4e--compose-cite msg)))
                 (mu4e-autotask-test--reply-to to))))
      (mu4e-autotask-test--accept-records msg))))

(defun mu4e-autotask-test--timed-invite (fields &optional zone)
  "Return a request with time FIELDS and optional VTIMEZONE text ZONE."
  (mu4e-autotask-test--transformed-msg
   "^\\(BEGIN:VEVENT\nORGANIZER:.*\n\\)DTSTART:.*\nDTEND:.*"
   (concat zone "\\1" fields)))

(cl-defun
 mu4e-autotask-test--check-event-time
 (fields timestamp &key zone (reply-fields fields))
 "Accept an invitation with time FIELDS, checking its recorded TIMESTAMP.
ZONE is optional VTIMEZONE text.  The reply must hold REPLY-FIELDS, by default
FIELDS, and no other time fields."
 (mu4e-autotask-test--with-rsvp
   (mu4e-autotask-test--accept-with-citation
    (mu4e-autotask-test--timed-invite fields zone))
   (should (member timestamp (split-string mu4e-autotask-test--posted "\n")))
   (let ((event
          (cadr
           (split-string (mu4e-autotask-test--unfolded-reply)
                         "^\\(?:BEGIN\\|END\\):VEVENT$"))))
     (should
      (equal
       (seq-filter
        (lambda (line)
          (string-match-p "^\\(?:DTSTART\\|DTEND\\|DURATION\\)[;:]" line))
        (split-string event "\n"))
       (split-string reply-fields "\n"))))))

(defmacro mu4e-autotask-test--with-time-zone (zone &rest body)
  "Run BODY with TZ set to ZONE and restore the original time zone."
  (declare (indent 1) (debug t))
  (let ((original (make-symbol "original")))
    `(let ((,original (getenv "TZ")))
       (unwind-protect
           (progn
             (setenv "TZ" ,zone)
             ,@body)
         (setenv "TZ" ,original)))))

(defconst mu4e-autotask-test--vtimezone
  "BEGIN:VTIMEZONE
TZID:Test/Example
BEGIN:STANDARD
DTSTART:19701025T040000
RRULE:FREQ=YEARLY;BYMONTH=10;BYDAY=-1SU
TZOFFSETFROM:+0300
TZOFFSETTO:+0200
END:STANDARD
BEGIN:DAYLIGHT
DTSTART:19700329T030000
RRULE:FREQ=YEARLY;BYMONTH=3;BYDAY=-1SU
TZOFFSETFROM:+0200
TZOFFSETTO:+0300
END:DAYLIGHT
END:VTIMEZONE
"
  "Spring and autumn transitions for Test/Example.")

(ert-deftest mu4e-autotask-test-icalendar-reply-keeps-time-zone-comment ()
  "An RSVP keeps a time zone's COMMENT but drops the event's."
  (mu4e-autotask-test--with-rsvp
    (mu4e-autotask-test--accept-recording-content
     (mu4e-autotask-test--timed-invite
      "DTSTART;TZID=Test/Example:20260611T160000\nCOMMENT:Meeting note"
      (string-replace
       "END:STANDARD"
       "COMMENT:Winter time\nEND:STANDARD"
       mu4e-autotask-test--vtimezone)))
    (should
     (equal
      (seq-filter
       (apply-partially #'string-match-p "^COMMENT[;:]")
       (string-lines (mu4e-autotask-test--unfolded-reply)))
      '("COMMENT:Winter time")))))

(ert-deftest mu4e-autotask-test-icalendar-all-day ()
  "An all-day event is recorded with dates only, through the day before DTEND."
  (mu4e-autotask-test--check-event-time
   "DTSTART;VALUE=DATE:20260611\nDTEND;VALUE=DATE:20260612" "<2026-06-11>")
  (mu4e-autotask-test--check-event-time
   "DTSTART;VALUE=DATE:20260611\nDTEND;VALUE=DATE:20260614"
   "<2026-06-11>--<2026-06-13>"))

(ert-deftest mu4e-autotask-test-icalendar-duration ()
  "DURATION gives a missing end, its days keeping the clock time.
Unless the start is a floating time, its hours are elapsed time across a clock
change."
  (mu4e-autotask-test--check-event-time
   "DTSTART;VALUE=DATE:20261229\nDURATION:P1W" "<2026-12-29>--<2027-01-04>")
  (mu4e-autotask-test--with-time-zone "Europe/Vilnius"
    (mu4e-autotask-test--check-event-time
     "DTSTART:20260611T150000Z\nDURATION:PT30M" "<2026-06-11 18:00-18:30>")
    (mu4e-autotask-test--check-event-time
     "DTSTART:20260611T150000Z\nDURATION:+PT30M" "<2026-06-11 18:00-18:30>"
     ;; Emacs 31 prints the duration anew.
     :reply-fields
     (if (featurep 'icalendar-parser)
         "DTSTART:20260611T150000Z\nDURATION:PT30M"
       "DTSTART:20260611T150000Z\nDURATION:+PT30M"))
    (mu4e-autotask-test--check-event-time
     "DTSTART:20260328T120000\nDURATION:P1DT1H"
     "<2026-03-28 12:00>--<2026-03-29 13:00>"))
  (mu4e-autotask-test--with-time-zone "UTC0"
    (mu4e-autotask-test--check-event-time
     "DTSTART;TZID=Test/Example:20260328T120000\nDURATION:P1D"
     "<2026-03-28 10:00>--<2026-03-29 09:00>"
     :zone mu4e-autotask-test--vtimezone)
    (mu4e-autotask-test--check-event-time
     "DTSTART;TZID=Test/Example:20260329T023000\nDURATION:PT2H"
     "<2026-03-29 00:30-02:30>"
     :zone mu4e-autotask-test--vtimezone)))

(ert-deftest mu4e-autotask-test-icalendar-start-only ()
  "Without DTEND and DURATION, a date lasts a day and a time ends at once.
The DURATION of an alarm is not the event's."
  (mu4e-autotask-test--check-event-time
   "DTSTART;VALUE=DATE:20260611" "<2026-06-11>")
  (mu4e-autotask-test--check-event-time
   "DTSTART:20260611T150000\nBEGIN:VALARM\nACTION:DISPLAY\nDESCRIPTION:Soon
TRIGGER:-PT15M\nREPEAT:2\nDURATION:PT5M\nEND:VALARM"
   "<2026-06-11 15:00-15:00>"
   :reply-fields "DTSTART:20260611T150000")
  ;; Emacs 31 drops a property it cannot read, here not one giving the end.
  (dolist (unreadable
           '("PRIORITY:high"
             "BEGIN:VALARM\nTRIGGER:-PT15M\nDURATION:bad\nEND:VALARM"))
    (mu4e-autotask-test--check-event-time
     (concat "DTSTART:20260611T150000\n" unreadable)
     "<2026-06-11 15:00-15:00>"
     :reply-fields "DTSTART:20260611T150000")))

(defun mu4e-autotask-test--should-refuse-to-prompt (msg reason)
  "Assert the invitation MSG is refused for REASON before the prompt.
Call it inside `mu4e-autotask-test--with-rsvp', where MSG is made."
  (mu4e-autotask-test--should-refuse reason
    (mu4e-autotask-test--accept-recording-content msg))
  (should-not mu4e-autotask-test--prompted))

(defun mu4e-autotask-test--should-refuse-times (fields reason &optional zone)
  "Assert an invitation with FIELDS is refused for REASON before the prompt.
FIELDS are time properties, and ZONE is optional VTIMEZONE text."
  (ert-info
   (fields)
   (mu4e-autotask-test--with-rsvp
     (mu4e-autotask-test--should-refuse-to-prompt
      (mu4e-autotask-test--timed-invite fields zone) reason))))

(defun mu4e-autotask-test--should-refuse-ends (ends)
  "Assert each of ENDS, time properties after a DTSTART, is refused as an end."
  (dolist (end ends)
    (mu4e-autotask-test--should-refuse-times
     (concat "DTSTART:20260611T150000Z\n" end)
     "Cannot read when the calendar event ends")))

(ert-deftest mu4e-autotask-test-icalendar-unusable-duration ()
  "A DURATION that is unreadable, not positive or overlong is refused."
  (mu4e-autotask-test--should-refuse-ends
   '("DURATION:bad"
     "DURATION:PT"
     "DURATION:P-1D"
     "DURATION:PT30"
     "DURATION:P1DT"
     "DURATION:PT30Mx"
     "DURATION:-PT1H"
     "DURATION:PT0S"
     "DURATION:P0W"
     "DURATION:P100000W"
     "DURATION:P100000D"
     "DURATION:P100000DT1H"
     "DURATION:PT10000000H"
     "DURATION:PT100000000M"
     "DURATION:PT1H100000000M"
     "DURATION:PT100000000S"
     "DURATION:PT1H100000000S"
     "DURATION:PT1M100000000S")))

(ert-deftest mu4e-autotask-test-icalendar-two-ends ()
  "An event that gives its end twice is refused, even if the two agree."
  (mu4e-autotask-test--should-refuse-ends
   '("DTEND:20260611T160000Z\nDURATION:PT1H"
     "DTEND:20260611T160000Z\nDTEND:20260611T170000Z")))

(ert-deftest mu4e-autotask-test-icalendar-two-starts ()
  "An event that gives its start twice is refused.
Emacs 29 and 30 overlook a name in lowercase and would take the other start."
  (dolist (name '("DTSTART" "dtstart"))
    (mu4e-autotask-test--should-refuse-times
     (concat
      name
      ":20260611T150000Z\nDTSTART:20260612T150000Z\nDTEND:20260612T160000Z")
     "Cannot read when the calendar event starts")))

(ert-deftest mu4e-autotask-test-icalendar-duration-without-default-case-fold ()
  "A DURATION is read regardless of the default `case-fold-search'."
  (mu4e-autotask-test--with-rsvp
    (mu4e-autotask-test--without-default-case-fold
      (mu4e-autotask-test--accept-recording-content
       (mu4e-autotask-test--timed-invite
        "DTSTART:20260611T150000Z\nDURATION:pt1h")))
    (should
     (member
      ;; Emacs 31 prints the duration anew.
      (if (featurep 'icalendar-parser)
          "DURATION:PT1H"
        "DURATION:pt1h")
      (split-string (mu4e-autotask-test--unfolded-reply) "\n")))))

(ert-deftest mu4e-autotask-test-icalendar-mixed-date-and-time ()
  "An event with a date at one end and a time at the other is refused.
So is a date with a DURATION that is not in whole days."
  (dolist (fields
           '("DTSTART;VALUE=DATE:20260611\nDTEND:20260611T170000Z"
             "DTSTART:20260611\nDTEND:20260611T170000Z"
             "DTSTART:20260611T150000Z\nDTEND;VALUE=DATE:20260612"
             "DTSTART;VALUE=DATE:20260611\nDURATION:PT1H"
             "DTSTART;VALUE=DATE:20260611\nDURATION:P1DT1H"))
    (mu4e-autotask-test--should-refuse-times
     fields "Cannot read when the calendar event ends"))
  (mu4e-autotask-test--check-event-time
   "DTSTART;VALUE=DATE:20260611\nDURATION:P1DT0S" "<2026-06-11>"
   ;; Emacs 31 prints the duration anew.
   :reply-fields
   (if (featurep 'icalendar-parser)
       "DTSTART;VALUE=DATE:20260611\nDURATION:P1D"
     "DTSTART;VALUE=DATE:20260611\nDURATION:P1DT0S")))

(ert-deftest mu4e-autotask-test-icalendar-time-marked-as-date ()
  "A time marked as a date is refused, unless it is a local midnight."
  (dolist (fields
           '("DTSTART;VALUE=DATE:20260611T150000Z"
             "DTSTART; VALUE = DATE ;X-FOO=bar:20260611T150000Z"
             "DTSTART;VALUE=DATE ;X-FOO=bar:20260611T150000Z"
             "DTSTART:20260611T150000Z\nDTEND;VALUE=DATE:20260611T160000Z"
             "RECURRENCE-ID;VALUE=DATE:20260611T150000Z
DTSTART:20260611T150000Z"))
    (mu4e-autotask-test--should-refuse-times
     fields "Calendar event has a time marked as a date"))
  (mu4e-autotask-test--check-event-time
   "DTSTART;VALUE=DATE:20260611T000000\nDTEND;VALUE=DATE:20260612T000000"
   "<2026-06-11>"
   ;; Emacs 31 prints the dates anew.
   :reply-fields
   (if (featurep 'icalendar-parser)
       "DTSTART;VALUE=DATE:20260611\nDTEND;VALUE=DATE:20260612"
     "DTSTART;VALUE=DATE:20260611T000000\nDTEND;VALUE=DATE:20260612T000000")))

(ert-deftest mu4e-autotask-test-icalendar-dropped-end ()
  "An end that the parser drops is refused, not taken for a missing one.
Emacs 31 drops an end it cannot read, Emacs 29 and 30 one whose name is in
lowercase."
  (mu4e-autotask-test--should-refuse-ends
   (if (featurep 'icalendar-parser)
       '("DTEND:bad"
         "DTEND:20260611T160000+0200"
         "DTEND;FOO:20260611T160000Z"
         "DURATION:PT1H30S")
     '("dtend:20260611T160000Z" "duration:PT1H"))))

(ert-deftest mu4e-autotask-test-icalendar-dropped-start ()
  "A start that the parser drops is not taken for a missing one.
Emacs 31 drops one with a malformed parameter, Emacs 29 and 30 one whose name is
in lowercase."
  (mu4e-autotask-test--should-refuse-times
   (concat
    (if (featurep 'icalendar-parser)
        "DTSTART;FOO:"
      "dtstart:")
    "20260611T150000Z\nDTEND:20260611T160000Z")
   "Cannot read when the calendar event starts"))

(ert-deftest mu4e-autotask-test-icalendar-time-of-next-line ()
  "A start or end that the parser takes from a later line is refused.
Emacs 29 and 30 do so after an empty or malformed parameter.  Emacs 31 drops
such a line."
  (pcase-dolist (`(,verb . ,fields)
                 '(("starts" .
                    "DTSTART;X-FOO=:20260611T150000Z
RECURRENCE-ID:20260601T090000Z
DTEND:20260611T160000Z")
                   ("starts" .
                    "DTSTART;FOO:20260611T150000Z
RECURRENCE-ID;X-FOO=bar:20260601T090000Z
DTEND:20260611T160000Z")
                   ("ends" .
                    "DTSTART:20260611T150000Z
DTEND;X-FOO=:20260611T160000Z
RECURRENCE-ID:20260618T150000Z")
                   ("ends" . "DTSTART:20260611T150000Z\nDURATION;X-FOO=:PT1H")))
    (mu4e-autotask-test--should-refuse-times
     fields (concat "Cannot read when the calendar event " verb))))

(ert-deftest mu4e-autotask-test-icalendar-time-zone-read ()
  "An event is recorded at its time if Emacs reads its time zone."
  (dolist (zone
           `("Test/Example" ,@(unless (featurep 'icalendar-parser)
                 '("\"Test/Example\""))))
    (mu4e-autotask-test--with-time-zone "UTC0"
      (mu4e-autotask-test--check-event-time
       (format "DTSTART;TZID=%s:20260611T110000\nDTEND;TZID=%s:20260611T120000"
               zone zone)
       "<2026-06-11 08:00-09:00>"
       :zone mu4e-autotask-test--vtimezone))))

(ert-deftest mu4e-autotask-test-icalendar-unreadable-time ()
  "A start or end that does not hold a whole, existing date or time is refused.
All versions take a UTC time with a lowercase designator for a local one, and
Emacs 29 and 30 move a date or time that does not exist and read on in the next
line for a time cut in its time zone."
  (pcase-dolist (`(,verb . ,fields)
                 '(("starts" . "DTSTART:20260230T100000Z")
                   ("starts" . "DTSTART;VALUE=DATE:20260230")
                   ("ends" . "DTSTART:20260611T150000Z\nDTEND:20260611T250000Z")
                   ("starts"
                    .
                    "DTSTART:20260611T150000z\nDTEND:20260611T160000z")
                   ("ends" . "DTSTART:20260611T150000Z\nDTEND:20260611T160000z")
                   ("starts" . "DTSTART;TZID=Test/Big\nZone:20260611T110000")
                   ("ends" .
                    "DTSTART:20260611T150000Z
DTEND;TZID=Test/Big\nZone:20260611T230000")))
    (mu4e-autotask-test--should-refuse-times
     fields (concat "Cannot read when the calendar event " verb))))

(ert-deftest mu4e-autotask-test-icalendar-cut-time ()
  "A time whose continuation line lost its leading blank is refused."
  (dolist (fields
           '("DTSTART;TZID=Test/Example:20260611T11\n0000"
             "DTSTART:20260611T150000Z\nDTEND:20260611T1530\n00Z"
             "DTSTART:20260611T150000Z\nDURATION:PT1\nH"))
    (mu4e-autotask-test--should-refuse-times
     fields "Calendar invitation has a line cut short")))

(ert-deftest mu4e-autotask-test-icalendar-date-check-linear-time ()
  "A long line of TZID parameters does not hang Emacs before the prompt."
  (let ((line
         (concat
          "DTSTART"
          (string-join (make-list 30000 ";TZID="))
          ":20260611T150000")))
    (mu4e-autotask-test--promptly
      (should-not (mu4e-autotask--icalendar-check-date line)))))

(ert-deftest mu4e-autotask-test-icalendar-parameter-ending-in-tzid ()
  "A parameter whose name only ends in TZID is not a time zone."
  (mu4e-autotask-test--with-time-zone "UTC0"
    (mu4e-autotask-test--check-event-time
     "DTSTART;X-ORIGINAL-TZID=Test/Example:20260611T150000Z
DTEND:20260611T160000Z"
     "<2026-06-11 15:00-16:00>")))

(ert-deftest mu4e-autotask-test-icalendar-zone-on-date-mixed-line-endings ()
  "A TZID on a date is refused on a line that decoding leaves ending in CRLF.
Decoding keeps the CRs that a quoted-printable part encodes if its line endings
are mixed, here by a bare LF at the end."
  (mu4e-autotask-test--with-rsvp
    (mu4e-autotask-test--should-refuse-to-prompt
     (mu4e-autotask-test--quoted-printable-msg
      (concat
       (string-replace
        "\n" "\r\n"
        (string-replace
         "DTSTART:20260611T150000Z\nDTEND:20260611T153000Z"
         "DTSTART;TZID=Test/Example;VALUE=DATE:20260611"
         (mu4e-autotask-test--invite-ics "REQUEST")))
       "\n"))
     "Calendar event has a time zone on a date or UTC time")))

(ert-deftest mu4e-autotask-test-icalendar-zone-on-date-or-utc-time ()
  "A TZID on a date or a UTC time is refused with or without its VTIMEZONE.
RFC 5545 forbids it, and Gnus versions read such a time differently."
  (dolist (zone (list nil mu4e-autotask-test--vtimezone))
    (dolist
        (fields
         '("DTSTART;TZID=Test/Example;VALUE=DATE:20260611"
           "DTSTART;TZID=Test/Example:20260611"
           "DTSTART;VALUE=DATE;TZID=\"Test/Example\":20260611"
           "DTSTART;VALUE=DATE;TZID=Test/Example:20260611T000000"
           "DTSTART;TZID =Test/Example;VALUE=DATE:20260611"
           "DTSTART:20260611T150000Z\nDTEND;TZID=Test/Example:20260611T160000Z"
           "DTSTART;TZID=Test/\n Example:20260611T150000Z"
           "RECURRENCE-ID;TZID=Test/Example:20260611T150000Z
DTSTART:20260611T150000Z"))
      (mu4e-autotask-test--should-refuse-times
       fields "Calendar event has a time zone on a date or UTC time"
       zone))))

(ert-deftest mu4e-autotask-test-icalendar-installed-org-gcal-keeps-stub ()
  "An org-gcal on `load-path' does not replace the recording stub.
Skipped once org-gcal is loaded, as `require' would then not load the fake."
  (skip-unless (not (featurep 'org-gcal)))
  (let* ((dir (make-temp-file "mu4e-autotask-test" t))
         (load-path (cons dir load-path)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "org-gcal.el" dir)
            (insert
             ";;; org-gcal.el --- fake -*- lexical-binding: t -*-\n"
             "(defun org-gcal-post-at-point (&rest _)\n"
             "  (error \"Installed org-gcal loaded\"))\n"
             "(provide 'org-gcal)\n"))
          (mu4e-autotask-test--with-rsvp
            (mu4e-autotask-test--accept-records
             (mu4e-autotask-test--request-msg))
            (should
             (string-match-p
              mu4e-autotask-test--recorded-event-re
              mu4e-autotask-test--posted))))
      (delete-directory dir t))))

(defconst mu4e-autotask-test--unrecordable-invitations
  `(,@(mapcar
       (pcase-lambda (`(,label . ,args))
         (append
          (list
           label
           '("Cannot read the time zone of the calendar event")
           #'mu4e-autotask-test--timed-invite)
          args))
       (cons
        `("End in a time zone given with a blank before the equals sign"
          "DTSTART:20260611T000000Z
DTEND;TZID =Test/Example;X-FOO=bar:20260611T230000"
          ,mu4e-autotask-test--vtimezone)
        (if (featurep 'icalendar-parser)
            `(("Start in a quoted time zone"
               "DTSTART;TZID=\"Test/Example\":20260611T110000
DTEND:20260611T230000Z"
               ,mu4e-autotask-test--vtimezone)
              ("End in a quoted time zone"
               "DTSTART:20260611T000000Z
DTEND;X-FOO=bar;TZID=\"Test/Example\":20260611T230000"
               ,mu4e-autotask-test--vtimezone)
              ("Start before the time zone does"
               "DTSTART;TZID=Test/Example:20260611T110000
DTEND:20260611T230000Z"
               ,(string-replace
                 "DTSTART:1970" "DTSTART:2027" mu4e-autotask-test--vtimezone)))
          `(("Start in a time zone given in lowercase"
             "DTSTART;tzid=Test/Example:20260611T110000
DTEND:20260611T230000Z"
             ,mu4e-autotask-test--vtimezone)
            ;; Not on Emacs 31, where Gnus cannot build a reply without the
            ;; VTIMEZONE, so the tests that send one would fail.
            ("End in a time zone that is not defined"
             "DTSTART:20260611T000000Z
DTEND;TZID=Test/Example:20260611T230000")
            ("Start in a time zone without rules"
             "DTSTART;TZID=Test/Example:20260611T110000
DTEND:20260611T230000Z"
             ,(replace-regexp-in-string
               "^RRULE.*\n" "" mu4e-autotask-test--vtimezone))))))
    ("Recurring"
     ("Cannot record a recurring event with org-gcal")
     mu4e-autotask-test--recurring-msg)
    ("Recurring by a rule cut short"
     ("Calendar invitation has a line cut short")
     mu4e-autotask-test--transformed-msg
     "^DTEND:.*\n"
     "\\&RRULE:FREQ=MONTHLY;BYDAY=MO,TU,WE,TH,FR;BY\nSETPOS=1\n")
    ("Recurring by a date"
     ("Cannot record a recurring event with org-gcal")
     mu4e-autotask-test--transformed-msg
     "^DTEND:.*\n"
     "\\&RDATE:20260618T150000Z\n")
    ("Recurring from an occurrence on"
     ("Cannot record a recurring event with org-gcal")
     mu4e-autotask-test--transformed-msg
     "^ORGANIZER:.*"
     "\\&\nRECURRENCE-ID;RANGE=THISANDFUTURE:20260611T150000Z")
    ("Recurring by a rule that Emacs 31 drops"
     ("Cannot record a recurring event with org-gcal")
     mu4e-autotask-test--transformed-msg
     "^DTEND:.*\n"
     "\\&RRULE:FREQ=WEEKLY;COUNT=10;\n")
    ("Recurring by a rule that Emacs 29 and 30 drop"
     ("Cannot record a recurring event with org-gcal")
     mu4e-autotask-test--transformed-msg
     "^ORGANIZER:.*"
     "\\&\nrrule:FREQ=WEEKLY")
    ("Recurring by a rule that all versions drop"
     ("Cannot record a recurring event with org-gcal")
     mu4e-autotask-test--transformed-msg
     "^DTEND:.*\n"
     "\\&RRULE :FREQ=WEEKLY\n")
    ("End before the start"
     ("Cannot record an event that ends before it starts")
     mu4e-autotask-test--timed-invite
     "DTSTART:20260611T150000Z\nDTEND:20260611T140000Z")
    ("All-day end before the start"
     ("Cannot record an event that ends before it starts")
     mu4e-autotask-test--timed-invite
     "DTSTART;VALUE=DATE:20260611\nDTEND;VALUE=DATE:20260610")
    ("File-setting text"
     ("Event text must not set file-wide settings: %S" "#+ARCHIVE: /tmp/x::")
     mu4e-autotask-test--request-msg
     "#+ARCHIVE: /tmp/x::")
    ("Diary sexp text" ("Event text must not hold an Org diary sexp: %S"
      "Agenda: see <%%(ignore)>")
     mu4e-autotask-test--request-msg "Agenda: see <%%(ignore)>")
    ("Drawer-end text"
     ("Event text must not hold an :END: that org-gcal misreads: %S"
      ":END: see agenda")
     mu4e-autotask-test--request-msg
     "Agenda\\n:END: see agenda")
    ("Control-character text"
     ("Event text must not hold a control character: %S" "Sync\0notes")
     mu4e-autotask-test--no-summary-msg
     "Sync\0notes")
    ("Raw-byte text"
     ("Event text must not hold raw bytes or non-Unicode characters: %S"
      "Sync\377notes")
     mu4e-autotask-test--no-summary-msg
     "Sync\377notes"))
  "Rows (LABEL REFUSAL MAKE-MSG . ARGS) of invitations whose events are refused.
REFUSAL is the `format' string and arguments of the message refusing to record
the event.  MAKE-MSG applied to ARGS returns the fake message.")

(defun mu4e-autotask-test--should-refuse-recording (msg refusal)
  "Assert accepting MSG, also tentatively, with a target signals REFUSAL first.
The error must come before sending, the target function must be called once
for each answer, and nothing posted.  Call it inside
`mu4e-autotask-test--with-rsvp', where MSG is made."
  (let ((mu4e-autotask-icalendar-event-target-function
         #'mu4e-autotask-test--nonexistent-target))
    (dolist (choose
             '(mu4e-autotask-test--choose-accept
               mu4e-autotask-test--choose-tentative))
      (ert-info
       ((symbol-name choose))
       (let ((mu4e-autotask-test--target-calls 0))
         (should
          (equal
           (should-error
            (mu4e-autotask-test--dispatch-rsvp
             msg choose #'mu4e-autotask-test--send-running-hooks)
            :type (car refusal))
           refusal))
         (should-not mu4e-autotask-test--sent)
         (should (equal mu4e-autotask-test--target-calls 1))
         (should-not mu4e-autotask-test--posted))))))

(ert-deftest mu4e-autotask-test-icalendar-decline-sends-without-event ()
  "Declining sends the RSVP but records no event despite a target function.
This holds for invitations whose acceptance is refused too."
  (pcase-dolist (`(,label ,_ ,make-msg . ,args)
                 (cons
                  '("One-off" nil mu4e-autotask-test--request-msg)
                  mu4e-autotask-test--unrecordable-invitations))
    (ert-info
     (label)
     (mu4e-autotask-test--with-rsvp
       (let ((mu4e-autotask-icalendar-event-target-function
              #'mu4e-autotask-test--nonexistent-target))
         (mu4e-autotask-test--dispatch-rsvp
          (apply make-msg args)
          #'mu4e-autotask-test--choose-decline
          #'mu4e-autotask-test--send-running-hooks)
         (should mu4e-autotask-test--sent)
         (should (equal mu4e-autotask-test--target-calls 0))
         (should-not mu4e-autotask-test--posted)
         (with-current-buffer (mu4e-autotask-test--reply-buffer)
           (should (string-match-p "PARTSTAT=DECLINED" (buffer-string)))))))))

(ert-deftest mu4e-autotask-test-icalendar-unrecordable-accept-refused ()
  "Accepting an invitation whose event is refused signals an error first.
So does a tentative answer.  The error comes before the RSVP is sent, once the
event target function returns a target: org-gcal cannot create recurring
events, an end before the start makes no usable timestamp, and some text must
not be written into the event file."
  (pcase-dolist (`(,label ,refusal ,make-msg . ,args)
                 mu4e-autotask-test--unrecordable-invitations)
    (ert-info
     (label)
     (mu4e-autotask-test--with-rsvp
       (mu4e-autotask-test--should-refuse-recording
        (apply make-msg args) (list 'user-error (apply #'format refusal)))))))

(defun mu4e-autotask-test--should-have-sent-with-nil-target ()
  "Assert the RSVP went out, the target ran once and nothing was posted."
  (should (eq mu4e-autotask-test--sent t))
  (should (equal mu4e-autotask-test--target-calls 1))
  (should-not mu4e-autotask-test--posted))

(ert-deftest mu4e-autotask-test-icalendar-unrecordable-target-nil-sends ()
  "Accepting an invitation whose event is refused sends if no target is found.
With the target function returning nil, no event would be recorded, so there
is nothing to refuse.  The target function is called once."
  (pcase-dolist (`(,label ,_ ,make-msg . ,args)
                 mu4e-autotask-test--unrecordable-invitations)
    (ert-info
     (label)
     (mu4e-autotask-test--with-rsvp
       (let ((mu4e-autotask-icalendar-event-target-function
              #'mu4e-autotask-test--nil-target))
         (mu4e-autotask-test--dispatch-rsvp
          (apply make-msg args)
          #'mu4e-autotask-test--choose-accept
          #'mu4e-autotask-test--send-running-hooks)
         (mu4e-autotask-test--should-have-sent-with-nil-target))))))

(ert-deftest mu4e-autotask-test-icalendar-unrecordable-without-target-sends ()
  "Without an event target, an invitation whose event is refused is answered."
  (pcase-dolist (`(,label ,_ ,make-msg . ,args)
                 mu4e-autotask-test--unrecordable-invitations)
    (ert-info
     (label)
     (mu4e-autotask-test--with-rsvp
       (mu4e-autotask-test--dispatch-rsvp
        (apply make-msg args)
        #'mu4e-autotask-test--choose-accept
        #'mu4e-autotask-test--send-running-hooks)
       (should mu4e-autotask-test--sent)))))

(ert-deftest mu4e-autotask-test-icalendar-rule-takes-precedence ()
  "A matching user rule wins over the built-in handler on a flagged message."
  (mu4e-autotask-test--with-rsvp
    (let* ((mu4e-autotask-test--called nil)
           (msg (mu4e-autotask-test--request-msg))
           (mu4e-autotask-rules
            '((:sender-exact
               "org@example.com"
               :action-fn mu4e-autotask-test--record-call))))
      (mu4e-autotask-test--dispatch-rsvp
       msg #'mu4e-autotask-test--choose-quit #'ignore)
      (should (equal mu4e-autotask-test--called msg))
      (should-not mu4e-autotask-test--prompted))))

(ert-deftest mu4e-autotask-test-icalendar-gate-off-no-prompt ()
  "With the handler disabled, a flagged message reports no rule matched."
  (mu4e-autotask-test--with-rsvp
    (let ((msg (mu4e-autotask-test--request-msg))
          (mu4e-autotask-handle-icalendar nil)
          (reported nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest _) (setq reported fmt))))
        (mu4e-autotask-test--dispatch-rsvp
         msg
         #'mu4e-autotask-test--choose-accept
         #'mu4e-autotask-test--send-running-hooks))
      (should-not mu4e-autotask-test--prompted)
      (should-not mu4e-autotask-test--sent)
      (should (equal reported "No automation rule matched for this message")))))

(ert-deftest mu4e-autotask-test-icalendar-no-calendar-part-errors ()
  "A flagged message without a text/calendar part signals a `user-error'."
  (mu4e-autotask-test--with-rsvp
    (let ((msg
           (mu4e-autotask-test--raw-invite-msg
            (concat
             mu4e-autotask-test--message-headers
             "Content-Type: text/plain\n"
             "\n"
             "Just text.\n"))))
      (should-error (mu4e-autotask-dispatch msg) :type 'user-error))))

(ert-deftest mu4e-autotask-test-icalendar-nested-multipart-parses ()
  "Accept a base64 all-day calendar part nested in multipart/alternative."
  (mu4e-autotask-test--with-rsvp
    (let ((msg
           (mu4e-autotask-test--raw-invite-msg
            (concat
             mu4e-autotask-test--message-headers
             "Content-Type: multipart/alternative; boundary=\"BND\"\n"
             "\n"
             "--BND\n"
             "Content-Type: text/plain\n"
             "\n"
             "Meeting invitation\n"
             "--BND\n"
             "Content-Type: text/calendar; method=REQUEST; charset=utf-8\n"
             "Content-Transfer-Encoding: base64\n"
             "\n"
             (base64-encode-string
              (replace-regexp-in-string
               "^DTSTART:.*\nDTEND:.*"
               "DTSTART;VALUE=DATE:20260611"
               (mu4e-autotask-test--invite-ics "REQUEST")))
             "\n--BND--\n"))))
      (mu4e-autotask-test--accept-with-citation msg)
      (should
       (member
        "<2026-06-11>" (split-string mu4e-autotask-test--posted "\n"))))))

(ert-deftest mu4e-autotask-test-icalendar-nested-unsupported-part ()
  "An invitation with a nested S/MIME part is refused before the prompt."
  (mu4e-autotask-test--with-rsvp
    (let ((msg
           (mu4e-autotask-test--raw-invite-msg
            (concat
             mu4e-autotask-test--message-headers
             "Content-Type: multipart/mixed; boundary=\"BND\"\n"
             "\n"
             "--BND\n"
             "Content-Type: text/calendar; method=REQUEST; charset=utf-8\n"
             "Content-Transfer-Encoding: base64\n"
             "\n"
             (base64-encode-string (mu4e-autotask-test--invite-ics "REQUEST"))
             "\n--BND\n"
             "Content-Type: application/pkcs7-mime; smime-type=signed-data\n"
             "Content-Transfer-Encoding: base64\n"
             "\n"
             "AAAA\n"
             "--BND--\n"))))
      (should
       (equal
        (should-error
         (mu4e-autotask-test--dispatch-rsvp
          msg #'mu4e-autotask-test--choose-accept #'ignore))
        '(user-error "Unsupported Content-Type: application/pkcs7-mime")))
      (should-not mu4e-autotask-test--prompted))))

(ert-deftest mu4e-autotask-test-icalendar-org-gcal-missing-errors ()
  "Recording an event without org-gcal signals a `user-error' before sending.
The missing package is fully predictable, so the RSVP must not go out only for
the recording to fail afterwards."
  (mu4e-autotask-test--with-rsvp
    (let ((msg (mu4e-autotask-test--request-msg))
          (mu4e-autotask-icalendar-event-target-function
           #'mu4e-autotask-test--nonexistent-target))
      (mu4e-autotask-test--without-org-gcal
        (should-error (mu4e-autotask-dispatch msg) :type 'user-error))
      (should-not mu4e-autotask-test--sent))))

(ert-deftest mu4e-autotask-test-icalendar-org-gcal-missing-target-nil-sends-once
    ()
  "Org-gcal absent with a nil-returning target sends and calls the target once.
The pre-send org-gcal check resolves the target before the send; the post-send
hook must not invoke the side-effecting target again."
  (mu4e-autotask-test--with-rsvp
    (let ((msg (mu4e-autotask-test--request-msg))
          (mu4e-autotask-icalendar-event-target-function
           #'mu4e-autotask-test--nil-target))
      (mu4e-autotask-test--without-org-gcal
        (mu4e-autotask-dispatch msg))
      (mu4e-autotask-test--should-have-sent-with-nil-target))))

(ert-deftest mu4e-autotask-test-icalendar-broken-org-gcal-target-nil-sends ()
  "A missing org-gcal dependency lets an RSVP through for a nil target."
  (mu4e-autotask-test--with-rsvp
    (let ((mu4e-autotask-test--missing-library "aio")
          (mu4e-autotask-icalendar-event-target-function
           #'mu4e-autotask-test--nil-target))
      (mu4e-autotask-test--dispatch-rsvp
       (mu4e-autotask-test--request-msg)
       #'mu4e-autotask-test--choose-accept
       #'mu4e-autotask-test--send-running-hooks)
      (mu4e-autotask-test--should-have-sent-with-nil-target))))

(ert-deftest mu4e-autotask-test-icalendar-broken-org-gcal-errors ()
  "A missing org-gcal dependency blocks the RSVP and is named in the error."
  (mu4e-autotask-test--with-rsvp
    (let ((mu4e-autotask-test--missing-library "aio"))
      (mu4e-autotask-test--should-refuse-recording
       (mu4e-autotask-test--request-msg)
       '(file-missing
         "Cannot open load file" "No such file or directory" "aio")))))

(ert-deftest mu4e-autotask-test-icalendar-org-gcal-post-error-becomes-warning ()
  "Queue a warning if `org-gcal-post-at-point' fails after the RSVP."
  (mu4e-autotask-test--with-target-file (msg org-file "")
    (cl-letf (((symbol-function 'read-multiple-choice)
               #'mu4e-autotask-test--choose-accept)
              ((symbol-function 'y-or-n-p) #'mu4e-autotask-test--confirm-send)
              ((symbol-function 'message-send-and-exit)
               #'mu4e-autotask-test--send-running-hooks)
              ((symbol-function 'org-gcal-post-at-point)
               (lambda (&rest _) (error "Google Calendar sync failed"))))
      (should
       (equal
        (mu4e-autotask-test--queued-warnings
          (mu4e-autotask-dispatch msg))
        (mu4e-autotask-test--follow-up-warnings
         "Google Calendar sync failed"))))
    (should mu4e-autotask-test--sent)))

(ert-deftest mu4e-autotask-test-icalendar-send-declined-no-event ()
  "Refusing the send confirmation bails without recording any event."
  (mu4e-autotask-test--with-rsvp
    (let ((msg (mu4e-autotask-test--request-msg))
          (mu4e-autotask-icalendar-event-target-function
           #'mu4e-autotask-test--nonexistent-target))
      (cl-letf (((symbol-function 'read-multiple-choice)
                 #'mu4e-autotask-test--choose-accept)
                ((symbol-function 'y-or-n-p) #'mu4e-autotask-test--refuse-send)
                ((symbol-function 'org-gcal-post-at-point)
                 #'mu4e-autotask-test--record-post))
        (should-error (mu4e-autotask-dispatch msg) :type 'user-error))
      (should (equal mu4e-autotask-test--target-calls 0))
      (should-not mu4e-autotask-test--posted))))

(ert-deftest mu4e-autotask-test-icalendar-description-sanitized-for-drawer ()
  "Description lines that would corrupt the org-gcal drawer are neutralized."
  (mu4e-autotask-test--with-rsvp
    (let ((msg (mu4e-autotask-test--request-msg "Line1\\n:END:\\n* Heading")))
      (mu4e-autotask-test--accept-records msg)
      (let ((posted mu4e-autotask-test--posted))
        (should posted)
        (should (string-match-p "^Line1$" posted))
        ;; Column-zero stars are escaped with org-gcal's lossless ✱
        ;; convention, which its drawer reader converts back to *.
        (should (string-match-p "^✱ Heading$" posted))
        ;; Only the properties and org-gcal drawer closers remain; the
        ;; :END: smuggled in via the description is gone.
        (should
         (equal
          2 (cl-count ":END:" (split-string posted "\n") :test #'string=)))))))

(ert-deftest mu4e-autotask-test-icalendar-description-trailing-newline-no-blank
    ()
  "Newlines ending a DESCRIPTION, or before a dropped :END:, add no blank line.
RFC 5545 allows a DESCRIPTION whose value ends with a `\\n' escape, decoding
to a trailing newline.  The sanitizer trims such newlines, also when a dropped
drawer closer follows them, and a value it reduces to the empty string is not
inserted at all."
  (pcase-dolist (`(,description . ,ending)
                 '(("Agenda\\n" . ">\n\nAgenda\n:END:\n")
                   ("Agenda\\n\\n:END:" . ">\n\nAgenda\n:END:\n")
                   ("\\n" . ">\n:END:\n")
                   ("\\n\\n:END:" . ">\n:END:\n")))
    (ert-info
     (description)
     (mu4e-autotask-test--with-rsvp
       (mu4e-autotask-test--accept-records
        (mu4e-autotask-test--request-msg description))
       (should (string-suffix-p ending mu4e-autotask-test--posted))))))

(ert-deftest mu4e-autotask-test-icalendar-description-leading-blank-line-kept ()
  "A DESCRIPTION starting with a blank line is recorded with that line.
org-gcal drops the drawer's timestamp line and up to two newlines after it."
  (mu4e-autotask-test--with-rsvp
    (mu4e-autotask-test--accept-records
     (mu4e-autotask-test--request-msg "\\nAgenda"))
    (should
     (string-match-p ">\n\n\nAgenda\n:END:\n\\'" mu4e-autotask-test--posted))))

(ert-deftest mu4e-autotask-test-icalendar-no-description-recorded ()
  "An invitation without DESCRIPTION records an entry without a description.
The org-gcal drawer closes right after the timestamp line."
  (mu4e-autotask-test--with-rsvp
    (mu4e-autotask-test--accept-records
     (mu4e-autotask-test--transformed-msg "^DESCRIPTION:.*\n" ""))
    (should mu4e-autotask-test--posted)
    (should (string-match-p ">\n:END:\n\\'" mu4e-autotask-test--posted))))

(ert-deftest
    mu4e-autotask-test-icalendar-description-blank-line-run-recorded-promptly
    ()
  "A description with a long run of blank lines inside is recorded promptly.
The interior run is kept, and all trailing newlines are trimmed without
rescanning it, which would take time quadratic in the run's length."
  (mu4e-autotask-test--with-rsvp
    (let ((run 80000))
      (mu4e-autotask-test--accept-records-promptly
       (mu4e-autotask-test--request-msg
        (concat
         "Agenda" (apply #'concat (make-list run "\\n")) "end\\n\\n\\n")))
      (should
       (string-suffix-p
        (concat
         ">\n\nAgenda" (make-string run ?\n) "end\n:END:\n")
        mu4e-autotask-test--posted)))))

(ert-deftest
    mu4e-autotask-test-icalendar-title-location-blank-run-recorded-promptly
    ()
  "A title and location with a long blank run inside reach org-gcal promptly.
The interior runs are kept.  Neither trimming each line's ends nor escaping
trailing tags in the title rescans them, which would take time quadratic in
their length."
  (mu4e-autotask-test--with-rsvp
    (let ((blanks (make-string 80000 ?\s)))
      (mu4e-autotask-test--accept-records-promptly
       (mu4e-autotask-test--transformed-msg
        "SUMMARY:Team meeting\nLOCATION:Room 5"
        (concat
         "SUMMARY:Team" blanks "meeting :daily:\nLOCATION:Room" blanks "5")))
      (let ((lines (string-lines mu4e-autotask-test--posted)))
        (should (member (concat "* Team" blanks "meeting :daily:\u200b") lines))
        (should (member (concat ":LOCATION: Room" blanks "5") lines))))))

(ert-deftest mu4e-autotask-test-icalendar-sanitizer-ignores-case-fold ()
  "A lowercase drawer closer is dropped even when case folding is off."
  (mu4e-autotask-test--with-rsvp
    (let ((msg (mu4e-autotask-test--request-msg "Line1\\n:end:\\nLine2"))
          (case-fold-search nil))
      (mu4e-autotask-test--accept-records msg)
      (let ((posted mu4e-autotask-test--posted))
        (should posted)
        (should (string-match-p "^Line1$" posted))
        (should (string-match-p "^Line2$" posted))
        ;; Org closes drawers case-insensitively, so the lowercase closer
        ;; must be dropped like the uppercase one.
        (should
         (equal
          0 (cl-count ":end:" (split-string posted "\n") :test #'string=)))))))

(ert-deftest mu4e-autotask-test-icalendar-tentative-partstat-and-event ()
  "A tentative RSVP replies with PARTSTAT=TENTATIVE and records the event."
  (mu4e-autotask-test--with-rsvp
    (let ((msg (mu4e-autotask-test--request-msg)))
      (mu4e-autotask-test--accept-records
       msg
       #'mu4e-autotask-test--choose-tentative)
      (should mu4e-autotask-test--posted)
      (with-current-buffer (mu4e-autotask-test--reply-buffer)
        (should (string-match-p "PARTSTAT=TENTATIVE" (buffer-string)))))))

(ert-deftest mu4e-autotask-test-icalendar-target-nil-skips-event ()
  "A target function returning nil sends the RSVP without recording."
  (mu4e-autotask-test--with-rsvp
    (let ((msg (mu4e-autotask-test--request-msg))
          (mu4e-autotask-icalendar-event-target-function #'ignore))
      (mu4e-autotask-test--dispatch-rsvp
       msg
       #'mu4e-autotask-test--choose-accept
       #'mu4e-autotask-test--send-running-hooks)
      (should mu4e-autotask-test--sent)
      (should-not mu4e-autotask-test--posted))))

(ert-deftest mu4e-autotask-test-icalendar-uninvited-still-replies ()
  "An invitation without a matching attendee still produces an RSVP reply."
  (mu4e-autotask-test--with-rsvp
    (let ((msg
           (mu4e-autotask-test--transformed-msg
            "MAILTO:me@example\\.com" "MAILTO:other@example.com")))
      (mu4e-autotask-test--accept-recording-content msg)
      (should mu4e-autotask-test--sent)
      (with-current-buffer (mu4e-autotask-test--reply-buffer)
        (should (string-match-p "PARTSTAT=ACCEPTED" (buffer-string)))))))

(ert-deftest mu4e-autotask-test-icalendar-undecodable-bytes ()
  "Emacs 31 refuses raw bytes before the prompt, with or without a fold."
  (skip-unless (featurep 'icalendar-parser))
  (pcase-dolist (`(,description ,charset ,coding)
                 '(("Bring\377 notes" "utf-8" "utf-8")
                   ("Bring\377\n  notes" "utf-8" "utf-8")
                   ;; The last UTF-8 byte of ” is undefined in windows-1252.
                   ("Bring “notes”" "iso-8859-1" "windows-1252")))
    (ert-info
     (description)
     (mu4e-autotask-test--with-rsvp
       (let ((mm-charset-override-alist '((iso-8859-1 . windows-1252)))
             (mu4e-autotask-icalendar-event-target-function
              #'mu4e-autotask-test--nil-target))
         (mu4e-autotask-test--should-refuse-to-prompt
          (mu4e-autotask-test--request-msg description nil charset)
          (concat "Cannot decode the calendar invitation as " coding))
         (should (zerop mu4e-autotask-test--target-calls)))))))

(defun mu4e-autotask-test--should-keep-title (title msg)
  "Assert that accepting MSG records and answers the event title TITLE."
  (mu4e-autotask-test--accept-records msg)
  (should (string-prefix-p (format "* %s\n" title) mu4e-autotask-test--posted))
  (should
   (string-match-p
    (format "^SUMMARY:\\(?:Accepted: \\)?%s$"
            (regexp-quote title))
    (mu4e-autotask-test--unfolded-reply))))

(ert-deftest mu4e-autotask-test-icalendar-charset-override ()
  "Decode the invitation's charset through `mm-charset-override-alist'."
  (let ((mm-charset-override-alist '((iso-8859-1 . windows-1252))))
    (mu4e-autotask-test--with-rsvp
      (mu4e-autotask-test--should-keep-title
       "It’s"
       (mu4e-autotask-test--quoted-printable-msg
        (string-replace
         "Team meeting" "It\222s" (mu4e-autotask-test--invite-ics "REQUEST"))
        "iso-8859-1")))))

(ert-deftest mu4e-autotask-test-icalendar-byte-order-mark ()
  "Ignore a leading byte order mark but keep U+FEFF in the event title."
  (let* ((title "Team\uFEFFmeeting")
         (ics
          (concat
           "\uFEFF"
           (string-replace
            "Team meeting" title (mu4e-autotask-test--invite-ics "REQUEST")))))
    (dolist (coding '(utf-8 utf-16le utf-16be))
      (ert-info
       ((symbol-name coding))
       (mu4e-autotask-test--with-rsvp
         (mu4e-autotask-test--should-keep-title
          title
          (mu4e-autotask-test--raw-invite-msg
           (concat
            (mu4e-autotask-test--invite-headers "REQUEST"
                                                (symbol-name coding) 'base64)
            (base64-encode-string (encode-coding-string ics coding))
            "\n"))))))))

(ert-deftest mu4e-autotask-test-icalendar-split-utf-8 ()
  "Folds inside a UTF-8 character leave the event and reply titles intact."
  (pcase-dolist (`(,label ,folds ,eol ,charset)
                 '(("LF fold" "\n " "\n" "utf-8")
                   ("LF folds" "\n \n\t" "\n" "utf-8")
                   ("CRLF fold" "\n " "\r\n" "utf-8")
                   ("CRLF folds" "\n \n\t" "\r\n" "utf-8")
                   ("Unknown charset" "\n " "\n" "utf8")
                   ("Mislabelled charset" "\n " "\n" "us-ascii")))
    (ert-info
     (label)
     (mu4e-autotask-test--with-rsvp
       (mu4e-autotask-test--should-keep-title
        "Re 会 x"
        (mu4e-autotask-test--quoted-printable-msg
         (string-replace
          "\n" eol
          (string-replace
           "Team meeting"
           (concat "Re \344\274" folds "\232 x")
           (mu4e-autotask-test--invite-ics "REQUEST")))
         charset))))))

(ert-deftest mu4e-autotask-test-icalendar-many-folds-in-character ()
  "A long run of folds inside a UTF-8 character is removed.
A pattern that repeats a group over the run overflows the regexp stack."
  (mu4e-autotask-test--with-rsvp
    (mu4e-autotask-test--should-keep-title
     "Re 会 x"
     (let ((coding-system-for-write 'utf-8-unix))
       (mu4e-autotask-test--transformed-msg
        "Team meeting"
        (concat
         "Re \344\274" (string-join (make-list 300000 "\n ")) "\232 x"))))))

(ert-deftest mu4e-autotask-test-icalendar-reply-folded-to-75-octets ()
  "Non-ASCII reply lines are folded to RFC 5545's 75-octet limit.
The limit is on the encoded wire form, so the fold must count UTF-8 octets,
not characters."
  (mu4e-autotask-test--with-rsvp
    (let* ((summary (make-string 60 ?会))
           (msg
            (mu4e-autotask-test--transformed-msg
             "SUMMARY:Team meeting" (concat "SUMMARY:" summary))))
      (mu4e-autotask-test--accept-recording-content msg)
      ;; The status prefix varies between Gnus versions; unfolding must
      ;; reassemble the long summary intact either way.
      (should
       (string-match-p
        (concat
         "^SUMMARY:\\(?:Accepted: \\)?" summary "$")
        (mu4e-autotask-test--unfolded-reply))))))

(ert-deftest mu4e-autotask-test-icalendar-reply-long-line-round-trips ()
  "A long ATTENDEE line folds into 75-octet lines and unfolds intact.
Folding a line repeatedly must keep every physical line within the limit,
mark each continuation with exactly one leading space, and lose nothing."
  (mu4e-autotask-test--with-rsvp
    (let* ((cn (make-string 130 ?x))
           (attendee
            (concat
             "ATTENDEE;RSVP=TRUE;PARTSTAT=ACCEPTED;CN="
             cn
             ":MAILTO:me@example.com"))
           (msg
            (mu4e-autotask-test--transformed-msg "CN=Me" (concat "CN=" cn))))
      (mu4e-autotask-test--accept-recording-content msg)
      (should
       (string-match-p
        (concat "^" (regexp-quote attendee) "$")
        (mu4e-autotask-test--unfolded-reply))))))

(ert-deftest mu4e-autotask-test-icalendar-location-collapsed-to-one-line ()
  "A multi-line event location lands in the LOCATION property on one line.
Its lines are trimmed of blanks and joined with \", \", empty ones dropped."
  (mu4e-autotask-test--with-rsvp
    (let ((msg
           (mu4e-autotask-test--transformed-msg
            "LOCATION:Room 5" "LOCATION:\\\\nRoom 5 \\\\n \\\\n Floor 2\\\\n")))
      (mu4e-autotask-test--accept-records msg)
      (should mu4e-autotask-test--posted)
      (should
       (string-match-p
        "^:LOCATION: Room 5, Floor 2$" mu4e-autotask-test--posted)))))

(ert-deftest mu4e-autotask-test-icalendar-missing-or-blank-location-omitted ()
  "A missing, empty or blank event location writes no LOCATION line.
A blank location has only line breaks and blanks."
  (dolist (location-line
           '("" "LOCATION:\n" "LOCATION: \n" "LOCATION:\\\\n \\\\n\n"))
    (ert-info
     ((mu4e-autotask-test--case-label "LOCATION line: %S" location-line))
     (mu4e-autotask-test--with-rsvp
       (mu4e-autotask-test--accept-records
        (mu4e-autotask-test--transformed-msg "LOCATION:Room 5\n" location-line))
       (should mu4e-autotask-test--posted)
       (should-not
        (string-match-p "^:LOCATION:" mu4e-autotask-test--posted))))))

(ert-deftest mu4e-autotask-test-icalendar-custom-org-gcal-names-honored ()
  "Customized org-gcal drawer and property names are used in the entry."
  (mu4e-autotask-test--with-rsvp
    (let ((msg (mu4e-autotask-test--request-msg))
          (org-gcal-drawer-name "custom-drawer")
          (org-gcal-calendar-id-property "gcal-id"))
      (mu4e-autotask-test--accept-records msg)
      (let ((posted mu4e-autotask-test--posted))
        (should posted)
        (should (string-match-p "^:gcal-id: cal@example.com$" posted))
        (should (string-match-p "^:custom-drawer:$" posted))
        (should-not (string-match-p "^:calendar-id:" posted))
        (should-not (string-match-p "^:org-gcal:$" posted))))))

(ert-deftest mu4e-autotask-test-icalendar-literal-event-title ()
  "Record the whole title without setting Org heading metadata."
  (pcase-dolist (`(,title ,expected)
                 '(("TODO list review" "\u200bTODO list review")
                   ("DONE" "\u200bDONE")
                   ("DONE: Retro" "\u200bDONE: Retro")
                   ("NEXT-gen review" "\u200bNEXT-gen review")
                   ("TODO's for launch" "\u200bTODO's for launch")
                   ("WAIT? Vendor call" "\u200bWAIT? Vendor call")
                   ("WAIT?" "\u200bWAIT?")
                   ("TODOs for launch" "TODOs for launch")
                   ("Standup :daily:" "Standup :daily:\u200b")
                   (":daily:" ":daily:\u200b")
                   ("Launch party:tada:" "Launch party:tada:\u200b")
                   ("[#A] Budget" "[\u200b#A] Budget")
                   ("[#?] COMMENT Planning" "[\u200b#?] COMMENT Planning")
                   ("Plan [#A] and [#B]" "Plan [\u200b#A] and [\u200b#B]")
                   ("COMMENT Planning" "\u200bCOMMENT Planning")
                   ("COMMENT" "\u200bCOMMENT")
                   ("COMMENTARY night" "COMMENTARY night")
                   ("NEXT Review :ARCHIVE:"
                    "\u200bNEXT Review :ARCHIVE\u200b:\u200b")
                   ("Notes :work:ARCHIVE:team:"
                    "Notes :work:ARCHIVE\u200b:team:\u200b")
                   ("Discuss :ARCHIVE: today" "Discuss :ARCHIVE\u200b: today")
                   ("Next review: daily" "Next review: daily")))
    (ert-info
     (title)
     (mu4e-autotask-test--with-rsvp
       (let* ((file (mu4e-autotask-test--temp-file ".org"))
              (mu4e-autotask-icalendar-event-target-function
               (mu4e-autotask-test--target-for file))
              posted
              face
              skips
              heading)
         (with-temp-file file
           (insert "#+TODO: TODO NEXT WAIT? | DONE\n"))
         (cl-letf (((symbol-function 'mu4e-autotask-test--record-post)
                    (lambda ()
                      (org-back-to-heading t)
                      ;; Org's search view skips under its own syntax table.
                      (setq skips
                            (mapcar
                             (lambda (table)
                               (with-syntax-table table
                                 (save-excursion
                                   (org-agenda-skip-entry-if 'todo 'any))))
                             (list (syntax-table) (org-search-syntax-table))))
                      (font-lock-ensure)
                      (setq
                       face (get-text-property (+ (point) 2) 'face)
                       heading (org-element-at-point)
                       posted
                       (org-get-heading
                        'no-tags 'no-todo 'no-priority 'no-comment)))))
           (mu4e-autotask-test--dispatch-rsvp
            (mu4e-autotask-test--transformed-msg
             "SUMMARY:Team meeting" (concat "SUMMARY:" title))
            #'mu4e-autotask-test--choose-accept
            #'mu4e-autotask-test--send-running-hooks))
         ;; An unescaped :ARCHIVE: would add `org-archived'.
         (should (eq face 'org-level-1))
         (should (equal posted expected))
         (should (equal skips '(nil nil)))
         (dolist (key '(:todo-keyword :priority :commentedp :tags))
           (should-not (org-element-property key heading))))))))

(ert-deftest mu4e-autotask-test-icalendar-multiline-summary-collapsed ()
  "A multi-line event summary lands in the org heading on one line.
Its lines are trimmed of blanks and joined with \", \", empty ones dropped."
  (mu4e-autotask-test--with-rsvp
    (let ((msg
           (mu4e-autotask-test--transformed-msg
            "SUMMARY:Team meeting"
            "SUMMARY:\\\\nTeam meeting \\\\n \\\\n Room 9\\\\n")))
      (mu4e-autotask-test--accept-records msg)
      (should mu4e-autotask-test--posted)
      (should
       (string-match-p
        "^\\* Team meeting, Room 9\n:PROPERTIES:$"
        mu4e-autotask-test--posted)))))

(ert-deftest
    mu4e-autotask-test-icalendar-missing-or-blank-summary-title-fallback
    ()
  "A missing, empty or blank SUMMARY titles the event after the Subject.
The Subject's lines are trimmed of blanks and joined with \", \", empty
ones dropped.  With an empty or blank Subject as well, the event is
titled (no title)."
  (dolist (summary-line '("" "SUMMARY:\n" "SUMMARY: \n" "SUMMARY:\\n\n"))
    (pcase-dolist (`(,subject . ,title)
                   '(("Meeting" . "Meeting")
                     (" Meeting " . "Meeting")
                     ("TODO Review :daily:" . "\u200bTODO Review :daily:\u200b")
                     ;; Emacs 31 drops the text up to a tab in SUMMARY.
                     ("Standup\t:daily:" . "Standup\t:daily:\u200b")
                     ("COMMENT\tPlanning" . "\u200bCOMMENT\tPlanning")
                     ("TODO\tReview" . "\u200bTODO\tReview")
                     ("\tMeeting\t" . "Meeting")
                     ("\nTeam meeting \n \n Room 9\n" . "Team meeting, Room 9")
                     ("" . "(no title)")
                     (" " . "(no title)")
                     (" \t" . "(no title)")))
      (ert-info
       ((mu4e-autotask-test--case-label "SUMMARY line: %S, Subject: %S"
                                        summary-line
                                        subject))
       (mu4e-autotask-test--with-rsvp
         (mu4e-autotask-test--accept-records
          (mu4e-autotask-test--no-summary-msg
           subject (cons "LOCATION:" (concat summary-line "LOCATION:"))))
         (should
          (string-match-p
           (concat
            "^\\* " (regexp-quote title) "\n:PROPERTIES:$")
           mu4e-autotask-test--posted)))))))

(defun mu4e-autotask-test--should-reply-without-summary (msg)
  "Accept MSG and assert that the reply accepts and carries no SUMMARY."
  (mu4e-autotask-test--accept-recording-content msg)
  (let ((reply (mu4e-autotask-test--unfolded-reply)))
    (should (string-match-p "PARTSTAT=ACCEPTED" reply))
    (should-not (string-match-p "^SUMMARY" reply))))

(ert-deftest mu4e-autotask-test-icalendar-no-summary-reply-omits-summary ()
  "The reply to an invitation without SUMMARY carries no SUMMARY either."
  (mu4e-autotask-test--with-rsvp
    (mu4e-autotask-test--should-reply-without-summary
     (mu4e-autotask-test--no-summary-msg))))

(ert-deftest mu4e-autotask-test-icalendar-no-summary-reply-mixed-line-endings ()
  "An invitation without SUMMARY that mixes CRLF and LF endings is answered.
Its quoted-printable part encodes the CRs, so they survive the CR removal of
reading the message file, and decoding keeps the CRs of mixed endings.  Only the
pre-Emacs 31 parser accepts such an invitation."
  (skip-unless (not (featurep 'icalendar-parser)))
  (mu4e-autotask-test--with-rsvp
    (mu4e-autotask-test--should-reply-without-summary
     (mu4e-autotask-test--quoted-printable-msg
      (mu4e-autotask-test--no-summary-ics
       '("\n" . "\r\n") '("PRODID:Test\r\n" . "PRODID:Test\n"))))))

(ert-deftest mu4e-autotask-test-icalendar-crlf-message-answered ()
  "An invitation stored with CRLF line endings is answered."
  (mu4e-autotask-test--with-rsvp
    (mu4e-autotask-test--accept-recording-content
     (mu4e-autotask-test--raw-invite-msg
      (string-replace
       "\n" "\r\n"
       (concat
        (mu4e-autotask-test--invite-headers "REQUEST")
        (mu4e-autotask-test--invite-ics "REQUEST")))))
    (should
     (string-match-p
      "PARTSTAT=ACCEPTED" (mu4e-autotask-test--unfolded-reply)))))

(ert-deftest mu4e-autotask-test-icalendar-no-summary-reply-lowercase-component
    ()
  "An invitation without SUMMARY and with a lowercase VEVENT is answered.
This holds with case folding off.  Only the Emacs 31 parser accepts a
lowercase component name."
  (skip-unless (featurep 'icalendar-parser))
  (mu4e-autotask-test--with-rsvp
    (let ((case-fold-search nil))
      (mu4e-autotask-test--should-reply-without-summary
       (mu4e-autotask-test--no-summary-msg nil '("VEVENT" . "vevent"))))))

(ert-deftest mu4e-autotask-test-icalendar-event-respects-narrowed-buffer ()
  "Recording appends at the buffer's true end despite its narrowing.
The pre-visited buffer's restriction and point are restored afterwards."
  (mu4e-autotask-test--with-target-file (msg
                                         org-file
                                         "* Existing\n** Nested\nBody\n")
    (let ((buf (find-file-noselect org-file)))
      (with-current-buffer buf
        ;; Narrow to the "** Nested\n" line, point inside it.
        (narrow-to-region 12 22)
        (goto-char 15))
      (mu4e-autotask-test--dispatch-rsvp
       msg
       #'mu4e-autotask-test--choose-accept
       #'mu4e-autotask-test--send-running-hooks)
      (should
       (string-prefix-p
        "* Existing\n** Nested\nBody\n* Team meeting\n"
        (mu4e-autotask-test--whole-text buf)))
      (mu4e-autotask-test--should-leave-unsaved
       org-file "* Existing\n** Nested\nBody\n")
      (with-current-buffer buf
        (should (equal (point-min) 12))
        (should (equal (point-max) 22))
        (should (equal (point) 15))))))

(ert-deftest mu4e-autotask-test-icalendar-event-recorded-past-unsaved-buffer ()
  "Recording appends to a target file's buffer with unsaved edits, unsaved.
org-gcal edits the entry it posts without saving, so a recording that refused
such a buffer refused the next one in the session, after its RSVP had been
sent.  Saving would save the user's edits too."
  (mu4e-autotask-test--with-target-file (msg org-file "* Existing\n")
    (with-current-buffer (find-file-noselect org-file)
      (goto-char (point-max))
      (insert "Unsaved note\n"))
    (should-not (mu4e-autotask-test--accept-warnings msg))
    (should
     (string-prefix-p
      "* Existing\nUnsaved note\n* Team meeting\n" mu4e-autotask-test--posted))
    (mu4e-autotask-test--should-leave-unsaved org-file "* Existing\n")))

(defmacro mu4e-autotask-test--with-open-capture (file &rest body)
  "Run BODY while an org-capture of an entry into FILE is open, then abort it."
  (declare (indent 1) (debug t))
  (let ((capture (make-symbol "capture")))
    `(let ((org-capture-templates
            (list (list "t" "Test" 'entry (list 'file ,file) "* Captured"))))
       (org-capture nil "t")
       (let ((,capture (current-buffer)))
         (should (buffer-local-value 'org-capture-mode ,capture))
         (unwind-protect
             (progn
               ,@body)
           (with-current-buffer ,capture
             (org-capture-kill)))))))

(ert-deftest mu4e-autotask-test-icalendar-malformed-target-refused ()
  "The event helper's refusal of a target arrives as the follow-up warning.
It comes after the send, with nothing posted.  The helper's own tests cover
each malformed part."
  (mu4e-autotask-test--with-target-file (msg org-file "")
    (pcase-let ((`(,_label ,target ,refusal)
                 (assoc
                  "Line break in calendar ID"
                  (mu4e-autotask-test--malformed-targets org-file))))
      (let ((mu4e-autotask-icalendar-event-target-function
             (lambda (_msg) target)))
        (should
         (equal
          (mu4e-autotask-test--accept-warnings msg)
          (mu4e-autotask-test--follow-up-warnings refusal)))
        (should-not mu4e-autotask-test--posted)))))

(ert-deftest mu4e-autotask-test-icalendar-non-org-file-keeps-open-buffer ()
  "Refusing a non-Org target file keeps a buffer the user already had open.
Nothing is written to that buffer or posted."
  (mu4e-autotask-test--with-target-file (msg
                                         org-file
                                         mu4e-autotask-test--text-mode-cookie)
    (let ((buffer (find-file-noselect org-file)))
      (should
       (equal
        (mu4e-autotask-test--accept-warnings msg)
        (mu4e-autotask-test--follow-up-warnings
         (mu4e-autotask-test--non-org-refusal org-file))))
      (should (buffer-live-p buffer))
      (should (eq (find-buffer-visiting org-file) buffer))
      (should
       (equal
        (mu4e-autotask-test--whole-text buffer)
        mu4e-autotask-test--text-mode-cookie))
      (should-not mu4e-autotask-test--posted))))

(ert-deftest mu4e-autotask-test-icalendar-unsafe-text-refused ()
  "Accepting an invitation with text unsafe to record is refused.
Org applies keyword lines such as \"#+ARCHIVE:\" to the whole file, so any
description line whose first non-blank characters are \"#+\" is refused.  So is
text like Emacs file-local variables: \"Local Variables:\" in any letter case in
the title, location or description, and \"-*-\" in the title, also when taken
from the Subject.  Org's agenda can evaluate \"%%(\" as a diary sexp in any of
these.  org-gcal can misread \":END:\" in the location, after \":PROPERTIES:\"
in the title, or in the description other than on a line of its own; any
\":END:\" in the title is refused.  Emacs reads a file holding a NUL as binary
and can read an otherwise 7-bit one holding an ESC as ISO-2022; these are tested
in the Subject, as Emacs 31's iCalendar parser drops text up to a control
character.  Raw undecoded bytes, as from invalid UTF-8 in the description, and
other characters outside Unicode, as from a description in the utf-8-emacs
charset, make Emacs ask for a coding system on saving.  As for a recurring
invitation, the error comes before the RSVP is sent.  This holds with case
folding off."
  (pcase-dolist
      (`(,refusal . ,rows)
       `(("Event text must not set file-wide settings: %S"
          ("Archive keyword on the first line"
           "#+ARCHIVE: /tmp/x::"
           mu4e-autotask-test--request-msg
           "#+ARCHIVE: /tmp/x::\\nNotes")
          ("Indented lowercase property"
           "  #+property: ARCHIVE /tmp/x::"
           mu4e-autotask-test--request-msg
           "Agenda\\n  #+property: ARCHIVE /tmp/x::")
          ("Block keyword line"
           "#+begin_quote"
           mu4e-autotask-test--request-msg
           "Agenda\\n#+begin_quote")
          ("Local variables block with prefix and suffix"
           "/* Local Variables: */"
           mu4e-autotask-test--request-msg
           "/* Local Variables: */\\n/* mode: text */")
          ("Lowercase block the drawer end closes"
           ":local variables:"
           mu4e-autotask-test--request-msg
           "Agenda\\n:local variables:\\n:mode: text")
          ("Local variables title"
           "Local Variables:"
           mu4e-autotask-test--transformed-msg
           "SUMMARY:Team meeting"
           "SUMMARY:Local Variables:")
          ("Lowercase local variables location line"
           "local variables:"
           mu4e-autotask-test--transformed-msg
           "LOCATION:Room 5"
           "LOCATION:Room 5\\\\nlocal variables:")
          ("File variables title"
           "Sync -*- mode: text -*-"
           mu4e-autotask-test--transformed-msg
           "SUMMARY:Team meeting"
           "SUMMARY:Sync -*- mode: text -*-")
          ("Lone file variables marker title"
           "Sync -*- weekly"
           mu4e-autotask-test--transformed-msg
           "SUMMARY:Team meeting"
           "SUMMARY:Sync -*- weekly")
          ("File variables Subject"
           "Sync -*- mode: text -*-"
           mu4e-autotask-test--no-summary-msg
           "Sync -*- mode: text -*-"))
         ("Event text must not hold an Org diary sexp: %S"
          ("Diary sexp line in description"
           "%%(ignore)"
           mu4e-autotask-test--request-msg
           "Agenda\\n%%(ignore)")
          ("Diary sexp mid-line in description"
           "Up 5%%(est.)"
           mu4e-autotask-test--request-msg
           "Up 5%%(est.)")
          ("Diary sexp timestamp in title"
           "Sync <%%(ignore)>"
           mu4e-autotask-test--transformed-msg
           "SUMMARY:Team meeting"
           "SUMMARY:Sync <%%(ignore)>")
          ("Bare diary sexp in title"
           "Sync %%(ignore)"
           mu4e-autotask-test--transformed-msg
           "SUMMARY:Team meeting"
           "SUMMARY:Sync %%(ignore)")
          ("Diary sexp timestamp in location"
           "Room <%%(ignore)>"
           mu4e-autotask-test--transformed-msg
           "LOCATION:Room 5"
           "LOCATION:Room <%%(ignore)>")
          ("Diary sexp Subject"
           "Sync <%%(ignore)>"
           mu4e-autotask-test--no-summary-msg
           "Sync <%%(ignore)>"))
         ("Event text must not hold a control character: %S" ("NUL Subject"
           "Sync\0notes"
           mu4e-autotask-test--no-summary-msg
           "Sync\0notes")
          ("Escape Subject"
           "Sync\enotes"
           mu4e-autotask-test--no-summary-msg
           "Sync\enotes"))
         ("Event text must not hold raw bytes or non-Unicode characters: %S"
          ("Raw byte Subject"
           "Sync\377notes"
           mu4e-autotask-test--no-summary-msg
           "Sync\377notes")
          ;; Emacs 31 refuses this before choosing a target.
          ,@(unless (featurep 'icalendar-parser)
              `(("Invalid UTF-8 in description"
                 ,(decode-coding-string "Bring\377 notes" 'utf-8)
                 mu4e-autotask-test--request-msg
                 "Bring\377 notes")))
          ("Non-Unicode description"
           ,(decode-coding-string
             "Bring\370\210\200\200\200 notes" 'utf-8-emacs)
           mu4e-autotask-test--request-msg
           "Bring\370\210\200\200\200 notes"
           nil
           "utf-8-emacs"))
         ("Event text must not hold an :END: that org-gcal misreads: %S"
          ("End marker in location"
           "Room :end: 5"
           mu4e-autotask-test--transformed-msg
           "LOCATION:Room 5"
           "LOCATION:Room :end: 5")
          ("End marker in title"
           "Sync :End: notes"
           mu4e-autotask-test--transformed-msg
           "SUMMARY:Team meeting"
           "SUMMARY:Sync :End: notes")
          ("Indented lowercase end marker leading a description line"
           "  :end: see agenda"
           mu4e-autotask-test--request-msg
           "Agenda\\n  :end: see agenda")
          ("Inline end marker in description"
           "Bring the :END: marker"
           mu4e-autotask-test--request-msg
           "Bring the :END: marker")
          ("End marker Subject"
           "Sync :end: notes"
           mu4e-autotask-test--no-summary-msg
           "Sync :end: notes"))))
    (pcase-dolist (`(,label ,text ,make-msg . ,args) rows)
      (ert-info
       (label)
       (mu4e-autotask-test--with-rsvp
         (let ((case-fold-search nil))
           (mu4e-autotask-test--should-refuse-recording
            (apply make-msg args)
            (list 'user-error (format refusal text)))))))))

(ert-deftest mu4e-autotask-test-icalendar-unsafe-text-boundaries-recorded ()
  "Text that is harmless where the entry puts it is recorded.
Such are \"#+\" after other text on a description line or starting the title or
location; \"-*-\" in the location or description; a single \"%\" before a
parenthesis; \":PROPERTIES:\" in the title; a description line of only
\":END:\", in any letter case and with surrounding blanks, which is dropped; and
decoded non-ASCII text up to the highest Unicode character.  The line written
from that text is posted."
  (pcase-dolist (`(,label ,line ,make-msg . ,args)
                 '(("Percent before a parenthesis"
                    "Up 5%(est.)"
                    mu4e-autotask-test--request-msg
                    "Up 5%(est.)")
                   ("Inline keyword description"
                    "Agenda: see #+ARCHIVE: docs"
                    mu4e-autotask-test--request-msg
                    "Agenda: see #+ARCHIVE: docs")
                   ("File variables description"
                    "Sync -*- mode: text -*-"
                    mu4e-autotask-test--request-msg
                    "Sync -*- mode: text -*-")
                   ("File variables location"
                    ":LOCATION: Room 5 -*- mode: text -*-"
                    mu4e-autotask-test--transformed-msg
                    "LOCATION:Room 5"
                    "LOCATION:Room 5 -*- mode: text -*-")
                   ("Keyword location"
                    ":LOCATION: #+ARCHIVE: x"
                    mu4e-autotask-test--transformed-msg
                    "LOCATION:Room 5"
                    "LOCATION:#+ARCHIVE: x")
                   ("Keyword title"
                    "* #+ARCHIVE: x"
                    mu4e-autotask-test--transformed-msg
                    "SUMMARY:Team meeting"
                    "SUMMARY:#+ARCHIVE: x")
                   ("Property drawer opener title"
                    "* Sync :PROPERTIES: notes"
                    mu4e-autotask-test--transformed-msg
                    "SUMMARY:Team meeting"
                    "SUMMARY:Sync :PROPERTIES: notes")
                   ;; Spaces, not tabs: Emacs 31's iCalendar parser drops
                   ;; the text up to a tab.
                   ("Blank-padded own-line end marker in description"
                    "Notes"
                    mu4e-autotask-test--request-msg
                    "Agenda\\n  :end: \\nNotes")
                   ("Non-ASCII description"
                    "Café ÿ €"
                    mu4e-autotask-test--request-msg
                    "Café ÿ €")
                   ("Emoji title"
                    "* Sync \U0001F600"
                    mu4e-autotask-test--transformed-msg
                    "SUMMARY:Team meeting"
                    "SUMMARY:Sync \U0001F600")
                   ("Highest Unicode character in description"
                    "Sync \U0010FFFF"
                    mu4e-autotask-test--request-msg
                    "Sync \U0010FFFF")))
    (ert-info
     (label)
     (mu4e-autotask-test--with-rsvp
       (mu4e-autotask-test--accept-records (apply make-msg args))
       (should (member line (split-string mu4e-autotask-test--posted "\n")))))))

(ert-deftest mu4e-autotask-test-icalendar-event-refused-during-capture ()
  "Recording refuses while an org-capture into the target file is open.
Aborting that capture deletes the region it captures into, which would take
in an entry appended at its end.  The refusal surfaces as the follow-up
warning, with nothing appended or posted."
  (mu4e-autotask-test--with-target-file (msg org-file "* Existing\n")
    (mu4e-autotask-test--with-open-capture org-file
      (let* ((base (find-buffer-visiting org-file))
             (before (mu4e-autotask-test--whole-text base))
             (warnings (mu4e-autotask-test--accept-warnings msg)))
        (should
         (equal
          warnings
          (mu4e-autotask-test--follow-up-warnings
           (concat
            org-file
            " has an org-capture in progress; not recording the event"))))
        (should-not mu4e-autotask-test--posted)
        (should (equal (mu4e-autotask-test--whole-text base) before))))))

(ert-deftest mu4e-autotask-test-icalendar-event-recorded-during-other-capture ()
  "Recording proceeds while an org-capture into another file is open.
The target file is visited, as it is whenever a capture into it is open."
  (mu4e-autotask-test--with-target-file (msg org-file "")
    (find-file-noselect org-file)
    (mu4e-autotask-test--with-open-capture (mu4e-autotask-test--temp-file
                                            ".org")
      (should-not (mu4e-autotask-test--accept-warnings msg))
      (should
       (string-match-p
        mu4e-autotask-test--recorded-event-re mu4e-autotask-test--posted)))))

(ert-deftest mu4e-autotask-test-icalendar-event-recorded-past-indirect-buffer ()
  "Recording proceeds past an indirect buffer of the target file.
Only one that an org-capture is open in refuses it."
  (mu4e-autotask-test--with-target-file (msg org-file "* Existing\n")
    (with-current-buffer (find-file-noselect org-file)
      (clone-indirect-buffer nil nil))
    (should-not (mu4e-autotask-test--accept-warnings msg))
    (should
     (string-prefix-p
      "* Existing\n* Team meeting\n" mu4e-autotask-test--posted))))

(defun mu4e-autotask-test--should-reply-to (address line)
  "Assert the RSVP goes to ADDRESS if LINE replaces the ORGANIZER property."
  (ert-info
   (line)
   (mu4e-autotask-test--with-rsvp
     (mu4e-autotask-test--accept-recording-content
      (mu4e-autotask-test--transformed-msg "^ORGANIZER.*" line))
     (should mu4e-autotask-test--sent)
     (should (equal mu4e-autotask-test--draft-to address)))))

(ert-deftest mu4e-autotask-test-icalendar-empty-organizer-uses-from ()
  "An ORGANIZER property that names nobody is like a missing one."
  (mu4e-autotask-test--should-reply-to "org@example.com" "ORGANIZER:")
  (mu4e-autotask-test--should-reply-to "org@example.com" "ORGANIZER:MAILTO:"))

(defun mu4e-autotask-test--should-refuse-to-reply (regexp rep reason)
  "Assert no RSVP goes out, for REASON, if REP replaces iCalendar REGEXP."
  (ert-info
   (rep)
   (mu4e-autotask-test--with-rsvp
     (let ((msg (mu4e-autotask-test--transformed-msg regexp rep)))
       (mu4e-autotask-test--should-refuse reason
         (mu4e-autotask-test--accept-recording-content msg))))))

(ert-deftest mu4e-autotask-test-icalendar-unreadable-organizer ()
  "An RSVP never goes to another address than the organizer's.
The parsers drop the organizer, take another part of the text for it, or leave
it as something else than an email address."
  (dolist (lines
           `("ORGANIZER;CN=Boss:mailto:"
             "ORGANIZER;CN=Boss:"
             "ORGANIZER;SENT-BY=\"mailto:assistant@example.com\":"
             "ORGANIZER:mailto:boss@example.com\nORGANIZER:mailto:x@example.com"
             "ORGANIZER :mailto:boss@example.com"
             "ORGANIZER:mailto:boss@example.com "
             "ORGANIZER;FOO:mailto:boss@example.com\nCONTACT;LANGUAGE=en:Boss"
             "ORGANIZER;SENT-BY=\"mailto:assistant@example.com\""
             "ORGANIZER:mailto:<boss@example.com>"
             "ORGANIZER:mailto:boss%2Bcal@example.com"
             "ORGANIZER:mailto:boss@example.com?subject=RSVP"
             "ORGANIZER:mailto:boss@example.com,other@example.com"
             "ORGANIZER:urn:uuid:01234567-89ab-cdef-0123-456789abcdef"
             "ORGANIZER:sip:boss@example.com"
             "ORGANIZER:boss@example.com"
             "ORGANIZER:mailto:'boss@example.com'"
             "ORGANIZER:mailto:boss@example.com(Boss)"
             "ORGANIZER:mailto://boss@example.com"
             "ORGANIZER: mailto:boss@example.com"
             "ORGANIZER :mailto:boss@example.com:"
             "ORGANIZER:mailto:boss@example.com,mailto:other@example.com"
             "ORGANIZER:boss@example.com;mailto:other@example.com"
             "ORGANIZER;SENT-BY=mailto:assistant@example.com"
             "ORGANIZER;CN=Boss:mailto:boss@example.com;x=y:mailto:\
other@example.com"
             "ORGANIZER;CN=Boss:mailto:boss@example.com
 ATTENDEE:mailto:other@example.com"
             "ORGANIZER;CN=\"Boss:mailto:boss@example.com
 ATTENDEE;CN=\"Me\":mailto:other@example.com"
             "ORGANIZER;EMAIL=boss@example.com:mailto:"
             "ORGANIZER;EMAIL =boss@example.com;CN=Boss:mailto:"
             "ORGANIZER;CN=Team:Sales:mailto:boss@example.com"
             ,@(unless (featurep 'icalendar-parser)
                 '("organizer:mailto:boss@example.com"
                   "COMMENT;FOO:hello
ORGANIZER:mailto:boss@example.com
CONTACT;LANGUAGE=en:Boss"))))
    (mu4e-autotask-test--should-refuse-to-reply
     "^ORGANIZER.*" lines "Cannot read who organizes the meeting")))

(ert-deftest mu4e-autotask-test-icalendar-readable-organizer ()
  "An RSVP goes to an organizer whose line is unusual but readable."
  (pcase-dolist (`(,line ,organizer)
                 '(("ORGANIZER:mailto:o'brien@example.com"
                    "o'brien@example.com")
                   ("ORGANIZER:mailto:boss+cal=x@my_host.example.com"
                    "boss+cal=x@my_host.example.com")
                   ("ORGANIZER;CN=Boss:\n mailto:boss@example.com"
                    "boss@example.com")
                   ("ORGANIZER;CN=Boss:mailto:boss@example.com\nX-FOO_BAR:1"
                    "boss@example.com")
                   ("ORGANIZER;CN=Boss:mailto:boss@example.com\n"
                    "boss@example.com")
                   ("ORGANIZER;CN=6\" pipe:mailto:boss@example.com"
                    "boss@example.com")
                   (
                    "ORGANIZER;SENT-BY=\"mailto:a@example.com\":mailto:\
boss@example.com"
                    "boss@example.com")))
    (mu4e-autotask-test--should-reply-to organizer line)))

(ert-deftest mu4e-autotask-test-icalendar-cut-line ()
  "A property whose continuation line lost its leading blank is refused.
That is before the prompt, as it does not take the reply."
  (pcase-dolist (`(,regexp ,rep)
                 '(("^ORGANIZER.*"
                    "ORGANIZER;CN=Boss:mailto:boss@exam\nple.com")
                   ("^ORGANIZER.*"
                    "ORGANIZER;CN=Boss:mailto:\nboss@example.com")
                   ("^ORGANIZER.*"
                    "ORGANIZER;CN=Boss:\nmailto:boss@example.com")
                   ("^ORGANIZER.*" "\\&\nRECURRENCE-ID:20260611T150000\nZ")
                   ("^ORGANIZER.*" "\\&\nRECURRENCE-ID:20260611T150000\nZ ")
                   ("^ORGANIZER.*"
                    "\\&\nRECURRENCE-ID;TZID=\"(UTC-06:00) Cent
ral Time (US & Canada)\":20260611T120000")
                   ("^UID:.*" "UID:Weekly sync 2026\nroom four")
                   ("^ORGANIZER.*"
                    "ORGANIZER;CN=Boss:mailto:boss@exam\n\nple.com")
                   ("^ORGANIZER.*"
                    "ORGANIZER;CN=Boss:\n\nmailto:boss@example.com")
                   ("^UID:.*"
                    "UID:040000008200E00074C5B7101A82E008\n00000000A0B1C2D3")))
    (ert-info
     (rep)
     (mu4e-autotask-test--with-rsvp
       (mu4e-autotask-test--should-refuse-to-prompt
        (mu4e-autotask-test--transformed-msg regexp rep)
        "Calendar invitation has a line cut short")))))

(ert-deftest mu4e-autotask-test-icalendar-malformed-occurrence ()
  "An occurrence that is not one date or time is refused before the prompt."
  (dolist (line
           '("RECURRENCE-ID:"
             "RECURRENCE-ID:20260611T150000Z\nRECURRENCE-ID:20260618T150000Z"
             "RECURRENCE-ID:20260230T150000Z"
             "RECURRENCE-ID;VALUE=DATE:20261301"
             "RECURRENCE-ID:20260611T240000Z"
             "RECURRENCE-ID:20260611T156000Z"
             "RECURRENCE-ID:20260611T150061Z"
             "RECURRENCE-ID:2026-06-11T15:00:00Z"
             "RECURRENCE-ID:20260611T150000Z "
             "RECURRENCE-ID:20260611T150000z"
             "RECURRENCE-ID;TZID=Test/Big\nZone:20260611T120000"))
    (ert-info
     (line)
     (mu4e-autotask-test--with-rsvp
       (mu4e-autotask-test--should-refuse-to-prompt
        (mu4e-autotask-test--transformed-msg
         "^ORGANIZER.*" (concat "\\&\n" line))
        "Cannot read which occurrence the invitation is for")))))

(ert-deftest mu4e-autotask-test-icalendar-unreadable-occurrence ()
  "An RSVP to one occurrence never answers another or the whole series."
  (dolist (line
           `("RECURRENCE-ID :20260611T150000Z"
             ,@(if (featurep 'icalendar-parser)
                   '("RECURRENCE-ID;FOO:20260611T150000Z"
                     "RECURRENCE-ID;TZID=\"Test/Zone\":20260611T110000"
                     "RECURRENCE-ID;RANGE=THISANDPRIOR:20260611T150000Z")
                 '("recurrence-id:20260611T150000Z"))))
    (mu4e-autotask-test--should-refuse-to-reply
     "^ORGANIZER.*"
     (concat "\\&\n" line)
     "Cannot read which occurrence the invitation is for")))

(defvar icalendar-pre-parsing-hook)
(defvar icalendar-pre-unfolding-hook)

(ert-deftest mu4e-autotask-test-icalendar-corrected-by-hooks ()
  "An invitation that the user's Emacs 31 hooks correct is not refused.
The parser runs the pre-unfolding one for the event only if a line is folded,
hence the fold in CN."
  (skip-unless (featurep 'icalendar-parser))
  (let ((icalendar-pre-parsing-hook
         '(icalendar-fix-missing-mailtos icalendar-fix-hyphenated-dates))
        (icalendar-pre-unfolding-hook
         (list
          (lambda ()
            (goto-char (point-min))
            (while (search-forward "\nple.com" nil t)
              (replace-match "\n ple.com"))))))
    (pcase-dolist (`(,organizer ,regexp ,rep ,reply-regexp)
                   '(("boss@example.com"
                      "^ORGANIZER.*"
                      "ORGANIZER;CN=Boss:boss@example.com"
                      "^ORGANIZER.*:mailto:boss@example\\.com$")
                     ("boss@example.com"
                      "^ORGANIZER.*"
                      "ORGANIZER;CN=\n Boss:mailto:boss@exam\nple.com"
                      "^ORGANIZER.*:mailto:boss@example\\.com$")
                     ("org@example.com"
                      "^ATTENDEE.*"
                      "ATTENDEE;PARTSTAT=NEEDS-ACTION;CN=Me:me@example.com"
                      "^ATTENDEE.*PARTSTAT=ACCEPTED.*:mailto:me@example\\.com$")
                     ("org@example.com"
                      "^ORGANIZER.*"
                      "\\&\nRECURRENCE-ID:2026-06-11T150000Z"
                      "^RECURRENCE-ID:20260611T150000Z$")))
      (ert-info
       (rep)
       (mu4e-autotask-test--with-rsvp
         (mu4e-autotask-test--accept-recording-content
          (mu4e-autotask-test--transformed-msg regexp rep))
         (should (equal mu4e-autotask-test--draft-to organizer))
         (should
          (string-match-p
           reply-regexp (mu4e-autotask-test--unfolded-reply))))))))

(ert-deftest mu4e-autotask-test-icalendar-hooks-not-run-before-emacs-31 ()
  "An RSVP on Emacs 29 and 30 does not run the hooks of the Emacs 31 parser.
An init file shared with Emacs 31 may put functions there that they lack."
  (skip-unless (not (featurep 'icalendar-parser)))
  (let ((icalendar-pre-parsing-hook '(icalendar-fix-missing-mailtos))
        (icalendar-pre-unfolding-hook '(icalendar-fix-line-endings)))
    (mu4e-autotask-test--with-rsvp
      (mu4e-autotask-test--accept-recording-content
       (mu4e-autotask-test--request-msg))
      (should mu4e-autotask-test--sent))))

(ert-deftest mu4e-autotask-test-icalendar-unreadable-uid ()
  "An RSVP that could not name its event is refused before the prompt."
  (dolist (line
           `(""
             "UID:\n"
             "UID: \n"
             "UID :test-uid-1\n"
             "UID:test-uid-1\nUID:other\n"
             "UID;X-FOO=ba\nr:test-uid-1\n"
             "UID;X-FOO=\"b:a\nr:test-uid-1\n"
             ,@(unless (featurep 'icalendar-parser)
                 '("uid:test-uid-1\n"))))
    (ert-info
     (line)
     (mu4e-autotask-test--with-rsvp
       (mu4e-autotask-test--should-refuse-to-prompt
        (mu4e-autotask-test--transformed-msg "^UID:.*\n" line)
        "Cannot read which event the invitation is for")))))

(ert-deftest mu4e-autotask-test-icalendar-misread-uid ()
  "An RSVP never names another event than the invitation."
  (skip-unless (featurep 'icalendar-parser))
  (dolist (line
           '("UID:CORP\\\\\\\\nick-1"
             "UID:team\t42"
             "UID;X-FOO=bar:abc;def=ghi:jkl"))
    (mu4e-autotask-test--should-refuse-to-reply
     "^UID:.*" line "Cannot read which event the invitation is for")))

(ert-deftest mu4e-autotask-test-icalendar-nested-uid ()
  "An RSVP names the event, not a component nested in it."
  (dolist (lines
           '("BEGIN:VLOCATION\nUID:room\nEND:VLOCATION\n\\&"
             "\\&\nBEGIN:VRESOURCE\nUID:beamer\nEND:VRESOURCE"
             "\\&
BEGIN:PARTICIPANT
UID:speaker
BEGIN:VLOCATION
UID:stage
END:VLOCATION
END:PARTICIPANT"))
    (ert-info
     (lines)
     (mu4e-autotask-test--with-rsvp
       (mu4e-autotask-test--accept-recording-content
        (mu4e-autotask-test--transformed-msg "^UID:.*" lines))
       (should mu4e-autotask-test--sent)
       (should
        (equal
         (seq-filter
          (lambda (line) (string-prefix-p "UID" line))
          (split-string (mu4e-autotask-test--unfolded-reply) "\n"))
         '("UID:test-uid-1")))))))

(ert-deftest mu4e-autotask-test-icalendar-readable-uid ()
  "An RSVP is sent if its UID differs from the invitation's only in form.
Emacs 31 prints it without parameters and escaped, 29 and 30 copy it."
  (pcase-dolist (`(,line ,printed)
                 (let ((start
                        (concat
                         "UID:040000008200E00074C5B7101A82E008"
                         (make-string 38 ?0)))
                       (end (make-string 38 ?A)))
                   `(("UID:a,b;c" "UID:a\\,b\\;c")
                     ("UID;X-FOO=bar:test-uid-1" "UID:test-uid-1")
                     (,(concat start "\n " end) ,(concat start end)))))
    (ert-info
     (line)
     (mu4e-autotask-test--with-rsvp
       (mu4e-autotask-test--accept-recording-content
        (mu4e-autotask-test--transformed-msg "^UID:.*" line))
       (should mu4e-autotask-test--sent)
       (should
        (member
         (if (featurep 'icalendar-parser)
             printed
           (string-replace "\n " "" line))
         (split-string (mu4e-autotask-test--unfolded-reply) "\n")))))))

(ert-deftest mu4e-autotask-test-icalendar-keeps-occurrence ()
  "An RSVP to one occurrence names it."
  (dolist (line
           '("RECURRENCE-ID:20260611T150000Z"
             "RECURRENCE-ID;VALUE=DATE:20260611"
             "RECURRENCE-ID;VALUE=DATE-TIME;TZID=Test/Zone:20260611T170000"))
    (mu4e-autotask-test--with-rsvp
      (mu4e-autotask-test--accept-recording-content
       (mu4e-autotask-test--transformed-msg
        "^BEGIN:VEVENT\\(?:\n.*\\)*?\nORGANIZER.*"
        (concat
         "BEGIN:VTIMEZONE
TZID:Test/Zone
BEGIN:STANDARD
DTSTART:19700101T000000
TZOFFSETFROM:+0200
TZOFFSETTO:+0200
END:STANDARD
END:VTIMEZONE
\\&
"
         line)))
      (should mu4e-autotask-test--sent)
      (should
       (member
        line (split-string (mu4e-autotask-test--unfolded-reply) "\n"))))))

(defun mu4e-autotask-test--two-events-msg (first second)
  "Return a fake REQUEST message with two events.
FIRST and SECOND are plists of the :line that each has besides the fixture's
and, unless as in the fixture, its :uid and :attendee line."
  (mu4e-autotask-test--transformed-msg
   (concat
    "^BEGIN:VEVENT\n\\(\\(?:.*\n\\)*?\\)\\(ATTENDEE.*\\)\n"
    "\\(\\(?:.*\n\\)*?\\)UID:\\(.*\\)\nEND:VEVENT\n")
   (mapconcat (lambda (event)
                (format "BEGIN:VEVENT\n%s\n\\1%s\n\\3UID:%s\nEND:VEVENT\n"
                        (plist-get event :line)
                        (or (plist-get event :attendee) "\\2")
                        (or (plist-get event :uid) "\\4")))
              (list first second)
              "")))

(ert-deftest mu4e-autotask-test-icalendar-several-events ()
  "An RSVP that would answer only the first of several events is refused."
  (pcase-dolist (`(,first ,second)
                 '(((:line "RECURRENCE-ID:20260611T150000Z")
                    (:line "RECURRENCE-ID:20260618T150000Z"))
                   ((:line "RECURRENCE-ID:20260611T150000Z")
                    (:line "RRULE:FREQ=WEEKLY"))
                   ((:line "SEQUENCE:0") (:line "SEQUENCE:0"))
                   ((:line "RRULE:FREQ=WEEKLY")
                    (:line "SEQUENCE:0" :uid "test-uid-2"))))
    (ert-info
     ((format "%S %S" first second))
     (mu4e-autotask-test--with-rsvp
       (mu4e-autotask-test--should-refuse-to-prompt
        (mu4e-autotask-test--two-events-msg first second)
        "Cannot answer an invitation to several events at once")))))

(ert-deftest mu4e-autotask-test-icalendar-malformed-event ()
  "An invitation with an event without a readable begin or end is refused.
It would hide that the RSVP answers only one of two events."
  (dolist (delimiters
           '(("BEGIN:VEVENT " "END:VEVENT" "BEGIN:VEVENT" "END:VEVENT")
             ("BEGIN:VEVENT" "END:VEVENT " "BEGIN:VEVENT" "END:VEVENT")
             ("BEGIN:VEVENT" "SEQUENCE:0" "BEGIN:VEVENT" "END:VEVENT")
             ("BEGIN:VEVENT" "END:VEVENT" "BEGIN:VEVENT " "END:VEVENT")
             ("BEGIN:VEVENT" "END:VEVENT" " BEGIN:VEVENT" "END:VEVENT")
             ("BEGIN:VEVENT" "END:VEVENT" "BEGIN:VEVENT " "END:VEVENT ")
             ("BEGIN:VEVENT" "END:VEVENT" "BEGIN: VEVENT" "END: VEVENT")))
    (ert-info
     ((format "%S" delimiters))
     (mu4e-autotask-test--with-rsvp
       (mu4e-autotask-test--should-refuse-to-prompt
        (mu4e-autotask-test--transformed-msg
         "^BEGIN:VEVENT\n\\(\\(?:.*\n\\)*?\\)END:VEVENT\n"
         (apply #'format "%s\n\\1%s\n%s\n\\1%s\n" delimiters))
        "Malformed VEVENT in calendar invitation")))))

(ert-deftest mu4e-autotask-test-icalendar-series-with-modified-occurrence ()
  "An invitation to a series is answered for the series."
  (mu4e-autotask-test--with-rsvp
    (mu4e-autotask-test--accept-recording-content
     (mu4e-autotask-test--two-events-msg
      '(:line "RRULE:FREQ=WEEKLY") '(:line "RECURRENCE-ID:20260618T150000Z")))
    (should mu4e-autotask-test--sent)
    (should-not
     (string-match-p "^RECURRENCE-ID" (mu4e-autotask-test--unfolded-reply)))))

(defun mu4e-autotask-test--accept-series (series occurrence)
  "Accept an invitation to a series with a modified occurrence.
SERIES and OCCURRENCE are the ATTENDEE lines of the events.  Decline to answer
as alias@example.com, an address of the user's."
  (let ((message-alternative-emails "alias@example\\.com"))
    (mu4e-autotask-test--dispatch-rsvp
     (mu4e-autotask-test--two-events-msg
      (list :line "RRULE:FREQ=WEEKLY" :attendee series)
      (list :line "RECURRENCE-ID:20260618T150000Z" :attendee occurrence))
     #'mu4e-autotask-test--choose-accept
     #'mu4e-autotask-test--send-recording-content
     (lambda (prompt)
       (not (string-prefix-p mu4e-autotask-test--from-question prompt))))))

(ert-deftest mu4e-autotask-test-icalendar-listed-only-for-occurrence ()
  "An RSVP does not answer a series for a user invited to an occurrence.
Nor does it if the user declines to answer as another address in the series."
  (pcase-dolist (`(,series ,occurrence)
                 '(("ATTENDEE:mailto:other@example.com"
                    "ATTENDEE:mailto:me@example.com")
                   ("ATTENDEE:mailto:alias@example.com"
                    "ATTENDEE:mailto:me@example.com")
                   ("ATTENDEE;CN=6\" A:mailto:other@example.com"
                    "ATTENDEE;CN=6\" B:mailto:me@example.com")
                   ("ATTENDEE;EMAIL=other@example.com:mailto:t-1@example.com"
                    "ATTENDEE;EMAIL=me@example.com:mailto:t-1@example.com")
                   ("ATTENDEE:mailto:other@example.com"
                    "ATTENDEE:mailto:me@exam\nple.com")))
    (ert-info
     ((concat series " " occurrence))
     (mu4e-autotask-test--with-rsvp
       (mu4e-autotask-test--should-refuse
           "Cannot answer an invitation to several events at once"
         (mu4e-autotask-test--accept-series series occurrence))))))

(ert-deftest mu4e-autotask-test-icalendar-unlisted-in-modified-series ()
  "An invitation to a series is answered if no occurrence may list the user.
That includes an address that the user declined to answer as for the series."
  (pcase-dolist (`(,series ,occurrence)
                 '(("ATTENDEE:mailto:list@example.com"
                    "ATTENDEE;PARTSTAT=TENTATIVE:mailto:list@example.com")
                   ("ATTENDEE:mailto:list@example.com"
                    "ATTENDEE:mailto:list@example.com
ATTENDEE;CN=Carol:mailto:carol@example.com
ATTENDEE;CN=Room 5:https://example.com/room5
ATTENDEE;CN=Room 6:sip:alias@example.com
ATTENDEE;CN=Room 7:mailto:")
                   ("ATTENDEE:mailto:list@example.com"
                    "ATTENDEE;CN=6\" list:mailto:list@example.com")
                   ("ATTENDEE:mailto:alias@example.com"
                    "ATTENDEE:mailto:alias@example.com")))
    (ert-info
     ((concat series " " occurrence))
     (mu4e-autotask-test--with-rsvp
       (mu4e-autotask-test--accept-series series occurrence)
       (should
        (member
         '("Test User" . "me@example.com")
         (mu4e-autotask-test--accepted-attendees
          (mu4e-autotask-test--unfolded-reply))))))))

(ert-deftest mu4e-autotask-test-icalendar-misspelled-range ()
  "An event that recurs from an occurrence on by a malformed RANGE is refused."
  (mu4e-autotask-test--with-rsvp
    (mu4e-autotask-test--should-refuse-recording
     (mu4e-autotask-test--transformed-msg
      "^ORGANIZER:.*"
      (concat
       "\\&\nRECURRENCE-ID;RANGE =THISANDFUTURE;VALUE=DATE-TIME:"
       "20260611T150000Z"))
     '(user-error "Cannot record a recurring event with org-gcal"))))

(ert-deftest mu4e-autotask-test-icalendar-reply-without-answer ()
  "An RSVP that would lack the answer or the user's address is refused."
  (dolist
      (lines
       (if (featurep 'icalendar-parser)
           '("ATTENDEE;CN=Me:mailto:me@example.com"
             "ATTENDEE;PARTSTAT=\"NEEDS-ACTION\";CN=Me:mailto:me@example.com"
             "ATTENDEE;PARTSTAT=X-FOO;CN=Me:mailto:me@example.com"
             "ATTENDEE;CN=Me:mailto:me@example.com
ATTENDEE;PARTSTAT=ACCEPTED;CN=Other:mailto:other@example.com")
         '("ATTENDEE;CN=Me;PARTSTAT=NEEDS-ACTION:mailto:me@example.com")))
    (mu4e-autotask-test--should-refuse-to-reply
     "^ATTENDEE.*" lines "Cannot put your answer into the RSVP")))

(ert-deftest mu4e-autotask-test-icalendar-keeps-rewritten-occurrence ()
  "An RSVP is sent if Emacs 31 only prints its occurrence differently."
  (skip-unless (featurep 'icalendar-parser))
  (pcase-dolist (`(,line ,printed)
                 '(("recurrence-id:20260611t150000Z"
                    "RECURRENCE-ID:20260611T150000Z")
                   ("RECURRENCE-ID;X-FOO=\"bar\":20260611T150000Z"
                    "RECURRENCE-ID;X-FOO=bar:20260611T150000Z")))
    (ert-info
     (line)
     (mu4e-autotask-test--with-rsvp
       (mu4e-autotask-test--accept-recording-content
        (mu4e-autotask-test--transformed-msg
         "^ORGANIZER.*" (concat "\\&\n" line)))
       (should mu4e-autotask-test--sent)
       (should
        (member
         printed (split-string (mu4e-autotask-test--unfolded-reply) "\n")))))))

(defun mu4e-autotask-test--unreadable-attendees ()
  "Return lines of an attendee who may be the user without a readable address."
  `("ATTENDEE ;CN=Other:mailto:other@example.com"
    "ATTENDEE;CN=Other:mailto:other@example.com "
    "ATTENDEE;FOO:mailto:other@example.com\nCONTACT;LANGUAGE=en:me@example.com"
    "ATTENDEE;CN=Other:mailto: other@example.com"
    "ATTENDEE;CN=Other:mailto:<other@example.com>"
    "ATTENDEE;CN=Other:mailto:other%2Btag@example.com"
    "ATTENDEE;CN=Other:mailto:other@example.com,me@example.com"
    "ATTENDEE;CN=Other:mailto:other@example.com;me@example.com"
    "ATTENDEE;CN=Other:mailto:other@example.com,mailto:me@example.com"
    "ATTENDEE;CN=Other:mailto:me@example.com,mailto:other@example.com"
    "ATTENDEE;CN=Other:mailto:'me@example.com'"
    "ATTENDEE;CN=Other:mailto:me@example.com(Me)"
    "ATTENDEE;CN=Other:mailto://me@example.com"
    "ATTENDEE;CN=Other:mailto:me"
    "ATTENDEE;CN=Other:mailto:other@example.com:"
    "ATTENDEE;CN=Team:Other:other@example.com"
    "ATTENDEE;CN=Other:other@example.com"
    "ATTENDEE;CN=Me:me@example.com"
    "ATTENDEE;CN=Me:mailto:me@exam\nple.com"
    "ATTENDEE;CN=Me:mail\nto:me@example.com"
    "ATTENDEE;CN=Me:\nmailto:me@example.com"
    "ATTENDEE;EMAIL=me@example.com:mailto:token-1234@example.com"
    "ATTENDEE;EMAIL=\"me@example.com\";CN=Me:urn:uuid:01234567-89ab"
    "ATTENDEE;EMAIL=me@example.com;CN=Me:sip:me@example.com"
    "ATTENDEE;CN=Other:mailto:me@example.com,mailto:tel:5"
    "ATTENDEE;CN=Me:mailto:me@example.com;x=y:mailto:other@example.com"
    "ATTENDEE;CN=Me:mailto:me@example.com;x=y:mailto:invalid:nomail"
    "ATTENDEE;CN=Me:mailto:me@example.com\n ATTENDEE:mailto:other@example.com"
    "ATTENDEE;EMAIL=me@example.com:mailto:"
    "ATTENDEE;EMAIL=\"mailto:me@example.com\":mailto:token-1234@example.com"
    "ATTENDEE;EMAIL=Me <me@example.com>:mailto:token-1234@example.com"
    "ATTENDEE;EMAIL=other@example.com,me@example.com:mailto:t-1@example.com"
    "ATTENDEE;EMAIL=\"me@example.com:mailto:token-1234@example.com"
    "ATTENDEE;EMAIL =me@example.com;CN=Me:mailto:token-1234@example.com"
    "ATTENDEE;EMAIL=o@example.com;EMAIL=me@example.com:mailto:t-1@example.com"
    "ATTENDEE;CN=Other:sip:other@example.com;me@example.com"
    "ATTENDEE;CN=Room 5:https://example.com/room5;me@example.com"
    "ATTENDEE;CN=Team:SIP:Other:mailto:me@example.com"
    "ATTENDEE;CN=Me:http://me@example.com"
    "ATTENDEE;CN=Me:smtp:/me@example.com"
    "ATTENDEE;CN=Me:mailto:mailto://me@example.com"
    "ATTENDEE;CN=Team:Other:mailto:other@example.com"
    ,@(unless (featurep 'icalendar-parser)
        '("attendee;CN=Other:mailto:other@example.com"))))

(ert-deftest mu4e-autotask-test-icalendar-unreadable-attendee ()
  "An unreadable attendee may be the user, unless From is listed readably."
  (dolist (lines (mu4e-autotask-test--unreadable-attendees))
    (mu4e-autotask-test--should-refuse-to-reply
     "^ATTENDEE.*" lines "Cannot read whether the invitation lists you")
    (ert-info
     (lines)
     (mu4e-autotask-test--with-rsvp
       (mu4e-autotask-test--accept-recording-content
        (mu4e-autotask-test--transformed-msg
         "^ATTENDEE.*" (concat "\\&\n" lines)))
       (should mu4e-autotask-test--sent)
       (should
        (equal
         (mu4e-autotask-test--accepted-attendees
          (mu4e-autotask-test--unfolded-reply))
         '(("Me" . "me@example.com"))))))))

(defun mu4e-autotask-test--accept-listed-as-jo (lines agree)
  "Accept an invitation listing jo@example.com, an address of the user's.
LINES are its other attendees.  AGREE answers whether to send From that
address."
  (let ((message-alternative-emails "\\`jo@example\\.com\\'"))
    (mu4e-autotask-test--dispatch-rsvp
     (mu4e-autotask-test--transformed-msg
      "^ATTENDEE.*"
      (concat
       "ATTENDEE;PARTSTAT=NEEDS-ACTION;CN=Jo:mailto:jo@example.com\n" lines))
     #'mu4e-autotask-test--choose-accept
     #'mu4e-autotask-test--send-recording-content
     (lambda (prompt)
       (or (not (string-prefix-p mu4e-autotask-test--from-question prompt))
           agree)))))

(ert-deftest mu4e-autotask-test-icalendar-unreadable-attendee-other-listed ()
  "Declining to answer as a listed address does not hide an unreadable one.
Agreeing answers as the listed address."
  (dolist (lines (mu4e-autotask-test--unreadable-attendees))
    (ert-info
     (lines)
     (mu4e-autotask-test--with-rsvp
       (mu4e-autotask-test--should-refuse
           "Cannot read whether the invitation lists you"
         (mu4e-autotask-test--accept-listed-as-jo lines nil)))
     (mu4e-autotask-test--with-rsvp
       (mu4e-autotask-test--accept-listed-as-jo lines t)
       (should
        (equal
         (mu4e-autotask-test--accepted-attendees
          (mu4e-autotask-test--unfolded-reply))
         '(("Jo" . "jo@example.com"))))))))

(ert-deftest mu4e-autotask-test-icalendar-unreadable-address-not-offered ()
  "The RSVP does not offer to answer as something else than one address.
A regexp for the user's addresses may match it."
  (dolist (address
           '("<jo@example.com>"
             "jo%2Btag@example.com"
             "list@example.com,jo@example.com"
             "list@example.com;jo@example.com"
             "list@example.com,mailto:jo@example.com"
             "'jo@example.com'"
             "jo@example.com(Jo)"))
    (ert-info
     (address)
     (mu4e-autotask-test--with-rsvp
       (let ((message-alternative-emails "jo.*@example\\.com"))
         (mu4e-autotask-test--should-refuse
             "Cannot read whether the invitation lists you"
           (mu4e-autotask-test--accept-recording-content
            (mu4e-autotask-test--transformed-msg
             "^ATTENDEE.*" (concat "ATTENDEE;CN=Jo:mailto:" address)))))))))

(ert-deftest mu4e-autotask-test-icalendar-unlisted-with-nameless-attendee ()
  "An attendee without an email address, or an alarm's, is not the user.
The RSVP does not offer to answer as such an address either."
  (dolist
      (lines
       '("ATTENDEE:"
         "ATTENDEE;CN=Room 5:mailto:"
         "ATTENDEE;CN=Room 5:invalid:nomail"
         "ATTENDEE;CN=Room 5:mailto:invalid:nomail"
         "ATTENDEE;CN=Room 5:sip:jo@example.com"
         "ATTENDEE;CN=Room 5:https://example.com/rooms/room5@example.com"
         "ATTENDEE;CN=Room 5:https://example.com:8443/room5"
         "ATTENDEE;EMAIL=room5@example.com:mailto:token-1234@example.com"
         "ATTENDEE;EMAIL=\"room5@example.com\":mailto:token-1234@example.com"
         "ATTENDEE;CN=Room 5:urn:uuid:01234567-89ab-cdef-0123-456789abcdef"
         "BEGIN:VALARM
ACTION:EMAIL
ATTENDEE:mailto:other@example.com
DESCRIPTION:Reminder
SUMMARY:Reminder
TRIGGER:-PT15M
END:VALARM"))
    (ert-info
     (lines)
     (mu4e-autotask-test--with-rsvp
       (let ((message-alternative-emails "jo.*@example\\.com"))
         (mu4e-autotask-test--accept-recording-content
          (mu4e-autotask-test--transformed-msg
           "^ATTENDEE.*\n\\(UID.*\\)"
           (concat "ATTENDEE;CN=List:mailto:list@example.com\n\\1\n" lines))))
       (should
        (equal
         (mu4e-autotask-test--accepted-attendees
          (mu4e-autotask-test--unfolded-reply))
         '(("Test User" . "me@example.com"))))))))

(ert-deftest mu4e-autotask-test-icalendar-declined-alias-with-email ()
  "An EMAIL parameter that repeats the address does not make it unreadable."
  (mu4e-autotask-test--with-rsvp
    (mu4e-autotask-test--accept-listed-as-jo
     "ATTENDEE;EMAIL=jo@example.com:mailto:jo@example.com" nil)
    (should
     (equal
      (mu4e-autotask-test--accepted-attendees
       (mu4e-autotask-test--unfolded-reply))
      '(("Test User" . "me@example.com"))))))

(ert-deftest mu4e-autotask-test-icalendar-ast-p-at-compile-time ()
  "Emacs 31 has all functions of its parser once this package is loaded.
Otherwise the package would read invitations with the older parser there."
  (skip-unless (featurep 'icalendar-parser))
  (should (eq (macroexpand '(mu4e-autotask--icalendar-ast-p)) t)))

(ert-deftest mu4e-autotask-test-icalendar-many-attendees-promptly ()
  "Finding the user among many attendees takes linear time."
  (dolist (own '("" "ATTENDEE;CN=Me:mailto:me@example.com\n"))
    (ert-info
     (own)
     (mu4e-autotask-test--with-rsvp
       (let ((msg
              (mu4e-autotask-test--transformed-msg
               "^ATTENDEE.*\n"
               (concat
                (mapconcat
                 (lambda (n) (format "ATTENDEE:mailto:a%d@example.com\n" n))
                 (number-sequence 1 4000))
                own))))
         (mu4e-autotask--with-mime-handle
          (handle msg "text/calendar")
          (with-temp-buffer
            (insert "From: Me <me@example.com>\n" mail-header-separator "\n")
            (mu4e-autotask-test--promptly
              (should
               (equal
                (mu4e-autotask--icalendar-reply-from handle)
                '("me@example.com" . "Me")))))))))))

(ert-deftest mu4e-autotask-test-icalendar-no-organizer-uses-reply-to ()
  "Without an ORGANIZER property, the RSVP goes to the message's Reply-To."
  (mu4e-autotask-test--with-rsvp
    (let ((msg (mu4e-autotask-test--no-organizer-msg "replyto@example.com")))
      (mu4e-autotask-test--accept-recording-content msg)
      (should mu4e-autotask-test--sent)
      (should (equal mu4e-autotask-test--draft-to "replyto@example.com")))))

(ert-deftest mu4e-autotask-test-icalendar-no-organizer-uses-from ()
  "Without ORGANIZER and Reply-To, the RSVP goes to the message's From."
  (mu4e-autotask-test--with-rsvp
    (let ((msg (mu4e-autotask-test--no-organizer-msg)))
      (mu4e-autotask-test--accept-recording-content msg)
      (should mu4e-autotask-test--sent)
      (should (equal mu4e-autotask-test--draft-to "sender@example.com")))))

(ert-deftest mu4e-autotask-test-icalendar-organizer-all-absent-errors ()
  "Organizer resolution errors when ORGANIZER, Reply-To, and From are absent.
`mu4e-autotask-dispatch' asserts a string sender from `:from' before the RSVP
path runs, and the organizer falls back to that same `:from', so this guard is
unreachable through dispatch; exercise `mu4e-autotask--icalendar-organizer'
directly."
  (mu4e-autotask-test--with-rsvp
    (let* ((file (mu4e-autotask-test--write-invite "REQUEST" nil t))
           (msg
            `(:path ,file :from nil :subject "Meeting" :flags (seen calendar))))
      (mu4e-autotask--with-mime-handle
       (handle msg "text/calendar")
       (let ((event
              (gnus-icalendar-event-from-handle
               handle (mu4e-personal-addresses 'no-regexp))))
         (should
          (equal
           (should-error
            (mu4e-autotask--icalendar-organizer msg event handle)
            :type 'user-error)
           '(user-error "Cannot find the meeting organizer"))))))))

(ert-deftest mu4e-autotask-test-icalendar-second-rsvp-keeps-pending-reply ()
  "A second RSVP must not clobber a pending draft's calendar payload.
mml resolves buffer-attached parts at send time, so each RSVP needs its own
reply buffer: with a shared buffer, a draft surviving past the flow (a
failed or quit send) would mail the next invitation's reply instead."
  (mu4e-autotask-test--with-rsvp
    (let ((msg-a (mu4e-autotask-test--request-msg)))
      ;; The send stand-in does nothing: draft A stays pending.
      (mu4e-autotask-test--dispatch-rsvp
       msg-a #'mu4e-autotask-test--choose-accept #'ignore)
      ;; Only one reply buffer exists after the first dispatch (the
      ;; `#'ignore' send left draft A pending); grab it directly rather
      ;; than parsing the draft's mml attachment markup.
      (let ((reply-buffer-a (mu4e-autotask-test--reply-buffer))
            (msg-b
             (mu4e-autotask-test--invite-msg
              (mu4e-autotask-test--write-transformed-request
               "UID:test-uid-1" "UID:test-uid-2"))))
        (mu4e-autotask-test--dispatch-rsvp
         msg-b #'mu4e-autotask-test--choose-accept #'ignore)
        (with-current-buffer reply-buffer-a
          (should (string-match-p "UID:test-uid-1" (buffer-string))))))))

(defvar mu4e-compose-reply-include-mime-types)

(ert-deftest mu4e-autotask-test-icalendar-reply-copies-no-parts ()
  "The RSVP copies no part of the invitation into the reply.
mu4e's reply copies the parts whose types
`mu4e-compose-reply-include-mime-types' lists."
  (mu4e-autotask-test--with-rsvp
    (let ((mu4e-compose-reply-include-mime-types '("text/x-patch"))
          (included 'unset))
      (cl-letf (((symbol-function 'mu4e-compose-reply-to)
                 (lambda (to)
                   (setq included mu4e-compose-reply-include-mime-types)
                   (mu4e-autotask-test--reply-to to))))
        (mu4e-autotask-test--dispatch-rsvp
         (mu4e-autotask-test--request-msg)
         #'mu4e-autotask-test--choose-accept
         #'ignore))
      (should (null included)))))

(defun mu4e-autotask-test--reply-to-finished (to)
  "Stand-in for `mu4e-compose-reply-to' that finishes the draft as mu4e does.
Create the draft to TO as `mu4e-autotask-test--reply-to' does, then finish
it as `mu4e-autotask-test--finish-draft' does."
  (mu4e-autotask-test--reply-to to)
  (mu4e-autotask-test--finish-draft))

(ert-deftest mu4e-autotask-test-icalendar-reply-signed-whole ()
  "Under a signing crypto policy, the reply's parts follow the <#secure> tag.
mu4e puts the tag at the top of the reply's body, and mml signs only what
follows it, so the reply's alternative is the signed part's only child."
  (mu4e-autotask-test--with-rsvp
    (let ((mu4e-autotask-test--draft-secure #'mml-secure-message-sign)
          (mu4e-compose-mode-hook nil))
      (cl-letf (((symbol-function 'mu4e-compose-reply-to)
                 #'mu4e-autotask-test--reply-to-finished))
        (mu4e-autotask-test--dispatch-rsvp
         (mu4e-autotask-test--request-msg)
         #'mu4e-autotask-test--choose-accept
         #'mu4e-autotask-test--send-recording-mml)))
    (mu4e-autotask-test--should-secure-all mu4e-autotask-test--sent 'sign)
    (let ((children
           (seq-filter
            #'mu4e-autotask-test--mml-child-p (cdar mu4e-autotask-test--sent))))
      (should (equal (mapcar #'car children) '(multipart)))
      (should (equal (cdr (assq 'type (cdar children))) "alternative")))))

(defun mu4e-autotask-test--send-recording-mime ()
  "Stand-in for `message-send-and-exit': record the draft encoded as MIME."
  (mml-to-mime)
  (setq mu4e-autotask-test--sent (buffer-string)))

(ert-deftest mu4e-autotask-test-icalendar-reply-attached-in-utf-8 ()
  "The reply part is sent in UTF-8 with a single charset parameter.
This holds even when mm prefers another charset for the reply's text."
  (mu4e-autotask-test--with-rsvp
    (let ((mm-coding-system-priorities '(iso-2022-jp utf-8)))
      (mu4e-autotask-test--dispatch-rsvp
       (mu4e-autotask-test--transformed-msg "SUMMARY:Team meeting" "SUMMARY:会議")
       #'mu4e-autotask-test--choose-accept
       #'mu4e-autotask-test--send-recording-mime))
    (let ((case-fold-search nil))
      (should
       (string-match-p
        "^Content-Type: text/calendar; method=REPLY; charset=utf-8$"
        mu4e-autotask-test--sent)))
    (with-temp-buffer
      (insert mu4e-autotask-test--sent)
      (goto-char (point-min))
      (search-forward (concat "\n" mail-header-separator "\n"))
      (replace-match "\n\n")
      (let ((handle (mm-dissect-buffer t t)))
        (unwind-protect
            (let ((calendar (nth 2 handle)))
              (should (equal (mm-handle-media-type calendar) "text/calendar"))
              (should
               (string-search
                "会議" (decode-coding-string (mm-get-part calendar) 'utf-8))))
          (mm-destroy-parts handle))))))

(ert-deftest mu4e-autotask-test-icalendar-no-stray-mime-buffers ()
  "The RSVP flow destroys all MIME part buffers it dissected."
  (mu4e-autotask-test--with-rsvp
    (let ((msg (mu4e-autotask-test--request-msg))
          (buffers-before (buffer-list)))
      (mu4e-autotask-test--dispatch-rsvp
       msg #'mu4e-autotask-test--choose-accept #'ignore)
      (should-not (mu4e-autotask-test--new-mm-buffers buffers-before)))))

;;; Email template

(ert-deftest mu4e-autotask-test-email-template-accessors ()
  "The template constructor and accessors round-trip the slot values."
  (let ((tmpl
         (make-mu4e-autotask-email-template
          :context "ctx"
          :to "a@b"
          :subject "Subj"
          :body "Body")))
    (should (equal (mu4e-autotask-email-template-context tmpl) "ctx"))
    (should (equal (mu4e-autotask-email-template-to tmpl) "a@b"))
    (should (equal (mu4e-autotask-email-template-subject tmpl) "Subj"))
    (should (equal (mu4e-autotask-email-template-body tmpl) "Body"))))

(ert-deftest mu4e-autotask-test-email-template-string-slots-default-empty ()
  "Omitted string slots default to an empty string, matching `:type string'."
  (let ((tmpl (make-mu4e-autotask-email-template)))
    (should (equal (mu4e-autotask-email-template-context tmpl) ""))
    (should (equal (mu4e-autotask-email-template-to tmpl) ""))
    (should (equal (mu4e-autotask-email-template-subject tmpl) ""))
    (should (equal (mu4e-autotask-email-template-body tmpl) ""))))

;;; Reading the message

(ert-deftest mu4e-autotask-test-raw-message ()
  "`mu4e-autotask-raw-message' returns the file at the message :path."
  (mu4e-autotask-test--with-message-file (file "Raw message body")
    (should
     (equal (mu4e-autotask-raw-message `(:path ,file)) "Raw message body"))))

(ert-deftest mu4e-autotask-test-raw-message-preserves-bytes ()
  "`mu4e-autotask-raw-message' returns file bytes verbatim.
CRLF line endings and 8-bit bytes are preserved, unlike a decoding read which
would strip CR and reinterpret high bytes."
  (let ((bytes (unibyte-string ?F ?r ?o ?m 13 10 13 10 ?x 255 13 10)))
    (mu4e-autotask-test--with-message-file (file bytes)
      (should (equal (mu4e-autotask-raw-message `(:path ,file)) bytes)))))

(ert-deftest mu4e-autotask-test-msg-content ()
  "Content accessors return the body of the matching MIME part."
  (mu4e-autotask-test--with-cleanup
    (mu4e-autotask-test--with-mime-parts (list
                                          (mu4e-autotask-test--part
                                           "plain text")
                                          (mu4e-autotask-test--part
                                           "<p>html</p>"
                                           "text/html"))
      (should (equal (mu4e-autotask-text-content) "plain text"))
      (should (equal (mu4e-autotask-html-content) "<p>html</p>"))
      (should (equal (mu4e-autotask-msg-content "text/plain") "plain text")))))

(ert-deftest mu4e-autotask-test-msg-content-returns-bytes ()
  "Content accessors undo the transfer encoding but not the declared charset."
  (mu4e-autotask-test--with-cleanup
    (mu4e-autotask-test--with-mime-parts (list
                                          (mu4e-autotask-test--part
                                           "Apmok=C4=97ti"
                                           nil 'quoted-printable "utf-8"))
      (let ((body (mu4e-autotask-text-content)))
        (should (equal body (encode-coding-string "Apmokėti" 'utf-8)))
        (should-not (multibyte-string-p body))))))

(ert-deftest mu4e-autotask-test-msg-content-missing-errors ()
  "Content accessors signal a `user-error' when the MIME type is absent."
  (mu4e-autotask-test--with-cleanup
    (mu4e-autotask-test--with-mime-parts (list
                                          (mu4e-autotask-test--part
                                           "plain text"))
      (should
       (equal
        (should-error (mu4e-autotask-html-content))
        '(user-error "No text/html part in this message")))
      (should
       (equal
        (should-error (mu4e-autotask-msg-content "text/calendar"))
        '(user-error "No text/calendar part in this message"))))
    (mu4e-autotask-test--with-mime-parts (list
                                          (mu4e-autotask-test--part
                                           "<p>html</p>"
                                           "text/html"))
      (should
       (equal
        (should-error (mu4e-autotask-text-content))
        '(user-error "No text/plain part in this message"))))))

(defmacro mu4e-autotask-test--with-message-file-at-point (contents &rest body)
  "Run BODY with the message at point stored in a file holding CONTENTS.
The view lists no part for that message, so content accessors read the file."
  (declare (indent 1) (debug (form body)))
  (let ((file (make-symbol "file")))
    `(mu4e-autotask-test--with-message-file (,file ,contents)
       ;; mu4e 1.12.6 inlines `mu4e-message-at-point', bypassing stubs.
       (with-temp-buffer
         (setq major-mode 'mu4e-headers-mode)
         (insert (propertize "Subject" 'msg (list :path ,file)))
         (goto-char (point-min))
         (mu4e-autotask-test--with-mime-parts nil
           ,@body)))))

(ert-deftest mu4e-autotask-test-msg-content-single-part ()
  "Content accessors read a message the view lists no part for from its file.
mu4e lists no part for a single-part text/plain message without a `format'
parameter."
  (mu4e-autotask-test--with-message-file-at-point
      (concat
       "Content-Type: text/plain; charset=utf-8\n"
       "Content-Transfer-Encoding: base64\n\n"
       (base64-encode-string "plain text")
       "\n")
    (should (equal (mu4e-autotask-text-content) "plain text"))
    (should-error (mu4e-autotask-html-content) :type 'user-error)))

(defun mu4e-autotask-test--crlf-file-text-content (message)
  "Return `mu4e-autotask-text-content' of MESSAGE stored with CRLF endings.
MESSAGE is the ASCII text of a message file with LF endings.  The view lists no
part for it, so the accessor reads the file."
  (let ((contents (string-replace "\n" "\r\n" message)))
    (mu4e-autotask-test--with-message-file-at-point contents
      (mu4e-autotask-text-content))))

(ert-deftest mu4e-autotask-test-msg-content-crlf-single-part ()
  "Content accessors read a single-part message stored with CRLF endings."
  (should
   (equal
    (mu4e-autotask-test--crlf-file-text-content
     (concat
      "Content-Type: text/plain; charset=us-ascii\n" "\n" "plain text\n"))
    "plain text\n")))

(ert-deftest mu4e-autotask-test-msg-content-crlf-multipart ()
  "Content accessors read a multipart message stored with CRLF endings."
  (should
   (equal
    (mu4e-autotask-test--crlf-file-text-content
     (concat
      "MIME-Version: 1.0\n"
      "Content-Type: multipart/alternative; boundary=\"b\"\n"
      "\n"
      "--b\n"
      "Content-Type: text/plain; charset=us-ascii\n"
      "\n"
      "plain text\n"
      "--b\n"
      "Content-Type: text/html; charset=us-ascii\n"
      "\n"
      "<p>html</p>\n"
      "--b--\n"))
    "plain text")))

(ert-deftest mu4e-autotask-test-msg-content-cr-removal ()
  "Content accessors delete trailing CRs and turn other CRs into newlines."
  (mu4e-autotask-test--with-message-file-at-point
      (concat
       "Content-Type: text/plain; charset=us-ascii\n" "\n" "plain\rtext\r\r\n")
    (should (equal (mu4e-autotask-text-content) "plain\ntext\n"))))

(ert-deftest mu4e-autotask-test-msg-content-unsupported-encoding ()
  "Content accessors refuse a part in a transfer encoding RFC 2045 lacks."
  (dolist (encoding '("x-uuencode" "nil" "NIL"))
    (mu4e-autotask-test--with-message-file-at-point
        (concat
         "Content-Type: text/plain; charset=us-ascii\n"
         "Content-Transfer-Encoding: "
         encoding
         "\n"
         "\n"
         "begin 644 marker\n"
         "/96YV/7!R;V1U8W1I;VX*\n"
         "`\n"
         "end\n")
      (should
       (equal
        (should-error (mu4e-autotask-text-content))
        (list
         'user-error
         (concat "Unsupported Content-Transfer-Encoding: " encoding)))))))

(ert-deftest mu4e-autotask-test-msg-content-encoding-letter-case ()
  "Content accessors accept each RFC 2045 transfer encoding in any letter case."
  (pcase-dolist (`(,encoding ,body)
                 `(("7BIT" "plain text")
                   ("8Bit" "plain text")
                   ("Binary" "plain text")
                   ("Quoted-Printable" "plain=20text")
                   ("Base64" ,(base64-encode-string "plain text"))))
    (mu4e-autotask-test--with-message-file-at-point
        (concat
         "Content-Type: text/plain; charset=us-ascii\n"
         "Content-Transfer-Encoding: "
         encoding
         "\n"
         "\n"
         body)
      (should (equal (mu4e-autotask-text-content) "plain text")))))

(ert-deftest mu4e-autotask-test-msg-content-smime ()
  "Content accessors refuse a message with an application/pkcs7-mime part."
  (pcase-dolist (`(,content-type ,media-type)
                 '(("application/pkcs7-mime; smime-type=signed-data"
                    "application/pkcs7-mime")
                   ("Application/X-PKCS7-MIME; smime-type=signed-data"
                    "application/x-pkcs7-mime")))
    (mu4e-autotask-test--with-message-file-at-point
        (concat
         "Content-Type: "
         content-type
         "\n"
         "Content-Transfer-Encoding: base64\n"
         "\n"
         "AAAA\n")
      (should
       (equal
        (should-error (mu4e-autotask-text-content))
        (list 'user-error (concat "Unsupported Content-Type: " media-type)))))))

(defun mu4e-autotask-test--mixed-message (second-part)
  "Return a multipart/mixed message of a text/plain part and SECOND-PART.
SECOND-PART is the text of the second part, its header included."
  (concat
   "MIME-Version: 1.0\n"
   "Content-Type: multipart/mixed; boundary=\"b\"\n"
   "\n"
   "--b\n"
   "Content-Type: text/plain; charset=us-ascii\n"
   "\n"
   "plain text\n"
   "--b\n"
   second-part
   "--b--\n"))

(ert-deftest mu4e-autotask-test-msg-content-nested-unsupported-part ()
  "Content accessors refuse a message whose nested part is unsupported."
  (pcase-dolist
      (`(,second-part ,error-message)
       `((,(concat
            "Content-Type: application/pkcs7-mime; smime-type=signed-data\n"
            "Content-Transfer-Encoding: base64\n"
            "\n"
            "AAAA\n")
          "Unsupported Content-Type: application/pkcs7-mime")
         (,(concat
            "Content-Type: application/octet-stream\n"
            "Content-Transfer-Encoding: x-uuencode\n"
            "\n"
            "begin 644 x\n"
            "`\n"
            "end\n")
          "Unsupported Content-Transfer-Encoding: x-uuencode")))
    (mu4e-autotask-test--with-message-file-at-point
        (mu4e-autotask-test--mixed-message second-part)
      (should
       (equal
        (should-error (mu4e-autotask-text-content))
        (list 'user-error error-message))))))

(ert-deftest mu4e-autotask-test-msg-content-view-encoding ()
  "Content accessors refuse a view part in a transfer encoding RFC 2045 lacks."
  (mu4e-autotask-test--with-cleanup
    (mu4e-autotask-test--with-mime-parts
        (list
         (mu4e-autotask-test--part "plain text")
         (mu4e-autotask-test--unsupported-encoding-part))
      (should
       (equal
        (should-error (mu4e-autotask-text-content))
        mu4e-autotask-test--unsupported-encoding-error)))))

(ert-deftest mu4e-autotask-test-msg-content-smime-type-parameter ()
  "Content accessors refuse an application/octet-stream part with `smime-type'."
  (mu4e-autotask-test--with-message-file-at-point
      (mu4e-autotask-test--mixed-message
       (concat
        "Content-Type: application/octet-stream; smime-type=signed-data\n"
        "Content-Disposition: attachment; filename=x.p7m\n"
        "Content-Transfer-Encoding: base64\n"
        "\n"
        "AAAA\n"))
    (should
     (equal
      (should-error (mu4e-autotask-text-content))
      '(user-error "Unsupported S/MIME part")))))

(ert-deftest mu4e-autotask-test-msg-content-p7m-attachment ()
  "Content accessors read a message with a .p7m attachment lacking `smime-type'.
This holds also where file names ending in .p7m are typed as S/MIME."
  (let ((mailcap-mime-extensions '((".p7m" . "application/pkcs7-mime")))
        (mailcap-mimetypes-parsed-p t))
    (mu4e-autotask-test--with-message-file-at-point
        (mu4e-autotask-test--mixed-message
         (concat
          "Content-Type: application/octet-stream\n"
          "Content-Disposition: attachment; filename=invoice.xml.p7m\n"
          "Content-Transfer-Encoding: base64\n"
          "\n"
          "AAAA\n"))
      (should (equal (mu4e-autotask-text-content) "plain text")))))

(ert-deftest mu4e-autotask-test-msg-content-smime-clear-signed ()
  "Content accessors read a clear-signed S/MIME message."
  (mu4e-autotask-test--with-message-file-at-point
      (concat
       "MIME-Version: 1.0\n"
       "Content-Type: multipart/signed; boundary=\"b\";\n"
       " protocol=\"application/pkcs7-signature\"\n"
       "\n"
       "--b\n"
       "Content-Type: text/plain; charset=us-ascii\n"
       "\n"
       "plain text\n"
       "--b\n"
       "Content-Type: application/pkcs7-signature; name=smime.p7s;\n"
       " smime-type=signed-data\n"
       "Content-Transfer-Encoding: base64\n"
       "\n"
       "AAAA\n"
       "--b--\n")
    (should (equal (mu4e-autotask-text-content) "plain text"))))

(ert-deftest mu4e-autotask-test-msg-content-quoted-header ()
  "Content accessors refuse an unsupported header line outside a part header.
A line in a body or in an attached message counts too."
  (pcase-dolist
      (`(,contents ,error-message)
       `((,(concat
            "Content-Type: text/plain; charset=us-ascii\n"
            "\n"
            "Content-Transfer-Encoding: x-uuencode\n")
          "Unsupported Content-Transfer-Encoding: x-uuencode")
         (,(mu4e-autotask-test--mixed-message
            (concat
             "Content-Type: message/rfc822\n"
             "\n"
             "Content-Type: application/pkcs7-mime; smime-type=signed-data\n"
             "Content-Transfer-Encoding: base64\n"
             "\n"
             "AAAA\n"))
          "Unsupported Content-Type: application/pkcs7-mime")))
    (mu4e-autotask-test--with-message-file-at-point contents
      (should
       (equal
        (should-error (mu4e-autotask-text-content))
        (list 'user-error error-message))))))

(defconst mu4e-autotask-test--pgp-encrypted-message
  (concat
   "MIME-Version: 1.0\n"
   "Content-Type: multipart/encrypted; boundary=\"b\";\n"
   " protocol=\"application/pgp-encrypted\"\n"
   "\n"
   "--b\n"
   "Content-Type: application/pgp-encrypted\n"
   "\n"
   "Version: 1\n"
   "--b\n"
   "Content-Type: application/octet-stream\n"
   "\n"
   "-----BEGIN PGP MESSAGE-----\n"
   "-----END PGP MESSAGE-----\n"
   "--b--\n")
  "A PGP/MIME encrypted message.")

(defconst mu4e-autotask-test--pgp-signed-message
  (concat
   "MIME-Version: 1.0\n"
   "Content-Type: multipart/signed; boundary=\"b\";\n"
   " protocol=\"application/pgp-signature\"\n"
   "\n"
   "--b\n"
   "Content-Type: text/plain; charset=us-ascii\n"
   "\n"
   "Deployed.\n"
   "--b\n"
   "Content-Type: application/pgp-signature\n"
   "\n"
   "-----BEGIN PGP SIGNATURE-----\n"
   "-----END PGP SIGNATURE-----\n"
   "--b--\n")
  "A PGP/MIME signed message whose text/plain part says Deployed.")

(ert-deftest mu4e-autotask-test-msg-content-pgp-no-prompt ()
  "Content accessors neither decrypt nor verify a PGP/MIME message file."
  (let ((mm-decrypt-option nil)
        (mm-verify-option nil))
    (cl-letf (((symbol-function 'y-or-n-p)
               #'mu4e-autotask-test--unexpected-prompt))
      (mu4e-autotask-test--with-message-file-at-point
          mu4e-autotask-test--pgp-encrypted-message
        (should
         (equal
          (should-error (mu4e-autotask-text-content))
          '(user-error "No text/plain part in this message"))))
      (mu4e-autotask-test--with-message-file-at-point
          mu4e-autotask-test--pgp-signed-message
        (should (equal (mu4e-autotask-text-content) "Deployed."))))))

(ert-deftest mu4e-autotask-test-msg-content-archive-not-unpacked ()
  "Content accessors run no external decoder on an archive part."
  (let ((original-executable-find (symbol-function 'executable-find)))
    (cl-letf (((symbol-function 'executable-find)
               (lambda (command &rest args)
                 (if (equal command "tnef")
                     "/usr/bin/tnef"
                   (apply original-executable-find command args))))
              ((symbol-function 'call-process-region)
               (lambda (&rest _) (ert-fail "An archive decoder ran"))))
      (mu4e-autotask-test--with-message-file-at-point
          (mu4e-autotask-test--mixed-message
           (concat
            "Content-Type: application/ms-tnef\n"
            "Content-Disposition: attachment; filename=winmail.dat\n"
            "Content-Transfer-Encoding: base64\n"
            "\n"
            "AAAA\n"))
        (should (equal (mu4e-autotask-text-content) "plain text"))))))

(ert-deftest mu4e-autotask-test-browse-html-url-matching ()
  "Open the link in the HTML part rather than one in the plain-text part."
  (mu4e-autotask-test--with-cleanup
    (should
     (equal
      (mu4e-autotask-test--browse-html
       (list
        (mu4e-autotask-test--part "href=\"https://billing.example/plain\"")
        (mu4e-autotask-test--part
         "<a href=\"https://billing.example/html\">Pay</a>"
         "text/html"))
       "href=\"\\([^\"]+\\)\"")
      (mu4e-autotask-test--opened "https://billing.example/html")))))

(ert-deftest mu4e-autotask-test-browse-html-url-matching-encoding ()
  "Refuse a message with a part in an unsupported encoding.
No URL is opened or reported."
  (mu4e-autotask-test--with-cleanup
    (mu4e-autotask-test--with-mime-parts
        (list
         (mu4e-autotask-test--part
          "<a href=\"https://billing.example/html\">Pay</a>"
          "text/html")
         (mu4e-autotask-test--unsupported-encoding-part))
      (mu4e-autotask-test--with-browse-report
        (should
         (equal
          (should-error
           (mu4e-autotask-browse-html-url-matching "href=\"\\([^\"]+\\)\""))
          mu4e-autotask-test--unsupported-encoding-error))
        (should (eq mu4e-autotask-test--browsed 'unset))
        (should-not reported)))))

(ert-deftest mu4e-autotask-test-browse-html-url-matching-group ()
  "Browse the capture GROUP that is given."
  (mu4e-autotask-test--with-cleanup
    (should
     (equal
      (mu4e-autotask-test--browse-html
       (list
        (mu4e-autotask-test--part
         "<a href=\"https://billing.example/pay\">Pay</a>"
         "text/html"))
       "\\(href\\)=\"\\([^\"]+\\)\"" nil 2)
      (mu4e-autotask-test--opened "https://billing.example/pay")))))

(ert-deftest mu4e-autotask-test-browse-html-url-matching-undoes-soft-breaks ()
  "Undo the quoted-printable soft line breaks of the HTML part."
  (mu4e-autotask-test--with-cleanup
    (should
     (equal
      (mu4e-autotask-test--browse-html
       (list
        (mu4e-autotask-test--part
         "<a href=3D\"https://billing.example/in=\nvoice?id=3D7\">Pay</a>"
         "text/html" 'quoted-printable))
       "href=\"\\([^\"]+\\)\"")
      (mu4e-autotask-test--opened "https://billing.example/invoice?id=7")))))

(ert-deftest mu4e-autotask-test-browse-html-url-matching-keeps-literal-equals ()
  "Keep a decoded `=' that precedes a hard line break in the captured URL.
The HTML body is already transfer-decoded, so it has no quoted-printable soft
line breaks left to undo."
  (mu4e-autotask-test--with-cleanup
    (should
     (equal
      (mu4e-autotask-test--browse-html
       (list
        (mu4e-autotask-test--part
         "<a href=3D\"https://billing.example/pay?a=3D\nb\">Pay</a>"
         "text/html" 'quoted-printable))
       "href=\"\\([^\"]+\\)\"")
      (mu4e-autotask-test--opened "https://billing.example/pay?a=b")))))

(ert-deftest mu4e-autotask-test-browse-html-url-matching-decodes-charset ()
  "Match a non-ASCII REGEXP against the body decoded from its declared charset."
  (mu4e-autotask-test--with-cleanup
    (should
     (equal
      (mu4e-autotask-test--browse-pay-link
       (concat
        "<a href=3D\"https://billing.example/help\">Pagalba</a>\n"
        "<a href=3D\"https://billing.example/pay\">Apmok=EBti</a>")
       "iso-8859-13")
      (mu4e-autotask-test--opened "https://billing.example/pay")))))

(ert-deftest mu4e-autotask-test-browse-html-url-matching-utf-8-fallback ()
  "Decode as UTF-8 an HTML body whose charset is absent, us-ascii or unknown.
A conflicting charset declared inside the HTML is ignored."
  (dolist (charset '(nil "us-ascii" "US_ASCII" "x-no-such-charset"))
    (mu4e-autotask-test--with-cleanup
      ;; CHARSET leads both sides so a failure shows which case it was.
      (should
       (equal
        (cons
         charset
         (mu4e-autotask-test--browse-pay-link
          (concat
           "<meta http-equiv=3D\"Content-Type\" content=3D\"text/html; "
           "charset=3Diso-8859-13\">\n"
           "<a href=3D\"https://billing.example/pay\">Apmok=C4=97ti</a>")
          charset))
        (cons
         charset
         (mu4e-autotask-test--opened "https://billing.example/pay")))))))

(ert-deftest mu4e-autotask-test-browse-html-url-matching-decodes-char-refs ()
  "Decode character references in the captured href of the HTML body."
  (mu4e-autotask-test--with-cleanup
    (should
     (equal
      (mu4e-autotask-test--browse-html
       (list
        (mu4e-autotask-test--part
         (concat
          "<a href=3D\"https://billing.example/pay?id&#x3D;7&amp;t&#61;"
          "pdf\">Pay</a>")
         "text/html" 'quoted-printable))
       "href=\"\\([^\"]+\\)\"")
      (mu4e-autotask-test--opened "https://billing.example/pay?id=7&t=pdf")))))

(ert-deftest mu4e-autotask-test-browse-html-url-matching-charset-override ()
  "Decode the HTML body's charset through `mm-charset-override-alist'."
  (let ((mm-charset-override-alist '((iso-8859-1 . windows-1252))))
    (mu4e-autotask-test--with-cleanup
      (should
       (equal
        (mu4e-autotask-test--browse-html
         (list
          (mu4e-autotask-test--part
           "<a href=3D\"https://billing.example/pay\">Pay 5=80</a>"
           "text/html" 'quoted-printable "iso-8859-1"))
         "href=\"\\([^\"]+\\)\">Pay 5€<")
        (mu4e-autotask-test--opened "https://billing.example/pay"))))))

(ert-deftest mu4e-autotask-test-browse-html-url-matching-regexp-sees-char-refs
    ()
  "REGEXP matches the HTML source, character references and all."
  (mu4e-autotask-test--with-cleanup
    (should
     (equal
      (mu4e-autotask-test--browse-html
       (list
        (mu4e-autotask-test--part
         "<a href=3D\"https://billing.example/pay\">Apmok&#279;ti</a>"
         "text/html" 'quoted-printable))
       "href=\"\\([^\"]+\\)\">Apmok&#279;ti<")
      (mu4e-autotask-test--opened "https://billing.example/pay")))))

(ert-deftest mu4e-autotask-test-browse-html-url-matching-saves-match-data ()
  "Leave the caller's match data intact."
  (mu4e-autotask-test--with-cleanup
    (let ((subject "caller data"))
      (string-match "caller \\(data\\)" subject)
      (let ((before (match-data)))
        (mu4e-autotask-test--browse-pay-link
         "<a href=3D\"https://billing.example/pay\">Apmok=C4=97ti</a>"
         "utf-8")
        (should (equal (match-data) before))))))

(ert-deftest mu4e-autotask-test-browse-html-url-matching-no-match ()
  "Return nil and report DESCRIPTION when the HTML body has no match."
  (mu4e-autotask-test--with-cleanup
    (should
     (equal
      (mu4e-autotask-test--browse-html (list
                                        (mu4e-autotask-test--part
                                         "<p>no link</p>"
                                         "text/html"))
                                       "href=\"\\([^\"]+\\)\"" "payment link")
      '(nil unset "Could not find the payment link")))))

(ert-deftest mu4e-autotask-test-browse-html-url-matching-no-html-errors ()
  "Signal a `user-error' and browse nothing when the message lacks text/html."
  (mu4e-autotask-test--with-cleanup
    (mu4e-autotask-test--with-mime-parts
        (list
         (mu4e-autotask-test--part "href=\"https://billing.example/plain\""))
      (mu4e-autotask-test--with-browse-report
        (should-error
         (mu4e-autotask-browse-html-url-matching "href=\"\\([^\"]+\\)\"")
         :type 'user-error)
        (should (eq mu4e-autotask-test--browsed 'unset))
        (should (null reported))))))

(ert-deftest mu4e-autotask-test-browse-url-matching-group-1 ()
  "`mu4e-autotask-browse-url-matching' visits capture group 1 and returns it.
It also reports the visited URL with an \"Opening <url>\" message."
  (mu4e-autotask-test--with-browse-report
    (should
     (equal
      (mu4e-autotask-browse-url-matching
       "href=\\(https://[^>]+\\)>" "x href=https://a.b/p> y")
      "https://a.b/p"))
    (should (equal mu4e-autotask-test--browsed "https://a.b/p"))
    (should (equal reported "Opening https://a.b/p"))))

(ert-deftest mu4e-autotask-test-browse-url-matching-strips-soft-breaks ()
  "`mu4e-autotask-browse-url-matching' strips quoted-printable soft line breaks.
A trailing = before a CRLF or LF is removed from the matched URL, repairing a
fold that REGEXP already spanned because its URL character class (here `[^>]')
admits the newline."
  (let ((mu4e-autotask-test--browsed 'unset))
    (cl-letf (((symbol-function 'browse-url)
               #'mu4e-autotask-test--record-browse))
      (mu4e-autotask-browse-url-matching
       "href=\\(https://[^>]+\\)>" "href=https://c.gle/AA=\r\nBB>")
      (should (equal mu4e-autotask-test--browsed "https://c.gle/AABB")))))

(ert-deftest mu4e-autotask-test-browse-url-matching-strips-url-whitespace ()
  "A raw tab, and tab, CR and LF from references, are removed after decoding."
  (mu4e-autotask-test--should-browse-whole
   "https://x/a&#10;b&#13;c&#9;d&#xA;e\tf" "https://x/abcdef"))

(ert-deftest mu4e-autotask-test-browse-url-matching-trims-padding ()
  "Trim spaces and C0 controls from both ends after decoding references."
  (mu4e-autotask-test--should-browse-whole
   "\0&#1; https://x/a&#32;&#31;" "https://x/a"))

(ert-deftest mu4e-autotask-test-browse-url-matching-space-run-trimmed-promptly
    ()
  "A URL with a long run of spaces inside is trimmed promptly.
The interior run is kept, and trimming the end does not rescan it, which would
take time quadratic in the run's length."
  (let ((url (concat "https://x/a" (make-string 80000 ?\s) "b")))
    (mu4e-autotask-test--promptly
      (mu4e-autotask-test--should-browse-whole (concat url " ") url))))

(ert-deftest mu4e-autotask-test-browse-url-matching-bare-fold-splitting-amp ()
  "A bare CR/LF that splits a reference is removed before decoding."
  (mu4e-autotask-test--with-browse-report
    (mu4e-autotask-browse-url-matching
     "href=\\(https://[^>]+\\)>" "href=https://x/a&am\r\np;b>")
    (should (equal mu4e-autotask-test--browsed "https://x/a&b"))
    (should (equal reported "Opening https://x/a&b"))))

(ert-deftest mu4e-autotask-test-browse-url-matching-raw-tab-splitting-amp ()
  "A raw tab that splits a reference is removed only after decoding.
So, as in a browser, the reference stays undecoded."
  (mu4e-autotask-test--should-browse-whole
   "https://x/a&am\tp;b" "https://x/a&amp;b"))

(ert-deftest mu4e-autotask-test-browse-url-matching-decodes-char-refs ()
  "`mu4e-autotask-browse-url-matching' decodes character references in the URL.
Numeric references in decimal and both hex cases, the five named ones, and the
uppercase forms of four of them."
  (mu4e-autotask-test--should-browse-whole
   (concat
    "https://x/a&amp;b&#61;c&#x3D;d&#x3d;&#X3D;&lt;&gt;&quot;&apos;"
    "&AMP;&LT;&GT;&QUOT;")
   "https://x/a&b=c=d==<>\"'&<>\""))

(ert-deftest mu4e-autotask-test-browse-url-matching-char-refs-single-pass ()
  "Each reference is decoded once, so a decoded `&' starts no new reference."
  (mu4e-autotask-test--should-browse-whole "&#38;amp;&amp;#61;" "&amp;&#61;"))

(ert-deftest mu4e-autotask-test-browse-url-matching-char-refs-verbatim ()
  "A decoded letter keeps its case and a decoded `\\' is no escape."
  (mu4e-autotask-test--should-browse-whole "&#X6A;&#92;" "j\\"))

(ert-deftest mu4e-autotask-test-browse-url-matching-invalid-code-points ()
  "A reference to an invalid code point becomes U+FFFD, as in HTML.
The 20-digit one is beyond `max-char', so it would otherwise signal."
  (mu4e-autotask-test--should-browse-whole
   "&#0;&#xD800;&#xDFFF;&#x110000;&#99999999999999999999;"
   (make-string 5 #xFFFD)))

(ert-deftest mu4e-autotask-test-browse-url-matching-valid-edge-code-points ()
  "References to the valid code points next to the invalid ranges decode."
  (mu4e-autotask-test--should-browse-whole
   "&#xD7FF;&#1;&#xE000;&#x10FFFF;" (string #xD7FF 1 #xE000 #x10FFFF)))

(ert-deftest mu4e-autotask-test-browse-url-matching-leaves-other-refs ()
  "Other names, other letter cases and references without `;' stay intact."
  (mu4e-autotask-test--should-browse-whole
   "&Amp;&APOS;&Lt;&nbsp;&#x;&#61b&#x3D&amp&#61"
   "&Amp;&APOS;&Lt;&nbsp;&#x;&#61b&#x3D&amp&#61"))

(ert-deftest mu4e-autotask-test-browse-url-matching-c1-code-points-kept ()
  "A reference to U+0080-U+009F is never remapped to Windows-1252."
  (mu4e-autotask-test--should-browse-whole "&#x80;&#159;" (string #x80 #x9F)))

(ert-deftest mu4e-autotask-test-browse-url-matching-group-0 ()
  "`mu4e-autotask-browse-url-matching' honors an explicit GROUP of 0."
  (let ((mu4e-autotask-test--browsed 'unset))
    (cl-letf (((symbol-function 'browse-url)
               #'mu4e-autotask-test--record-browse))
      (should
       (equal
        (mu4e-autotask-browse-url-matching
         "https://[^ ]+" "see https://a.b/x now" nil 0)
        "https://a.b/x"))
      (should (equal mu4e-autotask-test--browsed "https://a.b/x")))))

(ert-deftest mu4e-autotask-test-browse-url-matching-no-match ()
  "Return nil and do not browse when `mu4e-autotask-browse-url-matching' misses.
The miss message names the DESCRIPTION."
  (mu4e-autotask-test--with-browse-report
    (should
     (null
      (mu4e-autotask-browse-url-matching
       "https://[^ ]+" "no url here" "Example link")))
    (should (eq mu4e-autotask-test--browsed 'unset))
    (should (equal reported "Could not find the Example link"))))

(ert-deftest mu4e-autotask-test-browse-url-matching-no-match-default-description
    ()
  "With DESCRIPTION omitted, a miss message uses the \"URL\" default."
  (mu4e-autotask-test--with-browse-report
    (should
     (null (mu4e-autotask-browse-url-matching "https://[^ ]+" "no url here")))
    (should (eq mu4e-autotask-test--browsed 'unset))
    (should (equal reported "Could not find the URL"))))

(ert-deftest mu4e-autotask-test-browse-url-matching-strips-soft-breaks-lf ()
  "A bare-LF quoted-printable soft break (=\\n, no CR) is removed from the URL."
  (let ((mu4e-autotask-test--browsed 'unset))
    (cl-letf (((symbol-function 'browse-url)
               #'mu4e-autotask-test--record-browse))
      (mu4e-autotask-browse-url-matching
       "href=\\(https://[^>]+\\)>" "href=https://c.gle/AA=\nBB>")
      (should (equal mu4e-autotask-test--browsed "https://c.gle/AABB")))))

(ert-deftest mu4e-autotask-test-browse-url-matching-strips-bare-newline ()
  "A bare CR/LF (no preceding =) in the captured URL is removed, not browsed."
  (let ((mu4e-autotask-test--browsed 'unset))
    (cl-letf (((symbol-function 'browse-url)
               #'mu4e-autotask-test--record-browse))
      (mu4e-autotask-browse-url-matching
       "href=\\(https://[^>]+\\)>" "href=https://a.b/x\r\ny>")
      (should (equal mu4e-autotask-test--browsed "https://a.b/xy")))))

(ert-deftest mu4e-autotask-test-browse-url-matching-soft-break-splitting-amp ()
  "Soft-break stripping runs before `&amp;' decoding.
A soft break that splits the `&amp;' entity is repaired first, so the entity
then decodes to a single `&'."
  (let ((mu4e-autotask-test--browsed 'unset))
    (cl-letf (((symbol-function 'browse-url)
               #'mu4e-autotask-test--record-browse))
      (mu4e-autotask-browse-url-matching
       "href=\\(https://[^>]+\\)>" "href=https://x/a&am=\r\np;b>")
      (should (equal mu4e-autotask-test--browsed "https://x/a&b")))))

(ert-deftest mu4e-autotask-test-browse-url-matching-keeps-qp-escapes ()
  "Quoted-printable escapes other than soft line breaks stay undecoded."
  (mu4e-autotask-test--should-browse-whole
   "https://x/?a=3Db" "https://x/?a=3Db"))

(ert-deftest mu4e-autotask-test-browse-url-matching-empty-capture ()
  "A matching REGEXP whose capture group is empty takes the miss path.
`browse-url' is not called and the function returns nil rather than visiting an
empty URL."
  (mu4e-autotask-test--with-browse-report
    (should (null (mu4e-autotask-browse-url-matching "x\\(y*\\)" "x" "thing")))
    (should (eq mu4e-autotask-test--browsed 'unset))
    (should (equal reported "Could not find the thing"))))

(ert-deftest mu4e-autotask-test-browse-url-matching-capture-cleaned-away ()
  "A capture that the cleanup empties takes the miss path."
  (mu4e-autotask-test--with-browse-report
    (should
     (null
      (mu4e-autotask-browse-url-matching
       "x\\(.+\\)" "x\t&#9;&#10;&#xD; &#32;&#1;" "thing")))
    (should (eq mu4e-autotask-test--browsed 'unset))
    (should (equal reported "Could not find the thing"))))

(ert-deftest mu4e-autotask-test-browse-url-matching-nonparticipating-group ()
  "A REGEXP match whose capture group did not participate takes the miss path.
The nil capture must not crash; it falls through to the miss branch."
  (mu4e-autotask-test--with-browse-report
    (should
     (null (mu4e-autotask-browse-url-matching "a\\(b\\)?c" "ac" "thing")))
    (should (eq mu4e-autotask-test--browsed 'unset))
    (should (equal reported "Could not find the thing"))))

(ert-deftest mu4e-autotask-test-browse-url-matching-case-sensitive ()
  "Matching is case-sensitive regardless of the ambient `case-fold-search'.
With `case-fold-search' bound to t, a case-mismatched REGEXP does not match."
  (let ((mu4e-autotask-test--browsed 'unset)
        (case-fold-search t))
    (cl-letf (((symbol-function 'browse-url)
               #'mu4e-autotask-test--record-browse)
              ((symbol-function 'message) (lambda (&rest _args) nil)))
      ;; Case-mismatched scheme does not match under case-sensitive search.
      (should
       (null
        (mu4e-autotask-browse-url-matching
         "HTTPS://[^ ]+" "see https://a.b/x" nil 0)))
      (should (eq mu4e-autotask-test--browsed 'unset)))))

(defun mu4e-autotask-test--body-matches-p (message regexp)
  "Return non-nil if `mu4e-autotask-when-body-matches' runs on MESSAGE.
MESSAGE is the ASCII text of a message file, matched against REGEXP."
  (mu4e-autotask-test--with-message-file (file message)
    (mu4e-autotask-when-body-matches `(:path ,file) regexp #'always)))

(defun mu4e-autotask-test--text-plain-message (encoding body &optional charset)
  "Return a single-part text/plain message with BODY in ENCODING, a symbol.
Omit the Content-Transfer-Encoding header when ENCODING is nil.  The part
declares CHARSET, us-ascii if nil."
  (concat
   "MIME-Version: 1.0\n"
   (format "Content-Type: text/plain; charset=%s\n" (or charset "us-ascii"))
   (if encoding
       (format "Content-Transfer-Encoding: %s\n" encoding)
     "")
   "\n"
   body))

(ert-deftest mu4e-autotask-test-when-body-matches-runs-action ()
  "`mu4e-autotask-when-body-matches' calls ACTION with MSG on a body match.
It returns ACTION's value."
  (let ((seen 'unset))
    (mu4e-autotask-test--with-message-file (file
                                            "Payment site: epaslaugos.lt\n")
      (let ((msg `(:path ,file)))
        (should
         (eq
          (mu4e-autotask-when-body-matches
           msg "epaslaugos\\.lt"
           (lambda (m)
             (setq seen m)
             'done))
          'done))
        (should (eq seen msg))))))

(ert-deftest mu4e-autotask-test-when-body-matches-skips-and-reports ()
  "`mu4e-autotask-when-body-matches' skips ACTION and reports SKIP-MESSAGE.
On no match it returns nil and never calls ACTION."
  (let ((called nil)
        (reported nil))
    (mu4e-autotask-test--with-message-file (file
                                            "Payment site: somewhere.else\n")
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (setq reported (apply #'format fmt args)))))
        (should
         (null
          (mu4e-autotask-when-body-matches
           `(:path ,file)
           "epaslaugos\\.lt"
           (lambda (_m) (setq called t))
           "Not for epaslaugos.lt; nothing to do")))
        (should-not called)
        (should (equal reported "Not for epaslaugos.lt; nothing to do"))))))

(ert-deftest mu4e-autotask-test-when-body-matches-silent-without-skip-message ()
  "Stay silent on no match when SKIP-MESSAGE is nil."
  (let ((messaged nil))
    (mu4e-autotask-test--with-message-file (file "nothing relevant here\n")
      (cl-letf (((symbol-function 'message)
                 (lambda (&rest _) (setq messaged t))))
        (should
         (null
          (mu4e-autotask-when-body-matches
           `(:path ,file) "epaslaugos\\.lt" #'ignore)))
        (should-not messaged)))))

(ert-deftest mu4e-autotask-test-when-body-matches-silent-on-malformed-encoding
    ()
  "Stay silent on no match when a part's body or header is malformed.
The body is malformed quoted-printable, the header a malformed encoded word."
  (let ((displayed nil))
    (cl-letf (((symbol-function 'message)
               (lambda (&rest _)
                 (unless inhibit-message
                   (setq displayed t)))))
      (dolist (message
               (list
                (mu4e-autotask-test--text-plain-message
                 'quoted-printable "a = b\n")
                (concat
                 "Content-Description: =?us-ascii?Q?a=ZZ?=\n"
                 (mu4e-autotask-test--text-plain-message nil "Deployed.\n"))))
        (should-not
         (mu4e-autotask-test--body-matches-p message "env=production"))))
    (should-not displayed)))

(ert-deftest mu4e-autotask-test-when-body-matches-matches-headers ()
  "`mu4e-autotask-when-body-matches' matches the whole raw message, headers too.
A marker present only in a header still fires ACTION."
  (let ((fired nil))
    (mu4e-autotask-test--with-message-file (file
                                            (concat
                                             "From: alerts@example.com\n"
                                             "X-Environment: env=production\n"
                                             "Subject: alert\n"
                                             "\n"
                                             "Body has no marker here.\n"))
      (should
       (eq
        (mu4e-autotask-when-body-matches
         `(:path ,file) "env=production"
         (lambda (_m)
           (setq fired t)
           'done))
        'done))
      (should fired))))

(ert-deftest mu4e-autotask-test-when-body-matches-case-sensitive ()
  "`mu4e-autotask-when-body-matches' matches case-sensitively, ignoring folding.
A case-mismatched marker does not fire ACTION under `case-fold-search'."
  (let ((called nil)
        (case-fold-search t))
    (mu4e-autotask-test--with-message-file (file "Marker: ENV=PRODUCTION\n")
      (should
       (null
        (mu4e-autotask-when-body-matches
         `(:path ,file) "env=production" (lambda (_m) (setq called t)))))
      (should-not called))))

(ert-deftest mu4e-autotask-test-when-body-matches-quoted-printable ()
  "Match a marker that a quoted-printable body escapes and soft-breaks."
  (should
   (mu4e-autotask-test--body-matches-p
    (mu4e-autotask-test--text-plain-message
     'quoted-printable "Deployed to env=3Dproduc=\ntion.\n")
    "env=production")))

(ert-deftest mu4e-autotask-test-when-body-matches-base64 ()
  "Match a marker in a base64 body."
  (should
   (mu4e-autotask-test--body-matches-p
    (mu4e-autotask-test--text-plain-message
     'base64 (concat (base64-encode-string "Deployed to env=production.") "\n"))
    "env=production")))

(defconst mu4e-autotask-test--nested-html-message
  (concat
   "MIME-Version: 1.0\n"
   "Content-Type: multipart/alternative; boundary=\"b\"\n"
   "\n"
   "--b\n"
   "Content-Type: text/plain; charset=us-ascii\n"
   "\n"
   "Deployed.\n"
   "--b\n"
   "Content-Type: text/html; charset=us-ascii\n"
   "Content-Transfer-Encoding: quoted-printable\n"
   "\n"
   "<p>Deployed to <b>env=3Dproduction</b>.</p>\n"
   "--b--\n")
  "A multipart/alternative message with env=production only in its HTML part.
That part is quoted-printable, so the raw message does not hold the marker.")

(ert-deftest mu4e-autotask-test-when-body-matches-nested-html ()
  "Match a marker in a quoted-printable HTML part of multipart/alternative."
  (should
   (mu4e-autotask-test--body-matches-p
    mu4e-autotask-test--nested-html-message "env=production")))

(ert-deftest mu4e-autotask-test-when-body-matches-no-stray-mime-buffers ()
  "Matching transfer-decoded parts destroys the MIME part buffers it made."
  (let ((buffers-before (buffer-list)))
    (should
     (mu4e-autotask-test--body-matches-p
      mu4e-autotask-test--nested-html-message "env=production"))
    (should-not
     (mu4e-autotask-test--body-matches-p
      mu4e-autotask-test--nested-html-message "env=staging"))
    (should-not (mu4e-autotask-test--new-mm-buffers buffers-before))))

(ert-deftest mu4e-autotask-test-when-body-matches-secured-no-prompt ()
  "Do not offer to decrypt or verify a PGP/MIME message the raw match misses."
  (let ((mm-decrypt-option nil)
        (mm-verify-option nil))
    (cl-letf (((symbol-function 'y-or-n-p)
               #'mu4e-autotask-test--unexpected-prompt))
      (should-not
       (mu4e-autotask-test--body-matches-p
        mu4e-autotask-test--pgp-encrypted-message "env=production"))
      (should-not
       (mu4e-autotask-test--body-matches-p
        mu4e-autotask-test--pgp-signed-message "env=production")))))

(ert-deftest mu4e-autotask-test-when-body-matches-unreadable-parts ()
  "Signal a `user-error' when the raw match misses and parts are unsupported.
A raw match runs ACTION without reading the parts."
  (let ((message
         (concat
          "MIME-Version: 1.0\n"
          "Content-Type: application/pkcs7-mime; smime-type=signed-data\n"
          "Content-Transfer-Encoding: base64\n"
          "\n"
          "AAAA\n")))
    (should
     (mu4e-autotask-test--body-matches-p message "smime-type=signed-data"))
    (should
     (equal
      (should-error
       (mu4e-autotask-test--body-matches-p message "env=production"))
      '(user-error "Unsupported Content-Type: application/pkcs7-mime")))))

(ert-deftest mu4e-autotask-test-when-body-matches-decoded-non-ascii ()
  "Match a non-ASCII marker in a text part decoded from its charset."
  (pcase-dolist (`(,encoding ,body ,charset ,regexp)
                 `((quoted-printable
                    "Aplinka: produkcij=E0\n" "iso-8859-13" "produkcij\u0105")
                   (nil
                    ,(encode-coding-string
                      "\u672c\u756a\u74b0\u5883\u3067\u3059\n" 'iso-2022-jp)
                    "iso-2022-jp" "\u74b0\u5883")
                   (base64 "lVyOpoLFgrc=\n" "shift_jis" "\u8868\u793a")))
    (should
     (mu4e-autotask-test--body-matches-p
      (mu4e-autotask-test--text-plain-message encoding body charset) regexp))))

(ert-deftest mu4e-autotask-test-when-body-matches-crlf-identity-encodings ()
  "Match a line-end anchored marker in an identity-encoded part of a CRLF file."
  (dolist (encoding '(nil 7bit 8bit binary))
    (should
     (mu4e-autotask-test--body-matches-p
      (string-replace
       "\n" "\r\n"
       (mu4e-autotask-test--text-plain-message
        encoding "Environment: production\n"))
      "^Environment: production$"))))

(ert-deftest mu4e-autotask-test-when-body-matches-skips-non-text-parts ()
  "Do not match a marker that only a decoded non-text part contains."
  (should-not
   (mu4e-autotask-test--body-matches-p
    (concat
     "MIME-Version: 1.0\n"
     "Content-Type: multipart/mixed; boundary=\"b\"\n"
     "\n"
     "--b\n"
     "Content-Type: text/plain; charset=us-ascii\n"
     "\n"
     "Deployed.\n"
     "--b\n"
     "Content-Type: application/octet-stream\n"
     "Content-Transfer-Encoding: base64\n"
     "\n"
     (base64-encode-string "env=production")
     "\n"
     "--b--\n")
    "env=production")))

(ert-deftest mu4e-autotask-test-when-body-matches-decoded-case-sensitive ()
  "Match a transfer-decoded part case-sensitively, ignoring folding."
  (let ((case-fold-search t))
    (should-not
     (mu4e-autotask-test--body-matches-p
      (mu4e-autotask-test--text-plain-message
       'quoted-printable "Deployed to ENV=3DPRODUCTION.\n")
      "env=production"))))

(ert-deftest mu4e-autotask-test-dissection-keeps-view-content-ids ()
  "Reading a message's parts keeps an open view's inline images resolvable."
  (let* ((mm-content-id-alist nil)
         (message
          (concat
           "MIME-Version: 1.0\n"
           "Content-Type: multipart/related; boundary=\"b\"\n"
           "\n"
           "--b\n"
           "Content-Type: text/html; charset=us-ascii\n"
           "\n"
           "<p>Deployed.</p><img src=\"cid:logo@example\" alt=\"logo\">\n"
           "--b\n"
           "Content-Type: image/png\n"
           "Content-ID: <logo@example>\n"
           "Content-Transfer-Encoding: base64\n"
           "\n"
           "iVBORw0KGgo=\n"
           "--b--\n"))
         (view-handles
          (with-temp-buffer
            (insert message)
            (mm-dissect-buffer t))))
    (unwind-protect
        (let ((view-image (mm-get-content-id "logo@example")))
          (should (buffer-live-p (mm-handle-buffer view-image)))
          (should-not
           (mu4e-autotask-test--body-matches-p message "env=production"))
          (should (eq (mm-get-content-id "logo@example") view-image)))
      (mm-destroy-parts view-handles))))

(ert-deftest mu4e-autotask-test-csv-part-found ()
  "`mu4e-autotask-csv-part' returns the first .csv part."
  (mu4e-autotask-test--with-mime-parts '((:filename
                                          "notes.txt"
                                          :attachment-like t)
                                         (:filename
                                          "data.csv"
                                          :attachment-like t))
    (should
     (equal
      (mu4e-autotask-csv-part) '(:filename "data.csv" :attachment-like t)))))

(ert-deftest mu4e-autotask-test-csv-part-missing-errors ()
  "`mu4e-autotask-csv-part' signals a `user-error' when none is present."
  (mu4e-autotask-test--with-mime-parts '((:filename "a.txt" :attachment-like t))
    (should-error (mu4e-autotask-csv-part) :type 'user-error)))

(ert-deftest mu4e-autotask-test-pdf-part ()
  "`mu4e-autotask-pdf-part' returns the first .pdf part or nil."
  (mu4e-autotask-test--with-mime-parts '((:filename "a.txt" :attachment-like t)
                                         (:filename "b.pdf" :attachment-like t))
    (should
     (equal (mu4e-autotask-pdf-part) '(:filename "b.pdf" :attachment-like t))))
  (mu4e-autotask-test--with-mime-parts '((:filename "a.txt" :attachment-like t))
    (should-not (mu4e-autotask-pdf-part))))

(ert-deftest mu4e-autotask-test-view-helpers-multipart-part ()
  "View helpers accept a listed multipart part, which has no encoding."
  (mu4e-autotask-test--with-cleanup
    (mu4e-autotask-test--with-mime-parts (list
                                          (mu4e-autotask-test--multipart-part)
                                          (mu4e-autotask-test--part
                                           "<p>html</p>"
                                           "text/html")
                                          '(:filename
                                            "b.pdf"
                                            :attachment-like t))
      (should (equal (mu4e-autotask-html-content) "<p>html</p>"))
      (should
       (equal
        (mu4e-autotask-pdf-part) '(:filename "b.pdf" :attachment-like t))))))

(ert-deftest mu4e-autotask-test-view-helpers-unlisted-part ()
  "View helpers refuse an unlisted part in an unsupported encoding.
mu4e's view lists only the root of a multipart/related, so the x-uuencode image
is found only in Gnus's dissection of the message.  An inline attached message
merges its dissection with the outer message's."
  (mu4e-autotask-test--with-cleanup
    (let* ((root
            (mu4e-autotask-test--part "<a href=\"https://a.example/\">a</a>"
                                      "text/html"))
           (related
            (list
             "multipart/related" (plist-get root :handle)
             (plist-get
              (mu4e-autotask-test--unsupported-encoding-part)
              :handle)))
           (merged
            (list
             (list
              "multipart/mixed"
              (mu4e-autotask-test--handle "text")
              (mu4e-autotask-test--handle "msg" "message/rfc822"))
             related)))
      (dolist (tree (list related merged))
        (with-temp-buffer
          (setq-local gnus-article-mime-handles tree)
          (mu4e-autotask-test--with-mime-parts (list root)
            (mu4e-autotask-test--with-browse-report
              (dolist (call
                       (list
                        #'mu4e-autotask-html-content
                        (lambda ()
                          (mu4e-autotask-browse-html-url-matching
                           "href=\"\\([^\"]+\\)\""))
                        (lambda ()
                          (mu4e-autotask-for-each-attachment
                           (lambda (&rest _) (ert-fail "FN was called"))))))
                (should
                 (equal
                  (should-error (funcall call))
                  mu4e-autotask-test--unsupported-encoding-error)))
              (should (eq mu4e-autotask-test--browsed 'unset))
              (should-not reported))))))))

(cl-defun
 mu4e-autotask-test--attachment
 (part target-dir &optional (filename "attached.eml"))
 "Return PART as an attachment saved to TARGET-DIR under FILENAME."
 (append
  (list :target-dir target-dir :filename filename :attachment-like t) part))

(ert-deftest mu4e-autotask-test-view-helpers-attached-message ()
  "View helpers refuse an attached message declaring an unsupported encoding.
Gnus dissects an attached message only to show it inline, so its lines are
checked as a message file's are.  An attached message itself in such an encoding
is refused without being decoded."
  (mu4e-autotask-test--with-cleanup
    (let ((dir (make-temp-file "mu4e-autotask-test" t))
          (decoded nil))
      (unwind-protect
          ;; Gnus catches errors in the decoder, so record its call.
          (let ((mm-uu-decode-function (lambda (&rest _) (setq decoded t))))
            (dolist (attached
                     (list
                      (mu4e-autotask-test--attachment
                       (mu4e-autotask-test--part
                        (concat
                         "Content-Type: application/octet-stream\n"
                         "Content-Transfer-Encoding: x-uuencode\n\n"
                         "begin 644 x\n`\nend\n")
                        "message/rfc822")
                       dir)
                      (mu4e-autotask-test--attachment
                       (mu4e-autotask-test--unsupported-encoding-part
                        "message/rfc822")
                       dir)))
              (mu4e-autotask-test--with-mime-parts (list
                                                    (mu4e-autotask-test--part
                                                     "<p>html</p>"
                                                     "text/html")
                                                    attached)
                (dolist (call
                         (list
                          #'mu4e-autotask-html-content
                          (lambda ()
                            (mu4e-autotask-for-each-attachment
                             (lambda (&rest _) (ert-fail "FN was called"))))
                          (lambda () (mu4e-autotask-save-part-file attached))))
                  (should
                   (equal
                    (should-error (funcall call))
                    mu4e-autotask-test--unsupported-encoding-error)))))
            (should-not decoded)
            (should-not
             (directory-files dir nil directory-files-no-dot-files-regexp)))
        (delete-directory dir t)))))

(ert-deftest mu4e-autotask-test-view-helpers-attached-smime-message ()
  "View helpers accept an attached message with an S/MIME part.
Inside an attached message only transfer encodings are checked, as in the rest
of the view."
  (mu4e-autotask-test--with-cleanup
    (mu4e-autotask-test--with-mime-parts
        (list
         (mu4e-autotask-test--part "<p>html</p>" "text/html")
         (mu4e-autotask-test--attachment
          (mu4e-autotask-test--part (concat
                                     "Content-Type: application/pkcs7-mime\n"
                                     "Content-Transfer-Encoding: base64\n\n"
                                     "AAAA\n")
                                    "message/rfc822")
          "/tmp"))
      (should (equal (mu4e-autotask-html-content) "<p>html</p>")))))

(defun mu4e-autotask-test--on-both-paths (encoding body fn)
  "Call FN in the view and from the message file of the same message.
The message has a text/plain part and a message/rfc822 attachment stored as BODY
in transfer ENCODING, a symbol.  Its disposition keeps the view from showing it
inline, which would add its parts to the ones checked."
  (mu4e-autotask-test--with-cleanup
    (mu4e-autotask-test--with-mime-parts (list
                                          (mu4e-autotask-test--part
                                           "plain text")
                                          (mu4e-autotask-test--part
                                           body
                                           "message/rfc822" encoding))
      (funcall fn)))
  (mu4e-autotask-test--with-message-file-at-point
      (mu4e-autotask-test--mixed-message
       (format (concat
                "Content-Type: message/rfc822\n"
                "Content-Disposition: attachment\n"
                "Content-Transfer-Encoding: %s\n\n%s\n")
               encoding body))
    (funcall fn)))

(ert-deftest mu4e-autotask-test-attached-message-base64-lines ()
  "An attached message's lines are read as stored in the view and the file.
Its base64 encoding hides the x-uuencode it declares, so neither refuses it when
the view does not show it inline."
  (mu4e-autotask-test--on-both-paths
   'base64
   (base64-encode-string
    (concat
     "Content-Type: application/octet-stream\n"
     "Content-Transfer-Encoding: x-uuencode\n\n"
     "begin 644 x\n`\nend\n"))
   (lambda () (should (equal (mu4e-autotask-text-content) "plain text")))))

(ert-deftest mu4e-autotask-test-attached-message-quoted-printable-lines ()
  "An attached message's lines are read as stored in the view and the file.
As stored, its quoted-printable line declares an encoding RFC 2045 lacks."
  (mu4e-autotask-test--on-both-paths
   'quoted-printable
   (concat
    "Content-Type: text/plain\n"
    "Content-Transfer-Encoding: base=364\n\n"
    "x\n")
   (lambda ()
     (should
      (equal
       (should-error (mu4e-autotask-text-content))
       '(user-error "Unsupported Content-Transfer-Encoding: base364"))))))

(ert-deftest mu4e-autotask-test-view-helpers-no-listed-part ()
  "View helpers ignore Gnus's dissection when mu4e lists no part.
Outside a view, that dissection is not the message's."
  (mu4e-autotask-test--with-cleanup
    (with-temp-buffer
      (setq-local gnus-article-mime-handles
                  (plist-get
                   (mu4e-autotask-test--unsupported-encoding-part)
                   :handle))
      (mu4e-autotask-test--with-mime-parts nil
        (should-not (mu4e-autotask-pdf-part))))))

(ert-deftest mu4e-autotask-test-attachment-finders-encoding ()
  "Attachment finders refuse an inline part in an unsupported encoding."
  (mu4e-autotask-test--with-cleanup
    (pcase-dolist (`(,finder ,filename)
                   '((mu4e-autotask-csv-part "data.csv")
                     (mu4e-autotask-pdf-part "b.pdf")))
      (mu4e-autotask-test--with-mime-parts
          (list
           (list :filename filename :attachment-like t)
           (mu4e-autotask-test--unsupported-encoding-part))
        (should
         (equal
          (should-error (funcall finder))
          mu4e-autotask-test--unsupported-encoding-error))))))

(defun mu4e-autotask-test--file-bytes (path)
  "Return the bytes at PATH without decoding or line ending conversion."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally path)
    (buffer-string)))

(ert-deftest mu4e-autotask-test-save-part-file ()
  "`mu4e-autotask-save-part-file' writes plain text as is and returns its path."
  (mu4e-autotask-test--with-cleanup
    (let ((dir (make-temp-file "mu4e-autotask-test" t)))
      (unwind-protect
          (let* ((part
                  `(:target-dir
                    ,dir
                    :filename "out.txt"
                    :handle
                    ,(mu4e-autotask-test--handle "saved content"
                                                 "text/plain" nil "utf-8")))
                 (path (mu4e-autotask-save-part-file part)))
            (should (equal path (mu4e-join-paths dir "out.txt")))
            (should
             (equal
              (with-temp-buffer
                (insert-file-contents path)
                (buffer-string))
              "saved content")))
        (delete-directory dir t)))))

(defun mu4e-autotask-test--saved-html (bytes charset)
  "Save HTML BYTES with MIME CHARSET and return the bytes written."
  (mu4e-autotask-test--with-cleanup
    (let ((part
           (mu4e-autotask-test--part (base64-encode-string bytes)
                                     "text/html"
                                     'base64
                                     charset))
          (dir (make-temp-file "mu4e-autotask-test" t)))
      (unwind-protect
          (mu4e-autotask-test--file-bytes
           (mu4e-autotask-save-part-file
            (mu4e-autotask-test--attachment part dir "index.html")))
        (delete-directory dir t)))))

(ert-deftest mu4e-autotask-test-save-part-file-html-charset ()
  "Tag HTML as UTF-8 only if read as UTF-8 and valid, and keep its bytes."
  (pcase-dolist (`(,charset ,mm-charset-override-alist ,actual ,expected)
                 '(("us-ascii" nil utf-8 "utf-8")
                   ("ascii" nil utf-8 "utf-8")
                   ("iso-8859-1" ((iso-8859-1 . utf-8)) utf-8 "utf-8")
                   ("us-ascii" ((us-ascii . utf-8-auto)) utf-8 "utf-8")
                   ("us-ascii"
                    ((us-ascii . utf-8-with-signature))
                    utf-8
                    "utf-8")
                   ("utf-7" nil utf-7 "utf-7")
                   ("x-no-such-charset" nil utf-8 "x-no-such-charset")
                   ("us-ascii" nil windows-1252 "us-ascii")
                   ("iso-8859-1"
                    ((iso-8859-1 . utf-8))
                    iso-8859-1
                    "iso-8859-1")))
    (ert-info
     ((format "%s labelled %s with overrides %S"
              actual
              charset
              mm-charset-override-alist))
     (let ((body
            (encode-coding-string
             (format "<meta charset=\"%s\"></head><body>café</body></html>"
                     actual)
             actual)))
       (should
        (equal
         (mu4e-autotask-test--saved-html (concat "<html><head>" body) charset)
         (concat
          "<html><head><meta http-equiv=\"Content-Type\" "
          (format "content=\"text/html; charset=%s\">\n" expected)
          body)))))))

(ert-deftest mu4e-autotask-test-save-part-file-html-no-charset ()
  "Keep HTML's own charset declaration when the MIME part has none."
  (let ((bytes
         (encode-coding-string
          (concat
           "<html><head><meta charset=\"iso-2022-jp\"></head>"
           "<body>日本</body></html>")
          'iso-2022-jp)))
    (should (equal (mu4e-autotask-test--saved-html bytes nil) bytes))))

(ert-deftest mu4e-autotask-test-save-part-file-utf-16-html ()
  "Saving UTF-16 HTML preserves the byte order mark and adds no ASCII meta tag."
  (let ((bytes
         (encode-coding-string "<html>Hi</html>" 'utf-16le-with-signature))
        (mm-charset-override-alist '((us-ascii . utf-16le))))
    (should (equal (mu4e-autotask-test--saved-html bytes "utf-16le") bytes))
    (should (equal (mu4e-autotask-test--saved-html bytes "us-ascii") bytes))))

(ert-deftest mu4e-autotask-test-save-part-file-encoding ()
  "`mu4e-autotask-save-part-file' refuses a part in an unsupported encoding."
  (mu4e-autotask-test--with-cleanup
    (let ((dir (make-temp-file "mu4e-autotask-test" t)))
      (unwind-protect
          (progn
            (should
             (equal
              (should-error
               (mu4e-autotask-save-part-file
                `(:target-dir
                  ,dir
                  :filename
                  "x"
                  ,@(mu4e-autotask-test--unsupported-encoding-part))))
              mu4e-autotask-test--unsupported-encoding-error))
            (should-not (file-exists-p (mu4e-join-paths dir "x"))))
        (delete-directory dir t)))))

(defun mu4e-autotask-test--external-body-part (file target-dir)
  "Return an attachment part whose content is FILE, outside the message.
It is a message/external-body part with local-file access, as mu4e lists it,
saved to TARGET-DIR."
  (let ((handle
         (mu4e-autotask-test--handle "Content-Type: image/jpeg\n"
                                     "message/external-body")))
    (setcdr
     (mm-handle-type handle) `((access-type . "local-file") (name . ,file)))
    (list
     :target-dir target-dir
     :filename (file-name-nondirectory file)
     :attachment-like t
     :handle handle)))

(ert-deftest mu4e-autotask-test-attachment-helpers-external-body ()
  "Attachment helpers refuse a part whose content is outside the message.
The part is listed after ordinary attachments, which must not be saved either,
so the whole message is refused before any attachment is visited."
  (mu4e-autotask-test--with-cleanup
    (let ((source (make-temp-file "mu4e-autotask-test" t))
          (dir (make-temp-file "mu4e-autotask-test" t)))
      (unwind-protect
          (let* ((file (expand-file-name "referenced.jpg" source))
                 (part (mu4e-autotask-test--external-body-part file dir)))
            (write-region "jpg" nil file nil 'silent)
            (mu4e-autotask-test--with-mime-parts
                (list
                 (list
                  :target-dir dir
                  :filename "a.jpg"
                  :attachment-like t
                  :handle
                  (mu4e-autotask-test--handle "jpg"))
                 (list :filename "data.csv" :attachment-like t)
                 (list :filename "b.pdf" :attachment-like t)
                 part)
              (dolist (call
                       (list
                        #'mu4e-autotask-download-all-jpgs
                        #'mu4e-autotask-csv-part
                        #'mu4e-autotask-pdf-part
                        (lambda () (mu4e-autotask-save-part-file part))))
                (should
                 (equal
                  (should-error (funcall call))
                  '(user-error
                    "Unsupported Content-Type: message/external-body")))
                (should-not
                 (directory-files dir
                                  nil directory-files-no-dot-files-regexp)))))
        (delete-directory source t)
        (delete-directory dir t)))))

(ert-deftest mu4e-autotask-test-save-csv-part ()
  "`mu4e-autotask-save-csv-part' selects the .csv part, saves it, returns path."
  (mu4e-autotask-test--with-cleanup
    (let ((dir (make-temp-file "mu4e-autotask-test" t)))
      (unwind-protect
          (mu4e-autotask-test--with-mime-parts
              `((:filename "notes.txt" :attachment-like t)
                (:target-dir
                 ,dir
                 :filename "data.csv"
                 :attachment-like t
                 :handle
                 ,(mu4e-autotask-test--handle "a,b,c")))
            (let ((path (mu4e-autotask-save-csv-part)))
              (should (equal path (mu4e-join-paths dir "data.csv")))
              (should
               (equal
                (with-temp-buffer
                  (insert-file-contents path)
                  (buffer-string))
                "a,b,c")))
            (should
             (equal
              (mu4e-autotask-save-csv-part)
              (mu4e-join-paths dir "data(1).csv"))))
        (delete-directory dir t)))))

(ert-deftest mu4e-autotask-test-save-handle-to-file-no-extension ()
  "`mu4e-autotask-save-handle-to-file' can number a name without an extension."
  (mu4e-autotask-test--with-cleanup
    (let* ((handle (mu4e-autotask-test--handle "text"))
           (dir (make-temp-file "mu4e-autotask-test" t))
           (path (expand-file-name "LICENSE" dir)))
      (unwind-protect
          (should
           (equal
            (list
             (mu4e-autotask-save-handle-to-file handle path)
             (mu4e-autotask-save-handle-to-file handle path))
            (list path (expand-file-name "LICENSE(1)" dir))))
        (delete-directory dir t)))))

(ert-deftest mu4e-autotask-test-save-handle-to-file-dangling-symlink ()
  "`mu4e-autotask-save-handle-to-file' keeps a symlink to a missing file."
  (mu4e-autotask-test--with-cleanup
    (let* ((dir (make-temp-file "mu4e-autotask-test" t))
           (link (expand-file-name "a.pdf" dir))
           (target (expand-file-name "target.pdf" dir)))
      (unwind-protect
          (progn
            (make-symbolic-link target link)
            (should
             (equal
              (mu4e-autotask-save-handle-to-file
               (mu4e-autotask-test--handle "text") link)
              (expand-file-name "a(1).pdf" dir)))
            (should (equal (file-symlink-p link) target))
            (should-not (file-exists-p target)))
        (delete-directory dir t)))))

(ert-deftest mu4e-autotask-test-for-each-attachment ()
  "`mu4e-autotask-for-each-attachment' calls FN with handle and target path."
  (mu4e-autotask-test--with-cleanup
    (let ((h1 (mu4e-autotask-test--handle "a"))
          (h2 (mu4e-autotask-test--handle "b")))
      (should
       (equal
        (mu4e-autotask-test--saved-attachments
         `((:target-dir "/tmp" :filename "a.txt" :handle ,h1 :attachment-like t)
           (:target-dir
            "/tmp"
            :filename "b.jpg"
            :handle ,h2
            :attachment-like t)))
        `((,h1 . ,(mu4e-join-paths "/tmp" "a.txt"))
          (,h2 . ,(mu4e-join-paths "/tmp" "b.jpg"))))))))

(ert-deftest mu4e-autotask-test-attachment-savers-utf-16-csv ()
  "Saving or opening a base64 UTF-16 CSV attachment preserves every byte.
U+0D0A in UTF-16BE looks like CR LF to Gnus."
  (mu4e-autotask-test--with-cleanup
    (let* ((bytes (encode-coding-string "1,\u0d0a\n" 'utf-16be))
           (part
            (mu4e-autotask-test--part (base64-encode-string bytes)
                                      "text/csv"
                                      'base64
                                      "utf-16be")))
      (dolist (call
               (list
                (lambda ()
                  (mu4e-autotask-for-each-attachment
                   #'mu4e-autotask-save-handle-to-file))
                (lambda () (mu4e-autotask-open-all-attachments ".csv"))))
        (let ((dir (make-temp-file "mu4e-autotask-test" t)))
          (unwind-protect
              (mu4e-autotask-test--with-mime-parts
                  (list (mu4e-autotask-test--attachment part dir "data.csv"))
                (cl-letf (((symbol-function 'mu4e-autotask--open-file) #'ignore)
                          ((symbol-function
                            'mu4e-autotask--delete-file-after-delay)
                           #'ignore))
                  (funcall call))
                (should
                 (equal
                  (mu4e-autotask-test--file-bytes
                   (expand-file-name "data.csv" dir))
                  bytes)))
            (delete-directory dir t)))))))

(ert-deftest mu4e-autotask-test-attachment-savers-keep-existing-files ()
  "Saving keeps an existing file and every same-named attachment."
  (mu4e-autotask-test--with-cleanup
    (dolist (call
             (list
              (lambda ()
                (mu4e-autotask-for-each-attachment
                 #'mu4e-autotask-save-handle-to-file))
              #'mu4e-autotask-download-all-jpgs))
      (let ((dir (make-temp-file "mu4e-autotask-test" t)))
        (unwind-protect
            (progn
              (write-region "mine" nil (expand-file-name "a.jpg" dir)
                            nil
                            'silent)
              (mu4e-autotask-test--with-mime-parts
                  (mapcar
                   (lambda (content)
                     (mu4e-autotask-test--attachment
                      (mu4e-autotask-test--part content "image/jpeg")
                      dir
                      "a.jpg"))
                   '("one" "two"))
                (funcall call))
              (should
               (equal
                (mapcar
                 (lambda (name)
                   (cons
                    name
                    (mu4e-autotask-test--file-bytes
                     (expand-file-name name dir))))
                 (directory-files dir nil "jpg"))
                '(("a(1).jpg" . "one")
                  ("a(2).jpg" . "two")
                  ("a.jpg" . "mine")))))
          (delete-directory dir t))))))

(ert-deftest mu4e-autotask-test-for-each-attachment-skips-body-parts ()
  "`mu4e-autotask-for-each-attachment' skips non-attachment body parts.
mu4e marks inline body parts with a nil `:attachment-like' and invents a
filename for them; FN must not be called for those."
  (mu4e-autotask-test--with-cleanup
    (let ((body (mu4e-autotask-test--handle "body"))
          (h1 (mu4e-autotask-test--handle "a")))
      (should
       (equal
        (mu4e-autotask-test--saved-attachments
         `((:target-dir
            "/tmp"
            :filename "mime-part-01"
            :handle ,body
            :attachment-like nil)
           (:target-dir
            "/tmp"
            :filename "a.txt"
            :handle ,h1
            :attachment-like t)))
        `((,h1 . ,(mu4e-join-paths "/tmp" "a.txt"))))))))

(ert-deftest mu4e-autotask-test-for-each-attachment-encoding ()
  "`mu4e-autotask-for-each-attachment' refuses an unsupported encoding.
It signals a `user-error' before calling FN for any attachment if an inline body
part has a transfer encoding that RFC 2045 does not define."
  (mu4e-autotask-test--with-cleanup
    (mu4e-autotask-test--with-mime-parts
        `((:target-dir
           "/tmp"
           :filename "a.txt"
           :attachment-like t
           :handle
           ,(mu4e-autotask-test--handle "a"))
          (:target-dir
           "/tmp"
           :filename "mime-part-02"
           :attachment-like
           nil
           ,@(mu4e-autotask-test--unsupported-encoding-part)))
      (should
       (equal
        (should-error
         (mu4e-autotask-for-each-attachment
          (lambda (&rest _) (ert-fail "FN was called"))))
        mu4e-autotask-test--unsupported-encoding-error)))))

(ert-deftest mu4e-autotask-test-open-all-attachments ()
  "`mu4e-autotask-open-all-attachments' saves, opens, deletes matching parts.
It leaves an existing file with an attachment's name alone."
  (mu4e-autotask-test--with-cleanup
    (let* ((mu4e-autotask-test--saved nil)
           (opened nil)
           (deleted nil)
           (hp (mu4e-autotask-test--handle "pdf"))
           (ht (mu4e-autotask-test--handle "text"))
           (dir (make-temp-file "mu4e-autotask-test" t))
           (copy (mu4e-join-paths dir "a(1).pdf")))
      (unwind-protect
          (progn
            (write-region "mine" nil (expand-file-name "a.pdf" dir) nil 'silent)
            (mu4e-autotask-test--with-mime-parts `((:target-dir
                                                    ,dir
                                                    :filename "a.pdf"
                                                    :handle ,hp
                                                    :attachment-like t)
                                                   (:target-dir
                                                    ,dir
                                                    :filename "b.txt"
                                                    :handle ,ht
                                                    :attachment-like t))
              (cl-letf (((symbol-function 'mm-save-part-to-file)
                         #'mu4e-autotask-test--record-save)
                        ((symbol-function 'mu4e-autotask--open-file)
                         (lambda (path) (push path opened)))
                        ((symbol-function
                          'mu4e-autotask--delete-file-after-delay)
                         (lambda (path _delay) (push path deleted))))
                (mu4e-autotask-open-all-attachments ".pdf")))
            (should (equal mu4e-autotask-test--saved `((,hp . ,copy))))
            (should (equal opened (list copy)))
            (should (equal deleted (list copy))))
        (delete-directory dir t)))))

(ert-deftest mu4e-autotask-test-download-all-jpgs ()
  "`mu4e-autotask-download-all-jpgs' saves only the .jpg attachments."
  (mu4e-autotask-test--with-cleanup
    (let ((dir (make-temp-file "mu4e-autotask-test" t)))
      (unwind-protect
          (progn
            (mu4e-autotask-test--with-mime-parts
                (mapcar
                 (lambda (name)
                   (mu4e-autotask-test--attachment
                    (mu4e-autotask-test--part "content") dir name))
                 '("a.jpg" "b.pdf"))
              (mu4e-autotask-download-all-jpgs))
            (should
             (equal
              (directory-files dir
                               nil
                               directory-files-no-dot-files-regexp)
              '("a.jpg"))))
        (delete-directory dir t)))))

;;; Sending templated mail

(ert-deftest mu4e-autotask-test-send-email ()
  "`mu4e-autotask-send-email' threads the template and wires the success fn.
It resolves a relative attachment path in the caller's directory, not in one
that the context switch or the draft sets."
  (let* ((tmpl
          (make-mu4e-autotask-email-template
           :context "ctx"
           :to "to@x"
           :subject "Subj"
           :body "Body text"))
         (events nil)
         (draft-buffer nil)
         (success (lambda () (push 'success events))))
    (cl-letf (((symbol-function 'mu4e-context-switch)
               (lambda (_force name)
                 (push `(context ,name) events)
                 (setq-local default-directory "/context/")))
              ;; mu4e leaves the draft current in its attachment directory.
              ((symbol-function 'mu4e-compose-new)
               (lambda (to subject)
                 (push `(compose ,to ,subject) events)
                 (setq draft-buffer (generate-new-buffer " *draft*"))
                 (set-buffer draft-buffer)
                 (setq-local default-directory "/draft/")))
              ((symbol-function 'message-goto-body)
               (lambda ()
                 (push '(goto-body) events)
                 nil))
              ((symbol-function 'mml-attach-file)
               (lambda (f) (push `(attach ,f) events))))
      (mu4e-autotask-test--with-confirmed-send
          (lambda ()
            (push '(send) events)
            (mu4e-autotask-test--run-sent-hooks))
        (unwind-protect
            (let ((ambient-buffer nil))
              (with-temp-buffer
                (setq ambient-buffer (current-buffer))
                (setq-local default-directory "/caller/")
                (mu4e-autotask-send-email
                 tmpl '("invoice.pdf" "/tmp/file.pdf") success)
                (should (buffer-live-p draft-buffer))
                (with-current-buffer draft-buffer
                  (should (string-match-p "Body text" (buffer-string))))
                (with-current-buffer ambient-buffer
                  (should-not (string-match-p "Body text" (buffer-string))))))
          (when (buffer-live-p draft-buffer)
            (kill-buffer draft-buffer)))))
    (should
     (equal
      (nreverse events)
      '((context "ctx")
        (compose "to@x" "Subj")
        (goto-body)
        (attach "/caller/invoice.pdf")
        (attach "/tmp/file.pdf")
        (send)
        success)))))

(defvar mu4e-autotask-test--composed-context nil
  "Name, `message-signature', Sent and Drafts folders of a new draft.")

(defun mu4e-autotask-test--compose-new-in-context (to _subject)
  "Stand-in for `mu4e-compose-new' that picks context and folders as mu4e does.
Unless `mu4e-compose-context-policy' is `always-ask', which asks instead,
mu4e switches a new message to a context that matches its nil parent, and
takes its Sent and Drafts folders from the context matching that parent.
Record the context's name and `message-signature' and the folders in
`mu4e-autotask-test--composed-context', and leave current a draft to TO."
  (mu4e--context-autoswitch nil mu4e-compose-context-policy)
  (setq mu4e-autotask-test--composed-context
        (list
         (mu4e-context-name (mu4e-context-current))
         message-signature
         (mu4e-get-sent-folder)
         (mu4e-get-drafts-folder)))
  (mu4e-autotask-test--make-draft to))

(defvar mu4e-autotask-test--send-contexts nil
  "The `mu4e-contexts' a send stand-in saw, or nil before it ran.")

(defun mu4e-autotask-test--send-recording-contexts ()
  "Stand-in for `message-send-and-exit': record the contexts it sees.
Record them in `mu4e-autotask-test--send-contexts'.  The send hook of newer
mu4e, such as 1.14.4, switches to the draft's context, which needs them."
  (setq mu4e-autotask-test--send-contexts mu4e-contexts))

(ert-deftest mu4e-autotask-test-send-email-keeps-template-context ()
  "A message is composed in the template's context, though another matches.
Context B's match function accepts the nil parent of a new message, which
mu4e switches to under any `mu4e-compose-context-policy' but `always-ask',
which asks instead, and whose Sent and Drafts folders it takes.  The
compose must neither switch nor ask, and take context A's folders.  The
send still sees the contexts."
  (dolist (policy '(ask always-ask))
    (ert-info
     ((mu4e-autotask-test--case-label "Policy %S" policy))
     (mu4e-autotask-test--with-cleanup
       (let ((mu4e-contexts
              (list
               (make-mu4e-context
                :name "A"
                :vars
                '((message-signature . "SIG-A")
                  (mu4e-sent-folder . "/a/sent")
                  (mu4e-drafts-folder . "/a/drafts")))
               (make-mu4e-context
                :name "B"
                :match-func #'always
                :vars
                '((message-signature . "SIG-B")
                  (mu4e-sent-folder . "/b/sent")
                  (mu4e-drafts-folder . "/b/drafts")))))
             (mu4e-compose-context-policy policy)
             (mu4e--context-current nil)
             (message-signature nil)
             (mu4e-sent-folder nil)
             (mu4e-drafts-folder nil)
             (mu4e-autotask-test--composed-context nil)
             (mu4e-autotask-test--send-contexts nil))
         (cl-letf (((symbol-function 'mu4e-compose-new)
                    #'mu4e-autotask-test--compose-new-in-context)
                   ((symbol-function 'mu4e--query-items-refresh) #'ignore)
                   ((symbol-function 'mu4e--context-ask-user)
                    #'mu4e-autotask-test--unexpected-prompt))
           (mu4e-autotask-test--with-confirmed-send
               #'mu4e-autotask-test--send-recording-contexts
             (mu4e-autotask-send-email
              (make-mu4e-autotask-email-template
               :context "A"
               :to "to@x"
               :subject "Subj"
               :body "Body text")
              nil #'ignore)))
         (should
          (equal
           mu4e-autotask-test--composed-context
           '("A" "SIG-A" "/a/sent" "/a/drafts")))
         (should (eq mu4e-autotask-test--send-contexts mu4e-contexts)))))))

(defvar mu4e-autotask-test--reply-context nil
  "Context name and RSVP override values a reply stand-in saw, or nil.")

(defvar mu4e-autotask-test--context-prompts 0
  "How many times a context prompt stand-in ran.")

(defun mu4e-autotask-test--reply-to-in-context (to)
  "Stand-in for `mu4e-compose-reply-to' that picks the context as mu4e does.
mu4e switches a reply to the context `mu4e-compose-context-policy' picks before
composing it.  Record that context's name and the values of the variables the
RSVP overrides in `mu4e-autotask-test--reply-context', and leave current a
draft to TO."
  (mu4e--context-autoswitch nil mu4e-compose-context-policy)
  (setq mu4e-autotask-test--reply-context
        (list
         (mu4e-context-name (mu4e-context-current))
         message-signature
         message-cite-function
         mu4e-compose-reply-include-mime-types))
  (mu4e-autotask-test--reply-to to))

(defun mu4e-autotask-test--uninvited-msg ()
  "Return a meeting request that does not list the user."
  (mu4e-autotask-test--transformed-msg
   "MAILTO:me@example\\.com" "MAILTO:other@example.com"))

(defmacro mu4e-autotask-test--with-rsvp-contexts (policy b-name &rest body)
  "Run BODY in context A, with context B matching every message, under POLICY.
POLICY is the `mu4e-compose-context-policy'.  The contexts set the variables
the RSVP overrides and their own address; only B sets a name, B-NAME, and none
when B-NAME is nil.  A prompt for a context picks B and is counted in
`mu4e-autotask-test--context-prompts'.
Replies are composed by `mu4e-autotask-test--reply-to-in-context'.  Run inside
`mu4e-autotask-test--with-rsvp'."
  (declare (indent 2) (debug (form form body)))
  `(let* ((mu4e-contexts
           (list
            (make-mu4e-context
             :name "A"
             :vars
             '((message-signature . "SIG-A")
               (message-cite-function . message-cite-original)
               (mu4e-compose-reply-include-mime-types "text/x-patch")
               (user-mail-address . "a@example.com")))
            (make-mu4e-context
             :name "B"
             :match-func #'always
             :vars
             (append
              '((message-signature . "SIG-B")
                (message-cite-function
                 . message-cite-original-without-signature)
                (mu4e-compose-reply-include-mime-types "text/x-diff")
                (user-mail-address . "b@example.com"))
              (and-let* ((name ,b-name))
                (list (cons 'user-full-name name)))))))
          (mu4e-compose-context-policy ,policy)
          (mu4e--context-current (car mu4e-contexts))
          (message-signature "SIG-A")
          (message-cite-function #'message-cite-original)
          (mu4e-compose-reply-include-mime-types '("text/x-patch"))
          (user-mail-address "a@example.com")
          (mu4e-autotask-test--reply-context nil)
          (mu4e-autotask-test--context-prompts 0))
     (cl-letf (((symbol-function 'mu4e-compose-reply-to)
                #'mu4e-autotask-test--reply-to-in-context)
               ((symbol-function 'mu4e--query-items-refresh) #'ignore)
               ((symbol-function 'mu4e--context-ask-user)
                (lambda (_prompt)
                  (cl-incf mu4e-autotask-test--context-prompts)
                  (cadr mu4e-contexts))))
       ,@body)))

(ert-deftest mu4e-autotask-test-icalendar-reply-overrides-context ()
  "The RSVP's reply keeps its overrides though mu4e switches its context.
mu4e sets the switched-to context's variables, which must not replace the
RSVP's overrides, nor be lost once the RSVP is composed.  The context is asked
for once under `always-ask', and not at all under `ask', as B matches.  The
send still sees the contexts.  The invitation does not list the user, whom
context B names by another address."
  (pcase-dolist (`(,policy ,prompts) '((ask 0) (always-ask 1)))
    (ert-info
     ((mu4e-autotask-test--case-label "Policy %S" policy))
     (mu4e-autotask-test--with-rsvp
       (mu4e-autotask-test--with-rsvp-contexts policy "Name B"
         (let ((mu4e-autotask-test--send-contexts nil))
           (mu4e-autotask-test--dispatch-rsvp
            (mu4e-autotask-test--uninvited-msg)
            #'mu4e-autotask-test--choose-accept
            #'mu4e-autotask-test--send-recording-contexts)
           (should
            (equal
             mu4e-autotask-test--reply-context
             '("B" nil mu4e-message-cite-nothing nil)))
           (should (equal (mu4e-context-name (mu4e-context-current)) "B"))
           (should (equal message-signature "SIG-B"))
           (should
            (eq
             message-cite-function #'message-cite-original-without-signature))
           (should
            (equal mu4e-compose-reply-include-mime-types '("text/x-diff")))
           (should (eq mu4e-autotask-test--send-contexts mu4e-contexts))
           (should (equal mu4e-autotask-test--context-prompts prompts))))))))

(ert-deftest mu4e-autotask-test-icalendar-uninvited-reply-context-identity ()
  "An RSVP to an invitation not listing the user names the reply's context.
gnus-icalendar then adds an attendee, which must be the reply context B's
address and name, not context A's.  Only B sets a name, so the RSVP must also
check the name in B."
  (mu4e-autotask-test--with-rsvp
    (mu4e-autotask-test--with-rsvp-contexts 'ask "Name B"
      (let ((user-full-name ""))
        (mu4e-autotask-test--accept-recording-content
         (mu4e-autotask-test--uninvited-msg))
        (let ((reply (mu4e-autotask-test--unfolded-reply)))
          (should
           (string-match-p
            "^ATTENDEE;.*CN=Name B[;:].*mailto:b@example\\.com$" reply))
          (should-not (string-match-p "a@example\\.com" reply)))))))

(ert-deftest mu4e-autotask-test-icalendar-reply-context-blank-name-refused ()
  "A reply context that sets a blank variable `user-full-name' refuses the RSVP.
It is refused before the prompt and without switching to that context."
  (mu4e-autotask-test--with-rsvp
    (mu4e-autotask-test--with-rsvp-contexts 'ask ""
      (should
       (equal
        (should-error
         (mu4e-autotask-test--dispatch-rsvp
          (mu4e-autotask-test--uninvited-msg)
          #'mu4e-autotask-test--choose-accept
          #'ignore))
        (list
         'user-error
         (format-message
          "Sending a calendar RSVP requires setting `user-full-name'"))))
      (should-not mu4e-autotask-test--prompted)
      (should (equal (mu4e-context-name (mu4e-context-current)) "A")))))

(ert-deftest mu4e-autotask-test-icalendar-unreadable-organizer-keeps-context ()
  "An unreadable organizer is refused before the prompt and context switch."
  (mu4e-autotask-test--with-rsvp
    (mu4e-autotask-test--with-rsvp-contexts 'ask "Name B"
      (mu4e-autotask-test--should-refuse-to-prompt
       (mu4e-autotask-test--transformed-msg
        "^ORGANIZER.*" "ORGANIZER :mailto:boss@example.com")
       "Cannot read who organizes the meeting")
      (should (equal (mu4e-context-name (mu4e-context-current)) "A")))))

(ert-deftest mu4e-autotask-test-icalendar-reply-context-name-kept ()
  "An RSVP is named by the variable `user-full-name' if its context sets none.
The reply context sets none, or is current already, so switching to it sets
nothing, whatever its variables say."
  (pcase-dolist (`(,label ,b-name ,current ,attendee)
                 '(("Context without a name"
                    nil
                    "A"
                    ("Test User" . "b@example.com"))
                   ("Current context with a blank name"
                    ""
                    "B"
                    ("Test User" . "a@example.com"))))
    (ert-info
     (label)
     (mu4e-autotask-test--with-rsvp
       (mu4e-autotask-test--with-rsvp-contexts 'ask b-name
         (let ((mu4e--context-current
                (seq-find
                 (lambda (context)
                   (equal (mu4e-context-name context) current))
                 mu4e-contexts)))
           (mu4e-autotask-test--accept-recording-content
            (mu4e-autotask-test--uninvited-msg))
           (should
            (equal
             (mu4e-autotask-test--accepted-attendees
              (mu4e-autotask-test--unfolded-reply))
             (list attendee)))))))))

(defmacro mu4e-autotask-test--with-rsvp-identity (personal from &rest body)
  "Run BODY with mu4e's personal addresses PERSONAL and RSVP drafts From FROM.
Run inside `mu4e-autotask-test--with-rsvp'."
  (declare (indent 2) (debug (form form body)))
  (let ((personal-var (make-symbol "personal"))
        (from-var (make-symbol "from")))
    `(let ((,personal-var ,personal)
           (,from-var ,from))
       (cl-letf (((symbol-function 'mu4e-personal-addresses)
                  (lambda (&rest _) ,personal-var))
                 ((symbol-function 'mu4e-compose-reply-to)
                  (lambda (to)
                    (mu4e-autotask-test--reply-to to)
                    (message-replace-header "From" ,from-var))))
         ,@body))))

(ert-deftest mu4e-autotask-test-icalendar-uninvited-reply-from-identity ()
  "An RSVP to an invitation not listing the user names the identity it is From.
mu4e may send a reply From the personal address the invitation was sent to,
not the variable `user-mail-address'.  The attendee gnus-icalendar then adds
must name the address and name the RSVP is sent From, in any form of the
header, non-ASCII ones included, and its name, or the variable `user-full-name'
when From has none or it cannot be read beside a non-ASCII mailbox."
  (pcase-dolist (`(,from ,name ,address)
                 '(("Test User <alias@example.com>"
                    "Test User"
                    "alias@example.com")
                   ("alias@example.com (Test User)"
                    "Test User"
                    "alias@example.com")
                   ("alias@example.com (Foo @Bar)"
                    "Foo @Bar"
                    "alias@example.com")
                   ("Other Name <alias@example.com>"
                    "Other Name"
                    "alias@example.com")
                   ("alias@example.com" "Test User" "alias@example.com")
                   ("Jūratė Žukienė <alias@example.com>"
                    "Jūratė Žukienė"
                    "alias@example.com")
                   ("Иван Петров <alias@example.com>"
                    "Иван Петров"
                    "alias@example.com")
                   ("alias@example.com (Jūratė Žukienė)"
                    "Jūratė Žukienė"
                    "alias@example.com")
                   ("Žukienė <alias@žalgiris.lt>"
                    "Test User"
                    "alias@žalgiris.lt")))
    (ert-info
     ((mu4e-autotask-test--case-label "From %s" from))
     (mu4e-autotask-test--with-rsvp
       (let ((user-mail-address "main@example.com"))
         (mu4e-autotask-test--with-rsvp-identity '("me@example.com") from
           (mu4e-autotask-test--accept-recording-content
            (mu4e-autotask-test--uninvited-msg)))
         (let ((reply (mu4e-autotask-test--unfolded-reply)))
           (should
            (string-match-p
             (concat
              "^ATTENDEE;.*CN="
              (regexp-quote name)
              "[;:].*mailto:"
              (regexp-quote address)
              "$")
             reply))
           (should-not (string-match-p "main@example\\.com" reply))))))))

(ert-deftest mu4e-autotask-test-icalendar-unbuilt-reply-discards-draft ()
  "An RSVP whose iTIP reply cannot be built leaves no draft or reply buffer.
It cannot be built when gnus-icalendar builds none, or when the draft has no
From address to name the user by."
  (pcase-dolist (`(,label ,fn ,stand-in ,error-message)
                 `(("No reply built"
                    gnus-icalendar-event-reply-from-buffer
                    ,#'ignore
                    "Cannot build the iTIP reply for this invitation")
                   ("No From" mu4e-compose-reply-to
                    ,(lambda (to)
                       (mu4e-autotask-test--reply-to to)
                       (message-remove-header "From"))
                    "The RSVP draft has no From address")
                   ("From without an address" mu4e-compose-reply-to
                    ,(lambda (to)
                       (mu4e-autotask-test--reply-to to)
                       (message-replace-header "From" "Test User"))
                    "The RSVP draft has no From address")))
    (ert-info
     (label)
     (mu4e-autotask-test--with-rsvp
       (cl-letf (((symbol-function fn) stand-in))
         (should
          (equal
           (should-error
            (mu4e-autotask-test--accept-recording-content
             (mu4e-autotask-test--request-msg)))
           (list 'user-error error-message))))
       (mu4e-autotask-test--should-leave-no-rsvp-buffers)))))

(defun mu4e-autotask-test--accepted-attendees (reply)
  "Return the attendees the iTIP REPLY accepts for, in order.
Each is (CN . ADDRESS), the address in lower case."
  (let ((case-fold-search t))
    (seq-keep
     (lambda (line)
       (when (string-match-p "^ATTENDEE;.*PARTSTAT=ACCEPTED" line)
         (cons
          (progn
            (should (string-match ";CN=\"?\\([^\";:]*\\)" line))
            (match-string 1 line))
          (progn
            (should (string-match ":mailto:\\(.*\\)$" line))
            (downcase (match-string 1 line))))))
     (split-string reply "\r?\n"))))

(ert-deftest mu4e-autotask-test-icalendar-reply-answers-only-as-from ()
  "An RSVP accepts only for the attendee with the address it is From.
Another attendee whose address contains the user's, or whose name is the
user's, is not the user.  Emacs 29 and 30 cannot match an identity given as a
function, as `message-alternative-emails' may be."
  (pcase-dolist (`(,label ,regexp ,rep ,alternative-emails ,accepted)
                 '(("Address ending in the user's"
                    "MAILTO:me@example\\.com"
                    "MAILTO:jome@example.com"
                    nil
                    ("Test User" . "me@example.com"))
                   ("Address starting with the user's"
                    "MAILTO:me@example\\.com"
                    "MAILTO:me@example.community"
                    nil
                    ("Test User" . "me@example.com"))
                   ("Listed after an address ending in the user's"
                    "MAILTO:me@example\\.com"
                    "MAILTO:jome@example.com
ATTENDEE;RSVP=TRUE;PARTSTAT=NEEDS-ACTION;CN=Me:MAILTO:me@example.com"
                    nil
                    ("Me" . "me@example.com"))
                   ("Attendee with the user's address in another URI scheme"
                    "MAILTO:me@example\\.com"
                    "sip:me@example.com"
                    nil
                    ("Test User" . "me@example.com"))
                   ("Listed after the user's address in another URI scheme"
                    "CN=Me:MAILTO:me@example\\.com"
                    "CN=Room 5:sip:me@example.com
ATTENDEE;RSVP=TRUE;PARTSTAT=NEEDS-ACTION;CN=Me:MAILTO:me@example.com"
                    nil
                    ("Me" . "me@example.com"))
                   ("Listed after a misread address ending in the user's"
                    "^ATTENDEE.*"
                    "ATTENDEE;CN=Team:Other:mailto:me@example.com\n\\&"
                    nil
                    ("Me" . "me@example.com"))
                   ("Attendee named as the user"
                    "CN=Me:MAILTO:me@example\\.com"
                    "CN=Test User:MAILTO:other@example.com"
                    nil
                    ("Test User" . "me@example.com"))
                   ("Alternative addresses as a function"
                    "MAILTO:me@example\\.com"
                    "MAILTO:other@example.com"
                    ignore
                    ("Test User" . "me@example.com"))))
    (ert-info
     (label)
     (mu4e-autotask-test--with-rsvp
       (let ((message-alternative-emails alternative-emails))
         (mu4e-autotask-test--accept-recording-content
          (mu4e-autotask-test--transformed-msg regexp rep)))
       (should
        (equal
         (mu4e-autotask-test--accepted-attendees
          (mu4e-autotask-test--unfolded-reply))
         (list accepted)))))))

(ert-deftest mu4e-autotask-test-icalendar-reply-matches-from-in-any-case ()
  "An RSVP answers as its From address listed in another letter case.
The question whether to send From a listed address compares addresses
regardless of case, so the match must too, whatever `case-fold-search' is by
default and in the draft."
  (mu4e-autotask-test--with-rsvp
    (mu4e-autotask-test--without-default-case-fold
      (mu4e-autotask-test--accept-recording-content
       (mu4e-autotask-test--transformed-msg
        "MAILTO:me@example\\.com" "MAILTO:ME@Example.COM")))
    (should
     (equal
      (seq-filter
       (lambda (line) (string-prefix-p "ATTENDEE" line))
       (split-string (mu4e-autotask-test--unfolded-reply) "\r?\n"))
      '("ATTENDEE;RSVP=TRUE;PARTSTAT=ACCEPTED;CN=Me:MAILTO:ME@Example.COM")))))

(ert-deftest mu4e-autotask-test-icalendar-lowercase-mailto-without-case-fold ()
  "An RSVP finds addresses after a lowercase mailto: with case folding off.
It goes to the plain organizer address and asks about the user's other listed
address, even if the draft has its own `case-fold-search'."
  (mu4e-autotask-test--with-rsvp
    (let ((questions nil))
      (mu4e-autotask-test--without-default-case-fold
        (cl-letf (((symbol-function 'mu4e-personal-addresses)
                   (lambda (&rest _) '("other.me@example.com"))))
          (mu4e-autotask-test--dispatch-rsvp
           (mu4e-autotask-test--transformed-msg
            "MAILTO:\\(me\\|org\\)@" "mailto:other.\\1@")
           #'mu4e-autotask-test--choose-accept
           #'mu4e-autotask-test--send-recording-content
           (lambda (prompt)
             (when (string-prefix-p mu4e-autotask-test--from-question prompt)
               (push prompt questions))
             t))))
      (should (equal mu4e-autotask-test--draft-to "other.org@example.com"))
      (should
       (equal
        questions
        (list
         (concat
          mu4e-autotask-test--from-question
          "other.me@example.com, not me@example.com; send the RSVP From "
          "other.me@example.com rather than as a new attendee? "))))
      (should
       (equal
        (mu4e-autotask-test--accepted-attendees
         (mu4e-autotask-test--unfolded-reply))
        '(("Me" . "other.me@example.com")))))))

(ert-deftest mu4e-autotask-test-icalendar-unsent-rsvp-keeps-context ()
  "An RSVP left before composing does not switch the mu4e context.
Neither quitting at the prompt nor a refusal to record the event switches to
the context the reply would be sent in."
  (pcase-dolist (`(,label ,msg-fn ,choice ,target-fn ,error-message)
                 '(("Quit at the prompt"
                    mu4e-autotask-test--request-msg
                    mu4e-autotask-test--choose-quit
                    nil
                    "RSVP cancelled")
                   ("Recording refused"
                    mu4e-autotask-test--recurring-msg
                    mu4e-autotask-test--choose-accept
                    mu4e-autotask-test--nonexistent-target
                    "Cannot record a recurring event with org-gcal")))
    (ert-info
     (label)
     (mu4e-autotask-test--with-rsvp
       (mu4e-autotask-test--with-rsvp-contexts 'ask "Name B"
         (let ((mu4e-autotask-icalendar-event-target-function target-fn))
           (should
            (equal
             (should-error
              (mu4e-autotask-test--dispatch-rsvp
               (funcall msg-fn) choice #'ignore))
             (list 'user-error error-message))))
         (should (equal (mu4e-context-name (mu4e-context-current)) "A"))
         (should (equal message-signature "SIG-A")))))))

(ert-deftest mu4e-autotask-test-icalendar-reply-answers-as-from-among-listed ()
  "An invitation listing two of the user's addresses is answered as From's."
  (mu4e-autotask-test--with-rsvp
    (mu4e-autotask-test--with-rsvp-identity '("main@example.com"
                                              "alias@example.com")
                                            "Test User <alias@example.com>"
      (mu4e-autotask-test--accept-recording-content
       (mu4e-autotask-test--transformed-msg
        "MAILTO:me@example\\.com"
        "MAILTO:main@example.com
ATTENDEE;RSVP=TRUE;PARTSTAT=NEEDS-ACTION;CN=Alias:MAILTO:alias@example.com")))
    (should
     (equal
      (mu4e-autotask-test--accepted-attendees
       (mu4e-autotask-test--unfolded-reply))
      '(("Alias" . "alias@example.com"))))))

(ert-deftest mu4e-autotask-test-icalendar-reply-from-listed-address-question ()
  "An RSVP From an address the invitation does not list asks to send From one.
The invitation lists the user under a personal or alternative address, or the
variable `user-mail-address' of the reply's context, other than the one mu4e
sends the RSVP From, in any form of the From header.  The RSVP asks about each
listed address in turn.  Agreeing sends it From that address, under the From
name, or the variable `user-full-name' when that cannot be read.  Declining all
answers as From, an attendee the invitation does not list: a listed address
may be another's that an unanchored alternative-address regexp mistakes for
the user's."
  (pcase-dolist (`(,label
                   ,answers
                   ,user-address
                   ,personal
                   ,alternative-emails
                   ,listed
                   ,from
                   ,address
                   ,sent-from
                   ,attendee)
                 `(("Personal address"
                    (t)
                    "main@example.com"
                    ("me@example.com")
                    nil
                    ("me@example.com")
                    "Main Name <main@example.com>"
                    "main@example.com"
                    "Main Name <me@example.com>"
                    ("Me" . "me@example.com"))
                   ("Alternative address"
                    (t)
                    "main@example.com"
                    ("main@example.com")
                    "\\`me@example\\.com\\'"
                    ("me@example.com")
                    "Test User <main@example.com>"
                    "main@example.com"
                    "Test User <me@example.com>"
                    ("Me" . "me@example.com"))
                   ("Context's address"
                    (t)
                    "me@example.com"
                    nil
                    "\\`alias@example\\.com\\'"
                    ("me@example.com")
                    "Test User <alias@example.com>"
                    "alias@example.com"
                    "Test User <me@example.com>"
                    ("Me" . "me@example.com"))
                   ("Non-ASCII From mailbox"
                    (t)
                    "main@example.com"
                    ("me@example.com")
                    nil
                    ("me@example.com")
                    "Žukienė <žalia@example.lt>"
                    "žalia@example.lt"
                    "Test User <me@example.com>"
                    ("Me" . "me@example.com"))
                   ("Alias declined"
                    (nil)
                    "main@example.com"
                    ("me@example.com")
                    nil
                    ("me@example.com")
                    "Test User <main@example.com>"
                    "main@example.com"
                    "Test User <main@example.com>"
                    ("Test User" . "main@example.com"))
                   ("Address containing the user's declined"
                    (nil)
                    "me@example.com"
                    ("me@example.com")
                    ,(regexp-opt '("me@example.com"))
                    ("jome@example.com")
                    "Test User <me@example.com>"
                    "me@example.com"
                    "Test User <me@example.com>"
                    ("Test User" . "me@example.com"))
                   ("Address containing the user's declined, alias agreed"
                    (nil t)
                    "main@example.com"
                    ("main@example.com")
                    ,(regexp-opt '("me@example.com"))
                    ("jome@example.com" "me@example.com")
                    "Test User <main@example.com>"
                    "main@example.com"
                    "Test User <me@example.com>"
                    ("Me" . "me@example.com"))
                   ("Address containing the user's and alias declined"
                    (nil nil)
                    "main@example.com"
                    ("main@example.com")
                    ,(regexp-opt '("me@example.com"))
                    ("jome@example.com" "me@example.com")
                    "Test User <main@example.com>"
                    "main@example.com"
                    "Test User <main@example.com>"
                    ("Test User" . "main@example.com"))))
    (ert-info
     (label)
     (mu4e-autotask-test--with-rsvp
       (let ((user-mail-address user-address)
             (message-alternative-emails alternative-emails)
             (asked (seq-take listed (length answers)))
             (questions nil))
         (mu4e-autotask-test--with-rsvp-identity personal from
           (mu4e-autotask-test--dispatch-rsvp
            (mu4e-autotask-test--transformed-msg
             "MAILTO:me@example\\.com"
             (mapconcat
              (lambda (attendee-address) (concat "MAILTO:" attendee-address))
              listed
              "\nATTENDEE;RSVP=TRUE;PARTSTAT=NEEDS-ACTION;CN=Me:"))
            #'mu4e-autotask-test--choose-accept
            #'mu4e-autotask-test--send-recording-content
            (lambda (prompt)
              (if (string-prefix-p mu4e-autotask-test--from-question prompt)
                  (progn
                    (push prompt questions)
                    (pop answers))
                t))))
         (should
          (equal
           (nreverse questions)
           (mapcar
            (lambda (listed-address)
              (concat
               mu4e-autotask-test--from-question
               listed-address
               ", not "
               address
               "; send the RSVP From "
               listed-address
               " rather than as a new attendee? "))
            asked)))
         (should
          (string-match-p
           (concat "^From: " (regexp-quote sent-from) "$")
           mu4e-autotask-test--sent))
         (should
          (equal
           (mu4e-autotask-test--accepted-attendees
            (mu4e-autotask-test--unfolded-reply))
           (list attendee))))))))

(ert-deftest mu4e-autotask-test-icalendar-reply-answers-as-unclassified-from ()
  "An RSVP answers as its From address when listed, though not a personal one.
A hook may send the RSVP From an address mu4e does not class as the user's,
while the invitation also lists one it does."
  (pcase-dolist (`(,label ,personal ,alternative-emails)
                 '(("Other address personal" ("alias@example.com") nil)
                   ("Other address alternative"
                    nil
                    "\\`alias@example\\.com\\'")))
    (ert-info
     (label)
     (mu4e-autotask-test--with-rsvp
       (let ((message-alternative-emails alternative-emails))
         (mu4e-autotask-test--with-rsvp-identity personal
             "Test User <main@example.com>"
           (mu4e-autotask-test--accept-recording-content
            (mu4e-autotask-test--transformed-msg
             "MAILTO:me@example\\.com"
             "MAILTO:alias@example.com
ATTENDEE;RSVP=TRUE;PARTSTAT=NEEDS-ACTION;CN=Main:MAILTO:main@example.com"))))
       (should
        (equal
         (mu4e-autotask-test--accepted-attendees
          (mu4e-autotask-test--unfolded-reply))
         '(("Main" . "main@example.com"))))))))

(defun mu4e-autotask-test--compose-new-running-hooks (to subject)
  "Stand-in for `mu4e-compose-new' that runs `mu4e-compose-mode-hook'.
Leave current a new draft to TO with SUBJECT and a signature, finished as
`mu4e-autotask-test--finish-draft' does."
  (mu4e-autotask-test--make-draft to)
  (message-replace-header "Subject" subject)
  (goto-char (point-max))
  (insert "\n-- \nSIG\n")
  (mu4e-autotask-test--finish-draft))

(defun mu4e-autotask-test--send-template-mml (body attachments)
  "Send a template with BODY and ATTACHMENTS; return the MML parse sent.
The compose runs `mu4e-compose-mode-hook' and the draft is secured as
`mu4e-autotask-test--draft-secure' says.  The attachments go at point, not at
the end, whatever the session's `mml-attach-file-at-the-end'."
  (let ((mu4e-autotask-test--sent nil)
        (mml-attach-file-at-the-end nil))
    (cl-letf (((symbol-function 'mu4e-context-switch) #'ignore)
              ((symbol-function 'mu4e-compose-new)
               #'mu4e-autotask-test--compose-new-running-hooks))
      (mu4e-autotask-test--with-confirmed-send
          #'mu4e-autotask-test--send-recording-mml
        (mu4e-autotask-send-email
         (make-mu4e-autotask-email-template
          :context "ctx"
          :to "to@x"
          :subject "Subj"
          :body body)
         attachments #'ignore)))
    mu4e-autotask-test--sent))

(ert-deftest mu4e-autotask-test-send-email-secured-whole ()
  "Under a crypto policy, the body and attachments follow <#secure>.
mu4e puts the tag at the top of a new message's body, and mml signs or
encrypts only what follows it.  The template's body goes below the tag and
above the signature, ending its line, whether or not it ends in a line
break, and the attachments follow it."
  (pcase-dolist (`(,body ,secure ,mode ,attachments ,parts)
                 '(("Body text"
                    mml-secure-message-sign
                    sign
                    nil
                    ("Body text\n\n-- \nSIG\n"))
                   ("Body text\n"
                    mml-secure-message-sign
                    sign
                    nil
                    ("Body text\n\n-- \nSIG\n"))
                   ("Body text"
                    mml-secure-message-sign
                    sign
                    ("/tmp/file.pdf")
                    ("Body text\n" "/tmp/file.pdf" "\n-- \nSIG\n"))
                   ("Body text"
                    mml-secure-message-encrypt
                    encrypt
                    ("/tmp/file.pdf")
                    ("Body text\n" "/tmp/file.pdf" "\n-- \nSIG\n"))))
    (ert-info
     ((mu4e-autotask-test--case-label "Body %S, secure %S, attachments %S"
                                      body
                                      secure
                                      attachments))
     (mu4e-autotask-test--with-cleanup
       (let* ((mu4e-autotask-test--draft-secure secure)
              (mu4e-compose-mode-hook nil)
              (parsed (mu4e-autotask-test--send-template-mml body attachments)))
         (mu4e-autotask-test--should-secure-all parsed mode)
         (should (equal (mu4e-autotask-test--secured-parts parsed) parts)))))))

(ert-deftest mu4e-autotask-test-send-email-body-first ()
  "Without a <#secure> tag, the body goes first in the message body.
It goes above the text a `mu4e-compose-mode-hook' member put there and the
signature, and the attachments follow it."
  (mu4e-autotask-test--with-cleanup
    (let ((mu4e-autotask-test--draft-secure nil)
          (mu4e-compose-mode-hook '(mu4e-autotask-test--greeting-hook)))
      (should
       (equal
        (mapcar
         #'mu4e-autotask-test--mml-part-summary
         (mu4e-autotask-test--send-template-mml "Body text" '("/tmp/file.pdf")))
        '("Body text\n" "/tmp/file.pdf" "GREETING\n\n-- \nSIG\n"))))))

(ert-deftest mu4e-autotask-test-send-email-cancel ()
  "Declining the send discards the modified draft without a second prompt.
The compose buffer has been modified by the inserted body, so the real
`message-kill-buffer' would normally ask \"kill anyway?\"; declining the send
must suppress that and kill the buffer outright, then signal `user-error'."
  (let ((tmpl
         (make-mu4e-autotask-email-template
          :context "ctx"
          :to "to@x"
          :subject "Subj"
          :body "Body text"))
        (buf nil))
    (cl-letf (((symbol-function 'mu4e-context-switch) #'ignore)
              ((symbol-function 'mu4e-compose-new) #'ignore)
              ((symbol-function 'message-goto-body) #'ignore)
              ((symbol-function 'message-field-value)
               #'mu4e-autotask-test--message-subject)
              ((symbol-function 'y-or-n-p) #'mu4e-autotask-test--refuse-send)
              ((symbol-function 'yes-or-no-p)
               #'mu4e-autotask-test--unexpected-prompt))
      (with-temp-buffer
        (setq buf (current-buffer))
        (should-error
         (mu4e-autotask-send-email tmpl nil #'ignore)
         :type 'user-error)))
    (should-not (buffer-live-p buf))))

(ert-deftest mu4e-autotask-test-do-send-email-confirm ()
  "`mu4e-autotask-do-send-email' confirms, wires SUCCESS-FN, and sends.
This is the entry point for action functions that compose a message themselves
and then want the same confirm-and-send behavior."
  (let ((events nil))
    (with-temp-buffer
      (mu4e-autotask-test--send-confirmed
       (lambda ()
         (push 'send events)
         (mu4e-autotask-test--run-sent-hooks))
       (lambda () (push 'success events))))
    (should (equal (nreverse events) '(send success)))))

(ert-deftest mu4e-autotask-test-do-send-email-decline ()
  "Declining the send discards the compose buffer and signals `user-error'."
  (let ((buf nil)
        (sent nil))
    (cl-letf (((symbol-function 'message-field-value)
               #'mu4e-autotask-test--message-subject)
              ((symbol-function 'y-or-n-p) #'mu4e-autotask-test--refuse-send)
              ((symbol-function 'message-send-and-exit)
               (lambda () (setq sent t))))
      (with-temp-buffer
        (setq buf (current-buffer))
        (should-error
         (mu4e-autotask-do-send-email "to@x" #'ignore)
         :type 'user-error)))
    (should-not sent)
    (should-not (buffer-live-p buf))))

(ert-deftest mu4e-autotask-test-do-send-email-success-fn-error-contained ()
  "Defer a SUCCESS-FN error until mu4e has restored the window layout."
  (should
   (equal
    (mu4e-autotask-test--send-warnings
     #'mu4e-autotask-test--failing-success-fn)
    (mu4e-autotask-test--follow-up-warnings "Recording failed"))))

(ert-deftest mu4e-autotask-test-do-send-email-success-fn-quit-contained ()
  "A quit in SUCCESS-FN becomes a warning, not an aborted cleanup.
`quit' is not an `error' subtype, so without an explicit handler an interrupt
during the follow-up action would escape `message-sent-hook' and leave the
sent message in a re-sendable compose buffer."
  (should
   (equal
    (mu4e-autotask-test--send-warnings
     #'mu4e-autotask-test--quitting-success-fn)
    (mu4e-autotask-test--follow-up-warnings "Quit"))))

(defun mu4e-autotask-test--fail-send ()
  "Stand-in for `message-send-and-exit' whose send fails."
  (error "Sending failed"))

(ert-deftest mu4e-autotask-test-do-send-email-resend-runs-success-fn ()
  "A resend after a failed send still runs SUCCESS-FN, once.
The failed send leaves the compose buffer live with its sent hook, which a
resend from it runs."
  (let ((calls 0))
    (with-temp-buffer
      (should
       (equal
        (should-error
         (mu4e-autotask-test--send-confirmed
          #'mu4e-autotask-test--fail-send (lambda () (cl-incf calls))))
        '(error "Sending failed")))
      (should (zerop calls))
      (mu4e-autotask-test--run-sent-hooks)
      (should (= calls 1)))))

(ert-deftest mu4e-autotask-test-do-send-email-success-fn-runs-once ()
  "SUCCESS-FN runs once, however often the message is sent from the buffer.
A sent compose buffer is only buried, keeping its sent hook, and a confirmed
resend from it runs the hook again."
  (let ((calls 0))
    (with-temp-buffer
      (mu4e-autotask-test--send-confirmed
       #'mu4e-autotask-test--run-sent-hooks (lambda () (cl-incf calls)))
      (mu4e-autotask-test--run-sent-hooks)
      (should (= calls 1)))))

(ert-deftest mu4e-autotask-test-do-send-email-failing-success-fn-runs-once ()
  "SUCCESS-FN that signals still runs only once.
A resend must not repeat a follow-up that failed partway, such as an event
appended but not posted."
  (let ((calls 0))
    (should
     (equal
      (mu4e-autotask-test--queued-warnings
        (with-temp-buffer
          (mu4e-autotask-test--send-confirmed
           #'mu4e-autotask-test--run-sent-hooks
           (lambda ()
             (cl-incf calls)
             (mu4e-autotask-test--failing-success-fn)))
          (mu4e-autotask-test--run-sent-hooks)))
      (mu4e-autotask-test--follow-up-warnings "Recording failed")))
    (should (= calls 1))))

;;; Meta tests

(defconst mu4e-autotask-test--repo-root
  (file-name-directory
   (or load-file-name buffer-file-name (expand-file-name "./")))
  "Repository root directory, captured at test-file load time.
Used by repo-level meta tests that read project files (Eask,
`mu4e-autotask.el', NEWS) by name.")

(defun mu4e-autotask-test--read-repo-file (relative-name)
  "Return the contents of RELATIVE-NAME under the repository root."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name relative-name mu4e-autotask-test--repo-root))
    (buffer-string)))

(ert-deftest mu4e-autotask-test-meta-version-strings-agree ()
  "Test that the package version is consistent across all sites.
The `Eask' file's `(package ...)' form, `mu4e-autotask.el's `;; Version:'
header, and the `NEWS' top-section heading must all report the same
version; drift between them leads to MELPA/Eask metadata inconsistencies
at release time and to changelog/release-state confusion."
  (let* ((eask-content (mu4e-autotask-test--read-repo-file "Eask"))
         (el-content (mu4e-autotask-test--read-repo-file "mu4e-autotask.el"))
         (news-content (mu4e-autotask-test--read-repo-file "NEWS"))
         (eask-version
          (and
           (string-match
            "(package[ \t\n]+\"[^\"]+\"[ \t\n]+\"\\([^\"]+\\)\"" eask-content)
           (match-string 1 eask-content)))
         (el-version
          (and (string-match "^;;[ \t]+Version:[ \t]+\\(\\S-+\\)" el-content)
               (match-string 1 el-content)))
         (news-version
          (and (string-match
                "^\\* Changes in mu4e-autotask \\(\\S-+\\)" news-content)
               (match-string 1 news-content))))
    (should (stringp eask-version))
    (should (stringp el-version))
    (should (stringp news-version))
    (should (equal eask-version el-version))
    (should (equal eask-version news-version))))

(provide 'mu4e-autotask-test)

;; Local Variables:
;; package-lint-main-file: "mu4e-autotask.el"
;; End:

;;; mu4e-autotask-test.el ends here
