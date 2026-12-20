# Clinedi

Clinedi is a portable Common Lisp line editor for terminal applications. It
separates a Unicode-aware incremental editor from its blocking terminal
frontend, so applications can either feed it semantic events or use it as a
complete interactive input loop.

The editor handles:

- extended grapheme clusters
- terminal-cell layout
- wrapped multiline input
- history navigation
- bracketed paste
- completion presentation
- syntax-highlighting callbacks
- ghost-text suggestions

The application owns shell parsing, completion policy and history persistence.

## Editor snapshots and modal sessions

Use `line-editor-snapshot` and `line-editor-restore` to suspend completion
previews without losing history traversal, its saved draft, or the cursor.
Snapshots are reusable and own their text and history copies. Use
`line-editor-history-navigating-p` to inspect traversal and
`line-editor-replace-history` to replace bounded history while restoring the
original draft. Persist history in the application.

Create a `selection-session` with `make-selection-session`. Supply opaque
`:items`, an `:identity-key`, an `:identity-test`, and a string-valued
`:search-key`. Enable `:search-p` for case-insensitive, whitespace-separated
query terms. Use `selection-session-handle-event` in an existing event loop,
or `run-selection-session` with transport and presentation callbacks.

Read `selection-session-selector` for navigation and viewport state, and
`selection-session-query` for the current query. Replace candidate snapshots
with `selection-session-replace-items`; select a stable designator with
`selection-session-select-id`. Candidate labels may coincide without losing
selection identity.

For the modal loop, supply `:read-event`, `:input-ready-p`, `:poll-interval`,
`:refresh`, `:paint`, and optionally `:call-with-lock`. Query pending resizes
in `:refresh`. Return true after repainting there to omit a duplicate paint.
The loop queries it before readiness and again before event handling.
`:on-event` receives `(event selector)` and returns NIL for default handling,
`:continue`, `(:accept value)`, or `(:cancel)`. Handle `:poll` for background
updates. Keep titles, hints and application-specific actions in the callbacks.
`:on-close` runs on every exit, including a failed `:on-open`.

## Buffered transports and native modes

Use `stream-terminal-create` for buffered stream input and trusted presentation
output. Call `terminal-start`, `terminal-read-event`, `terminal-input-ready-p`,
`terminal-write`, `terminal-flush`, and `terminal-stop`. Plain bursts become one
`:insert` event; multiline bursts become sanitized `:paste` events. Mixed input
retains pending characters between reads. Configure a custom `:event-decoder`
with `(stream &key escape-delay)` and an `:event-prefix-p-function` when an
application-defined prefix must precede multiline-paste classification.
Use `read-paste-burst` to implement literal-paste bindings with explicit idle
and character limits. Choose styling with `:styling-p-function`.

Load the optional `clinedi/posix` system on SBCL, then instantiate
`posix-terminal` with `:input-stream`, `:output-stream`, and
`:input-file-descriptor`. Check the descriptor rather than the stream wrapper
for interactive mode. Read native dimensions with `terminal-file-descriptor-size`.
The transport falls back to line events for non-TTY input. Startup and shutdown
are idempotent. Failed activation rolls back partial protocols and native mode;
shutdown attempts every cleanup and reports the first failure as `terminal-error`.
For another native backend, implement `terminal-capture-input-mode`,
`terminal-activate-input-mode`, and `terminal-restore-input-mode` on a subclass.

For fullscreen output, call `terminal-enter-alternate-screen` after startup.
A return value of `:pending` means you must continue reading events. Check the
status again after each `:terminal-state-changed` event. Use
`frame-painter-paint` with `:terminal` only after `:active`. If you receive
`:unsupported`, no screen is available. Call `terminal-leave-alternate-screen`
on exit, even if acquisition is pending. You can acquire another screen in the
same session. Invalidate the painter before drawing on it.

Use the same terminal object and serialize reads, writes, and lifecycle calls.
The terminal must deliver report replies before the primary DA reply that ends
each batch. Clinedi waits for that reply before issuing another batch, even
after cancellation or restart on the same object. If a batch has no DA reply
within one second, keep reading events to start fullscreen without further
queries. Late replies are discarded until DA. If mode 1049 is unknown or
unreported, Clinedi assumes the usual alternate screen switch works and pairs
it with a restore on exit. It skips optional screen modes in this case.
An already active or permanently disabled buffer, or an explicit indication
that the switch failed, gives `:unsupported`. A query write or flush failure signals
`terminal-error`. Clinedi cannot tell whether the terminal will reply, so
restart and line reads fail on that object. Use a fresh transport with a
separate input stream. Do not hand input to another reader while a reply may
still arrive. Fallback and concealed line reads signal `terminal-error` before
reading if a reply is outstanding. Route CSI input through `read-event` if you
provide a custom event decoder. Do not send separate DA queries or change
modes owned by Clinedi during the session.

Clinedi restores the native mode and the reported values of the VT modes it
changes. It uses 1049 to preserve the primary screen, cursor, and rendition.
1049 uses the terminal's cursor-save slot, so a preceding DECSC save is outside
this guarantee. Clinedi sets Kitty keyboard flags for the current buffer
without pushing or popping the flag stack. It does not set the title or the
default colors or use their save stacks. For themed screens, apply rendition
to the row text and pass `:base-rendition` to the painter for the erased cells.

`terminal-read-concealed-line` reads one secret line, such as an API key, with
echo off: it turns echo off through `terminal-disable-input-echo`, reads the
line, strips a bracketed-paste wrapper, and restores the mode exactly once, also
when the read fails. When echo cannot be turned off on an interactive
descriptor it signals `terminal-error` before reading anything.

Call `terminal-current-size` for rows and columns with per-dimension fallbacks:
native adapter dimensions, interactive `tput`, `LINES`/`COLUMNS`, then defaults.
Pass `:file-descriptor` for native lookup and `:terminal-io` for the `tput`
interactivity check. Customize `:default-rows` and `:default-columns` as needed.
Without a native adapter, use the remaining fallbacks; pass
`:file-descriptor nil` to skip native lookup.

## Loading

Clinedi is an ASDF system. It uses
[cl-colorist](https://github.com/lambda-symbolics/cl-colorist) for ANSI text styling
and control-sequence parsing, and
[trivial-gray-streams](https://github.com/trivial-gray-streams/trivial-gray-streams)
for its streams.

```lisp
(ql:quickload :clinedi)
```

For local Quicklisp development, either place the checkout directly below
`~/quicklisp/local-projects/`, or add its parent directory before registering
local projects:

```lisp
(pushnew #P"/root/common-lisp/"
         ql:*local-project-directories*
         :test #'equal)
(ql:register-local-projects)
```

## Lisp source layout

On SBCL, load `clinedi/lisp-layout` to display compact Lisp source:

```lisp
(asdf:load-system "clinedi/lisp-layout")
(clinedi:lisp-source-layout "(defun square (x) (* x x))" 40)
```

The function changes whitespace between tokens without reading or evaluating
the source. Multiline or unbalanced input is returned verbatim. The column
count guides line breaking; individual tokens may exceed it. Use
`(asdf:test-system "clinedi/lisp-layout")` to run the layout checks.
## Incremental editor

```lisp
(let ((editor (clinedi:make-line-editor :history '("git status"))))
  (clinedi:line-editor-handle-event editor '(:insert "echo 猫"))
  (clinedi:line-editor-handle-event editor :left)
  (clinedi:line-editor-text editor))
```

`line-editor-handle-event` accepts semantic editing events and returns an
action plus an optional payload. This API is suitable for event-driven terminal
UIs that own their repaint loop.

For application-owned transcript viewports, `read-event` also decodes Page Up
and Page Down as `:page-up` and `:page-down`, Ctrl-Page Up and Ctrl-Page Down
as `:previous-section` and `:next-section`, Ctrl-Home and Ctrl-End as
`:scroll-top` and `:scroll-bottom`, SGR mouse wheel reports as `(:scroll -1)`
or `(:scroll 1)`, an SGR left-button press as `(:click column row)`, motion
while it is held as `(:drag column row)` and its release as
`(:release column row)`, all with one-based coordinates. Other buttons, and
motion without a button, decode as `:ignore`.
Handle these in the application's viewport before dispatching to the editor.
Enable mouse reporting only while that viewport owns the terminal.

- `:end-of-input` represents Ctrl-D and follows the usual delete-or-EOF behavior
- `:stream-end` represents physical stream EOF; handling it returns the
  `:end-of-input` action and keeps partial text
- `:insert-newline` adds an explicit newline
- Arrow events return `:up` or `:down` so event-driven callers can invoke
  `line-editor-move-vertical` with their current terminal width and prompt
  width, falling back to explicit history events when it reports no adjacent
  visual row

Pass `:auto-pair-p t` to insert matching `)`, `]`, and `}` when typing opening
braces, with the cursor between them. Type a closing brace to move over one
already at the cursor. Backspace between an empty pair deletes both braces.
An odd number of preceding backslashes escapes a typed brace.

Pass `:history-match-function` to the constructor to filter those history
events. The function receives the complete draft captured when traversal begins
and each candidate entry. Down past the newest match restores that draft and
its original cursor. An empty draft traverses every entry.

`:history-limit` and `:history-character-limit` bound the resident history;
the newest entry always stays. An application that keeps its complete history
elsewhere passes `:history-older-function`, or sets
`line-editor-history-older-function`. When traversal, filtered or not, passes
the oldest resident entry, the function receives the resident entry count and
returns the entries just older than them, oldest first, or `nil` when none
remain. Entries it loads stay navigable until traversal ends.

Pass `:word-delimiter-mode-p t` to make word movement and word deletion stop at
delimiters as well as whitespace. The default delimiter list is `-`, `_`, `/`,
`.`, and `:`; override it with `:word-delimiters`.
`line-editor-toggle-word-delimiter-mode` and the built-in
`:toggle-word-delimiter-mode` command switch the mode while an editor is active.

`read-event` maps these sequences to the same commands:

- Ctrl-U becomes `:kill-line`, deleting text before the cursor and moving it to
  the start of the buffer
- Ctrl-K becomes `:kill-to-end`, deleting text after the cursor
- Ctrl-Left, Alt-Left, and ESC `b` become `:word-left`
- Ctrl-Right, Alt-Right, and ESC `f` become `:word-right`
- Ctrl-W, Ctrl-Backspace, ESC Backspace, and ESC DEL become `:kill-word`
- ESC `d` becomes `:kill-word-right`
- A Ctrl-letter combination without an editing meaning, such as Ctrl-T,
  becomes `(:control #\t)` with the lowercase letter, for the application
  to bind

## Programmable keymaps

Clinedi decodes terminal input into semantic events, then resolves each event
through the editor's keymap. `default-line-editor-keymap` returns a fresh map
with the standard behavior, so an application can customize its own copy:

```lisp
(defparameter *application-keymap*
  (clinedi:default-line-editor-keymap))

;; Give Up and Down unconditional history behavior.
(clinedi:keymap-bind *application-keymap* :up :history-previous)
(clinedi:keymap-bind *application-keymap* :down :history-next)

(clinedi:edit-line "> " :keymap *application-keymap*)
```

Ctrl-Space decodes to `:focus-next`, and so does Ctrl-Tab where the terminal
reports it. The default keymap leaves it unbound, for a host that moves focus
between panes.

A binding maps an event to a built-in semantic command, a function, or a
non-keyword fbound symbol. Custom commands receive the editor and the original
event, and return the same action and optional payload pair as
`line-editor-handle-event`. They can call `line-editor-execute-command` to reuse
built-in behavior. `line-editor-command-for-event` exposes resolution separately
for event loops that need to inspect a command before executing it.

In `edit-line`, Home and End move to the editable edges of the current visual
row. In your own event loop, resolve the event and let completion handle the
command first. For a resolved `:home` or `:end`, call
`(line-editor-move-row-boundary editor command :columns columns :prompt-width width)`.
Pass the current terminal width and the cell width of the final editable prompt
line. Use zero if the prompt is on a separate row. Handle the command even if
the function returns `nil`, which means that the cursor was already at the edge.
Without screen geometry, `line-editor-execute-command` moves to the start or end
of the whole buffer.

Keymaps support parent fallback. For a compound event such as
`(:insert "x")`, lookup checks that exact event, then `:insert`, before moving
to the parent. `keymap-unbind` removes a local binding and reveals its parent;
binding an event to `nil` masks the parent. `copy-keymap` copies every map and
binding table in the parent chain, while `keymap-bindings` returns a detached
snapshot of one map's local entries.

## Candidate selection

`clinedi:selector` is application-neutral navigation and viewport state for
pickers and interactive completions. Candidate values are opaque, so an
application can use strings for file completion, model records for a picker,
or any other values while retaining control of filtering, labels, styling and
acceptance policy.

A selector can arrange candidates vertically or in a row-major grid that
measures candidate cell widths against the available terminal width.

- Arrow keys navigate that geometry
- Tab and Shift-Tab cycle candidates forward and backward
- Enter accepts
- ordinary editing input dismisses the chooser while returning the selected
  value
- in a selection session, pointer events answer nothing: a click, drag,
  release or wheel step leaves the choice open

```lisp
(let ((selector (clinedi:make-selector
                 :items '("source/" "source/main.lisp")
                 :arrangement :grid)))
  (clinedi:selector-arrange selector 80
                           :width-function #'clinedi:text-cell-width)
  (clinedi:selector-handle-event selector :history-next)
  (clinedi:selector-selected-item selector))
```

## Input pump

A multi-threaded program reads its terminal on one thread and still needs
modal pickers that take the keyboard for a while. `clinedi:make-input-pump`
creates that reader from a non-blocking `:ready-function` and a
`:step-function` that reads and handles one event (returning `:stop` ends the
reader). `input-pump-call-with-exclusive-input` gives a modal function sole
ownership of the terminal: on the reader thread it runs in place, elsewhere it
pauses and joins the reader and restarts it afterwards. Pauses nest; only the
outermost one stops and restarts the thread, and `:startable-p-function` can
veto a restart while the program shuts down.

```lisp
(let ((pump (clinedi:make-input-pump
             :ready-function (lambda () (terminal-input-ready-p terminal))
             :step-function (lambda () (handle (terminal-read-event terminal))))))
  (clinedi:input-pump-start pump)
  (clinedi:input-pump-call-with-exclusive-input
   pump (lambda () (run-picker terminal)))
  (clinedi:input-pump-stop pump))
```

## Pasted paths

Terminals paste a dragged file as its path, quoted or escaped as a shell would
read it, or as a `file://` URL. `clinedi:pasted-path` returns the local path
such a paste names, decoding percent-escaped UTF-8 in a file URL, or `nil` when
the text is not one path; `pasted-path-token` only reads the shell quoting.

## Blocking frontend

`clinedi:edit-line` owns key decoding and repainting while delegating terminal
raw mode, terminal size, completion, highlighting and suggestions to callbacks.
This keeps terminal policy and application semantics outside the library. The
terminal-size callback is refreshed while input is active, so wrapped text,
ghost suggestions and completion layouts follow terminal resizes. Pass
`:keymap` to customize command dispatch.

Ambiguous completions open a live selector below the edited text. The default
`:completion-arrangement :grid` fits as many measured columns as the terminal
width permits and collapses to a vertical list in narrow terminals. Callers can
request `:vertical` explicitly.

`live-region-append-and-present` appends and replacement-repaints in one
terminal write and flush for streaming applications. An optional `maximum-rows`
keeps long multiline content inside a cursor-following viewport while retaining
the complete presentation for later repainting. `live-region-resize` reconciles
the painted rows with terminal reflow before retracting them. Pass
`:repaint-p nil` when the application will immediately call
`live-region-present`.

Applications that manage their own presentation can use `clinedi:screen-window`
to obtain grapheme-safe start, end, and cursor indexes for the same bounded
multiline viewport behavior.
Use `clinedi:text-cell-prefix` to clip plain text on grapheme boundaries.
`clinedi:text-cell-fit` also adds spaces to fill the requested width. Pass
`:alignment :right` to put the padding before the clipped text.

## Transcript viewport

`clinedi:make-transcript-viewport` holds a scrollable transcript for a
fullscreen application. `transcript-viewport-append` adds plain text, its
styled display, and optional `(start end action)` click regions such as
cl-termdown's widget regions. Chunks stay unwrapped and each wrapped row
remembers the characters it shows, so `transcript-viewport-resize` reflows
the whole transcript while keeping the same first visible line.

For width-dependent layouts, pass `:layout-function` on append or replacement.
The callback receives the new width and returns plain text, styled display,
and click regions. Keep original source in the callback instead of hardwrapped
rows; it runs once per width change, never during unchanged paints. Initial
text and display already use the current width. Declare retained source size
with `:source-characters` so eviction accounts for it. A callback failure
leaves the previous layout available.

`transcript-viewport-layout` fits the viewport to a height, optionally
counting unfinished rows shown after it, and returns the first visible row;
`transcript-viewport-row-display` returns each row's trusted display and
`transcript-viewport-row-text` its plain characters.
Use `transcript-viewport-chunk-count` to count the resident chunks. Read the
text or tag by index with `transcript-viewport-chunk-text` or
`transcript-viewport-chunk-tag`. Index zero refers to the oldest chunk.
`transcript-viewport-scroll`, `-scroll-to-top`, `-follow` and `-page-rows`
move it, and following resumes at the newest output.
`transcript-viewport-jump` moves to the nearest row a predicate accepts, such
as a message header; with `:align :end` it instead shows the section that row
opens ending on the bottom row, and steps from the section under that row.
When the caller identifies sections by chunk, use
`transcript-viewport-jump-tagged` with a predicate of `(tag text)`. It aligns
accepted chunks by their last nonempty row, including chunks taller than the
window. Other chunks provide no jump targets and do not extend a section.
`transcript-viewport-hit` maps a mouse position to the click region action,
the chunk text, and the character index under it.
`transcript-viewport-selection-start` begins a selection at a mouse position,
`-selection-extend` stretches it to another, `-selection-text` returns the
plain characters it covers, and `-selection-clear` ends it. While a selection
lasts, `transcript-viewport-row-display` shows the selected characters of a
row in reverse video.
For drag autoscroll, use `transcript-viewport-selection-edge` to check the
pointer's direction and `transcript-viewport-selection-autoscroll` to move
one row and extend the selection. The caller schedules each step.
`transcript-viewport-checkpoint` and `-rollback` undo appends and scrolling
when painting fails.
Use `transcript-viewport-replace` to replace a resident chunk by its `EQUAL`
tag. Supply the new text, display and click regions. The return value is true
if the tag is resident and `NIL` otherwise. Take a checkpoint before you
publish the replacement so you can undo it and any evictions if painting fails.

For streaming output, pass `:start` and supply only the new suffix. Count plain
characters from zero. Cut at zero or just after a newline where the style has
been reset. Use independent styles and relative click offsets in the suffix.
Both sets of regions must be in order and must not overlap. If the cut falls
inside a region, replace the whole chunk instead.

To replace a range, call `transcript-viewport-splice` with the destination
viewport, the first tag and a viewport that contains the replacement chunks.
Use `:count` to specify how many chunks to remove. The default is one.
Use zero to insert before the tag or an empty viewport to delete a range.
The return values are true and the removed tags in transcript order, or
`NIL` and `NIL` if the tag is missing. Only evictions due to the character
limit result in calls to the eviction function.

For history paging, call `transcript-viewport-prepend` with the active
viewport and an older page rendered in another viewport. It copies the page,
keeps the first visible row when possible and removes chunks from the newer
edge if needed. It returns the viewport, the kept page's tags, and the
removed tags, both in transcript order. Handle those removals separately from
the callback for eviction at the older edge. Pass `:extra-rows` for any rows
outside the transcript in the current layout.

A long-running application bounds the transcript with
`:character-limit`. Past it, the oldest chunks are evicted down to three
quarters of the limit; the newest chunk always stays, and a scrolled view
keeps its first visible row. The resident text, displays and wrapped rows
count towards the limit, as does each click region. Give each chunk a `:tag`
when appending, and an `:evict-function` that receives each evicted chunk's
tag, so the application can offer the evicted output again from its own
history. `transcript-viewport-last-tag` reads and replaces the newest chunk's
tag; `transcript-viewport-evicted-count` and `-resident-characters` report
what eviction removed and what remains.

`clinedi:make-frame-snapshot` copies a sequence of trusted string rows with
`:height` and `:width`, both positive integers. A `frame-snapshot` is opaque and
logically immutable. Excess rows are dropped, missing rows are blank, and width
records geometry without clipping text. Read dimensions with
`frame-snapshot-height` and `frame-snapshot-width`; `frame-snapshot-rows` returns
a fresh vector of fresh strings.

`frame-snapshot-delta` takes a snapshot and a previous snapshot (or `nil`) and
returns two values: indexed rows and a complete flag. Indexed rows are fresh
`(zero-based-index text)` lists in increasing order. Missing or differently sized
baselines require a complete frame, omitting blank rows. Incremental deltas
include changed-to-blank rows. `frame-snapshot-apply` takes a previous snapshot
and indexed rows with `:height`, `:width`, and `:complete-p`, returning a new
snapshot. Complete frames start blank. Incremental frames return `nil` without a
matching baseline. High indices are ignored and duplicate indices use the last
text. Validate wire data and resource limits in the application before applying
trusted rows. Accessors, deltas, and applied snapshots do not share mutable
strings or containers with their inputs.

`clinedi:make-frame-painter` paints such a screen. `frame-painter-paint`
takes trusted display rows, the screen height and width, the cursor position
and visibility, and a write function. Write and flush the complete control string
once. Each frame is bracketed by DEC 2026 synchronized-output controls, including
its cursor and autowrap changes. Rows are drawn at absolute positions with
autowrap disabled; only changed rows are rewritten. A failed write, size change
or `frame-painter-invalidate` makes the next frame repaint completely.
`frame-painter-frame` returns fresh copies of the rows last written. Complete
repaints include every row, including blanks, and a nonlocal exit during control
generation or writing invalidates the previous frame.

## Semantic prompt markers and xterm controls

`clinedi:semantic-prompt-marker-sequence` returns OSC 133 controls for terminal
shell integration:

- `:prompt-start`, with `:redraw-p nil` adding `redraw=0` for applications
  that repaint their own prompt after a resize
- `:input-start`
- `:execution-start`
- `:command-finished`, with a nonnegative `:status` defaulting to zero

`clinedi:window-title-sequence` returns the OSC 0 window title control with
control characters removed and newlines joined. `clinedi:default-color-sequence`
takes `:foreground` or `:background` and a Colorist RGB color and returns the
OSC 10 or 11 control setting that terminal default;
`clinedi:default-color-reset-sequence` returns the OSC 110 or 111 control
restoring it. Every control ends with ST.

For a fullscreen viewport, `clinedi:alternate-screen-enter-sequence` and
`clinedi:alternate-screen-leave-sequence` switch to and from the alternate
screen buffer, and `clinedi:mouse-reporting-enable-sequence` and
`clinedi:mouse-reporting-disable-sequence` turn SGR button and drag reports on
and off, which `read-event` decodes as `:click`, `:drag`, `:release` and
`:scroll` events.

`clinedi:make-mode-tracking-output-stream` wraps an output stream, such as the
socket a remote session's output arrives on, and forwards everything unchanged
while recognizing the modes that output imposes: alternate screen, mouse
reporting, mouse drag reporting, SGR mouse encoding, bracketed paste, hidden cursor, disabled autowrap,
synchronized output, and OSC 10 or 11 default colors. Controls split across writes are
still recognized. `mode-tracking-output-stream-imposed-modes` lists the modes
currently held, and `mode-tracking-output-stream-restore` writes the controls
returning each to its default, so a dropped connection never leaves the local
terminal in the remote application's state. The stream is built on
trivial-gray-streams.

The application chooses when these trusted controls are written and flushed.

## Progress bars

Call `clinedi:progress-bar-spans` with a track width and a half-open fill range
in cells. The result is a list of `(style . text)` spans. Choose `:appearance`
from `:line` (the default), `:block`, `:equals`, `:hash` or `:dot`. Pass
`:track-style` and `:fill-style` to label the spans for your renderer.
`:bracketed-p t` adds two cells in the track style. `:marker-at` inserts one
cell in `:marker-style` at a track boundary from zero to the track width.

## Web URLs and hyperlinks

`clinedi:url-ranges` returns the character ranges of the `http` and `https`
URLs in a string. A URL runs to whitespace or a bracketing character and sheds
trailing sentence punctuation and unbalanced closing brackets.
`clinedi:url-at` returns the URL covering a character offset, and
`clinedi:web-url-p` accepts a string that is exactly one URL.

`clinedi:ansi-hyperlink` wraps text in an OSC 8 hyperlink, and
`clinedi:ansi-link-urls` links every URL in a string to itself. Both leave the
visible text unchanged, so `ansi-strip` and `wrap-styled-text` treat the result
like the plain string; wrapped rows reopen the link. Targets that are not
printable ASCII stay unlinked, and neither function emits controls while
`*presentation-enabled*` is false.

`clinedi:program-status-sequence` builds an OSC 7501 Program Status Protocol
report for an application, either about the program itself or about an
independent record such as `jobs/1234`. Titles and messages lose their control
characters and are truncated at whole UTF-8 characters to 192 and 2048 octets.
A `clinedi:program-status-records` set keeps up to 63 records:
`program-status-records-update` returns the controls that clear removed records
and send changed ones, and `program-status-records-replay` resends the working
records after an OSC 133 prompt start has expired them.

## Development

```sh
./script/bootstrap
./script/check
./script/check --fix
```

`./script/check` runs the tests on CCL and SBCL through `./check`, then checks
the source with [cheque](https://github.com/lambda-symbolics/cheque) as
`cheque.sexp` configures it. `--fix` skips the tests and repairs what cheque
can repair. cheque and its tools are development dependencies: `checks/qlfile`
lists them, and the check installs them on first use into
`~/.cache/cheque/tools/`. `./check` runs only the tests.

Part of the [Lambda Symbolics library shelf](https://www.lambda-symbolics.com/libraries).
