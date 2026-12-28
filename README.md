# ui-backend-iup

`ui-protocol` backend that shows a program in native widgets through IUP 4 (`cl-stack-iup`): Win32 on Windows, Cocoa on macOS, GTK 3 on Linux. Slice U2 of [ui.md](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/ui.md).

Needs `ui-protocol` 0.23.0 and `cl-stack-iup` 4.0.0.8. Loading the system loads the IUP library; no `load-*` call is needed.

## Example

```lisp
(asdf:load-system "ui-backend-iup")

(defpackage #:counter
  (:use #:cl)
  (:local-nicknames (#:ui #:ui-protocol) (#:backend #:ui-backend-iup)))
(in-package #:counter)

(defclass counter () ())

(defmethod ui:ui-init ((program counter)) 0)

(defmethod ui:ui-update ((program counter) count message)
  (ecase message
    (:increment (1+ count))
    (:reset 0)))

(defmethod ui:ui-view ((program counter) count)
  (list (ui:window
         (list (ui:text (format nil "Count: ~D" count) :key "count")
               (ui:stack (list (ui:button "Add one" :key "add" :on-click :increment)
                               (ui:button "Reset" :key "reset" :on-click :reset
                                                  :enabled (plusp count)))
                         :key "buttons" :direction :horizontal :gap :s))
         :key "main" :title "Counter")))

;; Returns the last model when the window is closed.
(ui:run-ui (make-instance 'counter) :backend (backend:make-iup-backend))
```

## API

Package `ui-backend-iup`.

| Symbol | What |
|--------|------|
| `iup-backend` | The backend class. Initargs `:show`, `:native-dialogs`. |
| `make-iup-backend` `&key (show t) (native-dialogs show)` | A new backend. Does not open IUP: `backend-start` does. |
| `iup-backend-show`, `iup-backend-native-dialogs-p` | Readers of the two options. |
| `iup-native-handle` `run key-path &key (part :control)` | The `Ihandle*` of a mounted node's part: `:control`, `:outer`, `:container`, `:label`, `:note` (the lines under a field), or `:viewport` (the scrollbox of a window, a dialog or an alert). `NIL` when no node is there or it has no such part. UI thread only (`ui-wrong-thread` otherwise). |
| `iup-control-class` `backend node` | Generic. The IUP class of the node's `:control`, a string; `NIL` for a node the backend does not show. Specialise it on a subclass to map a class to another IUP control. |
| `iup-work-areas` `backend` | Generic (0.4.0). The work areas of the monitors, a list of `(x y width height)` in pixels, the main monitor's first. No window grows larger than the one it is on. Specialise it on a subclass to keep windows smaller. |
| `iup-choose-files` `backend handle` | Generic. Called for a mounted file chooser when `native-dialogs` is true; `handle` is its `filedlg`. Returns the chosen paths, `NIL` when cancelled. The default method runs `IupPopup`. |
| `iup-open-url` `backend url` | Generic (0.7.0). Called when a person clicks a `link` with an `http`, `https` or `mailto` address. The default method runs `IupHelp` when windows are shown. |
| `iup-popup-menu` `backend menu x y` | Generic (0.7.0). Called for a context menu a person asked for: `menu` is its `Ihandle*`, `x` and `y` the place on the screen. The default method runs `IupPopup` when windows are shown. |
| `iup-call-error`, `iup-call-error-function` | An IUP call failed; the reader gives the C function's name. Inside an op it reaches the program as the `cause` of `ui-protocol:ui-backend-error`. |
| `iup-wrong-thread` | A `ui-error` (0.4.2): `backend-start` on a thread while another one has IUP open (see Threads). Restart `cl-stack-iup:retry`. |
| `iup-unmaskable-secret`, `iup-unmaskable-secret-class` | A secret node of a class IUP can only show in clear (see Secrets); the reader gives the node class. Also a `cause` of `ui-backend-error`. |

Everything else is `ui-protocol`: `run-ui`, `make-ui-run`, `ui-act`, `ui-tree`, `ui-stop`, and the restarts of `ui-backend-error` (`continue`, `abort-run`) and of an unsupported node (`use-placeholder`, `skip-node`).

One `iup-backend` can be started in a process at a time: IUP has one global state. A second `backend-start` signals `ui-protocol:ui-error` and leaves the first run alone.

## Options

- `show` (default `t`): `t` shows windows and the tray icon. `nil` maps every element and never shows it: for tests and for agents that drive the program with `ui-act`. `:inactive` shows windows without taking the focus.
- `native-dialogs` (default: the value of `show`): true opens the system file dialog for a mounted `file-chooser`, after the commit that mounts it, and answers the program with `:choose` paths or `:cancel`. `nil` opens nothing: the chooser is answered through `ui-act` only.

## Mapping

Each node has a `:control` element. `:outer` is what sits in the parent (the control, unless noted). `:container` holds the node's children.

| Node | IUP control | Parts |
|------|-------------|-------|
| `window` | `dialog` | `:viewport` a `scrollbox`, `:container` a `vbox` in it; a `menu-bar` child is the dialog's `MENU` |
| `dialog` | `dialog` | `:viewport` and `:container` as in a window; `PARENTDIALOG` is the window above |
| `alert` | `dialog` | `:viewport` a `scrollbox`; `:label` the text; `:container` an `hbox` with one `button` per entry of `buttons` |
| `file-chooser` | `filedlg` | |
| `tray` | `tray` | a `menu` child is the tray's `MENU`; on GTK, whose tray (XEmbed) has no `MENU`, the backend keeps the menu and pops it up on a press of button 3 |
| `menu-bar` | `menu` | `:container` the control |
| `menu` | `submenu` | `:container` a `menu`; under a tray the control is the `menu` |
| `menu-item` | `menuitem` | title is the label, a tab, the shortcut |
| `menu-separator` | `menuseparator` | |
| `stack` | `vbox`, or `hbox` for `:direction :horizontal` | `:container` the control; a change of `:direction` puts a new box in its place and moves the children into it |
| `grid` | `gridbox` | `:container` the control |
| `card`, `fieldset` | `frame` | `:container` a `vbox`; a card's footer is a `label` under it |
| `details` | `expander` | `:container` a `vbox` |
| `tabs` | `tabs` | one `vbox` pane per tab; `:container` is the active pane |
| `form` | `vbox` | `:container` the control |
| ui-layout's `constrained` | `backgroundbox` | `:container` a `cbox` in it; needs `ui-backend-iup/layout` (see Constraints) |
| `text`, `badge` | `label` | |
| `code-block` | `text`, `MULTILINE`, `READONLY` | `VISIBLELINES` is its number of lines, up to 20; since 0.4.1 in the first installed of SF Mono, Menlo, Consolas, Liberation Mono, else IUP's `Monospace`, in the size of the other text |
| `kv-list` | `gridbox`, two columns of `label` | |
| `table` | `table` | |
| `button`, `submit-button` | `button` | |
| `text-input`, `number-input` | `text` | with a `label` prop: `:outer` a `vbox` of `:label` and the control |
| `textarea` | `text`, `MULTILINE` | same; `VISIBLELINES` is `rows`, 3 when the program gives none |
| `date-input` | `datepick` | same |
| `select-input` | `list`, `DROPDOWN` | same |
| `checkbox` | `toggle` | `:checked :mixed` is the third state (`3STATE`); a click ends it with on and never sets it |
| `heading` | `label` | bold; a level is a part of the text's size: 2, 3/2, 5/4, 1, 7/8, 3/4 |
| `separator` | `label`, `SEPARATOR` | |
| `progress` | `progressbar` | without a `:value` it is `MARQUEE` (see Limits); with a `label` as a field |
| `image`, `icon` | `label` | `IMAGE` when IUP has an image of the name (`IupSetHandle`), else the `:alt` or the label as text |
| `link` | `link` | see Links |
| `item-list` | `vbox` | an `hbox` per child: a `label` with `1.` or a bullet, and the child |
| `toolbar`, `status-bar` | `hbox` | a vertical toolbar is a `vbox` |
| `scroll` | `scrollbox` | `:container` a box in it; asks for the room of its content, up to 200 pixels the way it scrolls, and takes what its parent has |
| `split` | `split` | two panes with a bar of 5 pixels in the window's color; `:position` 1 to 99; a new `:direction` makes a new split and moves the panes' children |
| `slider` | `val` | the value is the nearest `:step` from `:min`; the same type as they are |
| `switch` | `toggle` | with the look of a switch (on Windows since 0.7.3, a checkbox before) |
| `radio-group` | `radio` | `:container` a `vbox` of `toggle`s, the first one hidden: it is on when the program has no value |
| `listbox` | `list`, `MULTIPLE` by `:selection-mode` | an `option` is a line of it, 3 to 10 lines high |
| `combobox` | `list`, `DROPDOWN`, `EDITBOX` | an `option` is a line of it |
| `tree` | `tree` | a `tree-item` is a node of it |
| `popover` | `dialog` without a frame | under its `:anchor`, over it when there is no room below, inside the work area |
| `menu` as a child of a window | `menu` | a context menu, named by the `:context-menu` of other nodes |

`:enabled nil` is `ACTIVE=NO` on the control. `:visible nil` hides `:outer` and frees its room (`VISIBLE=NO`, `FLOATING=IGNORE`).

`text-input`, `number-input`, `textarea` and `code-block` are as wide as their container (`EXPAND=HORIZONTAL`). A `select-input` is as wide as its widest option. A field with a `label` begins and ends where one without does.

### Lists, trees and tables with a selection

Since 0.7.0. The rows of a `listbox`, a `tree` and a `combobox` are lines of one control: `iup-native-handle` gives `NIL` for an `option` and a `tree-item`, and the focus of a row goes to its collection. After a commit only the lines that differ are written, so a tree keeps what is open and where it is scrolled.

- **Rows that are not mounted.** When `:offset`, `:indices` and `:total` say that there are more rows, a line says how many ("… 87 more"). Choosing it sends `:range` with the next 20 and chooses nothing. A tree item with an unknown `:total` has one line "…"; opening it sends `:toggle`, and `:range 0 20` when it has no rows yet.
- **What is chosen** keeps the order in which it was chosen, and the keys of rows that are not mounted. With `:selection-mode :none`, on a row with `:enabled nil`, and when the program has a rule that refuses it, the choice goes back.
- `:activate` is a double click or Return; in a tree also IUP's own (`EXECUTELEAF_CB`). In a table without a selection a line that gets the focus is activated, as before; with one it is a double click.
- A `:description` follows the label after a dash: a line has one text.
- A combo box shows the label of its value, or what is typed. Typing sends `:search`; choosing a line sends `:change` with its key; with `:free` the text is a value too. The program filters the options.

### Notes, tooltips, waiting

The `:error` (in red) and the `:description` of a field stand under it, in a `label` that is its part `:note`. A `:tooltip`, else the label of `:a11y`, is the `TIP`. `:busy` shows the waiting cursor over the control and refuses nothing: that is a rule of the program.

### Links

A click opens an `http`, `https` or `mailto` address through the generic `iup-open-url` and then sends the program's `:on-click`. IUP itself opens nothing. An address of another kind, such as a path of a web site, is only the event, and so is every link in a secret container. With `:show nil` nothing is opened.

### Context menus, popovers, drags

- **Context menus** open with the right button, the menu key and Shift+F10, for the node or row there and else for the nearest one above it. The menu gets `:open` with the key path of the node; it is on screen after the program's next step. IUP tells of the right button on a label, a button, a list, a text, a tree, a toggle and a table, not on a link, a slider, a split or the empty room of a box.
- **Popovers** close (`:close`) with Escape, and with `:dismiss :any`, the default, also when they lose the focus. A `dialog` closes with Escape too unless its `:dismiss` is `:none`; then its close button does nothing either.
- **Drags.** A node or a row with `:drag` can be dragged to a node or a row with `:on-drop` in the same program. On a row that takes drops the position is `:on`; else its list gets `:before` and the key of the row, or `:on`. The source is named to the run (`*ui-drop-source*`), so the rules about `:drop` judge it. Nothing is dragged to or from another program. A node without a window of its own, such as a stack, takes no drops.
- **A text of another program** dropped on a window with `:on-drop-text` goes into the editable field there, else to the program. Dropped files still come as `:drop` of the window's `:on-drop`.

### Limits

- On Windows a `progress` of unknown length moves only in a process with a manifest for the common controls 6. In a plain SBCL its bar is empty.
- A tooltip is on the whole control, not on a row of a list.
- Drawn widgets, and charts, wait for [#13](https://github.com/egao1980/ui-backend-iup/issues/13).

### Sizes

A window or dialog opens at the natural size of its content, or at the `:width` and `:height` the program gives. When a later commit makes the content need more room, it grows to fit. It never shrinks by itself, and a size the user or the program chose stays while the content needs no more than before.

Since 0.4.0 it stops at the work area (the screen without the taskbar or the menu bar) of the monitor it is on, both when it opens and when it grows. What does not fit is reached by scrolling: with the scrollbar, with the wheel, and a control that gets the focus from the Tab key or from the program is scrolled to. A window that would reach past an edge after it grew is moved back, no further than needed. A size the program gives may be larger than the work area; the window then opens with its top left corner in it. A maximized or minimized window is left alone until it is neither.

A code block longer than 20 lines scrolls inside itself, and so does the text of a `textarea` with more lines than its `rows`.

IUP tells the work area of the main monitor only: another monitor is taken to keep as much room for a taskbar. When a window the user made smaller hides less than a scrollbar's width of its content, IUP's scrollbox does not scroll to that rest.

### Constraints

A program that uses `constrained`, the container of [ui-layout](https://github.com/egao1980/ui-layout), loads one more system (0.6.0). Without it the container is the stack it inherits from, and nothing here depends on `ui-layout`.

```lisp
(asdf:load-system "ui-backend-iup/layout")   ; needs ui-layout 0.4.0

(layout:constrained
 (list (ui:text "Navigation" :key "nav") (ui:textarea "notes" :key "notes"))
 :key "work"
 :constraints '((= (left "nav") 0) (= (top "nav") 0) (= (width "nav") 160)
                (= (left "notes") (+ (right "nav") 8)) (= (right "notes") (width :self))
                (>= (width "notes") 200)
                (= (top "notes") 0) (= (bottom "notes") (height :self))))
```

The control is a `backgroundbox` that takes the room its parent gives; `:container` is a `cbox` in it with the children at whole pixels. When the user resizes the window, the children move with it.

- **Size of the window.** The container reports the smallest size its constraints and contents allow, so a window opens and grows to fit them. In a smaller window the layout keeps that size and the window scrolls.
- **Size facts.** After a commit or a resize the run holds the container's `:width` and `:height` and each child's `:natural-width` and `:natural-height`, in pixels, under the names of `ui-layout:layout-fact-name`; a `choose` can read them. IUP knows no least or largest size of a control, so there is no fact for one: state it as a constraint. A child in a secret container has no facts.
- **A layout that cannot hold** keeps the last rectangles, and the report goes to the log once (`log-protocol`, a warning); for a secret container the log has no constraints. With no rectangles to keep, the children stand one below the other.
- A rectangle smaller than a stack, a card or another box needs does not make what is in the box smaller: it reaches over the edge. A hidden child keeps its place.

Medians on one machine (SBCL 2.6.11, Windows), texts of equal width in a row, a new width of the window: 0.9 ms for 3 children, 1.8 ms for 10, 4.2 ms for 30. The solver takes 0.01, 0.04 and 0.12 ms of that, IUP and Windows the rest.

Not shown: `drawing-view`, `chart`, and the canvas-only classes `file-input` and `live-region`. `backend-supports-p` is false for them and the protocol's unsupported-node handling applies (`use-placeholder` shows a label, `skip-node` leaves the node out).

A table shows the rows the program gives it. Clicking a sortable column header sends the program's `:on-sort` message; IUP does not sort the rows itself.

## Secrets

`:a11y (:secret t)` marks a node and everything below it (0.2.0). A node that moves below a secret container, or whose container gets the mark, changes with it.

- `text-input`, `number-input`: the platform's password control (`PASSWORD=YES`, set before the element is mapped), with its caption. The program gets what is typed. A field that becomes secret later, or stops being one, gets a new control in its place and keeps its text.
- `textarea`, `select-input`, `date-input`, and since 0.7.0 `slider`, `switch`, `radio-group`, `listbox`, `tree`, `combobox`: refused. IUP has no password mode for them, so the op fails with `iup-unmaskable-secret` inside `ui-backend-error`; after `continue` the node has no element. One that was on screen when it became secret is taken away. When a container's mark takes several away, the condition names one of them.
- Every other text (titles, labels, cells, pairs, tabs, buttons, menus, a tray's tooltip) is shown as `********`, whatever its length.
- A `checkbox` still shows on or off: IUP has no mark for it.
- A `progress` shows no value, a `link` keeps no address, and an image and a tooltip are not shown. The error under a secret field is what an agent is told of it.

## Read-only fields

`:read-only t` on an input (0.3.0): a person can focus it and copy, not change it. A text gets `READONLY`. IUP has nothing like it for a toggle, a list, a tree, a slider and a datepick: they look as before, and a change a person makes is put back and sends no event. The program changes the field as usual.

## The caret of a text field

For a `text-input` and a `textarea` (0.5.0) an agent reads the caret and the selection and sets them (`:select-text`), and writes at the caret (`:insert-text`), as in ui-protocol's [The caret of a text field](https://github.com/egao1980/cl-stack/blob/main/docs/capabilities/ui.md#the-caret-of-a-text-field). `backend-capabilities` say `:text-selection t`.

- Indices are Lisp characters. IUP counts them so on Win32, GTK and Cocoa: a character outside the BMP is one, and so is a line end.
- A field nobody touched has its caret at the start.
- When the program changes the text of a field the caret keeps its index. A text the field shows already is not written again, so the undo of what a person typed stays.
- **Undo.** In a `text-input` on Windows one undo takes the whole insert back. The multiline edit control of a `textarea` does less: its undo brings back what was replaced and leaves the inserted text. GTK 3 has no undo. Cocoa was not checked. A program that answers with another text than the field shows clears the undo.
- **Which end of a selection the caret is at** Win32 tells only for the field with the focus, and Cocoa never. There a selection counts as made forwards, unless an agent made it.

A field with `:initial-value` (or `:initial-checked`, `:initial-open`, `:initial-active`) starts at that value and keeps what the person does with it. Built again under the same key path it shows that again.

## Alerts (0.7.4, 0.7.5)

An alert takes the focus when it appears, on its first button, so put the safe answer first. When it asks something else (another `text`, `title`, `kind` or button list, a handler included) or was answered, it starts at its first button again. A redraw that changes none of these leaves the choice where the person put it. An alert that is not the active window takes no focus for this; it starts at the first button when the person comes back to it.

In `run-ui`, a press or the close box answers the question that is drawn, once. What a person did while the program was busy, or right after an answer, is no answer to the next question. When the program keeps the alert, it can be answered again as soon as the program has handled the first answer. A driven run (`ui-run-step`) has no waiting input and ignores no press.

No number of keys that wait answers a question nobody has seen (0.7.5; before, a second Enter did). Such keys do nothing, the Tab key too, but for Escape. The first key after them that counts is one pressed 50 ms after the last early Enter or later, so a person who goes on pressing gets an answer in; only a key held down does not. IUP on Windows needs 150 ms for each Enter on a button, also for one that is dropped: ten that wait hold the window for a second and a half.

When someone else answers and the next question has the same words and the same handlers, the backend is told of no change. Give each question a key of its own, or its number in the handlers.

## Threads

IUP runs on one thread: the thread that calls `run-ui` (or `ui-run-start`) is the UI thread, and every op, callback and `iup-native-handle` call belongs to it. On macOS that must be the process's main thread (`backend-requires-main-thread-p` is true there); `run-ui` moves there by itself when it can.

Other threads reach a running program through `ui-protocol` (`ui-act`, `ui-send`, `ui-tree`, `ui-call`, `ui-stop`): the backend posts a message to the IUP loop. With no native event loop (a driven run: `ui-run-step` and `backend-wait`), `backend-wait` pumps IUP events itself, so timers and `ui-wait-for` work there too.

Runs may follow each other on different threads (0.4.2): each one opens IUP on its own thread and closes it again. Before, a run that ended outside IUP's loop, such as a driven one, left a request to quit behind on Windows. The next `run-ui` on that thread returned at once, and one on another thread did not return when it was stopped. When a thread of yours opened IUP itself and has it open, only that thread can start a run: on Windows, `backend-start` on another one signals `iup-wrong-thread`, after two seconds when that thread does not process its messages. Close IUP there and invoke `cl-stack-iup:retry`, or start the run on that thread.

A program may replace its only window, or show none for a while (0.4.2): while a run lives, IUP's global `LOCKLOOP` is `YES`, so that IUP does not end the loop when the last window goes away. The value from before comes back when the run stops.

Closing the last window with no `:on-close` handler ends the run. IUP never closes a window by itself: the program decides.

## Not in 0.1

- Native shortcuts and app events. Subscriptions are accepted and nothing is delivered natively; a menu item shows its shortcut text and does not bind the key.
- HiDPI: sizes are IUP's raster pixels, with no scale handling.
- `:capture`: there are no screenshots; a capture request is refused as unsupported.
- Modality: a `dialog` or `alert` is a window above its owner, and the owner stays usable.
- `raw-html` and the native alert box (`:native-alert`): an alert is a dialog built from a label and buttons.

## Accessibility

Open item. The widgets are the platform's own, and an `a11y` label is written to the control's `TIP`. Nobody has checked the result with a screen reader yet: the manual VoiceOver and NVDA check has not been done.

## Tests

```
cl-repo install
cl-repo test
```

The tests open real IUP elements, unshown, so they need a display: on Linux, GTK 3 and an X server (CI installs `libgtk-3-0` and `xvfb` and starts Xvfb through `scripts/ci/`). The tests that send Windows messages (the mouse wheel, keys that wait) run only there.

On Windows the tests run in a second Lisp on a private desktop (`cl-stack-accesskit/desktop`): no window comes to the one you work on, and the run ends if one did. Run by hand in a Lisp on your own desktop, they refuse to start a backend.

## License

MIT.
