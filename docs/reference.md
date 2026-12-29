# Reference

What the [README](../README.md) leaves out: the options of widgets and
containers, the canvas, and the machine interface and MCP server in full. Calls
that you would type are written with the `bolt:` nickname (see the README);
names in running text are bare.

## Widgets

Every widget takes a required `:id` keyword: a name that stays with the widget
from frame to frame. It is what keeps a field's caret across frames and across a
reload, and what tests and replay scripts find a widget by. Leaving it out is an
error on the first frame, `missing-id`, which names the widget. Two things
inside one container with the same id are an error as well, `duplicate-id`,
which names both and the container: the ui could not tell them apart (they would
share the caret, the keyboard and what was drawn). Only widgets are required to
have an id; containers keep an optional `:id`. In a loop over data the id is the
item's own (`:id (task-id task)`), so that state follows the item when the list
is re-sorted.

Text takes the keys the platform's own text fields do. On a Mac: the arrows (with
Shift to select, Option to move by a word, Command to go to an end), Backspace and
forward delete (with Option, a word), Command-Backspace back to the start of the
line, Up and Down (in a one-line field, to the start and the end; with Option, by a
paragraph), Command-A, Command-Z and Command-Shift-Z (a run of typing, or of
deleting, is one edit), Command-C, Command-X and Command-V, and Cocoa's Control
keys: A and E (the ends of the paragraph), B, F, N and P (move), D and H (delete),
K and Y (delete to the end of the paragraph, and put it back), T (swap two
characters) and O (open a line). Home, End, Page Up and Page Down scroll and leave
the caret where it is; with Shift, or Option for a page, they move it. Your own
`DefaultKeyBinding.dict` is not read.

On Windows and Linux Control does what Command does above, Control with an arrow,
Backspace or Delete moves or deletes by a word (on Windows to the start of the next
word), Control-Up and Control-Down move by a paragraph, Control-Y redoes too,
Control-Insert, Shift-Insert and Shift-Delete copy, paste and cut, Home and End go
to the ends of the line, and Page Up and Page Down move the caret by a page (see
[On Windows](#on-windows)).

A field takes Up and Down only when they move the caret, so one with nowhere to go
is the app's; a combo box with suggestions takes neither from them. A line break
that is pasted into a field becomes a space. The pointer selects as in a Mac text
field: a press puts the caret, a drag selects, a double-click selects a word and
a triple-click all of the field, and a drag after a double- or triple-click goes
on by whole words or lines. A host made without a window (in a test or a replay)
keeps what is copied to itself, and never touches the clipboard.

While a text field, a combo box or a text area has the keyboard, what is typed
goes through the system's input method, as in a Mac text field. Text comes as it
is made (a letter, an accent made with a dead key, a character chosen in the
Character Viewer), and what Japanese, Chinese or Korean composes is shown at the
caret, underlined, until it is committed. As in the system's own fields, it is
also committed, where it was typed, when the keyboard goes elsewhere or a press
moves the caret; a field that is disabled or made read-only drops it. Only
committed text is the app's: the value the field returns, and what VoiceOver and
the machine interface read.
Committed text is undone as one edit. The caret blinks, and shows for as long
as it moves or the text changes; between the two halves of a blink the window is idle. A replay script records them as its
`:text` and `:composition` events. While something is composed, the input
method's candidates open where the platform's own fields have them: on a Mac and
on Windows under the start of what is composed, or of the clause being
converted, so they stay put as more is typed, and on Linux at the caret, as in
GTK's. On Windows the input method is the window's only while something takes
text, so an input method that is on never takes a key meant for a button or a
shortcut.

Every widget that draws text takes `:font`: `label`, `paragraph`, `button`,
`text-field`, `text-area`, `code-view`, `combo-box`, `checkbox`, `switch`,
`choice`, `tabs`, `dropdown`, `menu-button`, `list-box`, `tree` (its rows) and
`dialog` (its title). A font is data: a family's name (`"Menlo"`), a role of the
theme (`:body`, `:label`, `:heading`, `:code` or `:button`), or a list of one of
those and what differs from it, `("Mohave" :weight 500 :size 16)` or `(:heading
:size 30)`, which `(bolt:typeface "Mohave" :weight 500 :size 16)` writes for
you. What it says is `:weight` (1 to 1000 as CSS has it, 400 regular and 700
bold, or a name: `:thin`, `:extra-light`, `:light`, `:regular`, `:medium`,
`:semibold`, `:bold`, `:extra-bold`, `:black`), `:size` in points, `:tracking`
(points of space after each character) and `:line-height` (points from one line
to the next, the text in the middle of each; a label is that tall, a paragraph's
and a text area's lines that far apart). What it does not say is its role's: a
widget with no `:font` is in its role's font, the body's for most, the code's
for `code-view`, and the button's for `button`, `menu-button`, `tabs` and a
segmented `choice`. The face is the upright one of the family nearest the
weight. A `label` and a `paragraph` also take `:size` and `:weight` on their
own: `(bolt:label "16:22" :id :candles :size 34 :weight :bold)`. A change of
font lays the widget out again.

`(bolt:load-font-file path)` makes the fonts in a `.ttf`, `.otf` or `.ttc` file
ones the app can ask for by name while it runs, as if they were installed
(nothing is installed for the person), and returns the names of their families.
Load a font before the window first asks for it: a font asked for by a name the
system did not have then is the system's, and the window keeps it.

`"System"` is the Mac's own font (San Francisco, which the menus and buttons of
macOS are drawn in) and `"System Mono"` its monospaced design, at any weight:
`(bolt:label "12 wires" :id :wires :font '("System Mono" :size 11))`. Neither
has a name of its own that the system can be asked for. On Windows `"System"`
is Segoe UI, which Windows draws its own text in, and `"System Mono"` is
Cascadia Mono, or Consolas where there is no Cascadia Mono.

A `label` given `:turn :up` is turned a quarter to the left and reads upwards,
from its bottom, the tops of its letters to the left; `:turn :down` turns it to
the right, to read downwards from its top. It is then as wide as a line is tall
and as tall as its text is long, as a tab on the side of a window is:
`(bolt:label "OUTLINE" :id :rail-outline :turn :up)`. Its glyphs are the upright ones, turned
as they are drawn, so it is as sharp. A turned label cannot be `:selectable`.

`(bolt:image source &key id label tooltip width height tint (opacity 1) (flex
0))` draws an image. `source` is made once, at top level or in a `session-let`,
not in the app's function: `(bolt:load-image path &key scale)` reads a file
(PNG, JPEG, GIF, TIFF, HEIC and what else the system reads), and
`(bolt:make-image width height pixels &key (scale 1))` makes one from a vector
of bytes, red, green, blue and alpha for each pixel, row by row from the top,
not multiplied by alpha. Each image made is a new one to copy to the GPU, so one
made every frame is copied every frame. `scale` is the pixels a point: a file
whose name ends in `@2x` is 2, and `@3x` 3, unless `:scale` says otherwise.
The widget is the image's own size in points (`image-width`, `image-height`),
or `:width` by `:height`; given one of them, the other keeps the image's shape.
An image larger or smaller than its pixels is filtered; there are no smaller
copies made ahead, so one drawn at much less than half its size shimmers. With
`:tint`, a colour or a theme's name for one, it is an icon: its own colours are
not used, and the tint covers it as much as its alpha does, so
`(bolt:image +play+ :id :play :tint :text :label "Play")` follows the theme.
With `:tint :foreground` it is in the color that a label beside it would have,
which in a `pressable` is the one that can be read on what is drawn there.
Without a tint, it is drawn as it is, `:opacity` opaque. A screen reader reads an image
by its `:label`; one without is taken to be decoration and not read, and a
`pressable` that holds only a labelled icon is called by the label. An image of
more than 2048 pixels a side cannot be drawn yet (`image-too-large`).

A `label` or `paragraph` given `:selectable t` can be selected with the pointer,
as a text field can (a drag, a double-click for a word, a triple-click for all
of a label or a paragraph's line), and copied with Command-C; Command-A selects
all of it. A press gives it the keyboard, which it needs for those keys, but Tab
goes past it, and its selection shows only while it has the keyboard. In a
dialog it keeps the keyboard it was given. Text is not selectable unless it is
asked to be: a label in a button or a row is part of what is pressed.

`button` takes `:style` (`:primary` filled in the theme's button colour,
`:secondary` panel fill with border, or `:plain` transparent until hovered or
pressed) and `:icon` (an `image` drawn before the text and tinted with the
button's foreground colour).

A `choice` (`:key`, `:label`, `:test`), `tabs`, `dropdown`, or `list-box` can
select by domain keys instead of raw indices: `:label` maps each option to its
display string and `:key` extracts the key compared with `:test` (`equal` by
default).

`slider` moves by the arrows, by Page Up and Page Down (a fifth of its range) and
by Home and End. It takes `:step`: when positive, dragging and the keys snap to multiples
of `:step` from `minimum`, and when `minimum`, `maximum`, and `step` are integers
the returned value is an integer.

`checkbox` takes `:style`: `:box` (the default) marks a checked box with a square
inside it, and `:tick` fills a checked box with the theme's accent (its button
colour) and puts a tick in it in the button's text colour, as a web page's or a
Mac's check box is; disabled, the tick is dim, as a disabled button's words are.
Checked or not, it has the theme's `:radius`.

`switch` takes `:labelled-by` as `checkbox` does.

`on-change` (`(bolt:on-change (place widget-form) body...)`) and `sync`
(`(bolt:sync place widget-form)`) bind and update `place` automatically when a
stateful widget reports a change. `press-modifiers` returns the modifier bitmask
of the most recent pointer press.

`session-let*` binds kept session variables sequentially like `let*`.
`(bolt:state name &key window (occurrence 1))` reads a kept variable,
`(setf (bolt:state name &key window (occurrence 1)) value)` updates it from the
REPL and schedules a frame, and `(bolt:reset-state &key window)` clears kept
session state (and triggers hot-reload rebuild when available).

A `choice` puts its options side by side; with `:direction :vertical` it puts
them one under another, as radio buttons are on a Mac. With `:style :segmented`
it is one control of joined segments, the chosen one filled, as a Mac segmented
control is: for switching between views, `(bolt:choice '("Readings" "Calendar")
view :id :view :style :segmented)`. It works as any choice does, by the pointer,
the arrows and `set-value`, and is a `:radio-group` in the semantic tree (with
`:style :segmented` in its state), as AppKit's segmented control is to
VoiceOver. `(bolt:tabs '("Design" "Wire") page :id :pages)` is a tab bar, a
choice with `:style :tabs`: the tabs' words side by side over a hairline, the
chosen one marked under its words, and the app draws the page of the tab
chosen. It is a `:radio-group` with `:style :tabs` in the semantic tree, and a
tab group of radio buttons to VoiceOver. With `:rule nil` there is no hairline,
only the chosen tab's mark.

A `tree` shows ROOTS and what `:children` (a function of an item) gives
for each, one under another, each called by `:label` (a function of an item,
`princ-to-string` if not given) and indented 16 points a level, with a mark
before an item that has children:

```lisp
(bolt:tree (list view) :id :outline :children #'node-children
                            :label #'node-title :key #'node-id :selected picked)
```

`:key` (`identity` if not given) gives each item a key, unique in the tree and
compared with `equal`, which is also its row's id; `:selected` is the key of the
item selected, and the key selected now is returned, with whether it changed. A
press on a row selects its item; a press on the mark, or two on the row, opens
or closes it too. The tree takes the keyboard as one thing, so Tab goes past its
rows: Up and Down move the selection, Home and End go to the first and the last
row, Right opens what is selected or goes into it, and Left closes it or goes
out to its parent; typing the start of a row's words selects it. Everything is open until it is closed, and what is closed is
kept by the tree's id. It is an `:outline` of `:row`s in the semantic tree, each
with its `:level` (from 0), whether it is `:selected` and, for one with
children, whether it is `:expanded`; to VoiceOver it is an outline of rows. In a
view its items are lines, each indented two spaces for every level it is in
(`(:items ("Fruit" "  Apple" "Vegetables"))`), and its value is the place of
the line selected. `:row`, a function of an item and whether it is selected,
draws what its row shows in place of its label's words: its kind dim and its
name bright, a count at the right end. The row is still the tree's, with its
mark, its indent and its press, and a screen reader still calls it by
`:label`. A `switch` is a check box that looks like a light switch, for a
setting that takes effect at once. A `spinner` (`:size`, 18 points) is a ring of
dots that goes round, for work whose end is not known; it asks for a frame about
ten times a second while it is shown, so show it only while the work goes on.

A `dropdown` (a pop-up button) shows the option that is chosen; a press, or the
space bar, Return or an arrow with the keyboard on it, opens a menu of all of
them, with the chosen one marked. The menu floats above the screen, under the
dropdown (or over it, if there is no room under it). A row of it chooses; Up and
Down move the highlight and Return chooses it; Escape, or a press anywhere
outside the menu, closes it, and that press goes nowhere else. While the menu is
open the wheel scrolls nothing under it. `:width` makes the dropdown as wide as
that; by default it is as wide as what it shows. `:style :field` draws it as a
text field is drawn, its edge and its fill, with an arrow down at its right: a
value among others in a form, where a button would stand out. `:style :plain`
draws only its option's words, underlined while the pointer is on it: a setting
among words that say how things are, as a status line's `100%`.

A `slider` is a rounded track filled to a round thumb; `:style :line` draws it as
a hairline in the field's border colour, drawn over in the text's colour to the
thumb, which is an upright bar of it: one of several sliders close together, as
a colour's hue, saturation and lightness.

A menu with more rows than fit in the window shows as many as fit, with a bar at
its right edge that says where they are among them all; a `dropdown` or
`menu-button` given `:max-rows` shows no more than that. The wheel over the menu
moves its rows, the arrow keys keep the highlighted row in view, and letters
typed with the menu open move the highlight to the first row that begins with
them (what is typed within a second is one word). A row the pointer rests on is
highlighted only when the pointer moves onto it, so the keys and the wheel are
not undone by a pointer that is still. The machine interface's `set-value` on a
dropdown reaches any of its options, typing the start of it and going down or up
to it as a person would.

In an open menu Home and End go to its first and last row, and Escape closes it
(on a Mac, Command-period too). A `menu-button` is a button that opens a menu of commands, of which none is
marked; it returns the one chosen, on the frame it is chosen. Its menu works as
a dropdown's does.

A `context-menu` (`:id :items`) is a container: what is in it is laid out as a
column, and a press of the secondary button anywhere on it (or of the primary
button with Control down, as a Mac takes it) opens a menu of `:items` where the
pointer is. It returns the item chosen, on the frame it is chosen. A context
menu inside another's area takes the press first. On Windows and Linux the menu
key or Shift-F10 opens it under what has the keyboard in its area. While it is
open the keys are its own. What can be pressed in its
area says `:menu t` in the semantic tree, and VoiceOver offers to show the
menu there (VO-Shift-M), which it then reads. `:flex` is its share of the room
of the row or column it is in, its contents stretched across it.

```lisp
(let ((command (bolt:context-menu (:id :row-menu :items '("Rename" "Delete"))
                 (bolt:label (task-text task) :id :text))))
  (when (equal command "Delete") (remove-task task)))
```

A `popover` (`:id :open :anchor :placement`) floats, while the app says it is
`:open`, below (or, with `:placement :right`, beside) the widget whose id is
`:anchor`, which must be described before it in the same container. What its
body describes is inside it, one under another, and works as anywhere else. A
press outside it, or Escape (on a Mac, Command-period too), dismisses it: it returns true on that frame, and
the press goes nowhere else. Several can be open at once.

A `dialog` (`:id :open :title`) is modal: while `:open`, it is in the middle of
the window over a scrim, with `:title` over what its body describes. The pointer
reaches nothing under it, and the keyboard stays in it: it goes to the first
thing in it that can have it, and Tab goes round inside it. Escape (on a Mac,
Command-period too) dismisses it
(it returns true on that frame); its buttons say what they do as buttons do.

```lisp
(when (bolt:dialog (:id :confirm :open asking :title "Delete the file?")
        (bolt:row (:gap 8)
          (when (bolt:button "Cancel" :id :cancel) (setf asking nil))
          (when (bolt:button "Delete" :id :delete) (delete-file path) (setf asking nil))))
  (setf asking nil))
```

`shortcut` is a function too: `(bolt:shortcut #\s :shortcut)` is true in the
frame that Command-S is pressed (Control-S on Windows and Linux), and takes the
key, so nothing described after it sees it. `:shortcut` is the platform's key of shortcuts, `+modifier-shortcut+`; the others
are `:shift`, `:option` (`:alt`), `:control` and `:command` (`:super`, the
Command key, which is the Windows key on Windows).
The modifiers must be the ones held, no more; the key is a character or a
`+key-...+` code. A widget described before it that has the keyboard takes the
keys it uses first. The menu bar's (Command-H, -M, -Q and -W; Windows has none of
these) never reach the app.

A widget takes a key only as it is, or with Shift. With Command, Control or
Option (Alt) held it is the app's: `(bolt:shortcut #\Return :shortcut)` is heard
with the keyboard on a button, which it does not press, or in a field, which it
does not submit. In text, the keys that edit (listed
under `text-field` above) are taken with just their own modifiers. Two more are the
platforms' own: Alt-Down opens a dropdown or
a combo box on Windows and Linux, and Option-Return puts a line in a text area on
a Mac. A `canvas` with the keyboard is given every key.

Tab and Shift-Tab move the keyboard and are not heard; Tab with Option (Alt), Control
or Command held moves nothing and is a key like any other, so `(bolt:shortcut #\Tab
:control)` hears it (where the system passes it on: Command-Tab on a Mac and Alt-Tab
on Windows and Linux are the window switcher's). Tab to a text field or a combo
box selects what is in it. In a pane of a `dock`, a shortcut is heard only
while the pane is the active one, so two editors side by side do not both undo.

The window has the menu bar of a Mac app: the application's menu (Hide, Hide
Others, Show All, Quit), Edit (Undo, Redo, Cut, Copy, Paste, Delete, Select
All) and Window (Minimize, Zoom, Close). A command of the Edit menu, chosen with
the pointer or by its shortcut, reaches the app as its shortcut's key (Delete as
the Delete key, Backspace), so it does what that key does in whatever has the
keyboard. In a Lisp you work in
(`open-app`), Quit closes every window and leaves the Lisp running. A window on
Windows has a menu bar only for the app's own menus (see [Menus](#menus) and
[On Windows](#on-windows)).

`toast` is a function, not a widget: `(bolt:toast "Saved" :seconds 3)`, called
anywhere in the app's function (where a button says it was pressed), shows the
words at the bottom of the window, in the middle, for `:seconds` (3), the newer
under the older; a press on one puts it away. While a toast shows, the frames
ask for the next. In the semantic tree it is a `:toast`, and VoiceOver reads it
out as it comes.

A `combo-box` is a text field with a menu of suggestions under it:
`(bolt:combo-box text suggestions :id :city)`, where SUGGESTIONS are the strings
the app finds for the text, each frame. Typing opens them; Down and Up move into
them, Return or a press takes one (its text becomes the field's), and Escape
closes them; the space bar types. It accepts `:invalid`, `:plain`,
`:placeholder`, `:focus`, and `:max-rows` (and forwards the field options to its
field), and returns four values: the text, whether it changed, whether a
suggestion was taken, and whether Return was pressed. It is a `:combo-box` in the
tree and to VoiceOver (`AXComboBox`), and `set-value` types into it as into a
field.

`open-file-dialog` (`:id :show :types`) and `save-file-dialog` (`:id :show
:types :name`) ask the person for a file with the system's own Open and Save
panels. They are called every frame, as widgets are; on a frame `:show` is true
(pass what a button returned), the panel is shown, after the frame, and the call
returns the path chosen on the frame it comes back, once, and otherwise NIL (as
after Cancel). `:types` are the extensions allowed, without the dot; `:name` is
the name a Save panel offers. While a panel is open the window still does what
the REPL and an agent give it.

```lisp
(let ((path (bolt:open-file-dialog :id :open :types '("txt" "md")
                                   :show (bolt:button "Open..." :id :open-button))))
  (when path (setf document (load-document path))))
```

The system's other panels are asked for the same way. On a phone:

| Call | Shows | Returns, once |
|---|---|---|
| `(open-photo-dialog :id :show)` | the photo library | the path of a copy of the picture |
| `(share-dialog :id :show :text :url)` | the share sheet | true, when the sheet is shown |
| `(alert-dialog :id :show :title :message :buttons :destructive)` | an alert | the button pressed |
| `(date-dialog :id :show :date)` | a date picker, on `(year month day)` or today | the date, `(year month day)` |
| `(web-sign-in-dialog :id :show :url :scheme)` | a web page for signing in | the address of `:scheme` the page sent the person to |

Closed without an answer, each returns NIL and can be asked for again. On a desktop
`open-photo-dialog` is the Open panel for image files, and the others show nothing and return NIL: for
a question of your own on every platform, use `dialog`.

```lisp
(when (equal (bolt:alert-dialog :id :sure :title "Delete the draft?"
                                :buttons '("Keep" "Delete") :destructive "Delete"
                                :show (bolt:button "Delete..." :id :delete))
             "Delete")
  (delete-draft))
```

A web page signed in to with `web-sign-in-dialog` comes back to the app by an address with the app's
own scheme. On Android the app declares the scheme in its manifest (below); any other app can send
such an address there, so check what comes back, with a `state` of your own and PKCE for a code, as
OAuth for apps asks.

A `text-area` is a text field of several lines: `:rows` lines tall (6 if not
given) and `:width` wide (320), with the lines that are too long going on in the
next. It returns the text and whether it changed; its lines end in a line feed.
Return puts one in. Up and Down move a line, keeping to where across the first
of them started; on a Mac, Command-Up and Command-Down go to the start and the end
of the text, and Command-Left and Command-Right to the start and the end of the
line.
The other keys, the pointer, and copy, cut and paste, are a text field's (a
triple-click selects the paragraph, up to and with its line feed); a pasted line
break stays one (a return, or a return and a line feed, becomes a line feed). It
scrolls itself to keep the caret in sight, and the wheel scrolls it. In the
semantic tree it is a `:text-area` with the text as its value and `:caret`,
`:selection` and `:offset` in its state; the machine interface's `type-text` and
`set-value` type a line feed as Return.

A `text-area` or `code-view` given `:read-only t` lets the person select,
navigate, scroll and copy the text without editing it; both also accept
`:placeholder` and `:focus`.

A text field given `:placeholder` shows it, dimmed, while it is empty: what to
type there (`:placeholder "Search widgets"`). On a frame its `:focus` is true it
takes the keyboard, as a press on it would: a field that has just appeared for
typing, in place of a word that was pressed to edit it.

A text field given `:align :center` puts its text, and its placeholder, in its
middle while all of it fits, a number between a stepper's buttons; the caret, the pointer and the input
method follow it there. Text too long for the field scrolls from its start, as
in any field.

A text field or a text area given `:plain t` is drawn as its text alone, with
no box, until it has the keyboard (or, a text field, is `:invalid`): a value in
a table of settings, edited where it is shown, or code to read and copy.

A `code-view` is a text area for code: `(bolt:code-view source :id :source
:marks '((3 :field-invalid "NAME is not bound")))`. It is drawn in the theme's
`:code` font (Menlo unless the theme says otherwise) unless given `:font`, `:width` wide
(480) and `:rows` lines tall (12), with the number of each line in a column at
its left, as wide as the widest number needs. A long line goes on in the next
row, which has no number of its own. `:marks` marks lines, each `(line colour)`
or `(line colour note)`: the line's number from 1; a colour, or a theme's name
for one (`:field-invalid` for an error, `:accent` for the line a press called);
and the words of the mark. A marked line has a band across the area a quarter of
the colour, with a bar of it at the left. With `:plain t` it is the numbers and
the lines alone, with no box and no rule between them, until it has the keyboard,
as a plain text area is. It is edited as a text area is, and
returns the text, whether it changed, and the number of the line the caret is
on. In the semantic tree it is a `:text-area` with `:line-numbers t` and its
`:marks`, each `(line note)`, in its state; VoiceOver reads it as a text area
whose help says each mark, "Line 3: NAME is not bound."

Every widget also takes `:tooltip`, words that float under it when the pointer
has rested on it for half a second, until the pointer leaves or something is
pressed or typed. A widget with a tooltip takes the pointer even if it takes no
presses (a label, a disabled button). In the semantic tree the words are the
node's `:help`, and the shown tooltip is a `:tooltip` node; VoiceOver reads them
as the widget's help.

Every widget also takes `:flex`, its share of the free space of its container. A
widget that holds something but has no words of its own (a text field, a text
area, a slider, a choice, a list, a progress bar, a canvas) takes
`:labelled-by`, the id of the label that names it, which is what an agent calls
it by: `(bolt:text-field name :id :name :labelled-by :name-label)`. The label is
the one with that id nearest the widget: in its own container first, then
outward, so two panels can each have a label `:title` and a field labelled by
it. A `checkbox` given `""` as its words and `:labelled-by` is the box alone,
called what its label says. One with no label is called what its `:tooltip`
says, as a web page's title attribute names a field.

## Containers

`divider` (`:id :direction :thickness :color :dash :flex`) draws a thin rule separating
items in a column (`:horizontal`) or row (`:vertical`); like `spacer`, it needs
no `:id` and is omitted from the semantic tree. With `:dash`, a number (dashes
and gaps that long) or `(dash gap)`, as a panel's `:border-dash`, it is dashed:
`(bolt:divider :dash '(1 2))` is dotted, as the lines of a receipt are. The dash
and the gap are taken to the nearest quarter point, as a dashed stroke's are; a
gap that comes to nothing, or a divider that would need more than 4096 dashes, is
drawn solid.

`spacer` (`:flex`, 1 if not given) is empty room that takes its share of the
free space of the row or column it is in: `(bolt:row (:fill t) (bolt:label
"Title" :id :title) (bolt:spacer) (bolt:button "Done" :id :done))` puts the
button at the right edge. It holds nothing, so it takes no `:id`, and it is not
in the semantic tree.

A `list-box` scrolls to show the selected row on its first frame, and whenever
the app gives a selected row other than the one it gave last; while the
selection stays the same, the list stays where the wheel or its bar put it.
With the keyboard, the arrows move the selection and typing the start of a row's
words selects it. Home, End, Page Up and Page Down scroll a list on a Mac and keep
what is selected; on Windows and Linux they select.

Containers take their options in a list and their children after it:
`(bolt:column (:gap 10 :cross-align :center) ...)`. They are `column` and `row`
(`:gap :main-align :cross-align :fill :flex`), `stack` (children on top of each
other), `padding` (`:all :left :top :right :bottom`), `sized` (`:width :height
:min-width :min-height :max-width :max-height :flex`, constraining a single
child and clipping only when it overflows), `panel` (padding with a
background: `:color :radius`, and an edge, `:border-color` and `:border-width`,
1 if not given), `center`, `grid`, `pressable`, `scroll`, `lazy-list`, `split`,
`context-menu`, `popover`, `dialog` and `design-surface`. `padding`, `sized`,
`panel`, `center`, `pressable` and `tree-row` take a single child (wrapping
multiple children belongs in a `column` or `row`). `:cross-align :stretch`
makes each child as wide (in a column) as the column is given; where nothing
bounds that (a column in a row), as wide as its widest child, so that a mark
under a tab's words is as wide as they are.

`pressable` (`:id :tooltip :enabled :selected :name :look :color
:selected-color :border-color :border-width :radius :gap`, the padding keys and the sizes below) is a
container that is pressed as a button is: what is in it is one under another,
`:gap` apart, on a background that answers the pointer, and it returns true on
the frame it is clicked, by the pointer anywhere on it or by Space or Return
with the keyboard on it. `:look :button` draws it in the theme's button colours
and what is in it in the button's text colour; `:look :plain` (the default)
draws it on `:color` (the theme's panel colour if none), a little darker or
lighter under the pointer. Given `:selected`, it is a toggle, drawn on
`:selected-color` when on, or the theme's selected-row colour if none is given,
with the words in it that have no `:color` in the button's text colour
(a toggle that shows it is on by what is in it gives its `:color` again). What is in it that takes presses of its own
(a button, a field, selectable text) takes them first. To a screen reader it is
one button (a `:toggle-button` with `:selected` in its state, if it is a toggle)
named by `:name`, or by the words of the labels and paragraphs in it, joined by
commas; they are not things of their own, but what can be pressed or typed into
inside it is.

```lisp
(when (bolt:pressable (:id (list :day day) :all 6 :selected (= day shown))
        (bolt:label (day-number day) :id :number :size 16)
        (bolt:label (day-reading day) :id :reading :size 12))
  (setf shown day))
```

`grid` (`:columns :gap :row-gap :column-widths :row-heights` and the sizes
below) puts its children in `:columns` columns, filling each row before the
next, and stretches each to its cell. `:column-widths` is `:equal` (the default)
or a list of numbers, each column's share of the width; where nothing limits the
width, the columns are as wide as their widest child. `:row-heights` is `:auto`
(each row as tall as its tallest child), `:uniform` (every row as tall as the
tallest child of all, as the days of a month are) or a number of points. `:gap`
is between columns and `:row-gap` (`:gap` if not given) between rows. In the
semantic tree it is a `:grid`, and each child's state has its `:row` and
`:column`, from 0.

```lisp
(bolt:grid (:id :month :columns 7 :gap 4 :row-heights :uniform)
  (dolist (day days)
    (bolt:panel (:id (day-number day) :all 6)
      (bolt:label (day-name day) :id :name))))
```

`column`, `row`, `stack`, `padding`, `sized`, `panel`, `center`, `grid` and `pressable`
also take a size (as do `scroll`, `lazy-list`, `context-menu`, `popover`, `dialog`,
`split`, `drag-source`, `drop-target` and `design-surface`): `:width` and `:height`, which fix it, and `:min-width`,
`:min-height`, `:max-width` and `:max-height`, which bound it on one side. They
are in points and hold within what the container's parent allows, which wins (a
container stretched by `:cross-align :stretch` is as wide as it is stretched
to). What is in a container given a greatest size and is too large for it is cut
off at its edges: `(bolt:panel (:id :day :height 100) ...)` is 100 points tall
whatever is in it. What is cut off is out of sight to a screen reader and the
machine interface too, which will not press it. A row of settings given `:flex 1`
and a `:max-width` takes the room the rest of its row leaves and is cut off where
that ends, so that what comes after it always shows.

`stage` (`:id :width :height`) is a window inside the window: what is in it is
laid out one under another as in a window `:width` by `:height` points,
whatever room the stage is given. Given less, it shows what fits and cuts off
the rest, which cannot be pressed and is out of sight in the semantic tree;
given more, it is no larger. It is for a designer that shows a view, or an app,
at the size it is made for, which the person changes and the window does not:
the GUI designer's canvas and the studio's App pane are on stages.

`scroll` (`:id :height :width :min-width :min-height :max-width :max-height :gap :cross-align :flex :follow`) shows what is inside it, one under another, in a
window that the wheel or a trackpad moves up and down, with a bar at the right
edge when not all of it shows. The bar's thumb can be dragged, and a press above
or below it moves by a windowful. What is inside is kept out of the room the
bar is drawn in while it shows (as much as the style's bar needs: 20 points in `:almighty`), so that a child stretched across (`:cross-align
:stretch`) is laid out that much narrower and the bar is beside it, not over it.
Where nothing limits its width, it is that much wider than what is inside. The
rows of a `lazy-list` keep out of its bar the same way.
Its `:id` is required, since the place the window
is at is kept by it. The window is `:height` points tall where nothing gives it
a height (the window is as tall as what is inside if there is no `:height`), and
`:flex` gives it a share of a column's free space instead. It is as wide as it
is allowed to be (as wide as what is inside where nothing limits it), so its bar
is beside what is inside. The wheel goes first to what is inside it (a
`list-box` scrolls its own rows), and what is left moves the window while the
pointer is over the container or anything in it. When Tab brings the keyboard to
something out of the window, the window moves as little as shows all of it and
its ring. The ring round what has the keyboard is drawn past the container's
edges, where what is inside is cut off. What is out of the window cannot be
pressed, and is `:hidden` in the semantic tree. With `:follow`, the window stays
at the end of what is inside while it is there, as more is put at the end (a
log, a REPL, a chat): the wheel takes it back to read, and it follows again once
it is at the end again.

```lisp
(bolt:scroll (:id :log :height 300 :follow t)
  (dolist (line lines)
    (bolt:label (line-text line) :id (line-id line))))
```

Moving the window lays the screen out again, so a wheel tick costs what a change
of layout does: about 0.06 ms with 50 rows of a label and a button, and 2.8 ms
with 2000 rows.

`lazy-list` (`:id :key :row-height :height :width :min-width :min-height :max-width :max-height :flex :follow`) is a `scroll` for a
long list, in which only the rows that show are described. It is written like
`dolist`, and its body is one row, `:row-height` points tall (24 if not given):

```lisp
(bolt:lazy-list (task tasks :id :tasks :key #'task-id :row-height 28 :height 300)
  (bolt:row (:gap 8)
    (bolt:checkbox (task-text task) (task-done task) :id :done)))
```

The items are a vector (a list works, but it is walked from the start to the
first row that shows). `:key` gives an item's id, which is the id of its row:
what the ui keeps for a row (a caret, the keyboard) stays with its item when the
items are reordered or one is put in above it. Without `:key` a row is known by
its index. The window is `:height` points tall where nothing gives it a height
(400 if there is no `:height`), and `:width` wide, or as wide as it is allowed
to be. A wheel tick costs the same with a million rows as with a hundred, about
0.04 ms with rows of a label and a button. Tab reaches only the rows that are
described. In the semantic tree it is a `:scroll-area` whose state also has
`:row-count` and `:first-row`, and whose children are the rows that were
described.

`split` (`:id :direction :size :min :max :keep :flex :width :height`) is two panes
with a divider between them, the first form of its body in the first and the
second in the second:

```lisp
(bolt:split (:id :sides :size 240 :min 120 :flex 1)
  (bolt:column (:id :outline) ...)
  (bolt:column (:id :canvas) ...))
```

The panes are side by side, or one over the other with `:direction :vertical`.
The first is `:size` points wide (240 if not given) until the divider is
dragged, or moved by the arrow keys once Tab or a press has given it the
keyboard; the width is kept by the split's id, and returned. A `:size` other
than the one given the frame before is taken up, so an app that keeps the width
itself gives back what was returned. It is no less than
`:min` (80) and no more than `:max`, and the second has the rest. With `:keep
:second`, `:size` is the second pane's, which keeps it as the split is made
larger or smaller (a sidebar on the right), and the first has the rest. While
there is not room for the pane its size, it is shown smaller, leaving the other
`:min`, and it is its size again when there is room: the window made smaller
and larger again leaves it as it was, and the size returned is the one chosen.
The divider is not dragged past the room there is. Each pane, `:first` and `:second` by id, is a column whose
children are as wide as it is, and what does not fit in it is cut at its edge
and cannot be pressed there. A split takes all the room its parent gives it
along its panes, so it needs a parent that bounds it (a window's column, a
`:width`) or a `:width` and `:height` of its own. The divider is a `:splitter`
in the semantic tree, whose value is the first pane's width, and a splitter to
VoiceOver. In a view, the first widget in a split is in the first pane and the
others are in the second.

`dock` (`:id :layout :flex :width :height`) is panes that the person arranges,
each `(key title body...)`, in groups of tabs side by side or one over the
other:

```lisp
(setf layout
      (bolt:dock (:id :studio :layout layout :flex 1)
        (:outline "Outline" (outline view))
        (:canvas "Canvas" (canvas view))
        (:theme "Theme" (theme-pane))))
```

A group shows the pane of the tab chosen. A tab dragged and let go of on
another group's tabs, or the middle of a group, puts its pane in that group; let
go of near a group's edge (a quarter of the way in), it splits the group there,
the pane in a group of its own; an outline shows where it would go. A group left
empty goes, and the divider with it. What is in a pane keeps its state when the
pane moves: a caret, a scroll, the items of a tree that are closed. The layout
is data, returned each frame: `(:tabs selected key ...)` for a group, and
`(:split direction size first second)` for two side by side (`:horizontal`) or
one over the other (`:vertical`), the first `size` points (with `:second` after
the second, the second is, and keeps its size as the dock is made larger or
smaller: a sidebar on the right). `:min` (80) is how small a group is made, by
its divider or by the window. Give it back as
`:layout` to keep it, in `session-let` or a file; a `:layout` other than the one
given the frame before is taken up. With none, every pane is a tab of one
group; a pane the layout does not have goes in its first group, and one the
dock is not given is left out. The active pane is the one last pressed in, whose
tab was last chosen, or that has the keyboard (the first, until one is): only
its shortcuts are heard. The tabs are buttons in the semantic tree. A pane is
moved without the pointer too. Its tab's context menu has Move to Next Group
and Move to Previous Group (when there is another group), and Split Left,
Split Right, Split Up and Split Down (when its group has another pane), which
put it beside its group. Control-Shift-Right and Control-Shift-Left move the
active pane to the next and the previous group, unless what is in the pane
takes those keys. An app moves panes by giving the dock a layout:
`(bolt:show-pane layout key)` is the layout with the pane KEY shown in its
group, `(bolt:place-pane layout key anchor zone &optional size)` the layout
with KEY put in ANCHOR's group (`:into`) or beside it in a group of its own
(`:left`, `:right`, `:top`, `:bottom`, the group put beside SIZE points wide
or tall), and `(bolt:pane-group layout key)` the keys of the group that has
KEY.

The app can draw the tabs. `:tab` is a function of a pane's key, its title,
whether it is the pane its group shows and whether it is alone in the group,
which draws what the tab shows (in place of its title on a pill): the tab is
still the dock's, pressed, dragged and with its menu, and the same to a screen
reader. `:bar` is a function of the key of the pane a group shows, which gives
a function that draws after the tabs, in the same row, or `nil`: the pane's
own tools in its group's bar. A tab alone in its group, with nothing in the
bar, is as wide as the group.

```lisp
(bolt:dock (:id :studio :layout layout :flex 1
            :tab (lambda (key title chosen alone)
                   (declare (ignore key alone))
                   (bolt:label (string-upcase title) :id :face
                               :color (if chosen :text :dim-text)))
            :bar (lambda (key)
                   (and (eq key :canvas)
                        (lambda () (bolt:button "Zoom" :id :zoom)))))
  ...)
```

`app-pane` (`constructor &key id zoom width height flex mode selected tag
theme appearance` and the size limits) is another app, working, in an area of this one: a designer
showing the app being made. `(bolt:app-pane 'my-app:make-app :id :running
:zoom 2 :flex 1)` makes the app the first time (and again if the constructor
is another) and keeps it by the pane's id, wherever in the window the pane is
described (a pane of one dock, then of another), so two app panes of a window
need two ids. It is laid out in the pane's size divided by the
zoom and drawn `:zoom` times larger, its text in fonts that size so that it is
sharp. The pointer and the wheel over it, and the keys while it has the
keyboard (a press gives it), are the inner app's, in its own points, and so is
what is typed through the input method, whose candidates open by the inner
app's caret. It returns the inner app. In the window's semantic tree it is a
canvas with the inner app's tree inside it, where the pane shows it, so
VoiceOver reads and presses what is in it and the machine interface finds and
works it (`:within` the pane's id tells it from a thing with the same id
outside). A thing in it has the keyboard in the window only while the pane
does. When the window's app is made again because code was compiled, so is
the app in the pane, from its constructor: what its `session-let`s hold and
what was done to its widgets (the keyboard, a caret, a scroll) are kept, as
in a window. If it cannot be made, the one in the pane stays and the error is
printed.

With `:mode :design` the inner app is shown and given nothing: no press, key,
wheel or move of the pointer, and nothing in it is hovered. A press on it picks
the widget of a view (`define-view`) it is on, and `app-pane` returns the
view's name and the widget's id as its second and third values on the frame
of the press. The pane outlines the widget the pointer is over, and the one
`:selected` names, a list of a view's name and a widget's id, with corner
brackets and, with `:tag`, a tag over it that says `:tag`:
`(bolt:app-pane 'my-app:make-app :id :running :mode :design :selected (list
'my-app::sign-in :name))`. What is dragged (`drag-source`) over it goes into
the container of a view under the pointer, among that container's widgets
where it is let go of, which a marker shows; a widget of a view pressed and
moved is dragged, carrying `(:move id)`. On the frame of the drop the fourth
value is a list of the payload, the view's name, the container's id and the
index. A press with Command down is the inner app's, and what follows until it
is let go of, to try a widget while designing. `:mode :run`, the default, is
as above. `:theme`, a theme or its name, is what the inner app is drawn in, if
it gives none of its own, in place of the window's theme; `:appearance`,
`:light` or `:dark`, is what `(appearance)` says in it, in place of the window's.
A frame of the inner app that fails shows its last good frame with the error
over it, as a window's does, and the window the pane is in goes on.

`app-pane-frames` (`app`) is the times of the last frames, as many as 120, of
an app in an app pane, as `app-pane` returns it: a list, oldest first, of
each frame's build, layout and paint in nanoseconds (the build being its
builds' time but the layout's and the paint's), or `nil` for an app in no
pane. The studio charts them.

`app-pane-variables` (`app`) is the variables that an app in an app pane keeps
with `session-let`, live: a list of one property list for each, of `:name` (its
symbol), `:occurrence` (1, or more for a name the app binds again), `:value`,
`:form` (its initial form, as written) and `:pinned`; `nil` for an app in no
pane. `set-app-pane-variable` (`app name value &key occurrence`) gives one a
value, and the app is drawn again with it. `pin-app-pane-variable` (`app name
pinned &key occurrence`) pins one, or unpins it with `pinned` `nil`: a pinned
variable keeps its value when the app is made again even if its initial form
was edited, and takes the new form as its own, so that unpinned it is kept
until the form is edited again. The studio's Wire shows them, to edit and pin.

`app-pane-last-press` (`app view id`) is when the widget ID of the view VIEW
was last pressed in an app in an app pane: the number of the frame the press
came in (the app's frames counted from its first) and the universal time it
came at, as two values, or `nil` if it has not been pressed.

`app-pane-events` (`app`) is the last events, as many as 500, given to an app in
an app pane, oldest first: each a list of the number of the frame it came in
and the form a replay script writes it as, without its time (`(:pointer :kind
:down :x 40d0 :y 12d0 :button 0 :buttons 1)`, `(:key :kind :down :logical-key
#\a)`); and, as a second value, how many there have been. Only what the pane
gave the app is noted: a press that picks a widget in design mode is not.
`app-pane-changes` (`app`) is the last changes, as many as 500, to what the app
keeps with `session-let`, oldest first: each a property list of `:frame` (the
frame after which it was seen), `:name`, `:occurrence`, `:old` and `:new`. A
value is compared with the last frame's by `equal`, so one changed in place (a
list pushed onto destructively) is not seen to change. `app-pane-frame-number`
(`app`) is how many frames the app has drawn, the number of its last, as these
count them. `semantic-tree` (`app`) is what the app's screen means, as a screen
reader and the machine interface are told it: a node, a property list of `:id`,
`:role`, `:name`, `:value`, `:state`, `:bounds` (in the app's points) and
`:children`, each child a node; `nil` before it has drawn. The studio's Debug
shows them.

`design-surface` (`:id :selected :tag :flex :mark-color :tag-font` and size limits) is for a designer, which draws the view being designed in
it: what is in it is drawn as it looks, one under another, and none of it works. The pointer, a press
and the keyboard do not reach it, so a button in it is not hovered or pressed and a text field in it
takes no keys. A press on it returns the id of the innermost thing with an id that the press was on,
on the frame of the press: `(let ((pressed (bolt:design-surface (:id :canvas :selected picked) (draw
view)))) (when pressed (setf picked pressed)))`. The thing whose id is `:selected` is marked with
corner brackets in the theme's ring colour, and, with `:tag`, a tag over its top left that says
it; the thing the pointer is over is outlined in the theme's dim text colour. What is in it is
in the semantic tree as it would be anywhere, so the machine interface finds it (`:within` the
surface), and a click there, or VoiceOver's press, selects it. No input reaches anything in it:
not a shortcut, not a dialog's Escape, not a press that would close a popover. What floats above the
screen from a widget in it (a menu, a dialog) takes no input either, and a dialog there does not
keep the keyboard; a `canvas` in it with `:autofocus` is not given the keyboard. What floats is
still drawn where it would be, over the rest of the window (a dialog in the middle, with its scrim).

## Themes

A theme is the colours of the widgets, their font and its size, how round the
corners of a control are, and how much room there is in and round the controls.

The library has no theme of its own. A **design system** is a project that has a
style, which draws the widgets, and themes in it: load one with your app.

| System to load | Its themes | What it looks like |
|---|---|---|
| [`almighty-bolt-almighty`](https://github.com/killianarts/almighty-bolt-almighty) | `:almighty`, `:almighty-lisp`, `:almighty-dark` | Glossy, square faces on whatever can be pressed, light or dark |
| [`almighty-bolt-aqua`](https://github.com/killianarts/almighty-bolt-aqua) | `:aqua` | Mac OS X's first look: pinstripes and gel |
| [`almighty-bolt-system-6`](https://github.com/killianarts/almighty-bolt-system-6) | `:system-6` | The Macintosh in one bit to a pixel |
| [`almighty-bolt-genera`](https://github.com/killianarts/almighty-bolt-genera) | `:genera` | The windows of a Symbolics Lisp Machine |
| [`almighty-bolt-prototype`](https://github.com/killianarts/almighty-bolt-prototype) | `:prototype`, `:prototype-paper` | Flat black and white, with hairline edges |

The library's own examples, designers and tests use `almighty-bolt-almighty`.
[Styles](#styles) says how to make one.

`(set-window-themes &key light dark (if-set :replace))` says which themes windows
are drawn in, `:light` when the system shows windows light and `:dark` when it
shows them dark (a window changes when the system's setting does); given one, it
is both. A design system calls it when it is loaded, with `:if-set :keep`, which
leaves the themes there are: so the first one loaded has the windows, and an app
that calls it itself decides. `(window-theme appearance)` is the theme of a
window for `:light` or `:dark`. With none loaded and none said, opening a window
is an error, `no-window-theme`, that says what to load.

An app can draw in a theme of its own instead. `(appearance)` says which the system shows, `:dark` or `:light`, so that an
app with a light theme and a dark one of its own can draw in the one that suits:
`(with-theme ((if (eq (bolt:appearance) :dark) :my-dark :my-light)) ...)`.

`(define-theme name (&key base) &rest settings)` defines the theme
called `name`, a keyword, like `base` with `settings`:
`(define-theme :sea (:base :almighty) :accent "#20a090")`. With no `:base` it has
to give the seeds and a `:style`, and what it leaves out is worked out from them
or is the library's plain size or font. Defining it again changes
it, and an open window shows the change at once. `(make-theme &key name base
&rest settings)` makes one without naming it.

`(with-theme (theme) body...)` draws what `body` describes in `theme` (a theme
or its name), and a menu, popover or dialog that `body` opens. With it round the
whole app, the window and its background are in that theme. A tooltip and a
toast are in the window's theme.

The settings (`+theme-settings+`):

- The seeds, `:background`, `:text` and `:accent` (the colour of a button, a
  chosen row and the selection). A theme that gives a seed works out the colours
  that come from it again, and keeps its base's others; a colour given as well
  as its seed is what was given.
- The colours worked out from them: `:panel`, `:dim-text`, `:button-text` (the
  words on a button, and on the chosen row of a list or a menu), `:ring` (round
  what has the keyboard), `:field-border`, `:field-fill`, `:field-invalid`,
  `:field-disabled`, `:selection`, `:caret`, `:track`, `:thumb`,
  `:row-selected`, `:row-hover`, `:scrim`, `:tooltip`, `:tooltip-text`,
  `:button`, `:button-hover`, `:button-pressed` and `:button-disabled`.
- `:font-name` and `:font-size`, the family and size every role starts from.
- The font of each role (`+font-roles+`): `:body-font` (most widgets' text),
  `:label-font` (small words over things, for an app to ask for as `:label`),
  `:heading-font` (bold and two fifths larger unless given), `:code-font` (Menlo,
  two points smaller, unless given) and `:button-font`. Each is a font as a
  widget's `:font` takes it, but not another role: `:heading-font ("Georgia"
  :size 30)`. What it does not give is the role's own, from `:font-name` and
  `:font-size`. A role font can also be given as a designator literal read as data.
- `:radius`.
- `:style`, the name of the style that widgets are drawn in, one of
  `(style-names)`: see [Styles](#styles).
- What a style may draw by; each design system says which of these it heeds:
  `:border-width` (`0` to `8`, `1` if not given), `:shadow-style`
  (`+shadow-styles+`: `:none`, `:soft`, `:hard`, or `:stipple`), `:focus-style`
  (`+focus-styles+`: `:ring`, `:glow`, `:marquee`, or `:brackets`),
  `:caret-style` (`+caret-styles+`: `:bar`, `:thick`, or `:block`), and
  `:surface-pattern` (`+surface-patterns+`: `:solid`, `:pinstripe`,
  `:checkerboard`, `:dots`, or `:crosshatch`).
- `:spacing`, the seed of the sizes: 1 is the sizes listed in `+theme-sizes+`,
  1.25 a quarter more. A theme that gives it works out the sizes
  again, except those it gives too, each its size at 1 times the spacing, to the
  nearest point.
- The sizes, in points (`+theme-sizes+`, with each at a spacing of 1):
  `:button-padding-x` and `:button-padding-y` (round the words of a button, a
  menu button and a dropdown), `:field-padding-x` and `:field-padding-y` (round
  the text of a field, a combo box and a text area), `:row-height` (a row of a
  list box or a menu), `:menu-padding`, `:popover-padding`, `:popover-gap`,
  `:dialog-padding`, `:dialog-gap`, `:option-gap` and `:option-row-gap` (between
  the options of a choice), and `:control-height` (a checkbox, a switch, an
  option), `:slider-height` and `:progress-height`. The room in a toast and a
  tooltip follows the spacing as well.

A colour is `"#rrggbb"`, `"#rrggbbaa"`, or a packed colour (`pack-color`), and
`+theme-colors+` lists the settings that are colours. Where a widget or
container takes a `:color` (a label, a paragraph, a panel, a pressable), it may
also be a colour of the theme it is drawn in: a setting, such as `:accent` or
`:dim-text`; `(:accent :alpha 0.2)`, a colour with that much of it showing; or
`(:mix :accent :background 0.8)`, the colour that far from the one to the other,
each of which may be any of these. Such a colour follows the theme: a tint given
as `(:accent :alpha 0.2)` suits a dark window and a light one, and what
`with-theme` draws. `(theme-color designator)` is the packed colour of a
designator in the theme being described in (`(current-theme)`). Themes also
support custom `:extra` keyword colour plists (accessed with `theme-extra` and
resolved by `theme-color`), `(spaced size)` scales points by the theme's spacing,
`(change-theme-setting name key value)` updates a named theme setting,
`(find-theme name)` is the theme, `(theme-names)` the names there are,
`(theme-setting theme setting)` one of its values, `(theme-style theme)` its widget
style, and `(theme-form theme)` the
`define-theme` form that defines it again.
The theme designer lives in `almighty-bolt-studio`
(`(almighty-bolt-studio/theme-designer:open-designer)`, with a design system loaded): it makes a theme by eye, starting
from any theme there is, and writes its `define-theme` form. `(contrast-ratio a b)` is the WCAG contrast of two
colours (text is easy to read at 4.5 or more), `(mix-colors a b fraction)` a
colour between two, `(parse-color designator)` a packed colour, `(unpack-color color)` returns its four `0..255` channel values, and `(color-hex
color)` its `"#rrggbb"`.

### Styles

A style is an object that draws the widgets. How a widget works (its text, its
scrolling, what a press finds, what a screen reader reads) is the library's, and
the same in every style; what it looks like is a set of generic functions that
the style has methods for. The library defines the functions and has no style.

`(define-style name (superclass...) &key name)` defines a class of style and
registers it for themes to name: `my-look-style` is `:style :my-look`. Made from a
design system's, it draws what that does except where it has a method of its own:

```lisp
(bolt:define-style my-look-style (almighty-bolt-almighty:almighty-style))

(defmethod bolt:paint-button-chrome ((style my-look-style) canvas x y w h &key state &allow-other-keys)
  (bolt:push-rounded-rect canvas x y w h 4 (if (eq state :pressed) #x224466FF #x336699FF))
  #xFFFFFFFF)                    ; the color of its words

(bolt:define-theme :my-look (:base :almighty) :style :my-look)
```

With no superclass it is a `widget-style`, which draws nothing: it has to have a
method for each `paint-` function of what it is used for. A design system is
such a style and its themes, in a system that depends on `almighty-bolt` and
ends with
`(bolt:set-window-themes :light :my-look :dark :my-dark-look :if-set :keep)`;
those above are examples to start from. The package
`almighty-bolt/test-support/style-checks` checks what every style and theme has
to do: words that can be read, a caret that blinks, scrollbars that are dragged
where they are drawn, and icons in the color of the words beside them.

Every hook is a `style-generic-function`, so adding or redefining a method
automatically invalidates cached frames and repaints open windows. Available
hooks: `paint-background`, `paint-focus`, `paint-caret`,
`paint-button-chrome`, `paint-field-chrome`, `paint-gutter-chrome`,
`paint-slider`, `paint-progress`, `paint-checkbox-indicator`,
`paint-radio-indicator`, `paint-switch-control`, `paint-segments-chrome`,
`paint-tabs-chrome`, `paint-dropdown-chrome`, `paint-menu-chrome`,
`paint-menu-item-chrome`, `paint-scrollbar`, `paint-scroll-edges`,
`paint-list-row-chrome`,
`paint-tooltip-chrome`, `paint-toast-chrome`, `paint-spinner`,
`paint-splitter`, `paint-panel-chrome`, `paint-pressable-chrome`,
`paint-popover-chrome`, `paint-dialog-chrome`, `paint-scrim`,
`paint-divider`, `paint-tree-focus`, `paint-tree-row`, `style-metric`,
`paint-overscroll`,
`style-text-shift`, `style-scrollbar-inset`, and `style-scrollbar-track`. A bar is dragged where
it is drawn: `style-scrollbar-track` returns where the track begins, how long
it is and the least height of the thumb, `(scrollbar-thumb style h
shown-fraction position-fraction context)` returns the thumb's top and height
from it, `style-scrollbar-inset` is how far in from the right edge a press is
the bar's, and the `:scrollbar-room` of `style-metric` is the width kept for
the bar beside what scrolls. Two more metrics are heights: `:tab-padding-y`, the room above and
below the words of a tab (a button's, unless the style says otherwise), and `:plain-dropdown-room`,
how much taller a plain dropdown is than its words (4 points). `(style-text-shift style widget
&key variant state selected open color)` returns how far right and down the words of a `:button`,
its icon (`:button-icon`), the words of a `:dropdown`, a `:menu-button`, a `:segment`, a `:tab`, a
`:checkbox`, a `:radio` or a `:switch`, or all that is in a `:pressable`, are drawn from where they would be, so that they can go down with a face that is
pressed; it moves the drawing only, not the layout, what a press finds or what a screen reader is
told, and is 0 and 0 unless the style says otherwise. A method of `paint-field-chrome` may take `:context`,
which is `:text-field`, `:combo-box`, `:text-area`, `:code-view` or `:list-box`. `style-button-text` is the colour of the words,
given none of their own, in a pressable that looks like a button or is a toggle
that is on. `(style-pressable-text style theme outside &key color selected enabled)` is that of the words in
any other: a plain one, one of the app's own `color`, or, with `selected`, a toggle that is on and has
that color as its `:selected-color`. It returns `outside`, the color of words around the pressable
(`nil` for the theme's text), unless the style says otherwise, as one whose faces are light on a dark page must.
`(style-divider-color style theme)` is the color of a divider that is given none and is dashed or thicker
than a hairline (`paint-divider` draws a plain one). Style helpers `register-style`, `find-style`,
`style-names`, `invalidate-styles`, `with-alpha`, `paint-box-shadows`,
`paint-box-border`, `push-pattern` (`+fill-patterns+`), `make-nine-slice`,
`nine-slice-p`, `push-nine-slice`, and `context-push-nine-slice` are exported
from `almighty-bolt`.

## Time

`(bolt:now)` is the time of the frame in nanoseconds, and `(bolt:ask-for-frame)`
asks for another one: a still app draws nothing and costs no CPU, and an
animation asks for the next frame itself. `(bolt:build-again)` has the frame
being built built once more before it is shown, for something drawn early that
says what is learned later: a header that counts what the pane under it shows
keeps the count, and when it changes asks, and the frame shown says it. (A
frame is built again a few times at most.)

## Canvas

A panel or a pressable given `:border-color` has an edge of that colour,
`:border-width` points wide (1 if not given), drawn inside it and round its
corners: `(bolt:panel (:id :today :border-color :accent :border-width 2) ...)`
rings a day without hiding its own colour. In a canvas, `push-rounded-stroke`
draws such an edge: `(push-rounded-stroke list x y width height radius
stroke-width color &optional dash gap)`, a stroke of up to about 60 points.
`:border-dash` dashes the edge: a number for dashes and gaps that long, or
`(dash gap)`, `(bolt:panel (:id :drop :border-color :dim-text :border-dash '(6
4)) ...)`. The dashes start at the left end of the top side and go clockwise,
round the corners too, to the nearest quarter point, up to 1023.75 points each.

A panel or a pressable given `:shadow` casts a soft shadow under it: `(:x :y
:blur :spread :color)`, each optional, moved `x` across and `y` down, blurred by
`blur` points as a design tool blurs (it reaches about a blur and a half past
the panel; 0 is a sharp edge), `spread` points larger all round (smaller if
less than 0), in `color` (black a quarter showing if not given). A list of them
is drawn in order, the first under the rest, as a design tool stacks them:
`(bolt:panel (:id :card :all 16 :shadow '((:y 1 :blur 2 :color ("#000000"
:alpha 0.12)) (:y 8 :blur 24 :color ("#000000" :alpha 0.16)))) ...)`. A shadow
reaches past the panel's edges, but a scroll container, a pane or anything else
that cuts what is in it at its edges cuts it there too. A translucent panel
shows its shadow through it. In a canvas, `(push-shadow list x y width height
radius blur color)` draws one, before what casts it; `(push-backdrop-blur list x y width height
radius blur &optional tint)` draws what is under a rounded rectangle blurred, with `tint` laid over
it as far as its alpha says, the frosted glass of a translucent bar or sheet (each one makes the
renderer copy the frame so far, so draw a few a frame, not one a row); and `(context-push-image
context list image x y width height &key tint (opacity 1))` draws an image to
fill the rectangle, tinted as the widget's `:tint` is. `(push-rounded-gradient
list x y width height radius top-color bottom-color)` fills a rounded rectangle
with a vertical linear gradient (the bottom colour quantized to 6 bits per RGBA
channel).

A `canvas` (`width` and `height` may be `nil` when sized by `:flex` or a container) is an area that you draw in and handle input for. `painter` is called
with the display list, the context, and the width and height, and draws from the
top left; what it draws is drawn once if it is the same as last frame. The width
and height are those it was laid out at: a canvas given `:flex`, or held smaller
than it asks by its container, is painted at the size it has, from the frame after
the one that lays it out so, which it asks for at once (the first frame, not yet
laid out, paints it at the size it asks). Draw with
`push-rect`, `push-rounded-rect`, `push-clip` and `push-unclip`, colours made by
`pack-color`, and text with `context-push-text` after `context-font` (`context
name size &optional weight tracking`: a weight from 1 to 1000 or a name, `:thin`
to `:black`, and the points of space after each character) and
`context-measure`. `(context-push-text context list font string x baseline color
&optional turn)` with `turn` `:up` or `:down` draws the text turned a quarter
about the point `x`, `baseline`, where it starts, reading up or down from it.
The events the canvas returns are `(:press x y button
click-count)`, `(:move x y)`, `(:drag x y)`, `(:release x y inside-p)`, `(:key
event)` (see `key-event-logical-key` and the `+key-...+` and `+modifier-...+`
constants), `(:text string)`, `(:composition kind text selection-start
selection-length)`, `(:wheel dx dy)` and `(:exit)`, with points in the canvas.
`make-text-state` and `edit-text` are the text editing that the text field uses.
`:cursor` gives the pointer a shape over the canvas: `:arrow`, `:text`,
`:pointing-hand`, `:crosshair`, `:open-hand`, `:closed-hand`, `:not-allowed`,
`:resize-left-right` or `:resize-up-down`. The app can pass another each frame,
as what is under the pointer changes (a pointing hand over something that can be
pressed). The 7GUIs Cells and Circles and the stress apps' editor are canvases.

The pointer is a text cursor over a text field, a text area, a combo box and
selectable text, and while a selection is dragged from one; it is an arrow
everywhere else, unless a canvas says otherwise.

## Phones and touch

This is what the library does with what a phone sends it, and what an app can write for it; a
desktop sends none of it, and there these functions say nothing is in the way. The shells that run an
app on a phone are under **The native side**, below.

**Fingers.** The first finger down is the pointer, so buttons, sliders and lists work as they are.
In a scroll container or a lazy list a press waits until the finger taps or rests, and a finger that
goes up or down scrolls instead and presses nothing; one that goes sideways moves the slider it is
on. A finger reaches a small control from a little outside it, nothing stays hovered when it lifts,
and a touch the system takes away clicks nothing. A list scrolls on after a flick and past its ends
as the system does: rubber bands on iOS, a stretch on Android. A canvas given `:multi-touch t` is
also told of every finger that began on it, as `(:touch id kind x y)` events, `kind` being `:began`,
`:moved`, `:ended` or `:cancelled`.

**The edges of the screen.** `(bolt:safe-area () child)` keeps `child` clear of the status bar, the
home indicator and the software keyboard (`:edges` says which sides, `:keyboard nil` leaves the
keyboard out), and a focused field in a scroll container is brought above the keyboard.
`(bolt:safe-area-insets)` (top, right, bottom, left) and `(bolt:keyboard-inset)` give the numbers,
in points.

**The person's settings.** The themes' fonts grow with the text size the person has set;
`(bolt:font-scale)` is that factor, for a canvas's own fonts. `(bolt:reduced-motion-p)` and
`(bolt:high-contrast-p)` say what else they asked for, and `bolt:appearance` follows the system's.

**Back.** `(bolt:back-pressed)` is true in the frame the system's back gesture or button goes
through. A dialog or a menu that is open takes it first, as it takes Escape.
`(bolt:back-gesture)` gives the gesture as it goes (phase, progress and edge).
A frame that calls either takes the gesture, so ask only where there is somewhere to go back to:

```lisp
(when (and (cdr screens) (bolt:back-pressed))
  (pop screens))
```

Where a frame does not ask and nothing floats, the shell leaves back to the system (in C,
`bolt_host_takes_back`).

**Selecting text.** A tap puts the caret. Two taps or a long press on a `text-field`, `text-area` or
`code-view` select a word (a long press where there is none puts the caret there), and bring up a
knob under each end of the selection, to drag it by, and a bar with Cut, Copy, Paste and Select All.
They go when the person types or presses elsewhere. A password offers no Cut or Copy, and a
read-only area no Cut or Paste. On a selectable `label` or `paragraph` a long press brings up Copy
and Select All, with no knobs. A style draws the knobs with `paint-text-handle`. An iPhone asks the
person before an app reads the clipboard, so it asks when they press Paste.

**The software keyboard.** A text field says which keyboard it wants with `:keyboard` and what the
return key says with `:return-key`; `:autocorrect nil` turns correction off, and `:secure t` makes a
password field, which shows dots, is not read aloud and cannot be copied.

**Haptics.** `(bolt:haptic :success)` plays one, on a device that has them: `:selection`, `:light`,
`:medium`, `:heavy`, `:success`, `:warning` or `:error`.

**The native side.** [`native/include/bolt_mobile.h`](../native/include/bolt_mobile.h) says what a
phone app's native code calls and what it provides; the header is its documentation. The system
`almighty-bolt/mobile` is the Lisp behind it (with `almighty-bolt/mobile-c`, what ECL adds to call C), and an app is opened by the name it was given with
`(almighty-bolt/mobile/c-api:register-app "counter" 'make-counter)`. `native/build.lisp` makes the
static library, with ECL, and `make test-mobile ECL=/path/to/ecl` checks it from C.

**iOS.** [`native/ios/BoltKit/`](../native/ios/BoltKit/) is the shell for iOS 15 and later:

```objc
#import "BoltView.h"
#include "bolt_mobile.h"

/* Once, on the main thread, before any view. */
bolt_runtime_init(argc, argv);
/* One Bolt view at a time. */
window.rootViewController = [[BoltViewController alloc] initWithAppName:@"counter"];
```

It needs ECL built for this Mac, the Simulator and, for a device, iOS: `native/build-ecl.sh DIR host`,
then `ios-sim` and `ios`. `native/ios/build.sh simulator`, `device` or `xcframework` cross-compiles the
system `BOLT_SYSTEM` names (the sample's, `almighty-bolt/mobile-sample`, if none) and builds
`build/ios/`; it reads `ECL`, `ECL_IOS_SIM` and `ECL_IOS` for where each ECL is. An app links
`libBoltKit.a` with Foundation, UIKit, Metal, QuartzCore, CoreText, CoreGraphics,
UniformTypeIdentifiers, PhotosUI and AuthenticationServices; [`native/ios/Sample/`](../native/ios/Sample/) is one, with its Xcode project.
`make test-ios` builds it and runs its UI tests in the Simulator (`BOLT_SIMULATOR` names which, as
`xcodebuild -destination` does); typing needs the Simulator's software keyboard, which it hides while
a hardware keyboard is connected.

A font is asked for by name, as on macOS, and `"System"` and `"System Mono"` are the system's own.
`load-image` and `load-font-file` read files as on a desktop, and a photo is turned the way it says it
was held. The files the app carries, which `bolt:resource` names, are those in the app bundle:
`BOLT_RESOURCES=path/to/assets native/ios/build.sh` copies that directory into the sample's app.
A file to be saved has no panel on iOS: it is put in the app's documents, under the name offered.

**Android.** [`native/android/boltkit/`](../native/android/boltkit/) is the shell for Android 12 (API
31) and later, on arm64, a Gradle library module. An activity that is one app is:

```kotlin
class CounterActivity : BoltActivity() {
    override fun appName() = "counter"
}
```

`BoltView(activity, "counter")` is the view, for an activity of your own. Declare the activity with
`android:configChanges="uiMode|fontScale|orientation|screenSize|screenLayout|smallestScreenSize|density|keyboard|keyboardHidden|navigation|locale|layoutDirection|colorMode"`,
or a turned phone starts the app anew; with `android:windowSoftInputMode="adjustNothing"`, since the
app makes room for the keyboard itself; and the application with
`android:enableOnBackInvokedCallback="true"`, for predictive back. An app that signs in on the web
declares where it comes back to, with its own scheme:

```xml
<activity android:name="com.almightylisp.bolt.BoltRedirectActivity" android:exported="true"
          android:theme="@android:style/Theme.NoDisplay">
  <intent-filter>
    <action android:name="android.intent.action.VIEW" />
    <category android:name="android.intent.category.DEFAULT" />
    <category android:name="android.intent.category.BROWSABLE" />
    <data android:scheme="myapp" />
  </intent-filter>
</activity>
```

An activity of your own, not a `BoltActivity`, passes `onActivityResult` to the view's, for the
pickers, and tells it when it is paused and resumed (`boltView.paused()`, `boltView.resumed()`).

It needs ECL built for this Mac and for Android (`native/build-ecl.sh DIR host`, then `android`), the
Android SDK and NDK, Gradle, and the sources of HarfBuzz and FreeType. `native/android/build.sh`
cross-compiles the system `BOLT_SYSTEM` names (the sample's, `almighty-bolt/mobile-sample`, if none)
into `libboltkit.so` and builds the sample's APK; it reads `ECL`, `ECL_ANDROID`, `ANDROID_HOME`,
`ANDROID_NDK_HOME`, `HARFBUZZ_SRC`, `FREETYPE_SRC` and `GRADLE` for where each is.
`native/android/build.sh test` runs the sample's tests on the device or emulator `adb` has. On an
emulator, start it with `-gpu host`: in software a frame takes tens of milliseconds.

`load-image` and `load-font-file` read files as on a desktop. A font file's family is asked for by
name before the system's fonts, and what it lacks is drawn by them. The files the app carries, which
`bolt:resource` names, go in the package under `assets/bolt-resources/`, and BoltKit unpacks them into
the app's files when it starts, once for each install. `BOLT_RESOURCES=path/to/assets` names the
directory that `build.sh` puts in the sample.

A shell of your own provides `image_read` and `font_register` and calls
`bolt_set_resource_directory`; without them `load-image` and `load-font-file` signal errors.

**Changing the app while it runs.** A build you are working on can take new code, on either system,
without being built or launched again. Turn it on in the app: `boltView.reloadDirectory` on iOS,
`boltView.reloadFrom(directory)` on Android. The samples do when asked, in a build for the Simulator on
iOS and in a debuggable build on Android:

```bash
xcrun simctl launch booted com.almightylisp.bolt.sample -BoltApp counter -BoltReload YES
```

```bash
adb shell am start -n com.almightylisp.bolt.sample/.SampleActivity --es BoltApp counter --ez BoltReload true
```

Then `native/push.sh` sends source files to the running sample, which loads them and makes the app
again, with what its `session-let` keeps still there:

```bash
native/push.sh ios examples/counter.lisp
```

A file is loaded as ECL loads source, so what it defines is interpreted, not compiled, until the app
is built again. A file that does not load is reported in the device's log and the app goes on as it
was. There is no connection to the app and no REPL: the app looks in a folder of its own twice a
second. Whoever can write there can run any code in the app, so turn this on only in your own builds.

A font is asked for by name: `"System"` is the system's sans, a name with "Mono" in it its
monospace, and `"Times"` and `"Georgia"` its serif. A file to be saved has no panel: it is put in the
app's files directory, under the name offered. Image files are not read, and color emoji are drawn
in one color.

## Screens, tabs and sheets

A phone's ways of getting about, which work with a mouse too.

**Screens over one another.** `nav-stack` shows the first screen of a path, a list with the screen on
top first. Its body is run to describe a screen, and must describe any screen it is given: while one
slides over another, both are.

```lisp
(bolt:session-let ((path (list :places)))
  (lambda ()
    (bolt:column (:gap 0 :fill t)
      (bolt:nav-stack (screen path :id :stack
                                   :title (if (eq screen :places) "Places" screen)
                                   :back (pop path))
        (if (eq screen :places)
            (when (bolt:button "Harbor") (push "Harbor" path))
            (bolt:label screen))))))
```

A longer path slides the new screen in from the right, and a shorter one slides the top one away.
`:back` is what goes back one screen, run for the bar's `‹ Back` (`:back-label` says something else),
a swipe from the left edge of an iPhone, and Android's back. Without it there is no way back but the
app's own. The bar shows while there is a `:title` or somewhere to go back to, and keeps clear of the
status bar. Each screen keeps its scroll position and other state while it is on the path.

**Tabs.** `(bolt:tab-bar '("Places" "More") selected :id :tabs :badges '(nil 3))` returns the tab
chosen and whether it changed this frame; the app draws that tab's screen. Put it last in a column
that fills the window, and it reaches under the home indicator.

**Sheets.** A `bottom-sheet` shows while `:open` is true, and returns true on the frame the person
dismisses it:

```lisp
(when (bolt:bottom-sheet (:id :sheet :open open :detents '(:half :full))
        (bolt:label "Choose one"))
  (setf open nil))
```

It rests at its `:detents` (`:half`, `:full` or a height in points, the first the one it opens at;
`'(:half :full)` if not given).
A finger drags it between them; dragged up it grows before a list in it scrolls, and a list dragged
down from its top takes the sheet with it. A mouse drags it by its top. Dragging it below the
shortest, a press beside it, Escape or the system's back dismisses it.

**Pull to refresh.** `scroll` and `lazy-list` take `:on-refresh`, a function called when a finger
pulls the list down past its top and lets go, and `:refreshing`, true while the app is at it: a
spinner shows, and the list is not asked again until it is false.

**Long press.** A finger held still for half a second on a `context-menu` opens its menu, and
lifting it clicks nothing.

**What a style says.** `paint-page`, `paint-bar`, `paint-tab-item`, `style-tab-text`, `paint-sheet`
and `paint-refresh` draw these; `style-metric` has `:tab-bar-height` (49 points over the home
indicator) and `:transition-ms` (300, and none when the person has asked for reduced motion); and
`style-overlay-presentation` returns `:sheet` to bring the menus of `dropdown`, `menu-button` and
`context-menu` up from the bottom in rows 48 points tall, where the default is `:popup`.

## Numbers that move

`(bolt:spring id target)` is where the number called `id` has got to on its way to `target`, moved
as a spring moves it (`:response` is about how many seconds it takes, and `:damping` 1 comes to rest
without passing the target). `(bolt:tween id target :duration 0.2)` gets there in that many seconds,
along `:easing` (`:linear`, `:ease-in`, `:ease-out` or `:ease-in-out`). Both ask for frames until
they arrive, carry on from where they are when the target changes, start at `:from` if given, and
jump for a person who asked for less motion.

## The screen as a tree

Every widget says what it is (a `button`, a `text-field`, a `list`, a
`checkbox`...), what it is called, what it holds, its state (focused, disabled,
the caret, the selected item) and where it is, and the containers hold what is
in them. The tree is made when it is asked for, from the frame that was last
drawn, so a frame costs nothing for it. A node is a property list: `(:id :name
:role :text-field :name "Name:" :value "Ada" :state (:focused t :hovered t
:caret 3) :bounds (310.0 60.0 160.0 26.0))`.

### VoiceOver

VoiceOver reads the tree through the system's accessibility API. Each widget is
an element of the window's view, with its name as the label (a static text says
its words as its value), its value, whether it is enabled, and its place on the
screen, which is worked out when it is asked for so that a window that was moved
is where it says. The widget's `:id` is its accessibility identifier. The roles
are:

| Widget               | Role                  | Inside it                                                                                                                                   |
|----------------------|-----------------------|---------------------------------------------------------------------------------------------------------------------------------------------|
| `label`, `paragraph` | `AXStaticText`        |                                                                                                                                             |
| `button`             | `AXButton`            |                                                                                                                                             |
| `pressable`          | `AXButton`            | what can be pressed or typed into inside it; its labels are its name                                                                        |
| `grid`               | `AXGroup`             | its cells, each with its `:row` and `:column` in the semantic tree                                                                          |
| `text-field`         | `AXTextField`         |                                                                                                                                             |
| `text-area`          | `AXTextArea`          |                                                                                                                                             |
| `code-view`          | `AXTextArea`          | its help says what each of its marks says, with the line                                                                                    |
| `combo-box`          | `AXComboBox`          | while its suggestions show, an `AXMenuItem` for each                                                                                        |
| `checkbox`, `switch` | `AXCheckBox`          |                                                                                                                                             |
| `spinner`            | `AXBusyIndicator`     |                                                                                                                                             |
| `menu-button`        | `AXMenuButton`        | while its menu is open, an `AXMenuItem` for each row                                                                                        |
| `dropdown`           | `AXPopUpButton`       | its value is the option it shows; while its menu is open, an `AXMenuItem` for each row, which can be pressed                                |
| `slider`             | `AXSlider`            | its value, and its least and greatest                                                                                                       |
| `progress`           | `AXProgressIndicator` | its value, from 0 to 1                                                                                                                      |
| `image`              | `AXImage`             | only with a `:label`, which is its name                                                                                                     |
| `choice`             | `AXRadioGroup`        | an `AXRadioButton` for each option, valued 1 if it is the chosen one, with the identifier of the choice and the option's number after a dot |
| `list-box`           | `AXList`              | an `AXRow` for each row that is showing, the picked one selected, with the identifier of the list and the row's number after a dot          |
| `canvas`, `scrim`    | `AXGroup`             |                                                                                                                                             |

Containers that only lay things out (and `scroll`) are not elements, and what is
in them is taken up to their parent. An element stays the same object while its
widget is on the screen (it is found by the ids from the top, and by position
for a container with no id; a row by its number in the list, so that it is the
same when the list scrolls), so a screen reader's cursor stays on it.

A button, a check box, an option or a row can be pressed from VoiceOver; the
press is a move, a press and a release in the middle of the thing, delivered to
the window as a hand's would be, and a disabled one is not pressed. A slider can
be moved up or down by a twentieth of its range, by pressing where the value
then is. A text field can be given the keyboard, which a press on it does. The
view says which element has the keyboard and which is under a point. Once
something has asked what the window shows (VoiceOver, the Accessibility
Inspector), or while the system says that VoiceOver or Switch Control is
running, the system is told after each frame when a value changed, when elements
came or went, when one moved or changed size (so that the cursor of a screen
reader follows it), when the picked row of a list changed, and when the keyboard
moved; before that nothing is worked out until the system asks, and a window at
rest does no work. (The system's own flag for VoiceOver was found to say no
inside an app while VoiceOver was running, so it is not what this goes by
alone.) A list is read as the rows that are showing. On Windows, Narrator reads the same
tree (see [Narrator](#narrator)), and on Linux, Orca (see [Orca](#orca)).

VoiceOver says a changed value only for the thing its cursor is on. A `label` or
`paragraph` given `:live t` is read out, by announcement, whenever its text
changes, wherever the cursor is: `(bolt:label (princ-to-string count) :id :count
:live t)`. One that has just appeared is not read out, only one that changes;
use it for a result, a count or a status, not for text that changes every frame.

### Narrator

On Windows, Narrator, and any other client of UI Automation, reads the same tree,
through providers the window gives UI Automation: each widget is an element with
the control type that fits it (Text, Button, Edit, ComboBox for a combo box and
a dropdown, CheckBox, ProgressBar for a spinner and a progress bar, MenuItem,
Image, Slider, Separator for a divider, a Group of RadioButtons for a choice and
TabItems for a tab bar, List and ListItem, Tree and TreeItem), its name, its
value, whether it is enabled and has the keyboard, its place on the screen in
pixels, and the widget's `:id` as its AutomationId. An element is the same while
its widget is on the screen, as with VoiceOver.

What a screen reader does to an element is done as a hand would, by a press
where it is: Invoke presses a button, a menu item or a menu button; Toggle checks
a check box; Select chooses an option or a row; a slider is set to a value;
Expand and Collapse open and close a dropdown or a menu button; Show Context Menu
opens the menu of a thing in a `context-menu` (a dock's tab among them), as a
secondary press there does; and SetValue types into a field, in place of what it held (a click on it, the shortcut that
selects all, then the text). A field can be given the keyboard. A disabled one
answers that it is not enabled, and one that went away that it is not there.
While a client listens, the window tells UI Automation when the keyboard moved,
when a value changed, when an option or a row was chosen, when a dropdown or a
menu button opened or closed and when things came or went; a `:live` label's new words and a toast are read out as notifications of
the window's, wherever Narrator is.

### Orca

On Linux, Orca, and any other client of AT-SPI, reads the same tree over the
accessibility bus: the app is an application, each window a frame, and each
widget an object with the role that fits it (label, button, entry, text, combo
box for a combo box and a dropdown, check box, progress bar, slider, separator
for a divider, a panel of radio buttons for a choice and page tabs for a tab
bar, list and list item, tree and tree item, menu item, and the menu bar drawn
in the window with its menus), its name, its states, its place in the window
(Wayland does not say where the window is on the screen), a tooltip as its
description, and the widget's `:id` as its accessible id.

It is worked as with Narrator, by presses where things are: the actions `click`,
`expand`, `collapse` and `show-menu`; a slider's value set; a field's text read
a character, word or line at a time, and typed into; an option of a choice or a
row selected; a field given the keyboard. Once something has asked what a window
shows, or while the desktop says that a screen reader runs, the window tells
when elements came or went or moved, when a value or a text changed, when the
keyboard moved and when a dropdown opened or closed; a `:live` label's new words
and a toast are announcements. An app run with `NO_AT_BRIDGE=1` is not on the
accessibility bus, as GTK's are not.

Orca reads some things only one way, so the tree says them that way. A dropdown's
name ends with what it shows ("Fruit Apple"). The row the keyboard is on in an
open menu is said to have the keyboard, and so is the chosen option of a choice or
tab bar that has it. A menu item's shortcut is not said.

Two other things use the tree, in different systems because they are for
different people.

## Windows

An app can open more windows. `(bolt:open-window 'make-preferences :title "Preferences" :width 400 :height 300)` opens one that shows the app `make-preferences` makes, and returns it; `(bolt:close-window window)` closes it as its close button would. It can be called in the app's function, where a button says it was pressed (the window opens after the frame), or from the REPL while a window is open, or before one is, when it starts the windows as `open-app` does without being the app's window. In the app's function, `(bolt:this-window)` is the window the app is in, the one whose frame is being built: `(bolt:close-window (bolt:this-window))` where a button says it was pressed closes the app's own window, and `(bolt:open-window 'make-details :beside (bolt:this-window))` opens one next to it. Outside a frame it is `nil`.

Each window's app is an app of its own, with its own `session-let`. What two windows share is the Lisp they share: a closure that the constructor makes over the first app's variables, or a special variable. A frame in which one window took input (a press, a key, the wheel) draws the others again, so each shows what the other changed; a frame that took none does not, so windows do not keep waking each other. While you are developing (`open-app`, or `run-app` with `:hot` or `:watch-systems`), compiling code makes every window's app again. Closing the app's window leaves the others open, and closing the last one stops the windows' loop; `close-app` closes the app's window only. `(almighty-bolt/machine/host-session:open-session window)` is a machine-interface session on a window that `open-window` returned.

Where a window opens is given to `open-app`, `open-window` and `run-app`. `:top`, `:left`, `:bottom` and `:right` are points from that edge of the screen's usable area (below the menu bar and beside the Dock), as CSS's absolute positioning has them: `(bolt:open-window 'make-palette :top 0 :right 0)` opens in the top right corner. When both `:left` and `:right` are given `:left` is taken, and `:top` before `:bottom`; along an axis that has neither, the window is in the middle. `:beside window` (one that `open-app` or `open-window` returned) opens it next to that window, on its `:side` (`:right`, the default, `:left`, `:above` or `:below`), `:gap` points away (12), with the edges lined up, or on the other side if there is no room. With none of these, the first window opens in the middle of the screen and each after it below and to the right of the last one opened. Wherever a window goes, it is kept on the screen.

## On Windows

almighty-bolt runs on Windows 11, on ARM64 and x64, through Win32, Direct3D 11
and DirectWrite, with WIC for image files, UI Automation for screen readers and
IMM32 for input methods. An app is written once; what differs is what people
expect on each platform.

- **Keys.** Control is the key of shortcuts, where a Mac has Command:
  `:shortcut` (`+modifier-shortcut+`) is Control, so `(bolt:shortcut #\s
  :shortcut)` is Control-S. Control with an arrow or Backspace moves or deletes
  by a word, where a Mac has Option; Control-Y redoes, as Control-Shift-Z does;
  Home and End go to the ends of the line in a text area. `:option` is Alt and
  `:command` the Windows key. AltGr types the character it makes, as text,
  though Windows gives it as Control and Alt. A press with Control is a press:
  a secondary press is the right button's.
- **Menus.** Each window has a menu bar of its own, with the app's `app-menu`
  menus and nothing else (no application, Edit or Window menu), or none if the
  app has none. An item's shortcut is Control and its key, with Shift and Alt as
  it says; Alt or F10 goes to the menu bar, and Alt and a letter open the menu
  whose title it begins. A window is closed by its close box or Alt-F4.
- **Fonts.** `"System"` is Segoe UI, `"System Mono"` Cascadia Mono (Consolas
  where there is none).
- **Dark and light.** A window is dark or light as the person has Windows's
  apps (Settings, Personalization, Colours), and follows a change; its title bar
  does too.
- **The scale.** Each screen's: a window keeps its size in points when it moves
  to a screen of another scale.
- **The clipboard, dialogs and images.** The clipboard is Windows's, its text's
  lines ending in CR LF for other programs; `open-file-dialog` and
  `save-file-dialog` are the shell's; image files are read with WIC, and written
  as PNG.
- **Screen readers.** Narrator reads and works the window: see
  [Narrator](#narrator).
- **Input methods.** What Japanese, Chinese or Korean composes is drawn at the
  caret, its candidates under it.
- **Threads.** The windows have a thread of their own, so any REPL can open one,
  a terminal `sbcl`'s included.
- **MCP.** There is no `nc`: an MCP client that wants a pipe starts
  `scripts/mcp-pipe.lisp` with SBCL (see [The MCP server](#the-mcp-server)).

It has been tested on Windows 11 on ARM64, in a virtual machine, with ARM64 SBCL
2.6.4 and with x64 SBCL 2.6.11 under Windows's emulation; Windows 10, and an x64
PC, have not been tried. Typing through an input method's own keys has not been
tested: the window check drives Microsoft's Japanese IME through IMM32, as its
keys would.

## On Linux

Windows are Wayland's: under an X11 session there are none (`open-app` and `run-app` signal an
error that says there is no compositor). An app can also be run with no display at all, as its tests
run it. x86-64 and ARM64.

- **What it needs.** The shared libraries of EGL and OpenGL 3.3 (Mesa's, or a GPU driver's), Pango
  with its FreeType backend, HarfBuzz, Fontconfig, FreeType, GObject, gdk-pixbuf and zlib, and for
  windows those of Wayland, libxkbcommon and libdecor. On Debian and Ubuntu: `libegl1 libgl1
  libegl-mesa0 libgl1-mesa-dri libpango-1.0-0 libpangoft2-1.0-0 libharfbuzz0b libfontconfig1
  libfreetype6 libglib2.0-0 libgdk-pixbuf-2.0-0 zlib1g libwayland-client0 libwayland-egl1
  libwayland-cursor0 libxkbcommon0 libdecor-0-0 libdbus-1-3`. Nothing is compiled.
- **The desktop's portal.** Dark and light, and the file dialogs, come from `xdg-desktop-portal`
  with the backend of the desktop (`-gnome`, `-kde` or `-gtk`), which desktops install. Without it
  a window is light and a file dialog chooses nothing.
- **Title bars.** A compositor that draws none for its windows (GNOME's) gets them from a libdecor
  plugin. `libdecor-0-plugin-1-gtk`, which desktops come with, draws GNOME's own, for windows on the
  program's main thread: those of `run-app`, and those opened from an editor's REPL. Windows opened
  from the main thread (a terminal `sbcl`'s REPL) are on a thread of their own, which that plugin
  cannot draw for: `libdecor-0-plugin-1-cairo` gives them a plainer title bar, and without it they
  have none, and libdecor prints that `libdecor-gtk.so` failed to init.
- **Fonts.** `"System"` is what Fontconfig gives for `sans-serif` and `"System Mono"` for
  `monospace`, which each distribution chooses. `"Helvetica"`, `"Arial"`, `"Menlo"` and the other
  names apps written on a Mac or on Windows use are given a font of the same widths or the same kind,
  where one is installed.
- **Placement.** The compositor places windows: `:top`, `:left`, `:beside` and `:cascade` have no
  effect. A window that belongs to another is made its child.
- **Threads.** As on macOS, a window opened from a thread other than the main one (an editor's REPL,
  Sly's or SLIME's, is on one) runs on the main thread, which is interrupted for as long as a window
  is open. Opened from the main thread, the windows have a thread of their own instead, so a
  terminal `sbcl`'s REPL can open one too.
- **Keys.** Control is the key of shortcuts. A character typed with AltGr, a dead key or a Compose
  sequence arrives as text, and a shortcut on a layout with no Latin letters (Russian, Greek) is the
  letter of the first layout that has them.
- **Menus.** Wayland has no menu bar for an app, so a window whose app has `app-menu` menus draws
  one along its top, in the app's theme, and the app is laid out under it. It has the app's menus and
  nothing else. An item's shortcut is Control and its key, with Shift and Alt as it says, and takes
  the key before the app is given it. F10, or a press and release of Alt, opens the first menu; the
  arrows move in it and across to the others, Return chooses and Escape closes.
- **Dark and light.** A window is dark or light as the desktop's color scheme says, and follows a
  change.
- **File dialogs.** `open-file-dialog` and `save-file-dialog` are the portal's, shown over the
  window that asked.
- **Input methods.** What Japanese, Chinese or Korean composes is drawn at the caret, its
  candidates under it, through the compositor's text-input protocol (`zwp_text_input_v3`), which
  fcitx5 and IBus serve where the compositor passes it on. On a compositor without it there is no
  input method.
- **Screen readers.** Orca reads and works the window: see [Orca](#orca). It
  needs `at-spi2-core`, which desktops install.
- **Its own tests** need the fonts `fonts-liberation`, `fonts-dejavu-core`, `fonts-noto-cjk` and
  `fonts-lato`, and the `fc-match` command (`fontconfig`). The check that opens windows,
  [`examples/linux-smoke.lisp`](../examples/linux-smoke.lisp), runs under a headless sway
  (`scripts/headless-sway.sh`), with `sway`, `grim` and `wl-clipboard`, the portal
  (`xdg-desktop-portal` and `-gtk`), `at-spi2-core`, `python3-gi` and `python3-pyatspi`. Under
  another compositor, such as a headless Weston (`scripts/headless-weston.sh`) or KDE's KWin
  (`scripts/headless-kwin.sh`), it runs the checks that need no one at the pointer and keys.

It has been tested on Ubuntu 26.04 in virtual machines, with Mesa's software renderer: on ARM64,
and on x86-64 as Rosetta emulates it, where reading image files and the portal's dialogs failed
(the sandbox Ubuntu reads images in does not start there). Its windows have been run under
sway 1.11 with the GTK portal, under GNOME, and under KWin 6.6 with KDE's portal (on a virtual
output, not in a Plasma session): KWin draws their title bars, and dark and light and the file
dialogs are KDE's. Japanese input was tried with Mozc, through fcitx5 under sway and IBus under
GNOME. Orca 50, under GNOME, read the widgets, their changes, announcements and the menu bar.
Under GNOME, the title bar of a window already open stays as it was when the desktop changes between
dark and light. Under KWin on a virtual output, the first change after a window was maximized and
restored did not show until the frame after it; the cause is not known. Not tried with a GPU's
driver.

## Views

A view is a piece of a window, from all of it down to a row of a list, made in the GUI designer
(in `almighty-bolt-studio`) and kept by its name, a symbol of the app's package, so that two apps' or
libraries' views do not take each other's names. `(bolt:define-view login form)` defines it; the
designer writes a file of that form when it saves a view, named after the file and in the package
given in its Package field (the file begins with that `in-package`). FORM is
`(kind id (option value ...) what-is-in-it ...)`, the kinds being `:label`, `:button`,
`:text-field`, `:column` and `:row` and the options the widgets' own: `(:row :actions (:gap 8)
(:button :sign-in (:text "Sign in")))`. A form that cannot be drawn is an error when the file is
compiled: a kind there is no widget of, an option the widget does not take or a value it cannot
have, an id two widgets have, or something inside a widget that holds nothing. A view is defined
when its file is compiled too, so the code that draws it, compiled after it, is checked against it:
put the view's file before that code in the system.

The kinds are those of the catalogue, every widget and container of the library (a label, a
paragraph, a button, a text field, a text area, a combo box, a slider, a choice, a tab bar, a tree
view, a check box, a switch, a dropdown, a list box, a progress bar, a spinner; a column, a row, a grid, a stack,
a padding, a panel, a center, a scroll, a pressable, a split) and whatever an app adds; not the
spacer, which needs a row or column whose size is bounded, the dock, whose panes are code, or an
app pane or an inspector pane, which run code. `(:view :card (:name my-app::card))` is another view
drawn inside this one, by its name, with the node's id for its outermost widget: changed when that
view is defined again, and said in its place (not drawn for ever) if it is inside itself. It is not
wired from outside: the code that draws a view inside another wires it with a `view` of its own, or
the outer one's `:contents`. `(bolt:define-widget-entry :kind (:title :options :wires
:value :container) body)` adds one: OPTIONS are `(name type default)`, the type `:string`,
`:number`, `:boolean`, `:list` (of strings), `:view` (a view's name) or `(:choice keyword ...)`; WIRES are what code can give
it besides (`:on-press`); VALUE names the option that a place wired as `:value` shows; a CONTAINER
holds what the view puts in it. BODY draws one each frame, with each option a variable of its name,
each wire a variable holding the function wired there or `nil`, `id`, `set-value` (the setter of
the wired place, or `nil`) and, in a container, `(contents)` (or, for a container of two parts,
`(contents :first)` and `(contents :rest)`, the first thing in it and the others):

```lisp
(bolt:define-widget-entry :stars (:title "Stars" :options ((:count :number 3)) :value :count)
  (bolt:row (:id id :gap 4)
    (dotimes (i 5)
      (when (bolt:button (if (< i count) "*" ".") :id i)
        (when set-value (funcall set-value (1+ i)))))))
```

`(bolt:view login clause ...)` draws the view where it is called, wired to the code by its
clauses. Each clause is one widget of the view, by its kind and id, then what the code gives it:

- an option, by the widget's own name for it, worked out each frame: `(label :greeting :text
  (format nil "Hello ~a" name))`, `(button :sign-in :enabled (plusp (length name)))`;
- `:on-press` on a button: what a press does;
- `:value` on a widget that holds a value (a text field, a slider, a check box, a switch, a choice,
  a dropdown, a list box, your own): a place (a variable of `session-let`, say) that it shows and
  that the person sets;
- `:contents` on a column or row: what is drawn in it, after what the view has there.

What is not wired is as the view has it. `(bolt:view (message-row :id (message-id m)) ...)` gives
the view's outermost widget that id in place of its own, so that one view can be in one container
more than once, each wired to its own; ids inside it are its own.

The wiring is checked three times. When the code is compiled, a kind, an option or a wire that does
not exist is an error, and so, if the view is defined then, is an id it does not have or a widget of
another kind; a view not defined then is a style warning, and the check is made when it is drawn.
When a view is defined again (the designer saves it), the code that draws it is checked against it:
what no longer fits is a style warning, which the designer shows. Only code that can still run is
asked: the wiring of code compiled again, once the old code is no longer held, is forgotten (the
garbage is collected before a mismatch is said, so that it is). And when it is drawn, a
wiring that does not fit is an error, which a window shows over its last good frame. A view defined
again is drawn in every open window at once, with the code as it is.

A view drawn this way allocates nothing beyond what the same widgets written by hand do.

A view remembers the file it was defined in (`view-file` in `almighty-bolt/ui/views`). What a
view drew knows it: each widget of it on the screen knows the view's name and its own id in the
view, and what the code put in it with `:contents` is the code's. The inspector says so, and the
designer opens a view the image has by its name, live: every edit is made in the image as it is
made, so a running app that draws it (in a window, or in the studio's App pane) changes with it, and
Save writes it to the file it came from, if that file holds nothing but the view (one with code in
it too is not overwritten: Save asks where).

## Dragging

`(bolt:drag-source (:id :new-card :payload card :label "Card") ...)` is a container whose contents
can be dragged: a press on it and a move of the pointer (four points) begins a drag that carries
PAYLOAD, and a ghost under the pointer says LABEL. A press and a release in place is a click, and
then it returns `:clicked`. With `:stretch t` it is as wide (or tall) as the column (or row) it
is in. `(bolt:drop-target (:id :list :direction :vertical :gap 4 :accepts
fn) ...)` is a container, one under another (or side by side), that what is dragged can be let go
on: while it is over it, a bar shows where among its children it would go, and on the frame it is
let go it returns what was dragged and the index it goes at (the number of children with ids before
the place). `(bolt:dragging)` is what is being dragged, or `nil`. A design surface takes drops too:
its second value is what was dropped, the id of the container it goes into and the index there, and
a press on a thing in it and a move drags `(:move id)`.

## Menus

`(bolt:app-menu "File" '(("New" :key #\n) ("Open…" :key #\o) :separator ("Save" :key #\s)
("Save As…" :key #\s :shift t)))`, described in the app's function each frame as a widget is,
puts a menu of the app's own in the menu bar, after the application's menu and before Edit and
Window. An item is a string, `:separator`, or `(string :key char :shift bool :option bool)` for
one with a shortcut: Command and the key, with Shift or Option (Control on Windows, with Shift or Alt). It returns the item chosen (its
string) on the frame it is chosen, from the menu or by its shortcut, and otherwise `nil`. The menu
bar has the menus of the window that has the keyboard, as that window's last frame described them;
it is made again only when they change. Edit and Window are the system's: Undo, Cut, Copy, Paste,
Delete and Select All reach the app as their keys do. On Windows and Linux the menus are the
window's own, and there is no Edit or Window menu (see [On Windows](#on-windows) and
[On Linux](#on-linux)).

## When a frame fails

If the app's function, or the layout or painting of what it described, signals an error while a
window is open, the window shows the last frame that did not fail, with the error along its bottom,
and says the error once on the error output. The window goes on: what was shown is where it was, so
a press on it reaches the app, and a frame that lays out again is shown as any other. A layout that
fails because of what the app holds (an option it was given that the layout does not take) can be
put right that way, by a button that changes it back or an Undo. While frames fail, the machine
interface and VoiceOver are given the tree of the frame shown, as it was last asked for (they ask
often), so what they press is where it is shown; a state that only changes how something looks (a
toggle that is on) can be a frame behind. If nothing asked for it in a frame laid out as the one
shown, they are given the window, saying what failed. In a test,
and when an app's frame is made from the REPL, the error is the caller's, as before.

## The studio, designers, inspector and Emacs bridge

The GUI designer, theme designer, live inspector and Emacs bridge
(`emacs/almighty-bolt-studio.el`, `almighty-bolt-studio/emacs`) live in the
separate repository `almighty-bolt-studio`.

## The machine interface

**`almighty-bolt/machine`** is the Lisp side, in the `almighty-bolt` system: a
session on the open window that does what a person's hands do. Each action goes
in as the events a person would make (a click is a move, a press and a release
at the middle of the thing), and returns when the app has answered, which the
window says itself when it has nothing more to draw; there are no sleeps.

```lisp
(let ((session (almighty-bolt/machine/host-session:open-session)))   ; the window that open-app opened
  ;; m is a nickname for almighty-bolt/machine
  (m:see session)                                                    ; the tree
  (m:set-value session "Ada" :role :text-field :name "Name:")
  (m:click session :role :button :name "Create")
  (m:screenshot session))                                            ; a PNG, in a vector of bytes
```

Things are named by `:id`, or by `:role` and `:name`, and a name that fits two
things is an error that says so (`ambiguous-node`). Each call also takes
`:within`, the id of a container the thing is in, for an id that is used in more
than one container: `(m:click session :id :show :within :gregorian-search)`. The
calls are `see`, `find-node`, `click`, `double-click`, `secondary-click`,
`type-text`, `press-key`, `set-value`, `select-item`, `scroll`, `wait` and
`screenshot`. The tests of the 7GUIs drive their apps through it. A thing
scrolled out of the window of a `scroll` is `:hidden` in its state, with bounds
of no size where it went out, and `click`, `double-click` and `set-value` refuse
it with a message that says to scroll first; `scroll` on the container (its role
is `:scroll-area`, and its state has `:offset` and `:content-height`) brings it
into sight.

## The MCP server

**`almighty-bolt/mcp`** is an [MCP](https://modelcontextprotocol.io) server for
the open app, so that an agent can see it and use it. It is a separate system
(it needs `com.inuoe.jzon`, which `make deps` fetches), it does nothing until
you call it, and it listens on `127.0.0.1` only.

```lisp
(asdf:load-system "almighty-bolt/mcp")
(almighty-bolt/mcp:start-mcp-server :port 7071)
;; MCP server on 127.0.0.1:7071. For an MCP client that wants a pipe: command nc, arguments 127.0.0.1 7071
```

The server speaks MCP's newline-delimited JSON-RPC on that socket. A client that
starts its server as a program over a pipe, as most do, can use `nc` as the
pipe:

```json
{"mcpServers": {"my-app": {"command": "nc", "args": ["127.0.0.1", "7071"]}}}
```

Where there is no `nc`, as on Windows, the pipe is `scripts/mcp-pipe.lisp` in
this repository, run by SBCL: each line it reads goes to the server and each
answer comes out. On Windows the server prints this command, with the script's
whole path:

```json
{"mcpServers": {"my-app": {"command": "sbcl", "args": ["--script", "C:\\path\\to\\almighty-bolt\\scripts\\mcp-pipe.lisp", "7071"]}}}
```

The agent gets ten tools: `snapshot` (the screen as text, one line for each
thing with its role, name, id, value, state and place), `click`, `double_click`,
`secondary_click` (which opens a context menu), `type_text`, `press_key`,
`set_value`, `scroll`, `wait_idle` and `screenshot` (an image). Every action
answers with the screen as it is afterwards, so an agent needs one call to act
and see. What cannot be done (a thing that is not there, a disabled button, two
things of the same name) comes back as an error result that says why, and the
agent goes on. This is what the agent reads of the counter:

```
window @0,0,222,80
  static-text "34" id=count @24,24,36,32
  button "Count" id=count-button @130,26,68,29
```

`(almighty-bolt/mcp:stop-mcp-server)` closes it and every connection. Anything
on this machine that can connect to the port can work the app, which is why it
is local and has to be started by a call: leave it off in an app whose buttons
you would not let any program press.
