# almighty-bolt 0.3 release notes

*Under development*

Welcome to almighty-bolt X.Y! One paragraph on the theme of the release, then
links to the major sections: [what's new](#whats-new-in-xy),
[backwards incompatible changes](#backwards-incompatible-changes-in-xy),
[deprecations](#features-deprecated-in-xy).

See [Upgrading to X.Y](../upgrading.md) if you are moving from X.(Y-1).

<!-- highlights:start -->
## Highlights

- Area: one line a user would care about.
- Area: one line a user would care about.
<!-- highlights:end -->

## Platform and compatibility

- macOS on Apple silicon, with Metal, as before.
- New: Windows 11 on ARM64 and x64, with Direct3D 11 and DirectWrite (see [Windows](#windows)). Tested on Windows 11 on ARM64, in a virtual machine; Windows 10, and an x64 PC, have not been tried.
- SBCL 2.6. On Windows, 2.6.4 for ARM64 and 2.6.11 for x64 (run under Windows's emulation) are what it is tested with.

## What's new in X.Y

### Windows

almighty-bolt runs on Windows 11, on ARM64 and x64: the same app, the same widgets and the same tests, drawn with Direct3D 11 and DirectWrite. What differs is what people expect on Windows, and the [reference](../reference.md#on-windows) has it all.

- Control is the key of shortcuts: `(bolt:shortcut #\s :shortcut)` is Control-S there, Control with an arrow moves by a word, Control-Y redoes, and the inspector is Control-Shift-I.
- Each window has a menu bar of its own with the app's menus, chosen by their Control shortcuts, the mouse or Alt and F10.
- `"System"` is Segoe UI and `"System Mono"` Cascadia Mono (or Consolas). A window is dark or light as the person has Windows's apps, and follows a change.
- The clipboard, the Open and Save dialogs and image files are Windows's (WIC for images).
- Narrator reads the window through UI Automation and works it as a hand would: buttons, check boxes, sliders, choices and rows, dropdowns opened and closed, context menus shown, fields typed into; a `:live` label and a toast are read out.
- What an input method composes is drawn at the caret, its candidates under it.
- The windows have a thread of their own, so any REPL can open one.
- The MCP server works there too. Windows has no `nc`, so `scripts/mcp-pipe.lisp`, run with `sbcl --script` and the port, is the pipe for an MCP client that starts its server as a program; the server prints that command with the script's path.

There is no `make` there: `scripts/test.lisp` runs the tests and `examples/win32-smoke.lisp` opens windows (it types through Microsoft's Japanese IME, so it wants Japanese among the person's input languages). The Makefile's other targets run there as the `sbcl` lines they are: the 7GUIs tasks (`examples/7guis/run.lisp`, with `TASK=` in the environment) the REPL, hot reload and `run-app` checks (`examples/7guis/repl-smoke.lisp`, `examples/7guis/hot-smoke.lisp`, `examples/smoke.lisp`), and the studio's, read and worked as Narrator does it (`apps/studio/smoke.lisp`). So do the benchmarks of a frame, of what the instrumentation costs and of compiling (`bench/run.lisp`, with `WHICH=` in the environment); the one of an executable's startup, idle and memory (`WHICH=app`) is the Mac's. `scripts/build-image.lisp` saves the example apps as `build/apps.exe`, which opens the task `TASK=` names as on a Mac. `vend` has not been tried on Windows: fetch `vendored/` on a Mac or Linux and copy it.

### The inspector

While you develop an app (`open-app`, or `run-app` with `:hot`), Command-Option-I in its window opens the inspector in a window of its own beside it. Press Pick, then a widget in the app's window, and the press picks it instead of pressing it; the inspector says what it is, and an outline in the app's window shows where.

- Its kind and role, its id, its name and value, where it is and how big, and the theme it is drawn in.
- Whether it is enabled, and what the semantic tree says of its state: whether a check box is checked, the items of a list, the options of a choice.
- While it picks, the outline follows the pointer; Escape, in either window, stops.
- It changes the picked widget's value as a hand would: Press for a button or a check box, a field and Set for a text field or a slider, a button for each option of a choice, a dropdown or a list. The app stays in charge of what it holds, and the inspector says why when something cannot be done (the widget is disabled).
- It changes a setting of the theme the picked widget is drawn in (`accent`, `row-height`, `font-size`), which defines that theme again, and shows the theme's `define-theme` form to copy into the app's code.
- It is there only while the app is developed: in an app that is delivered, Command-Option-I is the app's. It closes with the app's window, and the app's semantic tree has nothing of it.

### Views: a design wired to code

A view made in the GUI designer is a file of Lisp that defines it, `(bolt:define-view login (:column :form (:gap 12) ...))`, and the app draws it with `bolt:view`, wiring its own code to it by the ids the designer gave:

```lisp
(bolt:view login
  (label :greeting :text (format nil "Hello ~a" name))
  (text-field :name :value name)
  (button :sign-in :enabled (plusp (length name)) :on-press (sign-in name password))
  (column :recent :contents (dolist (user (recent-users)) (bolt:button user :id user))))
```

- A clause names a widget of the view by its kind and id, and gives it options by the widget's own names, `:on-press` (a button), `:value` (a place a text field shows and typing sets) or `:contents` (what goes in a column or row). What is not wired is as the designer left it.
- Wiring that does not fit is an error when the code is compiled: an id the view does not have, a widget of another kind, an option or a wire the widget does not take. A view not yet defined then is a style warning, and the check is made when it is drawn.
- A view defined again (the designer saves it) is shown in every open window at once, without the app's code being compiled again, and the code that draws it is checked against it.
- `(bolt:view (message-row :id (message-id m)) ...)` draws one view many times in one container, each wired to its own.
- Drawing a view allocates nothing beyond the same widgets written by hand.

A view is named by a symbol of the app's package, as a function is, so that views of two apps or libraries do not take each other's names. It takes no parameters: what differs from one place it is drawn to the next is given by the wiring there.

### An app in a pane

`(bolt:app-pane 'my-app:make-app :id :running :zoom 2 :flex 1)` runs another app, working, in an area of this one, at a zoom, its text sharp at that size: the pointer, the wheel and the keys are its own there, and so is what is typed through the input method, whose candidates open by the caret in the pane. What is in it is in the window's semantic tree, inside the pane and where the pane shows it, so VoiceOver reads and presses its widgets and an agent finds them (`:within` the pane's id) and clicks, types and sets values in them; a field in it has the keyboard only while the pane does. When code is compiled, the app in the pane is made again with the window's, keeping its `session-let` state, the keyboard and its carets, as a window's app does; if the new code cannot make it, the one there stays. In the studio the app runs at a size of its own, as its window would be, set as the canvas's is; at a zoom, that size in its points is shown larger. `(bolt:stage (:id :frame :width 480 :height 360) ...)` is what both stand on: what is in it is laid out at that size, whatever room it is given, and cut off where the room ends. `(bolt:inspector-pane app :id :inspector)` is the inspector of it, beside it in the same window. For a widget that a view drew, the inspector says which view and widget it is and what of it the code gives, and in the studio Edit in the View opens the view in the designer, live, with the widget selected and the running app beside it: an edit there shows in the running app as it is made. The studio has both: an App pane, which runs the app whose constructor is named in its field, at 50%, 100% or 200%, and an Inspector pane that looks at it.

### The studio and Emacs

The studio runs in the Lisp Sly is connected to, and `emacs/almighty-bolt.el` keeps a buffer and the studio in step through it. Edit Source, in the inspector, on a widget picked in the running app, takes Emacs to its clause in the view's file, or to the code that drew it; Edit Wiring, to where the code wires it. Point on a widget's clause in a `define-view` selects that widget in the studio's designer, with the running app beside it. An edit in the designer rewrites the view's form in its buffer, as an edit Emacs's undo takes back, and a view's form typed in Emacs is defined in the image after a pause, so the running app follows without C-c C-c. A view typed in Emacs is read with `*read-eval*` off and checked, never evaluated; other code is compiled with C-c C-c as before. Emacs asks the Lisp what to do, so nothing is evaluated in Emacs from Lisp. Load the file, add `almighty-bolt-mode` to `lisp-mode-hook`, and turn on `almighty-bolt-bridge-mode` once Sly is connected; the Lisp side is the system `almighty-bolt/emacs`, which the studio loads.

### A font for every element

Every widget that draws text takes `:font`: a family, a role of the theme (`:body`, `:label`, `:heading`, `:code`, `:button`), or one of those with what differs, `(bolt:typeface "Mohave" :weight 500 :size 16 :tracking 1.3 :line-height 20)`. A weight is any from 1 to 1000 or a name (`:light`, `:medium`, `:semibold` and the rest); the tracking is the space after each character; the line height spaces a paragraph's and a text area's lines and sets a label's height. A theme gives each role its font, `:heading-font ("Georgia" :size 30)`, following its `:font-name` and `:font-size` for what it does not say, so a studio, or any app, can set its labels, headings, code and buttons apart. A font is data, written in a theme's `define-theme` form and read back. `(bolt:load-font-file "fonts/Mohave-Medium.ttf")` makes the fonts in a file ones the app can ask for by name, for as long as it runs, so an app can bring its own.

A label turns a quarter, for the tabs on the side of a window: `(bolt:label "OUTLINE" :id :rail-outline :turn :up)` reads upwards from its bottom and `:turn :down` downwards from its top, and the label is as wide as a line is tall. Each glyph is drawn from the same bitmap as upright, turned as it is drawn, so turned text is as sharp as upright text, and it turns in a view and in an app in a pane at a zoom too. In a canvas, `context-push-text` takes the turn as an optional last argument.

### Shadows and dashed edges

A panel or a pressable casts a soft shadow with `:shadow '(:y 8 :blur 24 :color ("#000000" :alpha 0.16))`, or several, stacked as a design tool stacks them: moved across and down, blurred, spread larger or smaller, in any colour. The blur is a design tool's (the Gaussian's standard deviation is half of it), so a shadow from a design is given the numbers the design has, and the shader draws it in one pass, its corners round with the panel's. It reaches past the panel's edges; a scroll container or a pane still cuts it at theirs. An edge can be dashed too: `:border-dash '(6 4)` on a panel or a pressable, or a number for dashes and gaps alike, for an outline or a place to drop something; the dashes go clockwise from the top left and round the corners. In a canvas, `push-shadow` draws a shadow and `push-rounded-stroke` takes a dash and a gap, and `push-rounded-stroke`, which the reference has described for canvases since 0.2, is now exported from `almighty-bolt` too.

### Images and icons

`(bolt:image source :id :chart :label "Sales by month")` draws an image, read from a file once with `(bolt:load-image "images/chart@2x.png")` (PNG, JPEG, GIF, TIFF, HEIC and the rest the system reads, at two pixels a point for a name ending in `@2x`) or made from bytes with `bolt:make-image`. It is its own size in points, or the `:width` and `:height` it is given, keeping its shape if given one, and filtered when drawn larger or smaller. With `:tint` it is an icon: its alpha in the tint, a colour or a theme's name for one, so a tool bar's icons follow the theme, `(bolt:image +play+ :id :play :tint :text :label "Play")`; without, it can be faded with `:opacity`. A screen reader reads an image by its label and passes over one without, which is decoration, and a pressable that is only an icon is called by the icon's label. Images are drawn from a texture of their own beside the glyphs', and in an app in a pane at a zoom. In a canvas, `context-push-image` draws one. Make an image once, not in the app's function: each one made is copied to the GPU.

### A code view

`(bolt:code-view source :id :source :marks '((3 :field-invalid "NAME is not bound")))` shows code to read and edit: a text area in the theme's code font, Menlo unless the theme or `:font` says otherwise, with the number of each line beside it, in a column as wide as the widest number needs. A long line goes on in the next row, under no number, so the numbers are the lines the code has. `:marks` marks lines with a colour, or a theme's name for one, and what the mark says: the line has a band across it and a bar at its left, and VoiceOver reads the marks as the area's help, "Line 3: NAME is not bound." It is edited as a text area is, and returns the number of the line the caret is on after the text and whether it changed.

### Docked panes

`(bolt:dock (:id :studio :layout layout) (:outline "Outline" ...) (:canvas "Canvas" ...))` is panes in groups of tabs, side by side or one over the other, that the person arranges: a tab dragged to another group's tabs puts its pane there, and to a group's edge splits the group. A split of the layout can keep the size of its second group, `(:split :horizontal 300 left right :second)`, as the studio's right-hand group does, and `:min` says how small a group may be made. A tab's context menu moves its pane to the next or the previous group, or splits its group with it, and Control-Shift-Right and -Left move the active pane, so a pane is moved with the keyboard, by an agent and by VoiceOver too. An app moves them too: `show-pane` brings a pane to the front, `place-pane` puts it in or beside another's group, and `pane-group` says which panes share a group. What is in a pane keeps its state when it moves, and a `shortcut` in a pane is heard only while it is the pane last pressed in or that has the keyboard. The layout is a list, returned each frame, for the app to keep and give back. A `split` given a new `:size` now takes it up, so an app can keep a split's width too.

### The studio, begun

`apps/studio` has the GUI designer and the theme designer in one window: `(almighty-bolt-studio:open-studio)` after loading the system `almighty-bolt-studio`. Their parts are panes of a dock, which the person arranges: the widgets to add and the outline, the canvas, the selected widget's options, the theme's settings and its preview, the app being made, running, and the inspector of it, with the GUI designer's toolbar over them. Each designer keeps what it holds (the view, the theme being made, the undo of each) while a part is hidden or moved, and Command-Z undoes in the one last used. Each designer gives its parts as functions, `designer-parts`, which its own window puts side by side as before.

### The studio's own theme

The studio is drawn in a theme of its own, light or dark as the system is: white and black, panels a step off them, and what is chosen in the text's colour, with corners of 4, imported once from the prototype's design system and the studio's from now on. The canvas shows the view being designed in the window's own theme, as the app would draw it. Its text is in the system's fonts, at the prototype's sizes and weights.

Two things came with it that any app can use. `"System"` and `"System Mono"` are font families: the Mac's own San Francisco and its monospaced design, at any weight, which have no name the system could be asked for before. And `(bolt:appearance)` says whether the window is `:dark` or `:light`, so that an app with a light theme and a dark one of its own draws in the one that suits: `(bolt:with-theme ((if (eq (bolt:appearance) :dark) :my-dark :my-light)) ...)`.

### The studio's title bar and modes

Over the studio is its title bar, as the prototype draws it: its name; the modes, Design, Wire, Debug, Theme and Agent, each a dock of its own whose arrangement is kept while another is shown; where the person is, the view, the app and the view's file; the Lisp the studio runs in, with a green dot while a view is live in it; Save, which saves the view from any mode; and Run Window, which opens the app being run in a window of its own. Until their own panes are built, Wire has the canvas, the options and the app, Debug the app and its inspector, Theme the theme's preview and settings, and Agent says it is not built yet. Point on a view's clause in Emacs, or Edit in the inspector, goes to Design. An app in an `app-pane` is now drawn again when the system goes dark or light, and a dock's chosen tab has its title in the theme's `:button-text`, which a theme makes readable on the chosen fill. The GUI designer's bar is in Design alone, without a Save of its own; its File menu is in every mode.

### The studio's rail, sections, bottom panel and status bar

Down the left of the studio is its rail: a dot that is green while a view is live, and, turned to read upwards, the mode, the view and how many widgets it has. The designer's sections have the studio's headers, a title, its kana, a line and a count, as "CATALOGUE カタログ ── 27". Under the panes, in every mode, is a bottom panel of its own panes, which the person arranges and makes taller: the REPL, the problems (what does not fit between the live view and the code that wires it, counted on its tab), the events and the agent. Along the bottom, the status bar says what was last done, where the view is saved, how many of its widgets are wired, how many problems there are and how many steps Undo can take back. The GUI designer's parts take `*heading*`, a function that draws their headings, which the studio gives.

### Wire as the prototype lays it out

Wire's panes are side by side, as in the prototype: the views (each with how many of its widgets the code wires) and, under them, the state of the app on the canvas; the view's code; its wires, on a darker strip; the code that wires it; and the selected wire. The two codes are plain, numbered lines with no box, and each pane says under a rule along its foot what it is (DEFINED IN THE IMAGE, COMPILED), a green dot for yes and a ring for no. The wires strip lists what the code wires first, each with its keys, and with the place a text field shows and sets (`TO :VALUE NAME`); then the buttons and other controls the code does not wire, so that what is left to wire is in sight; labels and containers nothing wires are not listed. The state is a row for each variable, with a line under it: its name, its value (typed into where it is), and STATE-LET, which pins it when pressed (it then says PINNED). The selected wire's rows are the same, and its buttons are outlined, as Save is. Files are said by their folder and name (`views/login.lisp`), in the title bar too, and the rail in Wire says how many wires the view has.

`examples/sign-in/` is the app the prototype shows: a sign-in form with three views drawn in the GUI designer (`views/`) and the code that wires them (`sign-in.lisp`), with its name, password and presses kept by `session-let`. Load `almighty-bolt-examples/sign-in`, open the view `login` in Wire, and run `almighty-bolt-examples/sign-in:make-login` on the canvas. `make studio-shots` opens it.

From the library:

- `bolt:code-view` takes `:plain`, as `text-area` does: the numbers and the lines alone, with no box and no rule between them, until it has the keyboard.
- A text field that flexes wider than the `:width` it asks for showed its text from as far along as that width would have needed, so a long value showed its end; it now keeps the caret in view at the width it is laid out at, and shows the text from the start where it has room.

### Debug as the prototype lays it out

Debug shows the app on the canvas as it runs, as the prototype does. On the left, every event the app was given (each a word, MOVE, DOWN, KEY, TEXT, and what it says, a place or a key), as a replay script has it, and every change to what it keeps (STATE name "An" → "Ann"), each with the number of the frame it came in. Over the canvas, its last 120 frames, each a bar of its build, layout and paint, the frame picked in red, and a line along them to pick one; a press on an event picks its frame too. On the right, the state it keeps as each last changed and in which frame; its semantic tree, each node its role in three letters (WIN, GRP, TXT, FLD, BTN) and what it is called; and whether every control has a name a screen reader says, and whether its text is easy to read in the theme it is drawn in. The bottom panel is the frame picked (its tab says which): its build, layout and paint, each a line as long as the longest, and what was given to the app and what changed in it; and the REPL and the agent behind it. The rail says the frame. The Events tab of the bottom panel in the other modes shows the same list.

Not built, as the prototype has them: replay (playing a script, stepping, a virtual clock, going back to a frame), what a press called and a stepper into it, allocation, GPU times, and the outlines over the canvas of what takes the pointer.

From the library:

- `app-pane-events` (`app`): the last 500 events given to an app in an app pane, each with the frame it came in and the form a replay script writes it as, and how many there have been.
- `app-pane-changes` (`app`): the last 500 changes to what it keeps with `session-let`, each with the frame after which it was seen, and its old and new values (compared by `equal`, so a value changed in place is not seen).
- `app-pane-frame-number` (`app`): how many frames it has drawn, as these count them.
- `semantic-tree` (`app`): what its screen means, as a screen reader is told it.

### Theme as the prototype lays it out

Theme's panes are the prototype's: on the left the seeds, each with its colour, its name, the colour typed in, and a thin slider for each of its hue, saturation and lightness, and under them the type and size; in the middle the preview, the widgets drawn in the theme on its background, framed, on the panel's grey, a form to sign in with first; on the right each colour worked out from the seeds, how readable the text is (a green dot where it is easy to read, an amber one and what it has to be where it is not), and the theme written down, with its name, to save. The REPL and the rest give way in Theme to a bar of the themes there are (not the studio's own), which starts the design from the one pressed, with Undo and Redo at its right. The rail says the theme's name.

In the theme designer, alone or in the studio:

- A design starts from any theme there is: the dark one, the light one, or one defined (its seeds, type and the colours it gives), keeping its name. Start from Dark or Light is gone.
- The font, its size, the corners, the spacing and the height of a row are typed into rows, each saying where it comes from: GIVEN, DEFAULT (the base's) or WORKED OUT. Pressed, GIVEN is taken back.
- Each colour worked out from the seeds is a row of its own (the menu of them is gone), saying `= text` where it is a seed's colour; a colour typed into one gives it.
- How readable each pair of colours is says how readable it has to be when it is not (`1.2 ■ 4.5 wanted`).
- The definition puts the base on a line under the name.
- `designer-parts` returns a property list of the parts, and a tool showing them gives their headings, rows, small words and dots (`*heading*`, `*row*`, `*small-font*`, `*code-font*`, `*verdict-color*`), as the GUI designer's `*heading*`.

`examples/sign-in` defines the prototype's theme, `:flight-manual`, which `make studio-shots` picks in Theme.

From the library: `slider` takes `:style :line`, a hairline in the field's border colour drawn over in the text's colour to the thumb, an upright bar.

### The canvas's tools

The canvas's bar starts with five tools, as in the prototype. The arrow picks a widget (Design), and the triangle runs the app (Run); the one in use is white on black. The plus gives the catalogue's search the keyboard, to find a widget to add. The grid shows or hides the backdrop's crosses, and the eye switches between the app running with its own data and the view drawn with its sample's; each is bright while it is on and dim while it is off. Where the pane is too narrow for the whole bar, its settings are cut off first, then the tools; Design and Run always show. The studio now opens at the prototype's size, 1728 by 1117 points (it was 1240 by 820), where the whole bar shows; on a smaller screen the window is made to fit it. The catalogue's tiles have the studio's icons for the dropdown and scroll as well.

From the library:

- `bolt:pressable` takes `:selected-color`: what a toggle is drawn on while it is on. Without it, it is the theme's selected row, as before. A toggle that shows it is on by what is in it (an icon brighter than when off) can give its `:color` again here.

### The studio's REPL, a transcript

The REPL reads as a terminal does: each form after its prompt, what it printed and returned under it, and the prompt again on the next line, where what you type goes, with no field drawn round it until it has the keyboard. The rail down the left now stops above the bottom panel, which runs the width of the window, as in the prototype. The bottom panel's chosen tab is underlined. Beside the dot, the title bar says IMAGE, or IMAGE LIVE while a view is live in it, then the Lisp, then the app running on the canvas, if there is one.

From the library:

- A column with `:cross-align :stretch` inside a row (where nothing bounds its width) now makes each child as wide as its widest. Before, it stretched nothing there, so an empty panel meant as a mark under a tab's words was no width at all.

### The selection marked in black and white

The selected widget on the canvas was marked in the theme's blue ring. Now, as in the prototype, its corner brackets and its tag are in the window's text colour, and the tag reads in capitals: BUTTON :SIGN-IN ■ WIRED. The GUI designer's own window keeps the ring.

From the library: `bolt:*mark-color*` (a colour or a theme's colour name; `nil`, the ring) and `bolt:*tag-font*`, bound around a design surface or an app pane, set how it marks the selection.

### The studio's canvas, a stage

The canvas is drawn as the prototype draws it. Behind the app is the studio's grey (a step off its background), with a small cross every 48 points. On it the app's window sits in the middle, its bar over it, edged and casting a shadow, in the theme the bar picks. Under the window a caption says what the canvas is: drawn by the library, live; drop a widget to insert it; Command-click to try it.

From the library:

- A `canvas` is painted at the size it was laid out at. Before, the painter was given the width and height the canvas asked for, even when `:flex` gave it more room or its container held it smaller, so a flexible canvas drew at its nominal size. Now the first frame paints at the size asked for, and when the canvas is laid out at another size, the frame after paints it at that size; the canvas asks for that frame itself.

### The studio's canvas bar

The canvas's settings were two rows of buttons over it. Now, as in the prototype, they are words in the canvas pane's header, after its tabs: WINDOW 480 × 360 ■ 100% ■ THEME :SYSTEM ■ LIVE DATA, then DESIGN and RUN at the right. The window's width and height are typed where they are said, and the zoom, the theme and the data are each a word that opens a menu of the others. In a narrow pane the settings are cut off where the room ends, and DESIGN and RUN always show. The app to run is typed in the window bar over the canvas, before the view's name. Its buttons are drawn as rings, so the studio stays black and white.

A script that drives the studio names the settings as they are drawn: `(m:set-value session "RUN" :id :canvas-mode)`, `":DARK"` for `:canvas-theme`, and `"SAMPLE DATA"` for `:canvas-data`.

From the library:

- `dropdown` takes `:style :plain`, which draws only its option's words, underlined while the pointer is on it.
- A widget with no label is named by its `:tooltip`.
- What a container given a greatest size (`:max-width`, `:height` and the like) cuts off is out of sight to a screen reader and the machine interface too, so the machine refuses to press it instead of pressing what is drawn there. A row given `:flex 1` and a `:max-width` takes the room the rest of its row leaves and is cut off where that ends.

### The studio without a tool bar

The prototype has no tool bar under the title bar, and now the studio has none. What the GUI designer's bar did is elsewhere. The File menu has New, Open View… (a dialog of the views the image has, to open one live), Open… and Save…. Undo and Redo are Command-Z and Command-Shift-Z, or the Edit menu's, and reach the designer last used, as before. Delete, or Edit > Delete, takes the selected widget out of the view; a field with the keyboard takes the key first, so typing never removes a widget. The package the view is saved in is a word of the title bar's breadcrumb: pressed, it is a field to type another in, and Return makes it a word again. The GUI designer's own window keeps its bar, with Delete and Open View… too.

From the library:

- A Mac's Edit menu has Delete, which gives the app the Delete key (Backspace), as Undo gives it Command-Z.
- `text-field` takes `:focus`: on a frame it is true, the field takes the keyboard, as a press would give it.

### The studio's catalogue and outline as its design

The catalogue is tiles, three to a row, each with an icon and its kind in small capitals inside a thin edge, under group headers such as "INPUT ■ 11"; the views the person has made are their own group, YOURS. The search says what to type in it. The catalogue scrolls by itself, so the outline under it shows whole, as in the prototype. The outline's rows say each widget's kind dim, its id, and for a container how many widgets are in it at the right end; the selected row is filled, its words in the colour that reads on it. The icons are the studio's, from `apps/studio/images/icon/` (`NAME.png`, or `NAME@2x.png` for a sharper one); a kind whose icon has no file yet shows a small square. The GUI designer gives its parts a hook for them, `*tile-icon*`, as it gives `*heading*`.

From the library:

- `tree` takes `:row`, a function of an item and whether it is selected that draws what its row shows. The row is the tree's still, and a screen reader calls it by `:label`.
- `text-field` takes `:placeholder`, what it shows, dimmed, while it is empty.

### The studio's inspector as its design

The inspector says what is selected as the prototype does: its kind, large, and its id beside it, with WIRED when the code wires it. Its id and options are a table, each a row of the option's name, its value, edited where it is shown, and where the value comes from (GIVEN, WIRED or DEFAULT), with a line under each. Under them, the container it is in and where in it, "IN ROW :ACTIONS ■ 2ND OF 2", over the container's gap and alignments. The wiring's code is in the code's font with no box around it, and under it a line says whether the code was checked against the view and fits, and the file and line of its `view` form. In the GUI designer's own window the selection is drawn the same way.

What it took from the library:

- `text-field` and `text-area` take `:plain`: the text alone, with no box, until it has the keyboard (or a text field is invalid).
- `dropdown` takes `:style :field`, drawn as a field, with an arrow down, rather than as a button.
- `checkbox` takes `:labelled-by`: with `""` for its words, the box alone, called what its label says.

### The studio's panes headed as its design

The studio's panes are headed as the prototype draws them. The tabs of each group are its header: the pane shown in bold capitals with its kana, the others as dim words beside it, then the header's line and the count of what the pane shows, as "CATALOGUE カタログ  THEME ── 27"; a pane alone in its group is headed as one section. The bottom panel's tabs are small capitals, the one shown underlined, and the frames' header has its legend. The panels are the window's background with a line between them, and the mode tabs have no line under them. `make studio-shots` draws the studio in each mode, dark and light, at the prototype's size, off-screen with the real renderer, to compare with its frames.

What made it is in the library:

- `dock` takes `:tab`, a function of a pane's key, its title, whether it is the one its group shows and whether it is alone there, which draws the tab's face. The tab is the dock's still: pressed, dragged, its menu and what a screen reader says of it are as before. Alone in its group with nothing in the bar, the tab is as wide as the group.
- `dock` takes `:bar`, a function of the key of the pane a group shows that gives a function to draw after the tabs, in the same row, or `nil`: a pane's own tools in its group's bar.
- `(bolt:build-again)` builds the frame being built once more before it is shown. Something drawn early (a header) that says what is learned later (how many things the pane under it showed) records it and asks, and the frame shown says it.
- `tabs` and `choice` take `:rule nil`, a tab bar with the chosen tab marked and no hairline under the others; `context-menu` takes `:flex`, to share a row's room; `drag-source` takes `:stretch`, to be as wide as what it is in.

### The studio's canvas is the app's window

The studio's canvas shows the app being made, running with its own data, on
a stage the size of its window, under a window's bar. The bar over the canvas
has the app's name, its zoom, and Design or Run. In Design, a press on the app
picks the widget of the view it is on: the view is opened, live, with the
widget selected, and outlined where the app draws it; the app has none of the
press. A widget dragged from the catalogue onto the app goes into
the view's container under the pointer, where it is let go of, and a widget
of the view is dragged to another place in it, as on the view drawn alone; the
app shows it at once; a press with Command down is the app's, to try a
widget. In Run, the app has the pointer and the keys. The bar also has the
zoom, the theme the app is drawn in (the window's, light or dark, whatever
the studio is), and Live or Sample: the app running, or the view drawn
alone. With no app named, the
canvas shows the view drawn alone, from its own options. The App pane is
gone: the canvas is in every mode that showed it, and the app is one app in
all of them, keeping what it holds when the mode changes.

The selected widget, on the app or on the view drawn alone, is marked with
corner brackets and a tag that says its kind, its id and whether the code
that draws the view wires it: `Button :sign-in · wired`. A widget dragged
from the catalogue says the id it will have: `Button :button-2`.

The catalogue is in groups (Text, Input, Display, Layout, and Other for an
app's own widgets), each with how many it shows, and is searched by name as
it is typed. The outline says each widget's kind abbreviated (`BTN :sign-in`)
and how many widgets each container has (`ROW :actions · 2`).

The options say where each value comes from: `given` by the view, `wired`
by the code that draws it, or the kind's `default`. Under them is the
container the widget is in, with its gap and alignments, to change from there.
The wiring part says where the code that wires the view is, `Wired in
app.lisp, line 42.`, and what of it does not fit the view.

The bottom panel has Frames: a bar for each of the last frames of the app on
the canvas, its build, layout and paint, and the last one's times in words.
`(bolt:app-pane-frames app)` gives those times, for an app in an app pane.
Command-G wraps the selected widget in a column, where it was, as one step
that Undo takes back.

`app-pane` takes `:mode :design`, which gives the inner app nothing and
returns the view and the widget a press picked, and what was let go of on a
container of a view and where (a Command-press is the inner app's); `:selected`,
marked as chosen, with a `:tag`; and `:appearance`, the inner app's light or dark in place
of the window's. An app pane is kept by its id wherever in the window it is.

### Wire: the views and the state

Wire's left pane lists the views the image has, each with how many of its
widgets the code loaded wires (`VIEW login 4`); pressing one opens it in the
designer, live, and it is chosen in the list. Under them is the state of the
app on the canvas: each variable its `session-let`s keep, by name, with its
value, live, as the app changes it. Type a value and press Return, and the
app has it and shows it; what does not read is marked, and the app keeps what
it had. A value that does not print to be read back (a hash table) is shown,
not edited. Pin a variable, and it keeps its value when the app is made again
even if its first value was edited in the code; a variable not pinned starts
again from its new first value, as a variable of `session-let` always has.

`(bolt:app-pane-variables app)` lists them for an app in an app pane,
`(bolt:set-app-pane-variable app 'count 41)` gives one a value and draws the
app again, and `(bolt:pin-app-pane-variable app 'count t)` pins it.

### Wire: the view's file and the code's

Wire shows, beside its views, the view being designed as its file is written
(in front of the canvas, which is a tab behind it) and the code that wires
it: the form of the code's file that has the `view` form, read from the file
as it is now, so that what is saved in Emacs shows, with its file and first
line over it (`app.lisp:42`). The selected widget's line is marked in both,
and the caret put on a widget's line in either selects it, on the canvas and
in the options. Under the view: whether it is defined in the image; under the
code: whether it fits the view, and how many of its widgets it wires.

The GUI designer now writes a view's file with each widget on a line of its
own, one column in from its container, as Emacs indents it; a view it sends
to an Emacs buffer is written the same way. A file written before still
loads.

### Wire: the wires

Wire lists each id of the view being designed and what the code's `view`
form wires of it (`:sign-in · to :enabled :on-press`), or that nothing does,
read from the code's file as it is now, with `*read-eval*` off. Pressing one
selects it. The selected wire says its kind and id, each clause the code
gives it as written (`:on-press (sign-in name password)`, wired), each option
the view gives it (`:text "Sign in"`, view), and when it was last pressed in
the app on the canvas (`frame 1031 ■ 12:04:22`); Go to the Code takes Emacs
to its clause.

`(bolt:app-pane-last-press app 'my-app::login :sign-in)` gives the number of
the frame and the universal time the widget of a view was last pressed in an
app in an app pane.

### Wire: light editing of the code

Under the selected wire, Write Code Here takes a clause for it,
`:on-press (sign-in name password)`: on Return it goes into the `view` form of
the code's file (in the widget's clause, in place of what that key had, or as
a new clause at the end of the form), and the form it is in is compiled, so
the app on the canvas has it as soon as it is made again (at once, in a
window). The names of the code's package complete the word being typed: press
one to write it. Write the Stub for Every Id adds `(button :sign-in)` for each
id the form has no clause for. Rename, with a new id, renames the widget in
the view (a step Undo takes back) and in the code's `view` form, and compiles
it. Each is an edit of the file's text where the reader finds the form, so
the rest of the file, its comments and how it is laid out, is as you wrote
it; nothing is evaluated in reading it.

The file is written as it is: a buffer of it in Emacs is behind until it is
read again (`auto-revert-mode` does it). Undo in the designer undoes a rename
in the view and not in the code. Rename changes the one file of code that the
studio shows.

### Problems, across files and before a save

The bottom panel's Problems are file by file, as the prototype lays them out:
what saving the view would drop (`Saving would drop :forgot, which
settings.lisp:8 wires.`), each file of code that wires the view, with the line
of its `view` form, and whether it fits (`Compiled; every wire fits the
view.`), and a note on what the image knows. They are asked again when a view
is defined and when code that wires one is compiled. Save, in the title bar or
the File menu, asks first when the view would leave a wire of the code with
nothing to wire: Cancel, or Save Anyway.

An app in an `app-pane` whose frame fails (a view that no longer fits the code
drawing it, say) now shows its last good frame with the error over it, as a
window does, and the window the pane is in goes on.

### The studio's REPL

The bottom panel's REPL evaluates what is typed in the image the studio runs in, in the package of the app being run (or the view's), as the prompt says: `counter> (+ 1 2)`. It shows what each form printed and what it returned, each value on a line of its own, or the error, in red, and goes on; `*`, `**`, `+` and the rest are set as in any REPL. Up and Down go back through what was typed. It runs on the window's thread, so a form that takes long holds the window as long.

A `scroll` takes `:follow`: it stays at the end of what is inside while it is there, as more is put at the end, and the wheel takes it back to read. The REPL's lines follow so.

### A tree view

`(bolt:tree roots :id :outline :children #'node-children :label #'node-title :key #'node-id :selected picked)` shows a tree of items, each indented a level further, with a mark that opens and closes those that have children, and returns the key selected. It takes the keyboard as one thing: the arrows move the selection, open and close. VoiceOver reads it as an outline of rows. The GUI designer's outline is one, so that a container's contents can be hidden while the rest is worked on.

### Two panes and a divider

`(bolt:split (:id :sides :size 240) left right)` puts LEFT and RIGHT side by side (or, with `:direction :vertical`, one over the other) with a divider between them that the pointer drags and the arrow keys move. The first pane's width is kept by the split's id and returned, within `:min` and `:max`; with `:keep :second` the second's is, which keeps it as the window is made larger or smaller (a sidebar on the right). A pane the window leaves no room for is shown smaller and is its size again when there is room. What does not fit in a pane is cut at its edge. VoiceOver reads the divider as a splitter. A view, and the GUI designer, can have one: the first widget in it goes in the first pane, the others in the second.

### Dragging

`(bolt:drag-source (:id :new-card :payload card :label "Card") ...)` drags what is in it, carrying PAYLOAD, with a ghost under the pointer; a press in place is still a click (`:clicked`). `(bolt:drop-target (:id :list) ...)` shows where among its children a drop would go and returns what was dropped and its index. In the GUI designer, a widget is dragged from the list on the left to where it goes in the view, and a widget of the view is dragged to another place in it; a click on the list still adds one.

### The app's own menus

`(bolt:app-menu "File" '(("New" :key #\n) :separator ("Save" :key #\s)))`, in the app's function, puts a menu of its own in the menu bar, after the application's menu and before Edit and Window, and returns the item chosen, from the menu or by its shortcut, on the frame it is chosen. The menu bar has the menus of the window that has the keyboard. The GUI designer has a File menu: New, Open… and Save….

### Every widget in the catalogue, and yours

A view, and the GUI designer, can have every widget and container of the library (but the spacer), not five: a paragraph, a text area, a combo box, a slider, a choice, a tab bar, a tree view, a check box, a switch, a dropdown, a list box, a progress bar, a spinner, a grid, a stack, a padding, a panel, a center, a scroll, a pressable and a split besides. `:value` wires a place to whatever widget holds a value (a slider's value, a check box's state, a list's selected index). And an app adds its own with `(bolt:define-widget-entry :stars (:title "Stars" :options ((:count :number 3)) :value :count) ...)`, its options, what can be wired to it and how it is drawn; the designer lists it and a view can have it. Options can be lists of strings (a dropdown's options), edited in the designer one to a line.

A view can be inside another: `(:view :card (:name card))` in a view's form draws the view `card` there. The GUI designer lists the views defined in the running Lisp under Views, to drag or click into the one being designed as any widget is, and a view's option on the right is a menu of them. A view inside itself says so in its place.

### The GUI designer, begun

`apps/gui-designer` is the start of the GUI designer on the [roadmap](../roadmap.md): `(almighty-bolt-gui-designer:open-designer)` after loading the system `almighty-bolt-gui-designer`. It shows on the left the widgets it knows (every one in the catalogue), the views defined and an outline of the view, the view being designed in the middle, and the selected widget on the right.

- The view is drawn with the real widgets, in the theme, as the app will draw it, but none of them works: a press selects the widget it was on (the innermost: a press between two widgets selects the column they are in), and typing goes nowhere. The selected widget is outlined, and so is the one the pointer is over.
- The outline is a tree of every widget of the view in order, by its kind and id, indented by how deep it is; the mark before a container hides what is in it, or shows it again. A row selects its widget, as a press in the view does, which is how a container whose children fill it (a row of buttons) is selected; the selected widget's row is chosen in it.
- A widget from the left goes at the end of the selected column or row, or just after the selected widget, or at the end of the view; it is called by its kind and a number (`:button-1`), and selected.
- On the right, the selected widget's options, each with an editor of its kind: a field for text and for numbers (a number that is not one is shown as wrong and changes nothing), a check box, a menu of choices. What is changed shows in the view at once. Its id is changed with Return, to one no other widget in the view has. Remove takes it out, with what is in it.
- Undo and Redo, in the toolbar and as Command-Z and Command-Shift-Z, take back every change to the view and put it back: a widget added or removed, an option changed (a word typed into one is one step), an id, a view opened or begun. A text field with the keyboard undoes its own typing first.
- New starts an empty view, Save… writes it to a `.lisp` file that defines it, `(almighty-bolt:define-view login (:column ...))`, named after the file and in the package given in the toolbar's Package field (the file begins with its `in-package`), and Open… reads one back, its name and package with it. The view is each widget as its kind, its id and the options that are not the default, by the widget's own names, then what is in it, such as `(:row :actions (:gap 8) (:button :sign-in (:text "Sign in")))`. A file is read with `*read-eval*` off and nothing in it is evaluated, and one that is not a view is not opened, with what is wrong said: a kind of widget the designer does not have, an option a widget does not have or a value it cannot have, an id two widgets have, or something inside a widget that holds nothing.
- Save also defines the view in the running Lisp, so an app's window that draws it shows it at once, and says if the app's code that wires it no longer fits (an id it wires that the view has lost).
- The view is designed at a size of its own, 480 by 360 to begin with, as a window: its width and height are typed over it, or dragged by the grip under its corner, and it is laid out at that size whatever the canvas's pane is, cut off where the pane ends rather than made narrower.
- Open View lists the views the running Lisp has, by `package::name`, and opens one live: every edit (and every Undo) is made in the image as it is made, so an app that draws the view, running, changes as it is edited, without a save or a compile. A view remembers the file it was defined in, and Save writes it there without asking, if that file holds nothing but the view; a file with code in it too is left as it is, and Save asks where.
- Below the selected widget, the start of the code that draws the view: `(bolt:view login (column :sign-in-form) (label :heading) ...)`, a line for each widget, to copy.

It is built on a new container, `design-surface`, which any designer can use: what is in it is drawn but does not work, no input reaches it (the pointer, the keyboard, a shortcut, a dialog's Escape; what floats from a widget in it, a menu or a dialog, takes none either, and a canvas in it is not given the keyboard), and a press on it returns the id of the thing it was on. `(bolt:design-surface (:id :canvas :selected picked) ...)` outlines the thing whose id is `picked`.

### More than one window

An app can open more windows: `(bolt:open-window 'make-preferences :title "Preferences" :width 400 :height 300)`, called where a button says it was pressed (the window opens after the frame) or from the REPL, opens a window that shows the app `make-preferences` makes, and returns it for `(bolt:close-window window)`.

- Each window's app is an app of its own, with its own `session-let`. Two windows share what Lisp shares: a closure over the first app's variables, or a special variable.
- A frame in which one window took input (a press, a key, the wheel) draws the others, so a preferences window and the window it sets show the same thing. A frame that took none wakes nobody, so windows at rest stay at rest.
- While you develop (`open-app`, or `run-app` with `:hot`), compiling code makes every window's app again, not only the first.
- Closing the app's window leaves the others open; closing the last stops the windows' loop and leaves the Lisp running. `close-app` closes the app's window only, and Quit (Command-Q) closes them all: before, it closed only the window in front.
- `open-session` takes a window, for the machine interface on a window other than the app's.
- Where a window opens can be given, to `open-app`, `open-window` and `run-app`: `:top`, `:left`, `:bottom` and `:right`, points from those edges of the screen's usable area as in CSS's absolute positioning (`:top 0 :right 0` is the top right corner), or `:beside window`, with `:side` (`:right`, `:left`, `:above`, `:below`) and `:gap`. A window given neither opens below and to the right of the last one, and the first in the middle of the screen; before, every window opened in the middle, on top of the others. The inspector opens beside the app's window.
- `(bolt:this-window)`, in an app's function, is the window the app is in, as `open-window` returns it: a button can close its own window with `(bolt:close-window (bolt:this-window))`, or open another next to it with `:beside (bolt:this-window)`. Outside a frame it is `nil`.

### Spacing in a theme

A theme now says how much room there is in and round the controls, as it says their colours, font and corners. It is worked out from one number, `:spacing`, as the colours are worked out from three seeds, and any of the sizes can be given on its own as well.

```lisp
(define-theme :roomy (:base :light)
  :spacing 1.25)        ; everything a quarter roomier

(define-theme :dense (:base :dark)
  :spacing 0.8
  :row-height 20)       ; and the rows of lists and menus exactly 20 points
```

At a spacing of 1 every widget is the size it was before. Each size is its size at 1 times the spacing, to the nearest point. The sizes, in points:

- `:button-padding-x` and `:button-padding-y` (14 and 7): round the words of a button, a menu button and a dropdown.
- `:field-padding-x` and `:field-padding-y` (8 and 6): round the text of a text field, a combo box and a text area.
- `:row-height` (24): a row of a list box or a menu. `:menu-padding` (4): round the rows of a menu.
- `:popover-padding` and `:popover-gap` (12 and 8), and `:dialog-padding` and `:dialog-gap` (20 and 12): inside a popover and a dialog, and between what is in them.
- `:option-gap` and `:option-row-gap` (20 and 6): between the options of a choice, side by side and one under another.
- `:control-height` (22): a checkbox, a switch and an option of a choice. `:slider-height` (24) and `:progress-height` (14).

The room in a toast and a tooltip follows the spacing too. What a mark is (a checkbox's box, a radio dot, a slider's thumb, a switch's track) stays its own size. The gaps between the parts of the app, which it gives with `:gap` and `padding`, are the app's.

A theme that gives the spacing works out every size again, except those it gives as well; a theme that does not give it keeps its base's. `theme-form` writes the spacing and the sizes down as numbers, and `+theme-sizes+` lists the sizes with what each is at a spacing of 1. The theme designer has a Spacing slider, from 50% to 200%.

### Minor features

#### Windowing

- A window whose frame fails no longer stops: it shows the last frame that did not fail, with the error along its bottom, says the error once (not on every move of the pointer), and goes on, so that a press on what it shows can put the app right. Tests and the REPL still get the error. The machine interface and VoiceOver are given the tree of the frame that is shown. See [When a frame fails](../reference.md#when-a-frame-fails).
- [`symbol`](../reference/page.md#symbol) now does X.

#### Rendering

- A `panel` or a `pressable` can have an edge: `:border-color` (any colour, a theme's too) and `:border-width`, drawn inside it, round its corners, antialiased as its fill is. It shows over a translucent fill, as a larger rectangle behind a smaller one would not: a calendar's today can be ringed in the accent colour and keep its own tint. The renderer draws it in the same pass as rectangles and glyphs; `push-rounded-stroke` puts one in a canvas.

- A `:color` can be a colour of the theme that the thing is drawn in, so that an app's tints suit a dark window and a light one without a colour for each: a setting (`:accent`, `:dim-text`, `:panel` ...), `(:accent :alpha 0.2)`, or `(:mix :accent :background 0.8)`. Labels, paragraphs, panels and pressables take them, and `"#rrggbb"` strings as well as packed colours. `(theme-color designator)` gives the packed colour.

#### Text

- `context-font` gives a font of any weight, from 1 to 1000 or by name (`:light`, `:medium`, `:semibold` and the rest): the upright face of the family nearest that weight and as wide as its regular face, so Helvetica Neue's `:black` is its bold and not its condensed black. And it takes a tracking, the points of space after each character, which measuring, carets, clicks in text and breaking into lines all count. In an app in a pane at a zoom, the tracking is drawn at the zoom too.

- `label` and `paragraph` take `:weight` (`:regular` or `:bold`) and `:font`, a font family: a time or a heading can be bold at the size of what is round it, and a number can be in `"Menlo"`. Bold is the family's bold face, made by Core Text; a family that has none is drawn regular. A paragraph is broken into lines again when its weight or font changes.

#### Layout

- `pressable` is a container that is pressed as a button is, so that a card, a calendar day or a row of two lines is one thing to press and not a button among labels. It returns true on the frame it is clicked, by the pointer anywhere on it or by Space or Return. It looks like a button (`:look :button`, with what is in it in the button's text colour) or like a panel that answers the pointer (`:look :plain`), and with `:selected` it is a toggle. A screen reader reads it as one button named by the words in it; a button or a field inside it is still pressed on its own.

- `grid` lays its children out in `:columns` columns, a row at a time, each stretched to its cell. The columns are equal or take shares of the width (`:column-widths '(1 2 1)`); the rows are each as tall as their tallest child (`:auto`), all as tall as the tallest child of all (`:uniform`, for a month of days whose cells should be one size), or a given height. In the semantic tree it is a `:grid`, and each cell says its `:row` and `:column`.

- A container can be given a size. `column`, `row`, `stack`, `padding`, `panel` and `center` take `:width` and `:height`, which fix it, and `:min-width`, `:min-height`, `:max-width` and `:max-height`, which bound one side. A paragraph in a container with a greatest width is broken to that width, and what is too large for a container with a greatest size is cut off at its edges, as in a scroll container. The limits hold within what the parent allows: a parent's limits win. Before, only a `scroll` took a height.

- `(spacer)` is empty room that takes the free space of the row or column it is in, so that what comes after it goes to the far edge: `(row (:fill t) (label "Title" :id :title) (spacer) (button "Done" :id :done))`. `:flex` gives it more than one share. It needs no id, since it holds nothing, and it is not in the semantic tree. It replaces an empty `(row (:id :gap :flex 1))`.

#### Input

- `choice` takes `:style :segmented`, which draws its options as one control of joined segments with the chosen one filled, as a Mac segmented control is: the usual look for switching between two or three views, which radio buttons are not. It is chosen as any choice is, and is a radio group in the semantic tree and to VoiceOver. `(bolt:tabs '("Design" "Wire") page :id :pages)` is a tab bar, a choice with `:style :tabs`, which VoiceOver reads as a tab group.

- A menu longer than the window shows as many rows as fit, with a bar that says where they are among them all, and scrolls: by the wheel, and by the arrow keys, which keep the highlighted row in view. `dropdown` and `menu-button` take `:max-rows`. Letters typed while a menu is open move the highlight to the first row they begin, as in a Mac pop-up button. Before, a dropdown of sixty countries opened a menu that ran past the bottom of the window. A row is highlighted by the pointer only when the pointer moves onto it, so a still pointer no longer takes the highlight back from the keys.

- A `list-box` whose selected row is out of its window shows it: on its first frame, and when the app selects a row other than the one it selected before (say, from a search field beside it). While the selection stays the same, the list stays where the wheel put it. Before, a list opened at its top whatever was selected.

- `(shortcut #\s :shortcut)` is true in the frame its keys are pressed, for the app's own keyboard shortcuts: `(when (bolt:shortcut #\s :shortcut) (save))`. It takes the key, and the modifiers held must be the ones given. `:shortcut` is the platform's key of shortcuts, Command on a Mac and Control on Windows and Linux (`+modifier-shortcut+`), so an app's shortcuts are the ones people expect on each; `:command` is still the Command key. `press_key` of the machine interface takes `"shortcut"` among its modifiers too.
- Option-Backspace and Option-Delete delete a word, before or after the caret, in a field and a text area (Control-Backspace and Control-Delete on Windows and Linux), as Option with an arrow moves by one. `text-delete-backward` and `text-delete-forward` take `:word`.
- VoiceOver shows a `context-menu`: on what can be pressed in its area it offers Show Menu (VO-Shift-M), which opens the menu there as a secondary press does, and then reads its items. The semantic tree marks those things `:menu t`. Before, a context menu could be opened only with the pointer.
- `canvas` takes `:cursor`, the shape the pointer has over it: a crosshair to draw with, a pointing hand over something that can be pressed, a hand to drag with, arrows to resize. The app can give another each frame.

#### Machine interface

- `make-session` takes `:app`, a function that returns the app instance the window runs, where it took `:variant`, and `session-app` is what `session-variant` was. The library's internal names follow: what a window runs is an app instance (`almighty-bolt/app-instance`, `immediate-app`, `host-app`), not a variant.
- Every call that names a thing (`find-node`, `click`, `set-value` and the rest) takes `:within`, the id of a container it is inside. Ids need be unique only within a container, so `(m:click session :id :show :within :gregorian-search)` presses the Show button of one panel of two that each have one. A name that fits more than one thing says to use it. The MCP server's tools take `within` as well.

#### Examples

- The 7GUIs tasks and the stress apps no longer carry the name of the immediate "variant", from when the project compared three kinds of ui. The make targets take `TASK=` alone (`make 7guis TASK=counter`, `make 7guis-smoke TASK=counter`, `make snapshots`, `make replay SCRIPT=…`), `make image` writes `build/apps`, each task's app is in `examples/7guis/<task>/app.lisp` (and `bench/stress/<app>/app.lisp`), and the systems are `almighty-bolt-7guis/apps` and `almighty-bolt-stress/apps`. Replay scripts no longer write `:variant :immediate` in their header; old scripts still play. Benchmark records are version 3, without `:variant`.
- The examples that draw in a canvas (the cells' grid, the circles and the stress apps' rows, editor and chart) import only from the public `almighty-bolt` package, as a program that uses the library does; they took the same functions from `almighty-bolt/internals` before. What they draw with is all public: `push-rect`, `context-push-text`, the key constants and the rest.
- The gallery shows how each widget, container and function in it is called, under it: its arguments and options with their defaults, as its lambda list has them, in a fixed-width face that can be selected and copied. It also shows the containers it did not have before, `grid`, `pressable` and `spacer`, and a segmented `choice`.
- The theme designer has Undo and Redo, by its buttons and by Command-Z and Command-Shift-Z: every change to the theme is taken back and put back, a run of changes to one control (a slider dragged, a colour typed) as one step.

### Compositional layout and API polish

- **`sized` and `divider`:** `(bolt:sized (:width 200) child)` constrains a single child using `:width`, `:height`, `:min-width`, `:min-height`, `:max-width`, `:max-height` and `:flex` (and emits GPU clip commands only when the child overflows). `(bolt:divider :direction :horizontal :thickness 1 :color :field-border)` draws a thin rule separating items in columns or rows without needing an `:id`.
- **Change macros and press modifiers:** `(bolt:on-change (place widget-form) body...)` and `(bolt:sync place widget-form)` eliminate `multiple-value-bind` boilerplate on stateful widgets. `(bolt:press-modifiers)` returns the modifier bitmask of the most recent pointer press.
- **Session state helpers:** `session-let*` binds kept state sequentially like `let*`. `state` accepts `:window` and `:occurrence`, `(setf (bolt:state 'name) value)` mutates kept state from the REPL and schedules a frame, and `(bolt:reset-state)` clears kept session variables (and triggers a hot-reload rebuild when enabled).
- **Theme utilities and custom tokens:** `current-theme`, `unpack-color`, `spaced`, and `change-theme-setting` are now exported from `almighty-bolt`. `make-theme` and `define-theme` accept `:extra` plists of custom keyword colour tokens (read via `theme-extra`, inherited by derived themes, and resolved by `theme-color`).
- **Richer widget controls:**
  - `button` takes `:style` (`:primary`, `:secondary`, `:plain`) and `:icon` (an `image`, tinted with button foreground).
  - `slider` takes `:step` (snaps drags and arrow keys; returns an integer when `minimum`, `maximum`, and `step` are integers).
  - `choice`, `tabs`, `dropdown` and `list-box` take `:key`, `:label` and `:test` (default `equal`) to work directly with domain keys/objects.
  - `combo-box` forwards `:invalid`, `:plain`, `:placeholder`, `:focus` and `:max-rows`, and returns whether Return was pressed as its fourth value.
  - `text-area` and `code-view` accept `:read-only`, `:placeholder` and `:focus`.
  - `switch` accepts `:labelled-by`, and `shortcut` accepts `:alt` (for `:option`) and `:super` (for `:command`).
  - `canvas` accepts `nil` for `width` or `height` (defaulting preferred size to `0`).
  - Container size limits (`:width`, `:height`, `:min-*`, `:max-*`) and layout props (`scroll :gap`/`:cross-align`, `lazy-list :follow`, `stage :flex`, `design-surface :mark-color`/`:tag-font`) are supported uniformly, and the view catalogue's `:text-field` adds an `:on-submit` wire.
- **Public exports:** `almighty-bolt` now exports semantic tree inspection helpers (`node-id`, `node-role`, `node-name`, `node-value`, `node-state`, `node-bounds`, `node-children`, `node-help`, `node-property`, `find-nodes`, `walk-nodes`), pure text-state operations (`text-state`, `text-state-anchor`, `text-state-selected-string`, `text-state=`, `text-insert`, `text-delete-backward`, `text-delete-forward`, `text-move`, `text-select-all`, `text-place-caret`, `text-replace`), condition readers (`missing-id-widget`, `missing-anchor`, `missing-anchor-anchor`, `duplicate-id-kinds`, `duplicate-id-container`, `image-too-large-*`), context/image accessors (`+cursors+`, `context-width`, `context-height`, `context-scale`, `context-break-lines`, `context-caret-rect`, `context-clipboard-text`, `context-set-clipboard-text`, `image-p`, `image-pixel-width`, `image-pixel-height`, `image-scale`), keyboard helpers (`key-event-physical-key`, `key-event-repeat-p`, `+modifier-word+`, `shortcut-modifiers-p`, `command-modifiers-p`), and dock helpers (`dock-panes`, `remove-pane`).

### Rendering performance

- **GPU & shader fast paths:** Triple-buffered Metal instance and command-buffer ring (`+frames-in-flight+ = 3`) overlaps CPU build/encoding with GPU execution; plain rectangles (`kind == 0u`) skip rounded-corner `sqrt` in both MSL and HLSL shaders; image `uv_box` clamping insets are precomputed in the vertex shader via `Frame.image_inv_size`; full-screen opaque background rectangles at command 0 are lifted to render pass clear colours; `copy-commands` uses typed `speed 3` array/SAP loops, coalesces no-op clips, and culls off-screen instances.
- **Text & atlas caching:** Cached per-line glyph atlas indices (with atlas identity and generation invalidation), cached `CTFont` attribute dictionaries, direct font ascent/descent metrics (`context-font-metrics`) instead of `"Hg"` test runs, reusable Core Graphics scratch `CGBitmapContext` with zero-copy Metal glyph atlas uploads, 1-slot MRU and `eq` face cache on `context`, `role-index` `case` dispatch in `theme-face`, and zero-consing macOS menu equality checks.
- **Immediate UI, layout & accessibility:** Build-1 hash/tooltip/outline/canvas computation is skipped when input triggers a rebuild; `own-hashes` has specialized `speed 3` fast paths for compositional wrappers (`padding`, `sized`, `center`, `stack`, `spacer`, `column`, `row`); bottom-up `box-overflows` tracking skips GPU clip/unclip pairs on sized containers that fit; `scroll` culls out-of-viewport children during painting; `paint-ring-past-edges` guards on focus and edge proximity; `keep-caret-visible` and wrapped paragraphs cache measurements; screen-reader bridges skip item rebuilds on unchanged frames (via `accessibility-stamp`) and reuse their scratch hash table; and `bench/stress/editor` batches all visible gutter and line drawing under one clip pair.

### Backwards incompatible changes in X.Y

#### Single-child containers enforce one child

`padding`, `sized`, `panel`, `center`, `pressable` and `tree-row` now signal an error if given more than one child, matching Flutter's single-child wrapper semantics; wrap multiple children explicitly in a `column` or `row`.

#### Split `:least` option renamed in view catalogue

In `define-widget-entry :split` and `define-view` forms using `:split`, the minimum-size option `:least` has been renamed to `:min`.

#### Positional ids, dialog titles and scroll offsets

Unnamed positional boxes hash `(mix (hash-of :positional) index)` so they cannot collide with explicit integer `:id`s. `dialog`'s built-in title label uses an internal id rather than `:title` so dialog bodies may freely use `:id :title`. `scroll-state-offset` and `scroll-state-content-height` are stored as `double-float` (for multi-million-row `lazy-list` precision).

#### `state-let` is `session-let`

`state-let` is now `session-let`, and does what it did: `let` for an app's variables, which a window keeps across reloads by their names. The new name says which kind of state they are. Of the three copies of an app's data (what is saved in a file or a database, what the app works with while it is open, and what the widgets show), it is the second, session state, which lasts until the app quits. That leaves "state" free for a widget's own, what it shows. Rename each use:

```lisp
(bolt:session-let ((count 0))
  (lambda () ...))
```

### `context-push-text` takes a turn

`context-push-text` is now `(context-push-text context display-list font string x baseline color &optional turn)`, with `turn` NIL, `:up` or `:down`. A method of it for a context of your own must take the optional argument too:

```lisp
(defmethod context-push-text ((context my-context) list font string x baseline color
                              &optional turn)
  (my-push-text list font string x baseline color turn))
```

### `context-font` takes a weight and a tracking

`context-font` is now `(context-font context name size &optional weight tracking)`. The weight is a number from 1 to 1000 as CSS has it (400 regular, 700 bold) or a name, `:thin`, `:extra-light`, `:light`, `:regular` (or NIL), `:medium`, `:semibold`, `:bold`, `:extra-bold` or `:black`; the tracking is the points of space after each character (0 or NIL for none). A method of it for a context of your own (a test double, say) must take both optional arguments, or SBCL says its lambda list does not agree with the generic function's:

```lisp
(defmethod context-font ((context my-context) name size &optional weight tracking)
  (my-font name size (or weight :regular) (or tracking 0)))
```

### Area

Before:

```lisp
(old-code)
```

After:

```lisp
(new-code)
```

What to do, and why the change was made.

## Features deprecated in X.Y

- `old-symbol` is deprecated. Use [`new-symbol`](../reference/page.md#new-symbol)
  instead. It will be removed in X.(Y+2).

## Features removed in X.Y

These features have reached the end of their deprecation cycle. See the
[X.(Y-2) release notes](X.(Y-2).md) for how to migrate.

## Bug fixes

- Fixed macOS Accessibility bridging internal symbol lookups by exporting CG rect accessors from `objc`, updated `set-text-input-caret` to accept any `real`, added `:left` float placement support, clamped `:lazy-list` `double-float` scroll offsets cleanly, replaced hardcoded button paddings in `paint` with theme padding tokens, fixed macro double-evaluation and added `unwind-protect` box cleanup across container macros, enforced `:id` checks on closed `popover`/`dialog` and `:placement` checks on `popover`, removed stale `:tool t` flags on `:selection-tag` and `:drag-ghost`, and wrapped multi-child `events-list` widgets in a `column` in `apps/studio/debug.lisp`.
- A press in one window that changes what another shows asked the other for a frame only after its own frame was over. Whoever waited for the first window to be idle (a click of the machine interface, or of an MCP tool) could then find the other idle too, still showing what it showed before. The other windows are asked before the frame ends now, so they are seen as wanted until they are drawn.
- A float put by another box than in the frame before, with nothing else in the frame changed, kept its old place: the GUI designer's outline of the selected widget stayed on the one selected before when the studio's right-hand pane showed the theme or the inspector, and only some rows of the outline seemed to select. A float is laid out again when its anchor is another box.

- Text fields, combo boxes and text areas took keys, but not what the system's input method makes of them. Japanese, Chinese and Korean could not be typed into them, and neither could an accent made with a dead key (Option-E, then E, for é) or a character from the Character Viewer. Now what is typed goes through the input method while one of them has the keyboard. What it is composing is shown at the caret, underlined, with the part it is converting underlined more, and its candidates open by the caret. Once committed, the text goes into the field as one edit, which Command-Z undoes whole. The app is given only committed text, and so are VoiceOver and the machine interface. A field that loses the keyboard while text is being composed drops it.
- An app's function that described two things at the top, with no container round them, showed only the last, and said nothing if they had ids of their own. It is now the error it already was when they had none (`duplicate-id`, which says to put them in a container).
- Text fields, combo boxes and text areas could not undo. Now Command-Z undoes an edit and Command-Shift-Z does it again. A run of typing is undone as one, and so is a run of deleting; a paste, a cut or a Return is one of its own, and a press or a key that moves the caret ends a run. When the app gives the field text of its own, what was done before can no longer be undone into it.
- An app whose whole interface was a dialog (or anything else that floats), with nothing described under it, showed an empty window. It now shows the dialog over an empty screen.
- The pointer was an arrow everywhere. It is now a text cursor over text fields, text areas, combo boxes and selectable text, as in other Mac apps.
- The menu bar had the application's menu with Quit only. It now has the menus every Mac app has: Hide, Hide Others and Show All beside Quit; Edit, with Undo, Redo, Cut, Copy, Paste and Select All, which do what their keys do in whatever has the keyboard; and Window, with Minimize, Zoom and Close.
- A key pressed with Command and Option was what Option makes of the key (Option-I is the dead key of the circumflex, and types nothing), so a `shortcut` with `:option` never came. With Command held, the key is now the key itself.
- A screenshot taken through a session opened as soon as a window was there (in `run-app`'s `:driver`, say) was a PNG one pixel square, since the window had not yet made a frame or been given its size. `open-session` now returns once it has.
- `:labelled-by` named a field after the first widget in the window with that id, though ids need be unique only within a container: of two panels that each had a label `:title` and a field labelled by it, both fields were called by the first panel's label. A field is now named by the label nearest it: among what is in its own container first, then outward.
- A panel given a transparent `:color` (`"#00000000"`, or `(pack-color 0 0 0 0)`) was drawn in the theme's panel colour, since 0 stood for "the theme's". It now draws nothing, and a panel with no `:color` is the theme's. The same holds for a label's or a paragraph's `:color`.
- A slider whose value the app keeps rounded (a whole number, say) was moved again in every build of a frame while the pointer held it, so the frame did not settle and a warning was printed, every frame of a drag. It now slides only when the pointer has moved, and shows the value the app keeps. The theme designer's Size, Corners and Spacing sliders did this.
- The wheel over a list, a lazy list, a scroll container or a text area inside a scroll container went to it even when it could move no further that way, so a page scrolled up to a list at its top stopped there. Now what cannot move the way the wheel goes leaves it to the container it is in: the page goes on up past the list, and over a text area whose lines all show the page scrolls. A menu or a popover still keeps the wheel from what is under it.
