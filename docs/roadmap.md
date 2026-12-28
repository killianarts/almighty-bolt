# Roadmap

What is planned after [0.1](releases/0.1.md). These are plans, not promises, and
the order inside a section is not a schedule. What has shipped is in the
[release notes](releases/) and the [change log](../CHANGELOG.md).

## Next

- **Windows.** Control over a window's title, size limits and full screen.
  (More than one window, and an app's own menus, are in 0.3.)

## Later

- **Images and icons.** Raster images from files or bytes, at any size, and
  icons as images tinted by the theme. (In 0.3.)
  - Vector icons (SVG or PDF), drawn sharp at any size, and the system's
    symbols.
  - Images of more than 2048 pixels a side, and smaller copies made ahead, so
    that one drawn much smaller does not shimmer.
  - Images in the GUI designer's catalogue.
- **Text and layout.**
  - A font for every element that draws text: its family, any weight, its
    size, letter spacing and line height; fonts by role (label, body, heading,
    code, button) in a theme; fonts loaded from an app's own files. (In 0.3.)
  - Italic, and rich text.
  - Text in capitals by its font, as a design tool's text styles say it, so
    that a theme's label and button fonts can be.
  - Words that do not fit cut short with an ellipsis, so that a row of them
    (the studio's title bar) narrows with its window.
  - Text turned 90 degrees. (In 0.3.)
  - A code view: code in the theme's code font, its lines numbered and marked.
    (In 0.3.)
    - Colours for the syntax, and a line brought into view when it is marked.
    - Read only, for code that is shown and not edited.
    - Tab and Return indenting as Lisp is indented.
    - The code view in the GUI designer's catalogue.
  - Wrapping layouts.
  - A table, and date and colour pickers.
- **Effects.** Shadows, glows, blur, opacity and other filters, and dashed
  strokes. (Soft shadows and dashed edges on panels and pressables are in
  0.3.)
  - An effect can reach past the edges of the widget it belongs to, by as far as
    it needs.
  - A soft shadow or glow is drawn in the shader. A blur or filter reads what is
    under it, so it is drawn to a texture off screen first.
  - A scroll's clip lets each effect's reach through, as it does now for the
    focus ring, which becomes one effect among the others.
- **Keeping pixels.** The renderer keeps the pixels it drew, in tiles, and
  repaints only the tiles whose drawing commands changed. It saves the GPU work, and the battery, of frames where only a
  caret blinks or an animation runs, and of expensive effects that did not
  change.
  - A command's area includes the reach of its effect. When a glow changes,
    every tile it reaches is repainted, not only the tile of its widget.
  - The cached frames are compared with frames painted without the cache, and
    must match exactly.
- **Interaction.**
  - Drag and drop from the Finder (inside an app, it is in 0.3).
  - Animation helpers (easing and tweens).
  - Undo and redo of the app's own changes (text fields undo their own already).
- **Tools.** The designers, the inspector and the tester become one app: see
  [almighty-bolt studio](#almighty-bolt-studio) below.
- **Web content.** A web view (WebKit's `WKWebView`) inside a window, laid out
  by the library like any widget and drawn by WebKit.
  - **Delivery.** An application bundle (`.app`) with an icon, and signing; and
    a helper for work that goes on in the background while the window stays
    alive.
- **Platforms.** X11 on Linux (Wayland is supported; Windows is in 0.3). A Coalton library.

## almighty-bolt studio

The one app for the front end of a native app is a tool of its own, in the
repository `almighty-bolt-studio`, with its own roadmap (`docs/roadmap.md`
there). What it needs of the library is here, under [Later](#later).
