# warren

A macOS Finder–style **Miller column** file browser, written from scratch in pure
Common Lisp. Directories cascade left-to-right as columns; a single click on a
folder opens its contents in a new column to the right. The UI is drawn with
[gesso](https://github.com/modus-lisp/gesso) (antialiased 2D vector graphics),
packed into a [glass](https://github.com/modus-lisp/glass) framebuffer, and
served over VNC — no FFI, no X, no toolkit.

## What it is

- **Miller / cascading columns** — each column lists one directory as a vertical
  list of rows: `[icon] name … [›]`. Columns are separated by 1px hairlines.
- **Single-click navigation** — clicking a row selects it, discards every column
  to the right, and (if it is a folder) appends a new column with that folder's
  contents. Clicking a file selects it and shows a trailing info panel
  (name / kind / size). After a click the view auto-scrolls horizontally so the
  newest column is visible, exactly like Finder.
- **Vector icons** — the folder, document, and row chevron are drawn as gesso
  paths (no image assets).
- **Path bar** — a bottom strip shows the full path of the current selection.
- **Scrolling** — the mouse wheel scrolls the column under the pointer.
- **Keyboard** — Up/Down move the selection in the active column, Left focuses the
  parent column, Right/Enter descend into a selected folder.

## Quick start

From a checkout beside its siblings (gesso, glass, scribe, pigment …), as in the
workspace:

```sh
bin/warren                       # serve on VNC :5900, rooted at your home directory
bin/warren --port 5901 --root /  # bin/warren --help for the options
bin/test                         # the offline tests, in a few seconds
```

Both are Lisp files that run on `$LISP` (default `sbcl`): `LISP=modus bin/test`.  In a
running image, `(warren.cli:main '("--help"))` is the same command without a process.

`bin/test` runs `inspect/fs-gate.lisp` (the listing rules, against a tree it builds in
`/tmp`) and the command's argument handling.

## Usage from Lisp

```lisp
(ql:quickload :warren)          ; or (asdf:load-system :warren)

;; Serve a browser over VNC on :5900, rooted at your home directory.
(warren:run)

;; Options:
(warren:run :port 5901 :root #p"/" :width 1200 :height 800)
```

Point any VNC client at `localhost:5900`. `warren:run` runs the paint pump on the
calling thread (the RFB server runs on its own); pass `:background t` to run it on
a separate thread and get the app object back immediately.

Dotfiles are hidden by default; bind `warren:*show-hidden*` to `t` before building
a column to include them.

### Places: Local and Network

`:root :places` starts from the places instead of one folder, as a Finder's sidebar
does: a **Local** section and a **Network** section, each place a folder with a name.
A network place has a `:connect` function, run (on a thread of its own, the column
saying "Connecting…") when it is chosen, that makes its folder listable — mounting a
file share there, say — and from then on it is browsed like any folder.

```lisp
(warren:add-place :local "Data" #p"/")
(warren:add-place :network "Pi" #p"/Volumes/Pi/"
                  :connect (lambda () (mount-the-share-at "/Volumes/Pi")))
(warren:run :root :places)
```

With no places added, the root lists this machine's `/` and the home folder.

### Headless rendering

```lisp
(let ((app (warren::make-browser :root #p"/home/me/")))
  (warren::render-to-png app "/tmp/view.png"))
```

`tests.lisp` runs the model assertions and writes three sample screenshots to
`shots/`.  It walks the workspace's own `reed/src/mp3` checkout, so it is run by hand
from the workspace rather than by `bin/test`: `$LISP --non-interactive --load tests.lisp`.

`desktop-5903.lisp` used to live here and has moved to `cortez/`. It was never
part of the library — the author's own launcher, kept alongside warren because it
was the only worked example of warren inside a full
[glass](https://github.com/modus-lisp/glass) desktop. It is a whole-desktop
composition rather than a warren file, and keeping it here meant every
application that wanted a root-menu entry had to edit the file browser to get
one. Its paths are machine-specific; read it, don't run it.

## Dependencies

- [gesso](https://github.com/modus-lisp/gesso) — 2D vector drawing (paths, fills,
  text via scribe)
- [glass](https://github.com/modus-lisp/glass) — in-memory framebuffer +
  from-scratch VNC/RFB server
- [scribe](https://github.com/modus-lisp/scribe) — font shaping / rasterization
  (pulled in by gesso)

## Architecture

- `src/fs.lisp` — directory listing (`uiop:subdirectories` / `directory-files`),
  sorted directories-first then case-insensitive; the column model.
- `src/icons.lisp` — folder / document / chevron glyphs as gesso paths.
- `src/view.lisp` — column layout, drawing, and point → (column, row) hit-testing.
- `src/app.lisp` — the glass app: a gesso canvas repainted on a dirty flag and
  blitted into the framebuffer, RFB pointer/key callbacks, the pump loop, and the
  single-click select / truncate / append logic. `run` mirrors a standard glass
  driver (make framebuffer → `glass:serve` on one thread → pump loop).
- `src/cli.lisp` — the `warren` command (`bin/warren`): `main` takes the arguments and
  returns an exit code.

## Status & limitations

Works: column navigation, single-click open, right-truncate, file info panel,
horizontal auto-scroll, wheel scrolling, keyboard navigation, the path bar,
unreadable-directory handling.

Not yet: double-click / open-with, file previews (image thumbnails, text peek),
drag & move, rename, a hidden-files toggle in the UI, a breadcrumb bar, and
keeping a selected row vertically scrolled into view in inactive columns.

## License

MIT.
