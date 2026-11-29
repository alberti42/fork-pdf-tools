# Changelog of epdfinfo

All notable changes to the epdfinfo server are documented in this file.
The changes to the Lisp files of pdf-tools are in `NEWS`.

The format is based on [Keep a Changelog 1.1.0](https://keepachangelog.com/en/1.1.0/),
and epdfinfo adheres to [Semantic Versioning 2.0.0](https://semver.org/spec/v2.0.0.html).
The version describes the protocol spoken by the server, separate from
the version of the pdf-tools package: the major number changes when a
reply changes shape, the minor number when a command is added, the patch
number for a fix.

The version is `EPDFINFO_VERSION` in `server/epdfinfo.h`.
`pdf-info-epdfinfo-version` in `lisp/pdf-info.el` must equal it; a test
checks this.  Change both, and add an entry here, in the commit that
changes the server.

## [Unreleased]

## [1.3.0] - 2026-11-29

### Added

- `addannot` takes the selection style 3, exact: each markup region is
  stored as given, not as the text selected in it.  The text selected in
  the markup edges read back from a document can reach the line above or
  below, so an annotation added again from them moved by a line.

## [1.2.1] - 2026-11-27

### Fixed

- A color `#rrggbb` is put on the whole 16-bit range: `ff` is `ffff`,
  not `ff00`.  The color of an annotation was saved one step short, and
  read back from the file as `#fe` where it was set to `#ff`.  The
  foreground and background of `:render/foreground` and
  `:render/background` were one step short too, e.g. `#ffffff` drawn as
  `#fefefe`.

## [1.2.0] - 2026-11-27

### Added

- `rename FILENAME NEWNAME` names the document open under `FILENAME`
  `NEWNAME` from then on.  The document stays as it is in memory, and
  its annotations, saved or not, keep their names.  A document open
  under `NEWNAME` is closed first.  The reply is 1 if a document was
  open under `FILENAME`, otherwise 0.  pdf-tools sends it when a buffer
  saves its PDF under another name, or its file is renamed, instead of
  closing the document and opening the new file, which names the
  annotations anew.

## [1.1.0] - 2026-10-24

### Added

- `renderpage` and `boundingbox` take the `:render/` options of
  `setoptions` as key value pairs after their other arguments.  They
  apply to that request only and take precedence over the options set
  with `setoptions`, which stay as they are.  pdf-tools sends them with
  each render, so a new server renders a document as the previous one
  did.

## [1.0.0] - 2026-10-24

The first version with a number.  Builds before it have no `version`
command, and pdf-tools treats them as older than 1.0.0.

### Added

- The `version` command and `epdfinfo --version`, which report
  `EPDFINFO_VERSION`.

### Fixed

- Text that was exactly "." ended a response early, and the rest of the
  response raised "Spurious communication from process epdfinfo".
  A period at the start of a string is now escaped
  ([#376](https://github.com/vedang/pdf-tools/pull/376)).
