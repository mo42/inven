# Changelog for `inven`

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to the
[Haskell Package Versioning Policy](https://pvp.haskell.org/).

## Init

### 0.1.0 - 2023-09-03

- Initial super-basic inventory command

## Initial release

### 0.1.1 - 2023-10-03

- Add optional fields: date, quantity
- Add optional fields: price, value, and category
- Place database in XDG user directory
- Proper parsing of arguments
- README.md
- Correctly use Maybe for optional arguments
- Value subcommand to see total value of items
- Edit subcommand to directly change inventory file

## Search and show

### 0.1.2 - 2024-01-23

- Count subcommand to see number of items in inventory
- Consume subcommand to reflect use of quantity
- Refined README.md
- Fix value function that considers quantities
- Prune subcommand to delete entries with zero quantity
- Show subcommand to print entries by ID
- Find subcommand to search for items with regular expressions
- Add code formatter and linter to pre-commit hooks

## Formatted table view, find, list, and other commands

### 1.0.0 - 2024-06-20

- Find subcommand shows item ID instead of quantity
- Refined find subcommand shows header and formats columns
- Container attribute to specify in which container an item is located
- Location attribute to specify were an item is located
- Save keys in a specific and useful order
- Expiry attribute to capture when an item expires (e.g., drugs)
- Expiry attribute as a date so that expired items can be listed
- Expired subcommand to list expired items
- Show items as a formatted table
- List command to show all items

## Web app with photos, add, delete, edit, and search

### 1.0.1 - 2025-09-14

- Subcommand to add photo of item to library
- Subcommand for a web server that serves inventory information
- Show the item's images in the served page
- Responsive grid overview of items with images
- Search bar to dynamically filter items
- Delete items from web app
- Add item from web app (desc. only)
- Dockerfile to create and deploy image
- Add item with more attributes from web app
- Edit existing items from web app

## Unreleased

### 1.0.2 - 2025-09-27

- Fix syntax in callback
- Improved UI of edit and add pages
- Support fuzzy search in web app
- Fix delete action for web UI

## Self-hosting: security, packaging, and storage

### 1.1.0 - Unreleased

- Security: the web server only serves web assets and item photos; it no
  longer exposes the inventory file or anything else in the data directory
- Security: `inven serve` listens on 127.0.0.1 by default; new `--host` and
  `--port` options (use `--host 0.0.0.0` to reach it from other devices)
- Security: reject cross-site form posts and deletes (CSRF), so other web
  pages open in the browser cannot change the inventory
- Security: optional password protection for the web app via the
  `INVEN_PASSWORD` environment variable; warn when serving to the network
  without one
- Commit the vendored crossfilter2 library so fresh clones and Docker builds
  have the filter charts
- Embed the web assets (CSS, JavaScript) in the binary: `inven serve` now
  works from any directory and no longer copies files into the data directory
- `INVEN_DATA_DIR` environment variable to store the inventory in another
  directory than `~/.local/share/inven`
- Package metadata (synopsis, category, repository links)
- Test suite covering the inventory operations, YAML storage, and the web
  app including its security checks (`stack test`)
- Continuous integration: build and test on Linux and macOS, check
  formatting (fourmolu) and lints (hlint)
- Store the inventory in an SQLite database (`inven.db`) instead of
  `inventory.yml`; an existing `inventory.yml` and its photos are imported
  automatically on first run (the old file is kept as
  `inventory.yml.imported`)
- Item IDs are never reused, so a deleted item's photo or ID cannot end up
  on a new item
- The command line and the web app can be used at the same time without
  overwriting each other's changes
- Photos live in a `photos` folder; `inven add --photo` copies the photo
  instead of moving it, and deleting or pruning items deletes their photos
- `inven edit` checks the edited YAML and keeps the inventory unchanged (and
  the edits in a file) if it is invalid
- `export` subcommand prints all items as YAML, e.g. for backups
- Docker image: multi-stage build with a pinned GHC (via stack) on a slim
  Debian runtime; the inventory lives in the `/data` volume
- Web app: add, replace, or remove an item's photo in the add and edit forms
  (also from a phone's camera or gallery)
- Web app: set the purchase date and expiry date in the add and edit forms
- Docker: stop the container promptly (`docker stop` used to wait 10 s and then kill it)
- Web app: crop and rotate photos before saving them; a 📷 button on every
  item card leads to its photo; photos are scaled to at most 1600 pixels and
  stored as JPEG
- Web app: sort items by description, category, location, container, dates, value, price, or quantity
- Web app: redesigned header, search field, and sort buttons (instead of a drop-down); the overview page now scales properly on phones
- Web app: collapsible overview above the search field (closed by default)
  that shows all items by category, location, container, value, and dates
  as connected bands (parallel sets and coordinates, from the
  [parallel-plots](https://github.com/mo42/parallel-plots) library); clicking categories,
  ribbons, or ranges in it filters the item cards together with the search;
  it replaces the histogram filters (and crossfilter) below the search field
- Web app: the search, the overview's filters and bands, and the place in the
  list are kept (per browser tab) when editing or adding an item and when
  reloading; after saving, the edited item is scrolled into view and
  highlighted
- Web app: selecting *Other* in the overview shows the rare categories it
  combines in an extra band below, so they can be filtered too
- Web app: Material Symbols icons instead of emoji (vendored as SVGs, no new
  dependency); item cards share one layout (square photo area with a
  placeholder, title of at most two lines, category, location and container
  side by side, the quantity as "×3" when more than one), two columns on
  phones, and corner radii are consistent throughout
- Security: `INVEN_PASSWORD_FILE` reads the web app's password from a file
  (e.g. a Docker secret) instead of the environment; inven refuses to start
  if that file is unreadable or empty, and warns about passwords shorter than
  16 characters when serving to the network
- Security: strict Content Security Policy (no inline scripts) and related
  headers (`nosniff`, no framing, same-origin referrers) on every response
- Security: request bodies are limited to 10 MB, so a huge upload cannot
  exhaust the server's memory
- Security: uploaded photos are checked by their contents (JPEG, PNG, WebP,
  or GIF), not by their name or claimed type
- Security: form posts that the browser marks as cross-site
  (`Sec-Fetch-Site`) are rejected
- Docker: `compose.yaml` for running on your own computer and
  `compose.public.yaml` with Caddy for HTTPS on the internet; both read the
  password from a secret and run the containers with a read-only file system,
  no Linux capabilities, and memory and process limits
- Web app: the overview uses the parallel-plots library (the renamed facets
  library)
- Web app: the icon sprite no longer contains the icons' license text as a
  broken icon
- Web app: category, container and location are multi-select fields in the add
  and edit forms; picking a value suggests the most likely ones for the empty
  fields, to be confirmed before they are saved. The overview splits
  containers and locations at commas, as it did for categories
- Web app: rename a category, container or location in all items by clicking
  its text in the add and edit forms; renaming to an existing one merges them
- Released under the MIT License; the licenses of the vendored d3 and
  Cropper.js are included in `vendor/`
- Continuous integration on GitHub runs the build and the tests
- Web app: clicking an item card opens a page with the item's photo and all
  its properties; the pencil button still opens the edit form
- Web app: keep the invoice of an item as a PDF; it is listed with the other
  properties on the item page and shown as an icon next to the category, location and
  container on the item's card. The database
  gets an `invoice` column (schema 2); older versions of inven cannot open it
  afterwards
- `inven serve --dev` for working on inven: styles and scripts are read from
  the current directory on every request and nothing is cached by browsers
- Every command has its own `--help` (e.g. `inven serve --help`)
- Web app: the photos on the item cards are shown whole instead of cropped to
  a square, also very tall or wide ones; the cards keep their size
- Web app: parallel-plots updated (eec23a7): selecting *Other* opens its
  categories in an indented band that takes over the colours
