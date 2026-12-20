# inven
Keep track of all your stuff. Manage your physical belongings with `inven` 📦📜

The web app (`inven serve`) with the overview open and filtered to the
garage: the tools and sports gear kept there, the containers they are in, and
what they are worth.
![inven in the browser: the overview links categories, rooms, containers and values; the items in the garage are highlighted, with their cards below](example.png)

## Installation

Build and installation requirements:
- GHC
- Stack

```sh
git clone https://github.com/mo42/inven.git && cd inven
stack install
```

If you have `.local/bin` in your PATH environment variable, you should be able
to run the `inven` command.

### Docker

The image only contains the `inven` binary on a slim Debian base and runs as
user ID 1000. The inventory lives in `/data`. Both Compose files below build
the image, keep the inventory in a Docker volume, and lock the container down
(read-only file system, no Linux capabilities, memory and process limits).
They read the password from `secrets/inven_password` (a Docker secret), so it
doesn't show up in `docker inspect` or the process list.

**On your own computer** (http://127.0.0.1:4200):
```sh
git clone https://github.com/mo42/inven.git && cd inven
mkdir -p secrets && openssl rand -base64 24 > secrets/inven_password
docker compose up -d
```
To reach it from other devices in your home network, change the address in
`ports:` in `compose.yaml` to this computer's LAN address. To use your
existing inventory (and the command line next to the container), mount
`~/.local/share/inven` instead of the volume; see the comments in the file.

**On a server on the internet**, with HTTPS: you need a domain name whose DNS
record points at the server, and ports 80 and 443 open.
```sh
git clone https://github.com/mo42/inven.git && cd inven
mkdir -p secrets && openssl rand -base64 24 > secrets/inven_password
echo INVEN_DOMAIN=inventory.example.com > .env
docker compose -f compose.public.yaml up -d
```
[Caddy](https://caddyserver.com) gets a certificate from Let's Encrypt and
forwards to inven, which is not reachable from outside by itself and has no
network access of its own. Open `https://inventory.example.com` and log in
with any user name and the password from `secrets/inven_password`.

Use a long random password like the one above: anyone on the internet can
try to guess it. Back up the `inven-data` volume regularly, e.g. with
`docker compose cp inven:/data ./backup`.

Without Compose:
```sh
docker build -t inven-app .
docker run -d --read-only --tmpfs /tmp --cap-drop ALL \
    --security-opt no-new-privileges \
    -p 127.0.0.1:4200:4200 \
    -v ./secrets:/run/secrets:ro,Z \
    -e INVEN_PASSWORD_FILE=/run/secrets/inven_password \
    -v ~/.local/share/inven:/data:rw,Z \
    inven-app
```
A mounted data directory must be writable by user ID 1000. Mount the whole
`secrets` directory, not just the file: with a read-only file system, Podman
cannot mount single files under `/run`.

## Usage

The inventory is an SQLite database `inven.db` with `photos` and `invoices`
folders next to it, in `~/.local/share/inven` (more precisely `$XDG_DATA_HOME/inven`).
Set `INVEN_DATA_DIR` to use another directory, e.g. a folder shared by your
household. The command line and a running `inven serve` can be used at the
same time.

**Backups:** copy the whole data directory, or run `inven export > backup.yml`
for a readable copy of all items (without the photos and invoices).

**Upgrading from inven 1.0:** the first run of a newer version imports the old
`inventory.yml` and photos into the database and renames the file to
`inventory.yml.imported`. Stop a running `inven serve` of the old version
first.

```
$ inven --help
Usage: inven COMMAND

Available options:
  -h,--help                Show this help text

Available commands:
  add                      Add an item
  find                     Find item by reg. exp.
  remove                   Remove an item
  value                    Sum of all values
  count                    Number of items
  edit                     Edit item in editor manually
  consume                  Consume item (ie, decrement quantity)
  prune                    Clear items from database where quantity is zero
  show                     Show item
  expired                  List expired items
  list                     List all items
  export                   Print all items as YAML (e.g. for backups)
  serve                    Start web server for browsing inventory
```


### Web app

```sh
inven serve                      # http://127.0.0.1:4200, only from this computer
INVEN_PASSWORD_FILE=~/.config/inven/password inven serve --host 0.0.0.0 --port 4200
```

The **Overview** above the search field (click it to open) shows all items at
once: one band each for category, location, container, value, and more,
connected so that you see, for example, which categories are kept where.
Click categories, ribbons, or brush across ranges to filter the items below;
the search combines with these filters, and items it hides are shown greyed
out in the overview. Drag bands to reorder them and switch dimensions on and
off with the buttons at its top. The overview is drawn with
[parallel-plots](https://github.com/mo42/parallel-plots).

The search, the overview and your place in the list are kept while you edit
or add items and when you reload the page: after saving an item you are back
at it, with the same filters. They are kept per browser tab; a new tab starts
with all items.

Click an item to see its photo and all its properties; the pencil button on
the item, or **Edit** on its page, opens the edit form.

Sort the items with the buttons below the search field, e.g. by category,
location, purchase date, or value; click the active one again to reverse the
order.

Category, container and location take several values each: pick them from the
values already in use or type new ones (separated by commas, so a single value
cannot contain one). When you pick a value, inven suggests the most common
ones of similar items for the fields that are still empty, e.g. the shelf for
a book. Suggestions are dashed and amber, and are only saved once you confirm
them.

To tidy up names, click the text of a chosen value in the add or edit form,
e.g. the category "bike", and enter a new one: it is renamed in all items at
once. If the new name exists already, the two are merged.

To add a photo, open the item and click **Add photo**; to change one, use
the photo field in the edit form. After picking a photo (or taking one with a
phone's camera) you can crop and rotate it before saving; it is stored as a
JPEG of at most 1600 pixels.

Each item can also keep its invoice as a PDF: choose it in the **Invoice**
field of the add or edit form. The item page lists it with the other
properties, and the item's card shows a receipt icon next to its category,
location and container; both open the PDF.

By default the server only accepts connections from the same computer. To use
it from phones or other computers in your home network, listen on `0.0.0.0`
and set a password: put it into a file and point `INVEN_PASSWORD_FILE` at it,
or set it directly in `INVEN_PASSWORD`. The browser then asks for a user name
(anything, e.g. your name) and that password.

The password travels unencrypted over plain HTTP. If inven is reachable from
outside your home network, put a reverse proxy with HTTPS in front of it
(`compose.public.yaml` sets one up, see [Docker](#docker)), or reach your home
network over a VPN such as WireGuard or Tailscale.

The web app sends a strict Content Security Policy and related headers,
rejects form posts from other sites, accepts request bodies of at most 10 MB,
and only stores photos whose contents are JPEG, PNG, WebP or GIF images and
invoices that are PDF files. Photo and invoice of one upload share the 10 MB.

### Add item to your inventory

#### Examples
```sh
inven add --text="Some item description"
inven add --text="Some item description" --value=42.42 --date=2023-07-01
```

#### Required and optional parameters or attributes
```sh
$ inven add
Missing: --text description

Usage: inven add --text description [--date date] [--quantity quantity]
                 [--value value] [--price price] [--category category]
                 [--container container] [--location location] [--expiry expiry]
                 [--photo photo]

  Add item
```


### Remove or consume item from inventory by ID
Consume means that used up one piece (i.e., the quantity is decremented).
Remove means that the entire record is deleted.
```sh
inven consume 42
inven remove 43
```

### Search Inventory Database
```
$ inven find --regex="music"
ID Category                    Description  Purchased Value Price Quantity
01 music                       Yamaha CP50 2015-10-01 450.0  none        1
02 music    Bach The Well-Tempered Clavier 2019-04-02  none  20.0        1
```

## Development

Run the tests with `stack test`. While working on the web app, start the
server from the source directory with `--dev` and a separate data directory:

```sh
INVEN_DATA_DIR=/tmp/inven-dev stack run -- serve --dev
```

Styles and scripts (`style.css`, `*.js`, `vendor/`) are then read from the
source directory on every request and browsers are told not to cache
anything, so a reload shows your changes right away. Changes to the Haskell
code still need a restart. Without `--dev`, inven serves the copies built
into the binary.

## License

inven is released under the [MIT License](LICENSE). The browser libraries in
`vendor/` keep their own licenses (MIT, ISC and Apache-2.0); see
[vendor/README.md](vendor/README.md).
