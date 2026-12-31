# bhw-www

## Architecture

One SBCL process serves six parts, each a group of package-inferred
systems under `src/`:

- `site/` -- the personal website (`pages`) and the frame every page shares
  (`layout`).
- `bible/` -- the Douay-Rheims reader: its graph-db store (`database`), text,
  links and Montezuma search (`text`), pages (`reader`).
- `slack-bot/` -- the van-booking bot: its graph-db store (`database`),
  `nlp` / `booking-nlp`, the schedule spreadsheet
  (`van-booking`, through the Apps Script in `van-booking.gs`), and the Slack
  endpoints and reminder scheduler (`bot`). Trips are found and ordered by date
  (`trip-date`, an integer as 20270102), never by the sheet's label; neither the
  labels nor the tabs' names have a year, so a tab's is the one that puts it
  nearest today (`booking-nlp:nearest-dates`), a label's is its tab's, and a label
  whose weekday contradicts its date has none. Slack's text is made plain once
  where it comes in (`bot::unescape-slack-text`) and escaped once, in
  `post-slack-message`, which everything posted must go through.
- `plp/` -- the praise lyrics presenter: a song as data, its text format
  (chords written in the words as `[G]`), its slides and the transposing of
  its chords (`song`), its graph-db store of songs, tags and setlists
  (`database`), the chord book's import (`import`), the rooms that tie a
  console to its screens (`live`), and the pages `/plp`, `/plp/console/CODE`
  (`console`, which is also the musician's page: each slide once, chords
  over the words, sized by the server) and `/plp/screen/CODE` (`screen`). Its pages are public; saving
  a song or a setlist needs `$BHW_PLP_PASSPHRASE`. The lyrics are not in the
  repository: store, staging files and waiting images are under
  `<data root>/plp/`, and the tests use a public-domain hymn. `import` runs
  poppler's `pdftotext` through `guix shell poppler` (no profile has it), on
  a development machine only:
  `(bhw/plp/import:import-book PDF)` stages the songs with a `REPORT.txt`,
  `(bhw/plp/import:load-staging)` stores them, as often as they are corrected.
  Chords are placed by the PDF's word coordinates (`pdftotext -tsv`);
  `add-chords-to-staging` and `add-chords-to-store` give them to songs staged
  and stored without, leaving their corrections.
  The console and the screen draw a change to their room in their own page's
  thread (`clog:post` from `live`'s subscriber), and unsubscribe in a close
  hook; the screen's clock is a `clog:schedule` timer.
  Without the server its pages go on in the browser (CLOG's `serve-locally`,
  below): `session` is a room's state and what each action makes of it, which
  `live`'s rooms and the browser both run; `local` is the pages' own `update`
  and `view`, and the songs as they get them (`/plp-songs.json`, made again
  when `db:revision` changes); `chart` is slides as HTML. A change to what a
  room holds or to a key goes in `session`; one to how the console or screen
  looks goes in `console`/`screen` and again in `local`'s shell and view.
  `live:adopt` takes in what a page that comes back did, which anyone may send
  (`session:read-session`), and `session:merge-sessions` settles it with the
  room.
- `grocery/` -- a household's grocery list at `/grocery`, public and without
  accounts: a list as a plist and what each thing done to it makes of it
  (`run`, with how much to buy and the merging of phones), its graph-db store of
  items, shops and lists (`database`), the printed sheet the store starts with
  (`catalogue`), the areas of each shop and which one an item should be in until
  its aisle is noted (`areas`: a guess made when asked for, never stored with the
  item; a shop's stored places have the areas among them, by name; what one of an
  item is, its `:unit`, is guessed in the same way: read it with `catalogue:size-of`), the one list
  there is now, its lock and its subscribers
  (`live`), the pages (`pages`) and the shopping page (`local`). Amounts are
  integers, in quarters. A page is a shell and a function giving what each of
  its parts holds (`pages::open-page`), drawn again after any change where they
  differ; events come by `data-do` and `data-name` attributes
  (`clog:set-on-page-events`), so nothing typed in may stand in a part that
  another's change draws again, but for a field whose value is a part of its own
  (`:value`), named by its id: `open-page` knows what was typed there and does not
  send it back. The day of the next trip is the list's `:trip`, a date as text,
  which `next-run` moves on two weeks. The shopping page is one definition: `local`'s
  `shop-update` and `shop-view` run in the browser without the server and on the
  server with it (ids `gl-` there, `gs-` here), so a change goes in one place;
  what needs the server is in `pages:on-shop`. A row's three registers (got,
  dealt, aisle: `run::*registers*`) each have a time, and the later is taken. A
  closed list is not changed but for its rows, by a phone back within a day.
- `feeds/` -- RSS and Atom feeds as mail, with no pages: the list,
  s-expressions read with `*read-eval*` off (`subscriptions`; the laptop's
  Emacs reads the same file, so its form changes in both), the formats, read
  with Plump (`feed`), an item as a message and its Maildir (`mail`), the
  graph-db store of what was delivered (`database`), and the thread that polls
  (`poller`, which keeps the last list that read while a new one does not).
  The list is `<data root>/feeds/feeds.scm`, which is private, so not in the
  repository, and without which nothing is polled (the log and a message say so;
  every notice has a listed feed's `X-Feed-URL`, as the laptop shows no other
  message): the laptop's `feeds-sync` job copies it there over SSH and fetches
  `<data root>/feeds/maildir/` with mbsync, through Dovecot's `imap` on the
  host. An item's message is named by a
  hash of the feed's URL (without its scheme) and the item's id; a change to
  `poller::item-key` would deliver everything again, and one to
  `feed:html-text`, which `item-digest` hashes, replace every message still in
  its feed.

`main.lisp` is the composition root: `initialize-application` opens the
stores, starts the scheduler and CLOG, and has each part register its routes.
Loading the system opens and starts nothing. It also has local-time read
`/etc/localtime` again (`booking-nlp:use-host-time-zone`): local-time
reads its zone only on load, so the executable, saved in a build container
without one, would keep UTC while CL's `decode-universal-time` follows the
host; the bot's days and times take local-time's. An error in a page's handler
is logged with its backtrace (`clog-connection:*break-on-error*`, off by
default, is for a REPL: in the executable it would exit the process); there
is no static root, so only `assets/` (and the favicon) of the checkout is
served. The web server is `site-acceptor`
there, a Hunchentoot acceptor subclassing the CLOG fork's `clog-acceptor`: it
answers the request guard, the Slack endpoints, POST /theme, the presenter's
`/plp-images/` and the local pages' data before CLOG,
and sends files with ETags (its `serve-static-file` method). Those handlers
take a request plist and return `(status headers body)`; `request-env` and
`reply` convert, so they are tested without a server. `http.lisp` is the
client the bot's calls to Slack and to the Apps Script, and the feeds
(`fetch`, octets up to a limit), go through: Drakma,
with certificates verified and a deadline on the whole exchange (Drakma has
no read timeout on SBCL). Its TLS is pure-tls's, in Lisp, in place of cl+ssl
and OpenSSL: TLS 1.3 only (a server without it fails the handshake), roots
from `$SSL_CERT_FILE`, else `$SSL_CERT_DIR`. `fetch` offers X25519 first: by
default pure-tls offers only X25519MLKEM768, and its second ClientHello, when a
server without that asks for another group, is refused by some. `store.lisp` is the
graph-db plumbing the stores share (one system directory per process). A
vertex is found by its key through a unique constraint, read with
`graph-db:unique-lookup`: a `:unique` slot, or `def-unique` for a key of two
slots or more. graph-db's open builds the index of a constraint the store
lacks (one declared later, or dropped by a rollback's older build) from the
vertices stored, once. Pages
run no script of the site's own (CLOG's own runtime aside): the colour theme
is a cookie set by POST /theme (`site/layout`), and the index's slideshow and
greeting are CSS.

`clog/` is a fork of CLOG (`clog.asd` at the root beside `bhw.asd`: system
`clog`, its core, which the application loads; `clog/gui`, `clog/media` and
`clog/extensions`, which only the tests load), without MGL-PAX, CL-DBI,
Clack, Lack, websocket-driver or jQuery, on Hunchentoot with its own RFC 6455
websockets (`clog-websocket.lisp`); the scripts it sends the browser are plain
DOM calls and the helpers in `clog/static-files/js/boot.js`. Each page's
handlers, events, posted functions and timers run one at a time in the page's
own thread, batched into one message each; a page outlives a dropped
websocket (it reconnects and is sent what it missed) and reloads when the
server no longer knows it; it is told its path, cookies, headers and the
browser's time zone on connecting (`clog:request-path`, `request-cookie`,
`client-timezone-offset`), and form fields can be mirrored on the server
(`clog:mirror`). Websockets are out of Hunchentoot's thread count, with
limits of their own. `clog/README.org` lists what was cut and changed from
upstream's commit; its tests are `src/tests/clog.lisp`.
A route may have a local page (`clog-connection:serve-locally`, once for each
scope, which has a script, service worker and cache of its own), which the
browser runs without the server: functions defined with
`clog-local:define-local-function`, compiled for SBCL and to JavaScript from a
part of Common Lisp without assignment, loops, `format` or keyword arguments
(`clog-local::*operators*` lists it; anything else is an error when the file is
compiled). `src/tests/local.lisp` runs that JavaScript in QuickJS and compares
it with the Lisp, and a page with its room; the browser's own part
(`local.js`, `worker.js`) has no test in the build, so a change to it needs a
look in a browser, with the connection cut.

`acl2/` is functions written in the part of Common Lisp that ACL2 reasons
about (`bhw/acl2`, a system of its own in `bhw.asd`, not package-inferred):
how lines go on slides, where a slide next stands, notes and their
transposition, trip windows and their clashes, when a reminder is due. Each
file is an ACL2 book and SBCL's source alike; `formal/` proves theorems about
them (`formal/README.org`), so the theorems are about the code that runs.
Their bodies name Common Lisp's symbols and their own functions only (ACL2's,
`natp` or `len`, stand in guards, measures and `local` lemmas, which SBCL
skips), and every function's guard is verified; `src/tests/acl2.lisp` checks
the bodies and compares each caller with the Lisp it replaced. A caller keeps
to the guards: it checks what a book would quietly take outside them.
`plp/chords` is Coalton: a note is a letter and an accidental as types, read
from and written to the names `song`'s chords use, so the notes it passes
`bhw/acl2` meet their guard by construction.

Packages `:use` only `common-lisp`; everything else comes in through
`:import-from` or `:local-nicknames`. A Coalton package `:use`s `coalton` and
`coalton-prelude` instead, and names no variable after a constructor (the
reader folds case: a variable `note` hides the constructor `Note`). Tests are
cl-falsify (`thephoeron/cl-falsify`; its API is in `docs/` of the checkout
`~/cl-falsify`), under `src/tests/` mirroring `src/`: each package defines a
suite named after its last component (`bhw/tests/slack-bot/nlp::nlp`), every
`deftest` names it with `:suite`, and `bhw/tests`'s test-op runs them all
through `cl-falsify:test-system` with a fixed seed, failing on any test not
corroborated or skipped. Expectations are `expect` (`(expect (not x))` for a
negation), `expect-equal`, `expect-signals` and `expect-no-signal`; a group of
expectations is marked by a comment, not a form. A property is a test of many
`:trials`, each drawing its inputs with `with-factors` from cl-falsify's
generators or `bhw/tests/test-utils:generator` (whose body draws with `below`,
`chance` and `pick` from the trial's seed: never `random`), with `:evidence
(:max-failure-rate r)` as many trials as `(cl-falsify:trials-needed r)` asks.
A small domain covered whole, or a table of cases, is a `defexperiment`, a
verdict per point (keep designs to a few thousand points: each costs about
0.5 ms; loop over a larger domain inside a point and record the inputs that
differ). Set-up shared by a test's trials goes in an experiment's
`:before-experiment`/`:after-experiment`, as a fixture runs around each
trial; the bible's tests open its store in a fixture (`bible-store`, once per
test, unless the hooks opened it) and skip (`skip-trial`) without it. A
failing trial replays alone (`cl-falsify:replay-trial`), and
`cl-falsify:reduce-trial` cuts a failing string or list factor down.
`src/tests/fuzz.lisp` checks properties of what reads outside input (request
paths, Slack's requests, websocket frames and messages, bookings, song texts,
a room's keys, the presenter's store, what a shopper's phone sends, feeds) on such random inputs; its sub-suites
run alone (`(cl-falsify:run 'bhw/tests/fuzz::songs)`).

## Commands

- `guix build -f guix.scm`: compiles, runs every test suite (the `check`
  phase), then saves the executable (`bin/bhw-www` in its store
  output) from an image that loaded only the system. Its source is the files
  of HEAD's commit (Guix's `git-predicate`) with their working-tree contents,
  so a new file is left out until it is committed. Production builds the same
  file with the host's Guix (README.org, "Deployment").
- `guix shell -D -f guix.scm`: the development environment. Its cache follows
  `guix.scm`'s mtime, so it is never stale.
- `formal/certify.sh`: certifies the ACL2 books, `src/acl2/` then `formal/`,
  each in an ACL2 of its own (`$ACL2`, else `acl2`), output in `BOOK.out`.
  `guix build -e "(begin (load \"$PWD/guix.scm\") bhw-formal)"` runs it with
  `guix.scm`'s ACL2, from HEAD's files as above. Neither is part of
  `guix build -f guix.scm`: production builds without ACL2.
- `guix.scm` swaps three dependencies through the whole graph
  (`with-dependency-variants`): it grafts a CFFI without GCC (`--no-grafts`
  brings GCC back), and rebuilds what loads cl+ssl on pure-tls (which
  provides a system `cl+ssl`, its compatibility layer) and Hunchentoot
  without SSL (its `.asd` pushes `:hunchentoot-no-ssl`). Only a variant with
  every file of the original can be grafted: ASDF configurations link into
  each other's, and a graft leaves links to missing files dangling; and a
  package left on cl+ssl would register it beside pure-tls's. The CLOG
  fork's dependencies are the package's own inputs.

## cl-mcp

cl-mcp gives a persistent SBCL worker with the project loaded. Use it where it
costs fewer tokens than the built-in tools, and the built-in tools everywhere
else: it wins when the alternative is reading a whole file or starting an SBCL,
and loses on small files, non-Lisp files and short edits.

Use cl-mcp for:
- **Questions about running code**: `repl-eval` in the worker, not a standalone
  `sbcl --load` script, which reloads the system on every question (minutes)
  and leaves a log to filter. Likewise `code-find-references`, `clos-describe`,
  `lisp-macroexpand`, `inspect-object`.
- **One definition in a large file**: `lisp-read-file` with `name_pattern`, or
  `collapsed=true` for an outline, rather than reading `slack-bot/bot.lisp` or
  `slack-bot/van-booking.lisp` whole.
- **Finding a definition or its callers**: `clgrep-search` returns the
  enclosing form's signature, so a hit needs no second read for context.
- **One test package**: `load-system` `bhw/tests/<path>` (e.g.
  `bhw/tests/slack-bot/nlp`), then `repl-eval`
  `(cl-falsify:run 'bhw/tests/slack-bot/nlp::nlp)` for the report: each
  falsified test with its failed expectations and their arguments. cl-mcp's
  `run-tests` knows Rove and FiveAM, not cl-falsify (it would only capture the
  text). `cl-falsify:last-report` and its readers give the results as data.

Use the built-in tools for:
- Non-Lisp files, small files, and edits of a few lines (`Edit` costs what
  `lisp-patch-form` does).
- `src/tests/slack-bot/bot.lisp`: cl-mcp's editors cannot parse it (SBCL
  character names). Edit it with `Edit`; its suite runs in the worker.
- The full gate: `guix build -f guix.scm`, through Bash with the output
  filtered.

Setup: a local-scope MCP server in `~/.claude.json` runs `cl-mcp-stdio` (from
Guix Home) inside `guix shell -D -f /home/ben/bhw-www/guix.scm`, so
the worker finds the dependencies however Claude Code was started. Then
`load-system` `bhw/tests`. After a change to `guix.scm` that
needs a package built, build the shell once (`guix shell -D -f guix.scm --
true`) before starting Claude Code, or cl-mcp may time out connecting. Not
under another Guix's `time-machine`: its SBCL may differ from cl-mcp's, and
loading then fails with `INVALID-FASL-VERSION`.
