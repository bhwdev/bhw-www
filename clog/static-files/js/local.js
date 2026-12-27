// local.js: a CLOG page that goes on without the server.  Loaded, after
// boot.js, by the pages of the routes that have a local page
// (clog-local.lisp), whose functions, compiled from Lisp, follow this file.
//
// While the connection is up the server draws the page as any other, and
// tells this what the page's state is (sync).  When the connection is lost --
// the socket closed, or an event unanswered for a second and a half -- the
// page's own functions take over (enter): what the server drew is hidden, not
// removed, and UPDATE and VIEW answer the events, those the server never
// answered first.  The state is kept in localStorage, which is also how the
// pages of one browser that share it follow each other without a server.
//
// Once there is a connection again the server is sent the state it last gave
// (base), what it has become (mine) and how long ago that changed here; it
// merges them, draws, and answers with the state there now is (ack), and the
// page is the server's again (leave).

clog_local = (function () {
    'use strict';

    // What the functions are compiled to call: Lisp's, on values that are
    // numbers, strings, true, null and arrays that are never empty.
    var L = {
        list_of: function (a) { return a.length ? a : null; },
        as_value: function (f) {
            return function () { return f.apply(null, arguments) ? true : null; };
        },
        equal: function (a, b) {
            if (a === b) { return true; }
            return Array.isArray(a) && Array.isArray(b) && a.length === b.length
                && a.every(function (x, i) { return L.equal(x, b[i]); });
        },
        not: function (x) { return x === null; },
        endp: function (x) { return x === null; },
        consp: function (x) { return Array.isArray(x); },
        atom: function (x) { return !Array.isArray(x); },
        integerp: function (x) { return Number.isInteger(x); },
        stringp: function (x) { return typeof x == 'string'; },
        zerop: function (x) { return x === 0; },
        plusp: function (x) { return x > 0; },
        minusp: function (x) { return x < 0; },
        holds: function (x, l) { return L.place_of(x, l) !== null; },
        every: function (f, l) { return (l || []).every(function (x) { return f(x) !== null; }); },
        some: function (f, l) { return (l || []).some(function (x) { return f(x) !== null; }); },
        inc: function (x) { return x + 1; },
        dec: function (x) { return x - 1; },
        mod: function (a, b) { return a - b * Math.floor(a / b); },
        floor: function (a, b) { return Math.floor(b === undefined ? a : a / b); },
        max: Math.max,
        min: Math.min,
        car: function (l) { return l === null ? null : l[0]; },
        second: function (l) { return L.nth(1, l); },
        third: function (l) { return L.nth(2, l); },
        cdr: function (l) { return L.nthcdr(1, l); },
        cons: function (x, l) { return [x].concat(l || []); },
        list: function () { return L.list_of(Array.prototype.slice.call(arguments)); },
        append: function () {
            var out = [];
            for (var i = 0; i < arguments.length; i++) {
                if (arguments[i] !== null) { out = out.concat(arguments[i]); }
            }
            return L.list_of(out);
        },
        reverse: function (l) { return l === null ? null : l.slice().reverse(); },
        nth: function (n, l) { return l !== null && n >= 0 && n < l.length ? l[n] : null; },
        nthcdr: function (n, l) { return l === null ? null : L.list_of(l.slice(n)); },
        // Strings are measured and cut in characters, as Lisp's are, not in
        // the halves UTF-16 makes of some.
        length: function (x) {
            return x === null ? 0 : typeof x == 'string' ? Array.from(x).length : x.length;
        },
        subseq: function (x, a, b) {
            var end = b === undefined || b === null ? undefined : b;
            if (x === null) { return null; }
            return typeof x == 'string' ? Array.from(x).slice(a, end).join('')
                : L.list_of(x.slice(a, end));
        },
        getf: function (l, k, other) {
            for (var i = 0; l !== null && i < l.length; i += 2) {
                if (l[i] === k) { return i + 1 < l.length ? l[i + 1] : null; }
            }
            return other === undefined ? null : other;
        },
        mapcar: function (f, l, m) {
            if (m === undefined) {
                return l === null ? null : l.map(function (x) { return f(x); });
            }
            return L.list_of((l || []).slice(0, (m || []).length)
                             .map(function (x, i) { return f(x, m[i]); }));
        },
        mapcan: function (f, l) { return L.append.apply(null, (l || []).map(function (x) { return f(x); })); },
        keep: function (f, l) {
            return L.list_of((l || []).filter(function (x) { return f(x) !== null; }));
        },
        remove_if: function (f, l) {
            return L.list_of((l || []).filter(function (x) { return f(x) === null; }));
        },
        find_if: function (f, l) { return L.nth(L.position_if(f, l) ?? Infinity, l); },
        position_if: function (f, l) {
            var i = (l || []).findIndex(function (x) { return f(x) !== null; });
            return i < 0 ? null : i;
        },
        downcase: function (s) { return s.toLowerCase(); },
        upcase: function (s) { return s.toUpperCase(); },
        search: function (a, s) {
            var i = s.indexOf(a);
            return i < 0 ? null : Array.from(s.slice(0, i)).length;
        },
        put: function (l, k, v) {
            var out = (l || []).slice();
            for (var i = 0; i < out.length; i += 2) {
                if (out[i] === k) { out[i + 1] = v; return out; }
            }
            out.push(k, v);
            return out;
        },
        cat_all: function (l) {
            return (l || []).map(function (x) { return x === null ? '' : String(x); }).join('');
        },
        cat: function () { return L.cat_all(Array.prototype.slice.call(arguments)); },
        pad: function (n) { return String(n).padStart(2, '0'); },
        fields: function (s, separators) {
            var out = [''];
            Array.from(s).forEach(function (c) {
                if (separators.indexOf(c) >= 0) { out.push(''); } else { out[out.length - 1] += c; }
            });
            return out;
        },
        trim: function (s) { return s.replace(/^[ \t\n\r]+|[ \t\n\r]+$/g, ''); },
        whole_number: function (s) { return /^[0-9]{1,9}$/.test(s) ? parseInt(s, 10) : null; },
        place_of: function (x, l) {
            var i = (l || []).findIndex(function (y) { return L.equal(x, y); });
            return i < 0 ? null : i;
        },
        assoc: function (x, l) { return L.find_if(function (e) { return L.equal(x, e[0]) ? true : null; }, l); },
        enumerate: function (l) {
            return l === null ? null : l.map(function (x, i) { return [i, x]; });
        },
        escape_text: function (s) {
            return (s || '').replace(/[&<>"']/g, function (c) {
                return {'&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;'}[c];
            });
        }
    };

    var PATIENCE = 1500;     // how long an event may go unanswered, in ms
    var PREFIX = 'clog-local:';

    var page = null;         // the route's local page, or null
    var key = null;          // what its state is kept under
    var record = null;       // {base, mine, rev, dirty, time}
    var here = null;         // this page's own part of the state
    var data = null;         // what the page's functions are given to read
    var wanted = null;       // the version of it the server has
    var fetching = false;
    var settled = false;     // true once the server has answered push
    var active = false;      // true while the page is drawn here
    var opened = false;      // true once a socket has opened
    var drawn = {};          // what each part drawn holds
    var left = null;         // the element of the server's that had the focus
    var pending = [];        // [number, time, event] of each unanswered
    var events = 0;          // how many events there have been
    var pings = [];          // for each ping out, the events before it
    var synced = null;       // when the state here was last the server's
    var worker = null, scope = null;

    // The state.

    function load() {
        if (key !== null) {
            try {
                var text = localStorage.getItem(PREFIX + key);
                if (text) { record = JSON.parse(text); }
            } catch (e) { console.error(e); }
        }
        return record;
    }

    function save(r) {
        r.time = Date.now();
        r.scope = scope;
        record = r;
        if (key === null) { return; }
        try {
            localStorage.setItem(PREFIX + key, JSON.stringify(r));
        } catch (e) { console.error(e); }
    }

    function revision() {
        return Date.now().toString(36) + Math.random().toString(36).slice(2, 8);
    }

    // The key whose state was saved last by a page of this scope (a record
    // without one is older than scopes): what this browser was doing.
    function recent() {
        var best = null, time = 0;
        try {
            for (var i = 0; i < localStorage.length; i++) {
                var name = localStorage.key(i);
                if (name.indexOf(PREFIX) == 0) {
                    var r = JSON.parse(localStorage.getItem(name));
                    if (r && r.time > time && (!r.scope || r.scope == scope)) { time = r.time; best = name.slice(PREFIX.length); }
                }
            }
        } catch (e) { console.error(e); }
        return best;
    }

    function environment() {
        return [':path', location.pathname,
                ':now', Math.floor(Date.now() / 1000) + 2208988800,  // Lisp's universal time
                ':offset', new Date().getTimezoneOffset(),
                ':random', Math.floor(Math.random() * 0x7fffffff),
                ':recent', recent()];
    }

    // The data.

    // From the worker's copy, if it has one, unless FRESH.
    function fetch_data(fresh) {
        if (!page.data || fetching) { return Promise.resolve(); }
        fetching = true;
        return fetch(page.data, fresh ? {cache: 'reload'} : {}).then(function (r) {
            if (!r.ok) { throw new Error('HTTP ' + r.status); }
            return r.json();
        }).then(function (d) {
            fetching = false;
            data = d;
            draw();
            ready();
            if (!fresh && wanted !== null && L.getf(data, ':version') !== wanted) {
                fetch_data(true);
            }
        }).catch(function (e) {
            fetching = false;
            console.warn('The page\'s data did not come: ' + e);
            if (data === null) { setTimeout(fetch_data, 5000, fresh); }
        });
    }

    // The page says so (the class clog-local-ready) once it would open
    // without a connection.
    function ready() {
        if (!navigator.serviceWorker || (page.data && data === null)) { return; }
        navigator.serviceWorker.ready.then(function () {
            document.documentElement.classList.add('clog-local-ready');
        });
    }

    // Drawing.

    function root() {
        var el = document.getElementById('clog-local');
        if (!el) {
            el = document.createElement('div');
            el.id = 'clog-local';
            el.innerHTML = page.shell || '';
            document.body.appendChild(el);
            drawn = {};
        }
        return el;
    }

    function follow(el) {
        var x = page.follow && el && el.querySelector(page.follow);
        if (x) { x.scrollIntoView({block: 'nearest'}); }
    }

    // What the page says of its connection, whoever draws the rest of it.

    var SYNCED = 'clog-synced:';

    function agree() {
        if (!page || !page.status || active || !settled) { return; }
        synced = Date.now();
        if (key !== null) {
            try { localStorage.setItem(SYNCED + key, String(synced)); } catch (e) {}
        }
    }

    function draw_status() {
        if (!page.status) { return; }
        var text;
        try {
            text = page.status(active ? null : true, synced === null ? null
                               : Math.max(0, Math.floor((Date.now() - synced) / 1000))) || '';
        } catch (e) { console.error(e); return; }
        document.querySelectorAll('[data-clog-status]').forEach(function (el) {
            if (el.textContent !== text) { el.textContent = text; }
        });
    }

    function draw() {
        if (!active) { return; }
        var el = root(), changed = false;
        try {
            (page.view(record.mine, here, data, environment()) || []).forEach(function (part) {
                var name = part[0] + ' ' + part[1], text = part[2] === null ? '' : part[2];
                if (drawn[name] === text) { return; }
                var target = document.getElementById(part[0]);
                if (!target) { return; }
                drawn[name] = text;
                changed = true;
                if (part[1] == ':html') {
                    target.innerHTML = text;
                } else if (part[1] == ':value') {
                    if (target.value !== text) { target.value = text; }
                } else {
                    target.setAttribute(part[1].slice(1), text);
                }
            });
        } catch (e) { console.error(e); }
        if (changed) { follow(el); }
    }

    // Do what EVENT asks.  True when the page took it.
    function update(event) {
        var out;
        try {
            out = page.update(event, record.mine, here, data, environment());
        } catch (e) {
            console.error(e);
            return false;
        }
        here = L.second(out);
        if (!L.equal(L.car(out), record.mine)) {
            save({base: record.base, mine: L.car(out), rev: revision(), dirty: true});
        }
        draw();
        if (L.nth(3, out)) {
            var el = document.getElementById(L.nth(3, out));
            if (el) { el.focus(); }
        }
        if (L.nth(4, out)) { location.href = L.nth(4, out); }
        return L.third(out) !== null;
    }

    // Taking over, and giving back.

    function enter() {
        if (active || !page) { return; }
        load();
        var first = page.start(environment());
        if (!record) { record = {base: null, mine: L.car(first), rev: revision(), dirty: false}; }
        if (here === null) { here = L.second(first); }
        active = true;
        left = document.activeElement;
        clog_outbox = clog_outbox.filter(function (m) { return m.slice(0, 2) != 'E:'; });
        document.documentElement.classList.add('clog-local');
        if (!document.title && page.title) { document.title = page.title; }
        var missed = pending;
        pending = [];
        draw();
        missed.forEach(function (p) { update(p[2]); });
        // Another page of this browser lost the server; this one has it.
        if (ws && ws.readyState == 1) { push(); }
    }

    function leave() {
        settled = true;
        if (!document.documentElement.classList.contains('clog-local')) { return; }
        var field = document.activeElement && document.activeElement.dataset.name;
        active = false;
        document.documentElement.classList.remove('clog-local');
        try { sessionStorage.removeItem('clog-local'); } catch (e) {}
        // What was drawn while hidden could take neither the focus nor
        // a place in view.  A field being typed in goes on in the server's
        // field of the same name; one that was, before, in that.
        var el = (field && document.querySelector('body>:not(#clog-local) [data-name="'
                                                  + CSS.escape(field) + '"]'))
            || (left && left !== document.body && left.isConnected && left)
            || document.querySelector('[autofocus]');
        if (el) { el.focus(); }
        Array.from(document.body.children).forEach(function (x) {
            if (x.id != 'clog-local') { follow(x); }
        });
    }

    function push() {
        load();
        if (!record || !record.mine) {
            record = record || {base: null, mine: null, rev: revision(), dirty: false};
        }
        clog_send('L:' + JSON.stringify([
            record.rev, record.base, record.mine,
            record.dirty ? Math.floor((Date.now() - record.time) / 1000) : null, here]));
    }

    // Events, for the page's own functions: when it is drawn here they
    // answer them, when not they are kept until the server has.

    function field_of(e) {
        return e.target.closest && e.target.closest('input,select,textarea');
    }

    function on_key(e) {
        if (e.ctrlKey || e.altKey || e.metaKey) { return; }
        var field = field_of(e);
        if (active) {
            var event = [':key', e.key, e.shiftKey ? true : null,
                         field ? field.dataset.name || '' : null];
            if (update(event)) { e.preventDefault(); }
            e.stopPropagation();
        } else if (!field) {
            await_answer([':key', e.key, e.shiftKey ? true : null, null]);
        }
    }

    function on_click(e) {
        var el = e.target.closest && e.target.closest('[data-do]');
        if (!el) { return; }
        var event = [':click', el.dataset.do, el.dataset.arg === undefined ? null : el.dataset.arg];
        if (active) {
            // A button that kept the focus would take the space bar.
            if (document.activeElement && !field_of(e)) { document.activeElement.blur(); }
            update(event);
        } else {
            await_answer(event);
        }
    }

    function on_input(e) {
        var field = field_of(e);
        if (active && field && field.dataset.name) {
            update([':input', field.dataset.name, field.value]);
        }
    }

    function await_answer(event) {
        pending.push([++events, Date.now(), event]);
        if (!ws || ws.readyState != 1) {
            // Once the page's own handlers have run, which send it too.
            if (opened) { setTimeout(enter, 0); }
        } else {
            setTimeout(clog_ping, 0);
        }
    }

    // What the server sends (CLOG:LOCAL-STATE and the answer to push).

    function sync(shared, mine_here, version) {
        load();
        if (!record || !record.dirty) {
            save({base: shared, mine: shared, rev: record ? record.rev : revision(), dirty: false});
        }
        if (mine_here !== null) { here = mine_here; }
        if (version !== null && version !== wanted) {
            wanted = version;
            if (data !== null && L.getf(data, ':version') !== version) { fetch_data(true); }
        }
        draw();
    }

    function ack(rev, shared) {
        if (rev === null) { leave(); agree(); return; }     // the page has no state
        load();
        if (record && record.rev !== rev) { push(); return; }
        save({base: shared, mine: shared, rev: rev, dirty: false});
        leave();
        agree();
    }

    // What boot.js tells.

    function pages(worker_path, worker_scope, all) {
        worker = worker_path;
        scope = worker_scope;
        var path = location.pathname;
        all.forEach(function (p) {
            if ((path == p.path || path.indexOf(p.path + '/') == 0)
                && (!page || p.path.length > page.path.length)) {
                page = p;
            }
        });
    }

    function begin() {
        if (!page) { return; }
        key = page.key ? page.key(location.pathname) : null;
        if (key !== null) {
            try { synced = Number(localStorage.getItem(SYNCED + key)) || null; } catch (e) {}
        }
        var style = document.createElement('style');
        style.textContent = 'html.clog-local body>:not(#clog-local){display:none!important}'
            + 'html:not(.clog-local) #clog-local{display:none!important}';
        document.head.appendChild(style);
        (page.styles || []).forEach(function (href) {
            var link = document.createElement('link');
            link.rel = 'stylesheet';
            link.href = href;
            document.head.appendChild(link);
        });
        document.addEventListener('keydown', on_key, true);
        document.addEventListener('click', on_click, true);
        document.addEventListener('input', on_input, true);
        window.addEventListener('offline', enter);
        window.addEventListener('storage', function (e) {
            if (key === null || e.key !== PREFIX + key || !e.newValue) { return; }
            load();
            if (record.dirty) { enter(); }
            draw();
        });
        // A page that reads no data has none kept either: it opens without the
        // server once one that does has been opened with it.
        if (navigator.serviceWorker && page.data) {
            navigator.serviceWorker.register(worker, {scope: scope})
                .catch(function (e) { console.warn('No service worker: ' + e); });
            if (navigator.storage && navigator.storage.persist) { navigator.storage.persist(); }
        }
        setInterval(function () {
            draw_status();
            if (active) {
                draw();              // the time goes on
            } else if (pending.length && Date.now() - pending[0][1] > PATIENCE) {
                clog_abandon();
                enter();
            }
        }, 250);
        load();
        var again = null;
        try { again = sessionStorage.getItem('clog-local'); } catch (e) {}
        var got = fetch_data();
        if (again || (record && record.dirty) || !navigator.onLine) {
            // Nothing is shown, neither what the server draws before it has
            // the state, until this draws: at once, if the data comes soon.
            document.documentElement.classList.add('clog-local');
            var timer = setTimeout(function () { if (!settled) { enter(); } }, 1000);
            got.then(function () { clearTimeout(timer); if (!settled) { enter(); } });
        } else {
            setTimeout(function () { if (!opened) { enter(); } }, 2000);
        }
    }

    return {
        L: L,
        pages: pages,
        begin: begin,
        sync: sync,
        ack: ack,
        active: function () { return active; },
        opened: function () {
            opened = true;
            pings = [];
            if (page) { push(); }
        },
        closed: function () {
            pings = [];
            if (page) {
                // A moment for the socket to come back, unless someone waits.
                setTimeout(function () { if (!ws || ws.readyState != 1) { enter(); } },
                           pending.length ? 0 : 1000);
            }
        },
        reloading: function () {
            if (active) { try { sessionStorage.setItem('clog-local', '1'); } catch (e) {} }
        },
        pinged: function () { pings.push(events); },
        answered: function () {
            var n = pings.shift();
            pending = pending.filter(function (p) { return p[0] > n; });
            agree();
        }
    };
})();
