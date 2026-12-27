// worker.js: the service worker of the pages that go on without the server
// (clog-local.lisp).  The server writes VERSION, SCOPE, PAGES, DATA and FILES
// before it: the version's name, the start of the addresses it serves, the
// routes with local pages, the data their functions read, and the files they
// need.
//
// It keeps them when it is installed, and answers a request for one from the
// server when there is one and from what it kept when there is not.  A page
// of a route is kept as the route's one boot page, whatever the rest of its
// path.  The data it answers with its copy at once: the page asks for a fresh
// one ({cache: 'reload'}) when the server tells it of another version.  Any
// other request it leaves to the browser.

const CACHES = 'clog-local ' + SCOPE + ' ';   // this worker's, of any version
const CACHE = CACHES + VERSION;
const PATIENCE = 3000;        // ms the server has to answer
const PATIENCE_DOWN = 300;    // and when it has just failed to
let failed = 0;               // when it last did
const FOREVER = /\/js\/(boot|local)\.[0-9a-f]+\.js$/;   // named by their contents

self.addEventListener('install', function (event) {
    event.waitUntil(caches.open(CACHE).then(function (cache) {
        return Promise.all(PAGES.concat(DATA, FILES).map(function (path) {
            return fetch(path, {cache: 'no-cache'}).then(function (response) {
                if (!response.ok) { throw new Error(path + ': HTTP ' + response.status); }
                return cache.put(path, response);
            });
        }));
    }).then(function () { return self.skipWaiting(); }));
});

self.addEventListener('activate', function (event) {
    event.waitUntil(caches.keys().then(function (names) {
        return Promise.all(names.map(function (name) {
            if (name == CACHE) { return null; }
            if (name.indexOf(CACHES) == 0) { return caches.delete(name); }
            // Before the scope was in the name: this worker's if it has its pages.
            if (/^clog-local [0-9a-f]+$/.test(name)) {
                return caches.open(name).then(function (cache) {
                    return cache.match(PAGES[0]);
                }).then(function (page) { return page ? caches.delete(name) : null; });
            }
            return null;
        }));
    }).then(function () { return self.clients.claim(); }));
});

// The server's answer to REQUEST, if it comes in time and is not a proxy's
// saying that there is no server.
function from_server(request) {
    return new Promise(function (resolve, reject) {
        var fail = function (error) { failed = Date.now(); reject(error); };
        var timer = setTimeout(function () { fail(new Error('timeout')); },
                               Date.now() - failed < 30000 ? PATIENCE_DOWN : PATIENCE);
        fetch(request).then(function (response) {
            clearTimeout(timer);
            if (response.status >= 500) { fail(new Error('HTTP ' + response.status)); }
            else { failed = 0; resolve(response); }
        }, function (error) { clearTimeout(timer); fail(error); });
    });
}

function kept(path) {
    return caches.open(CACHE).then(function (cache) { return cache.match(path); });
}

// The server's answer, kept in place of the last; that if there is none.
function fresh(event, path) {
    return from_server(event.request).then(function (response) {
        if (response.ok) {
            var copy = response.clone();
            event.waitUntil(caches.open(CACHE).then(function (cache) {
                return cache.put(path, copy);
            }));
        }
        return response;
    }).catch(function (error) {
        return kept(path).then(function (file) {
            if (file) { return file; }
            throw error;
        });
    });
}

function route_of(path) {
    return PAGES.filter(function (page) {
        return path == page || path.indexOf(page + '/') == 0;
    }).sort(function (a, b) { return b.length - a.length; })[0];
}

self.addEventListener('fetch', function (event) {
    var request = event.request, url = new URL(request.url);
    if (request.method != 'GET' || url.origin != location.origin) { return; }
    if (request.mode == 'navigate') {
        var route = route_of(url.pathname);
        if (route) {
            event.respondWith(from_server(request).catch(function (error) {
                return kept(route).then(function (page) {
                    if (page) { return page; }
                    throw error;
                });
            }));
        }
    } else if (FOREVER.test(url.pathname)) {
        event.respondWith(kept(url.pathname).then(function (file) {
            return file || fetch(request);
        }));
    } else if (DATA.indexOf(url.pathname) >= 0 && request.cache != 'reload') {
        event.respondWith(kept(url.pathname).then(function (file) {
            return file || fresh(event, url.pathname);
        }));
    } else if (DATA.indexOf(url.pathname) >= 0 || FILES.indexOf(url.pathname) >= 0) {
        event.respondWith(fresh(event, url.pathname));
    }
});
