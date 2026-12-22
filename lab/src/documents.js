(() => {
    if (window !== window.top || location.origin !== '__LAB_ORIGIN__') return;
    const open = window.open;
    // host.openWindow checks only for null after the asynchronous import.
    window.open = function (url, target, features) {
        if (target === '_blank' && typeof url === 'string') {
            const match = url.startsWith(location.origin + '/') &&
                /^\/([a-f0-9]{8}-(?:[a-f0-9]{4}-){3}[a-f0-9]{12})\/$/.exec(url.slice(location.origin.length));
            if (match) {
                location.assign('/__lab_document__/' + match[1]);
                return {};
            }
        }
        return open.apply(this, arguments);
    };
})();
