// Only the top-level document reports metadata. No native commands are exposed.
(() => {
    if (window !== top || location.origin !== 'http://localhost:41337') return;
    // Only acknowledge the exact document opened by the Lab tab manager.
    // Other popup failures (including requests awaiting a Future) need the retry UI.
    window.labTabOpened = url => {
        const alert = document.querySelector('jmv-headeralert');
        if (!alert || alert._url !== url || alert._future || typeof alert.hide !== 'function') return;
        clearTimeout(alert._timeoutId);
        alert.hide();
    };
    function start() {
        const root = document.documentElement;
        let model;
        function publish() {
            const style = root.dataset.uiStyle;
            const tone = style === 'classic' ? 'classic' : root.dataset.uiTone || 'paper';
            const name = document.querySelector('.header-file-name')?.textContent?.trim() || '';
            const title = 'lab/' + tone + '/' + Number(!!model?.get('edited')) + '/' + name;
            if (document.title !== title) document.title = title;
        }
        new MutationObserver(publish).observe(root, {
            attributes: true, attributeFilter: ['data-ui-style', 'data-ui-tone']
        });
        function connect() {
            const next = document.getElementById('spreadsheet')?.model;
            if (!next) return;
            model = next;
            model.on('change:edited', publish);
            const header = document.querySelector('.header-file-name');
            if (header) new MutationObserver(publish).observe(header, {
                childList: true, characterData: true, subtree: true
            });
            publish();
            watcher.disconnect();
        }
        const watcher = new MutationObserver(connect);
        watcher.observe(document.body, { childList: true, subtree: true });
        connect();
    }
    if (document.readyState === 'loading') addEventListener('DOMContentLoaded', start, {once:true});
    else start();
})();
