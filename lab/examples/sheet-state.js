// Only the top-level document interacts with Lab. No native commands are exposed.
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
    function rememberSplit(panel) {
        const data = panel?.getSection?.(0);
        const results = panel?.getSection?.(-1);
        if (!data || !results || data === results) return;

        // main.ts switches to one pane below 850px and back above 880px.
        // SplitPanel saves widths after shrinking, when results may already
        // be at their minimum. Keep the last two-pane layout in this tab.
        let split;
        const observer = new ResizeObserver(() => {
            if (innerWidth < 850 || panel.mode !== 'mixed' ||
                !data.adjustable || !results.adjustable) return;
            const columns = getComputedStyle(panel).gridTemplateColumns.split(' ');
            const left = parseFloat(columns[0]);
            const right = parseFloat(columns.at(-1));
            if (left >= 200 && right >= 200)
                split = { left, gap: panel.clientWidth - left - right };
        });
        observer.observe(data);
        observer.observe(results);

        let compact = false;
        panel.addEventListener('mode-changed', () => {
            if (panel.mode !== 'mixed') {
                compact = innerWidth < 850;
                return;
            }
            if (!compact || !split) return;
            compact = false;
            // setMode reads lastWidth after dispatching mode-changed.
            const available = panel.clientWidth - split.gap;
            if (available < 400) return;
            data.lastWidth = Math.min(split.left, available - 200);
            results.lastWidth = available - data.lastWidth;
        });
    }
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
            if (navigator.userAgent.includes('Windows'))
                rememberSplit(document.getElementById('main-view'));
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
