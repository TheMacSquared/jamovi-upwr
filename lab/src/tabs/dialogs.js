// File dialogs of the operating system for the client. The client gets paths,
// so opened files reach the list of recent documents. The page only asks for
// a dialog: Lab shows it, and the user chooses.
(() => {
    if (window !== top || location.origin !== '__LAB_ORIGIN__') return;
    const waiting = new Map();
    let last = 0;
    function ask(type, options = {}) {
        const id = ++last;
        const query = new URLSearchParams({
            id, type,
            title: options.title || '',
            path: options.defaultPath || '',
            filters: JSON.stringify((options.filters || []).map(
                f => [f.description || f.name || '', f.extensions])),
        });
        return new Promise(resolve => {
            waiting.set(id, resolve);
            window.open(location.origin + '/lab-dialog?' + query, '_blank');
        });
    }
    window.labDialogClosed = (id, paths) => {
        waiting.get(id)?.(paths.map(p => p.replace(/\\/g, '/')));
        waiting.delete(id);
    };
    window.losLab = {
        async showOpenDialog(options) {
            const paths = await ask(options?.multiple ? 'openMany' : 'open', options);
            return paths.length ? { cancelled: false, paths } : { cancelled: true };
        },
        async showSaveDialogExternal(options) {
            const [file] = await ask('save', options);
            return file ? { cancelled: false, file } : { cancelled: true };
        },
    };
})();
