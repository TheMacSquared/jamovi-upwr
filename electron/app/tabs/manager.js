'use strict';

const path = require('path');

const { reorder, closeTargets, shortcut } = require('./logic');
const { ClosePlan } = require('./closeplan');
const { strings, fill } = require('./strings');

// Document tabs. Each document lives in a WebContentsView of its own, and that
// same view is shown, hidden and moved between windows: the page is never
// reloaded, so its connection, unsaved changes, undo history, selection and
// layout carry on. This class is the only register of which window a document
// is in; anything that needs the window of a page asks windowOf().

const BAR_HEIGHT = process.platform === 'darwin' ? 28 : 32;
const MIN_WIDTH = 800;
const MIN_HEIGHT = 600 + BAR_HEIGHT;
const DEFAULT_SIZE = { width: 1280, height: 800 };
const REPLY_TIMEOUT = 5000;
const EDITING_TIMEOUT = 2000;
const TONES = [ 'classic', 'paper', 'dim', 'steinhaus', 'academia' ];

// where the views of inactive tabs wait. A hidden view keeps its draggable
// regions, which would otherwise catch clicks meant for the active document
const PARKED = -20000;

const delay = (ms) => new Promise((resolve) => setTimeout(resolve, ms));

class TabManager {

    // options:
    //   electron   the electron module
    //   preload    path of the documents' preload script
    //   icon       window icon
    //   blankUrl   returns the url of a new, blank document
    //   onSheet    called with the webContents of each new document
    constructor(options) {
        this.electron = options.electron;
        this.preload = options.preload;
        this.icon = options.icon;
        this.blankUrl = options.blankUrl;
        this.onSheet = options.onSheet || (() => {});
        this.groups = [];  // most recently focused first
        this.plan = null;
        this.language = 'pl';
        this._serial = 0;
        this._requests = new Map();
        this._cursor = () => this.electron.screen.getCursorScreenPoint();

        const { ipcMain } = this.electron;
        ipcMain.on('tab-bar', (event, message) => this._onBar(event.sender, message));
        ipcMain.on('document-reply', (event, reply) => this._onReply(event.sender, reply));
    }

    // --- register -----------------------------------------------------------

    find(webContents) {
        for (const group of this.groups) {
            const tab = group.tabs.find((tab) => tab.view.webContents === webContents);
            if (tab)
                return { group, tab };
        }
        return null;
    }

    windowOf(webContents) {
        const found = this.find(webContents);
        return found ? found.group.win : null;
    }

    _locate(id) {
        for (const group of this.groups) {
            const tab = group.tabs.find((tab) => tab.id === id);
            if (tab)
                return { group, tab };
        }
        return null;
    }

    _title(tab) {
        return tab.title || this._strings().untitled;
    }

    _strings() {
        return strings(this.language);
    }

    // --- windows ------------------------------------------------------------

    _createGroup(bounds) {
        const { BaseWindow, WebContentsView } = this.electron;

        const win = new BaseWindow({
            ...DEFAULT_SIZE,
            ...bounds,
            minWidth: MIN_WIDTH,
            minHeight: MIN_HEIGHT,
            title: 'LOS-stat',
            icon: this.icon,
            backgroundColor: '#eae6e4',
            frame: process.platform !== 'win32',
            ...(process.platform === 'darwin' ? {
                titleBarStyle: 'hidden',
                trafficLightPosition: { x: 12, y: 7 },
            } : {}),
        });

        const bar = new WebContentsView({
            webPreferences: {
                contextIsolation: true,
                sandbox: true,
                preload: path.join(__dirname, 'barpreload.js'),
                focusOnNavigation: false,  // the keyboard belongs to the document
            },
        });
        const group = { id: ++this._serial, win, bar, tabs: [], active: null, closing: false };
        this.groups.unshift(group);

        win.contentView.addChildView(bar);
        bar.webContents.on('will-navigate', (event) => event.preventDefault());
        bar.webContents.setWindowOpenHandler(() => ({ action: 'deny' }));
        this._watchShortcuts(bar.webContents);
        bar.webContents.loadFile(path.join(__dirname, 'bar.html'));

        win.on('resize', () => this._layout(group));
        for (const event of [ 'maximize', 'unmaximize', 'restore', 'enter-full-screen', 'leave-full-screen' ]) {
            win.on(event, () => {
                this._layout(group);
                this._draw(group);
            });
        }
        win.on('focus', () => {
            this.groups = [ group, ...this.groups.filter((other) => other !== group) ];
            const tab = this._activeTab(group);
            if (tab)
                tab.view.webContents.focus();
        });
        win.on('close', (event) => {
            if (group.closing)
                return;
            event.preventDefault();
            this.requestClose({ type: 'window', id: group.id });
        });

        this._layout(group);
        return group;
    }

    _destroyGroup(group) {
        group.closing = true;
        this.groups = this.groups.filter((other) => other !== group);
        // the views of a window aren't destroyed along with it
        group.bar.webContents.close();
        group.win.destroy();
    }

    _activeTab(group) {
        return group.tabs.find((tab) => tab.id === group.active);
    }

    _layout(group) {
        const { win } = group;
        if (win.isDestroyed() || win.isMinimized())
            return;
        const [ width, height ] = win.getContentSize();
        // windows reports an iconic size around minimise and restore. passed on
        // to the document, it would move the splitter for good
        if (width < MIN_WIDTH / 2 || height < MIN_HEIGHT / 2)
            return;
        group.bar.setBounds({ x: 0, y: 0, width, height: BAR_HEIGHT });
        const tab = this._activeTab(group);
        if (tab)
            tab.view.setBounds({ x: 0, y: BAR_HEIGHT, width, height: height - BAR_HEIGHT });
    }

    _draw(group) {
        const { win, bar } = group;
        if (win.isDestroyed())
            return;

        const active = this._activeTab(group);
        const texts = this._strings();
        bar.webContents.send('tab-bar-render', {
            active: group.active,
            tabs: group.tabs.map((tab) => ({ id: tab.id, title: this._title(tab), edited: tab.edited })),
            tone: active ? active.tone : 'paper',
            os: process.platform,
            language: texts === strings('pl') ? 'pl' : 'en',
            fullscreen: win.isFullScreen(),
            maximized: win.isMaximized(),
            strings: texts,
        });
        if (active)
            win.setTitle(active.title ? `LOS-stat - ${ active.title }` : 'LOS-stat');
        if (process.platform === 'darwin')
            win.setDocumentEdited(group.tabs.some((tab) => tab.edited));
    }

    _select(group, id, { focus = true } = {}) {
        const tab = group.tabs.find((tab) => tab.id === id);
        if ( ! tab)
            return;
        group.active = id;
        this._layout(group);
        tab.view.setVisible(true);
        for (const other of group.tabs) {
            if (other !== tab)
                this._park(other);
        }
        this._draw(group);
        if (focus) {
            if (group.win.isMinimized())
                group.win.restore();
            group.win.focus();
            tab.view.webContents.focus();
        }
    }

    // out of sight, at its current size so that its layout doesn't change
    _park(tab) {
        const { width, height } = tab.view.getBounds();
        tab.view.setVisible(false);
        tab.view.setBounds({ x: PARKED, y: 0, width, height });
    }

    // after a tab has left the group
    _afterRemoval(group, index) {
        if (group.tabs.length === 0)
            this._destroyGroup(group);
        else if (this._activeTab(group))
            this._draw(group);
        else
            this._select(group, group.tabs[Math.min(index, group.tabs.length - 1)].id, { focus: false });
    }

    // --- opening ------------------------------------------------------------

    // Opens a url in a new tab, of the given group or of a new window. Resolves
    // when the page has loaded; if it can't be, the tab is taken away again
    async open(url, { group, bounds } = {}) {
        this.cancelClose();

        const previous = group ? group.active : null;
        const target = group || this._createGroup(bounds);
        const { WebContentsView } = this.electron;
        const view = new WebContentsView({
            webPreferences: {
                contextIsolation: true,
                preload: this.preload,
            },
        });
        const tab = { id: ++this._serial, view, title: '', tone: this._tone(target), edited: false };

        this._watchShortcuts(view.webContents);
        this.onSheet(view.webContents);

        target.tabs.push(tab);
        target.win.contentView.addChildView(view);
        this._select(target, tab.id);

        try {
            await this._load(tab, url);
        }
        catch (e) {
            const found = this._locate(tab.id);
            // the only document of a window stays, so there's something to see
            if (found && previous !== null && found.group.tabs.length > 1) {
                this._removeTab(tab.id);
                if (found.group.tabs.some((other) => other.id === previous))
                    this._select(found.group, previous);
            }
            throw e;
        }
        return tab.id;
    }

    // Opens a url in the window used last
    openInCurrent(url) {
        return this.open(url, { group: this.groups[0] });
    }

    // Replaces a blank document in its own tab
    async navigate(webContents, url) {
        const found = this.find(webContents);
        if ( ! found)
            return;
        found.tab.title = '';
        found.tab.edited = false;
        await this._load(found.tab, url);
    }

    async _load(tab, url) {
        try {
            await tab.view.webContents.loadURL(url);
        }
        catch (e) {
            if (e.code !== 'ERR_ABORTED')  // the page moved on by itself
                throw e;
        }
    }

    _tone(group) {
        const active = this._activeTab(group);
        return active ? active.tone : 'paper';
    }

    // --- state reported by the documents --------------------------------------

    setState(webContents, { title, tone, edited }) {
        const found = this.find(webContents);
        if ( ! found)
            return;
        const { group, tab } = found;
        tab.title = String(title || '').trim();
        tab.tone = TONES.includes(tone) ? tone : 'paper';
        tab.edited = edited === true;
        this._draw(group);
    }

    setLanguage(code) {
        this.language = code;
        this.groups.forEach((group) => this._draw(group));
    }

    // --- the bar ------------------------------------------------------------

    _onBar(sender, { command, id }) {
        const group = this.groups.find((group) => group.bar.webContents === sender);
        if ( ! group)
            return;
        const { win } = group;

        switch (command) {
        case 'ready':
            this._draw(group);
            return;
        case 'minimize':
            win.minimize();
            return;
        case 'maximize':
            if (win.isMaximized())
                win.unmaximize();
            else
                win.maximize();
            return;
        }

        if (this.plan)  // questions about closing come first
            return;

        switch (command) {
        case 'close-window':
            this.requestClose({ type: 'window', id: group.id });
            break;
        case 'new':
            this.open(this.blankUrl(), { group }).catch((e) => console.log(e));
            break;
        case 'select':
            this._select(group, id);
            break;
        case 'close':
            this.requestClose({ type: 'tab', id });
            break;
        case 'drop':
            this._drop(group, id, this._cursor()).catch((e) => console.log(e));
            break;
        }
    }

    async _drop(group, id, point) {
        const target = this._barAt(point, group);

        if (target === null) {
            if (group.tabs.length > 1)
                this.detach(id, point);
            return;
        }

        const x = Math.round(point.x - target.win.getContentBounds().x);
        const slot = await Promise.race([
            target.bar.webContents.executeJavaScript(`insertion(${ x })`),
            delay(2000).then(() => target.tabs.length),
        ]);
        this.move(id, target, slot);
    }

    // the group whose bar is at a point of the screen
    _barAt(point, first) {
        for (const group of [ first, ...this.groups.filter((other) => other !== first) ]) {
            const { win } = group;
            if (win.isDestroyed() || win.isMinimized() || ! win.isVisible())
                continue;
            const { x, y, width } = win.getContentBounds();
            if (point.x >= x && point.x < x + width && point.y >= y && point.y < y + BAR_HEIGHT)
                return group;
        }
        return null;
    }

    // Moves a tab to a window of its own, of the same size
    detach(id, point) {
        const { group } = this._locate(id);
        const { width, height } = group.win.getNormalBounds();
        const { workArea } = this.electron.screen.getDisplayNearestPoint(point);
        const bounds = {
            width,
            height,
            x: Math.max(workArea.x, Math.round(point.x) - 100),
            y: Math.max(workArea.y, Math.round(point.y) - Math.round(BAR_HEIGHT / 2)),
        };
        const target = this._createGroup(bounds);
        this._matchSize(target.win, group.win, bounds);
        this.move(id, target, 0);
        return target;
    }

    // At a scale such as 150%, windows rounds a new window up by a few units.
    // The next one torn off from it would be larger again, and so on, so the
    // difference is measured and taken off
    _matchSize(win, source, { width, height }) {
        const plain = ! source.isMaximized() && ! source.isFullScreen() && ! source.isMinimized();
        const size = (win) => {
            const { width, height } = win.getNormalBounds();
            return plain ? win.getContentSize() : [ width, height ];
        };
        const wanted = size(source);
        for (let i = 0; i < 3; i++) {
            const actual = size(win);
            const dx = wanted[0] - actual[0];
            const dy = wanted[1] - actual[1];
            // anything larger isn't rounding: the system limits the window
            if ((dx === 0 && dy === 0) || Math.max(Math.abs(dx), Math.abs(dy)) > 10)
                return;
            width += dx;
            height += dy;
            win.setSize(width, height);
        }
    }

    // Moves a tab to a slot of the same or another window. The view itself
    // changes hands; if that fails, it goes back to where it was
    move(id, target, slot) {
        const { group: source, tab } = this._locate(id);
        const index = source.tabs.indexOf(tab);

        if (source === target) {
            source.tabs = reorder(source.tabs, index, slot);
            this._select(source, id);
            return;
        }

        try {
            target.win.contentView.addChildView(tab.view);
            if ( ! target.win.contentView.children.includes(tab.view))
                throw new Error('The document was not moved');
        }
        catch (e) {
            source.win.contentView.addChildView(tab.view);
            if (target.tabs.length === 0)
                this._destroyGroup(target);
            this._select(source, source.active);
            throw e;
        }

        source.tabs.splice(index, 1);
        target.tabs.splice(slot, 0, tab);
        this._select(target, id);
        this._afterRemoval(source, index);
    }

    // --- keyboard and menu ----------------------------------------------------

    _watchShortcuts(webContents) {
        webContents.on('before-input-event', (event, input) => {
            const command = shortcut(input);
            if (command === null)
                return;
            event.preventDefault();
            const group = this.groups.find((group) => group.bar.webContents === webContents)
                || (this.find(webContents) || {}).group;
            if (group && ! this.plan)
                this._cycle(group, command === 'next' ? 1 : -1);
        });
    }

    _cycle(group, step) {
        const index = group.tabs.findIndex((tab) => tab.id === group.active);
        const count = group.tabs.length;
        this._select(group, group.tabs[(index + step + count) % count].id);
    }

    closeCurrentTab() {
        const group = this._focusedGroup();
        if (group && group.active !== null)
            this.requestClose({ type: 'tab', id: group.active });
    }

    closeCurrentWindow() {
        const group = this._focusedGroup();
        if (group)
            this.requestClose({ type: 'window', id: group.id });
    }

    _focusedGroup() {
        const focused = this.electron.BaseWindow.getFocusedWindow();
        return this.groups.find((group) => group.win === focused) || null;
    }

    // --- closing --------------------------------------------------------------

    closeDocument(webContents) {
        const found = this.find(webContents);
        if (found)
            return this.requestClose({ type: 'tab', id: found.tab.id });
    }

    // whether the application may quit now. If not, the user is asked, and
    // closing the last window quits it
    canQuit() {
        if (this.groups.length === 0)
            return true;
        this.requestClose({ type: 'quit' });
        return false;
    }

    // scope: { type: 'tab' | 'window' | 'quit', id }
    async requestClose(scope) {
        if (this.plan)
            return false;
        const targets = closeTargets(this.groups, scope);
        const plan = new ClosePlan(scope, targets, this._documents());
        this.plan = plan;
        const approved = await plan.run();
        if (this.plan === plan)
            this.plan = null;
        if (approved)
            this._close(scope);
        return approved;
    }

    cancelClose() {
        if (this.plan) {
            this.plan.cancel();
            this.plan = null;
        }
    }

    _close(scope) {
        if (scope.type === 'tab') {
            this._removeTab(scope.id);
            return;
        }
        for (const group of [ ...this.groups ]) {
            if (scope.type === 'window' && group.id !== scope.id)
                continue;
            for (const tab of group.tabs)
                tab.view.webContents.close();
            group.tabs = [];
            this._destroyGroup(group);
        }
    }

    _removeTab(id) {
        const found = this._locate(id);
        if ( ! found)
            return;
        const { group, tab } = found;
        const index = group.tabs.indexOf(tab);
        const wasActive = group.active === id;
        group.tabs.splice(index, 1);
        if (wasActive)
            group.active = null;
        if (group.tabs.length > 0)
            this._afterRemoval(group, index);  // the next tab shows first
        group.win.contentView.removeChildView(tab.view);
        tab.view.webContents.close();
        if (group.tabs.length === 0)
            this._destroyGroup(group);
    }

    // Sends a request to a document. Resolves undefined when there's no answer
    _request(tab, type, args, timeout) {
        const { webContents } = tab.view;
        if ( ! webContents || webContents.isDestroyed() || webContents.isCrashed())
            return Promise.resolve(undefined);
        const requestId = ++this._serial;
        return new Promise((resolve) => {
            const timer = timeout && setTimeout(() => finish(undefined), timeout);
            const gone = () => finish(undefined);
            const finish = (value) => {
                clearTimeout(timer);
                this._requests.delete(requestId);
                webContents.off('render-process-gone', gone);
                webContents.off('destroyed', gone);
                resolve(value);
            };
            webContents.once('render-process-gone', gone);
            webContents.once('destroyed', gone);
            this._requests.set(requestId, { webContents, finish });
            webContents.send('document-request', { requestId, type, args });
        });
    }

    _onReply(sender, { requestId, value }) {
        const request = this._requests.get(requestId);
        if (request && request.webContents === sender)
            request.finish(value);
    }

    // the platform side of ClosePlan
    _documents() {
        const ask = (id, type, args, timeout = REPLY_TIMEOUT) => {
            const found = this._locate(id);
            return found ? this._request(found.tab, type, args, timeout) : Promise.resolve(undefined);
        };

        const failed = (id, reason) => {
            const texts = this._strings();
            return ask(id, 'close-failed', {
                title: texts.staysOpen, detail: texts[reason] || texts.failed, ok: texts.ok,
            }, 0);
        };

        return {
            prepare: (id) => ask(id, 'close-prepare'),

            freeze: (id) => ask(id, 'close-freeze'),

            release: (id) => {
                const found = this._locate(id);
                const webContents = found && found.tab.view.webContents;  // undefined once destroyed
                if (webContents && ! webContents.isDestroyed())
                    webContents.send('document-request', { type: 'close-release' });
            },

            state: async (id) => {
                const deadline = Date.now() + EDITING_TIMEOUT;
                while (true) {
                    const state = await ask(id, 'close-state');
                    if (state === undefined)
                        return 'dead';
                    if (state !== 'editing' || Date.now() > deadline)
                        return state;
                    await delay(100);
                }
            },

            show: (id) => {
                const found = this._locate(id);
                if (found)
                    this._select(found.group, id);
            },

            ask: (id, { count, scope }) => {
                const found = this._locate(id);
                if ( ! found)
                    return Promise.resolve('cancel');
                const { group, tab } = found;
                const texts = this._strings();
                const context = { tab: texts.scopeTab, window: texts.scopeWindow, quit: texts.scopeQuit }[scope];
                const number = fill(texts.tabNumber, { n: group.tabs.indexOf(tab) + 1 });
                const detail = count > 1 ? fill(texts.many, { count }) : texts.one;
                return ask(id, 'close-ask', {
                    title: fill(texts.question, { title: this._title(tab) }),
                    detail: `${ context } · ${ number }. ${ detail }`,
                    buttons: [
                        { value: 'discard', label: texts.discard },
                        { value: 'cancel', label: texts.cancel },
                        ...(count > 1 ? [ { value: 'all', label: texts.saveAll } ] : []),
                        { value: 'save', label: texts.save },
                    ],
                }, 0);
            },

            // the client answers 'saved', 'cancelled', or why it couldn't
            save: async (id) => {
                const result = await ask(id, 'close-save', undefined, 0);
                if (result === 'saved')
                    return true;
                if (result !== 'cancelled' && result !== undefined)
                    await failed(id, result);
                return false;
            },

            unavailable: (id) => {
                const found = this._locate(id);
                if (found)
                    found.group.bar.webContents.send('tab-bar-unavailable');
            },

            confirmDead: async (id) => {
                const found = this._locate(id);
                if ( ! found)
                    return true;
                const texts = this._strings();
                const { response } = await this.electron.dialog.showMessageBox(found.group.win, {
                    type: 'warning',
                    message: fill(texts.dead, { title: this._title(found.tab) }),
                    detail: texts.deadDetail,
                    buttons: [ texts.cancel, texts.deadClose ],
                    defaultId: 0,
                    cancelId: 0,
                    noLink: true,
                });
                return response === 1;
            },
        };
    }
}

module.exports = { TabManager, BAR_HEIGHT };
