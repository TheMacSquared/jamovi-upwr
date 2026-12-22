'use strict';

// The tab manager against a stand-in for electron. It checks the bookkeeping:
// who owns which view, what is closed and when. That a real page survives the
// move is checked by packaging/tests/karty (it needs a display).

const test = require('node:test');
const assert = require('node:assert/strict');
const { EventEmitter } = require('node:events');
const { TabManager, BAR_HEIGHT } = require('../app/tabs/manager');

function createElectron() {
    const world = { windows: [], cursor: { x: 0, y: 0 }, failMove: false, messageBox: 0 };

    class WebContents extends EventEmitter {
        constructor() {
            super();
            this.sent = [];
            this.closed = false;
            this.doc = { state: 'clean', answer: 'cancel', saves: true };
        }
        async loadURL(url) {
            this.url = url;
            if (url.includes('broken'))
                throw Object.assign(new Error('failed'), { code: 'ERR_CONNECTION_REFUSED' });
        }
        async loadFile() {}
        setWindowOpenHandler() {}
        focus() { world.focused = this; }
        isDestroyed() { return this.closed; }
        isCrashed() { return this.crashed === true; }
        close() { this.closed = true; this.emit('destroyed'); }
        async executeJavaScript() { return this.slot ?? 0; }
        send(channel, message) {
            this.sent.push([ channel, message ]);
            if (channel !== 'document-request' || message.requestId === undefined)
                return;
            let value = null;
            if (message.type === 'close-state')
                value = this.doc.state;
            else if (message.type === 'close-ask')
                value = this.doc.answer;
            else if (message.type === 'close-save') {
                if (this.doc.saves)
                    this.doc.state = 'clean';
                value = this.doc.saves ? 'saved' : 'cancelled';
            }
            setImmediate(() => world.ipcMain.emit('document-reply', { sender: this },
                { requestId: message.requestId, value }));
        }
    }
    class WebContentsView {
        constructor() { this.webContents = new WebContents(); this.visible = true; this.bounds = { x: 0, y: 0, width: 0, height: 0 }; }
        setBounds(bounds) { this.bounds = bounds; }
        getBounds() { return this.bounds; }
        setVisible(visible) { this.visible = visible; }
    }
    class BaseWindow extends EventEmitter {
        constructor(options) {
            super();
            this.bounds = { x: 100, y: 100, width: options.width, height: options.height };
            // what windows adds at a fractional scale
            this.bounds.width += world.grow || 0;
            this.bounds.height += world.grow || 0;
            if (options.x !== undefined)
                Object.assign(this.bounds, { x: options.x, y: options.y });
            this.contentView = {
                children: [],
                addChildView: (view) => {
                    if (world.failMove && this !== world.failMove.source && view === world.failMove.view)
                        throw new Error('no');
                    for (const win of world.windows)
                        win.contentView.children = win.contentView.children.filter((x) => x !== view);
                    this.contentView.children.push(view);
                },
                removeChildView: (view) => {
                    assert.equal(this.destroyed, undefined);
                    this.contentView.children = this.contentView.children.filter((x) => x !== view);
                },
            };
            world.windows.push(this);
        }
        static getFocusedWindow() { return world.windows.find((win) => win === world.focusedWindow); }
        getContentSize() { return [ this.bounds.width, this.bounds.height ]; }
        getContentBounds() { return this.bounds; }
        setSize(width, height) {
            this.bounds.width = width + (world.grow || 0);
            this.bounds.height = height + (world.grow || 0);
        }
        getNormalBounds() { return this.bounds; }
        isDestroyed() { return this.destroyed === true; }
        isMinimized() { return this.minimized === true; }
        isMaximized() { return false; }
        isFullScreen() { return false; }
        isVisible() { return true; }
        restore() { this.minimized = false; }
        focus() { world.focusedWindow = this; this.emit('focus'); }
        setTitle(title) { this.title = title; }
        setDocumentEdited(edited) { this.edited = edited; }
        destroy() { this.destroyed = true; }
    }
    world.ipcMain = new EventEmitter();
    world.electron = {
        BaseWindow, WebContentsView, ipcMain: world.ipcMain,
        screen: {
            getCursorScreenPoint: () => world.cursor,
            getDisplayNearestPoint: () => ({ workArea: { x: 0, y: 25, width: 2000, height: 1200 } }),
        },
        dialog: { showMessageBox: async () => ({ response: world.messageBox }) },
    };
    return world;
}

const settle = () => new Promise((resolve) => setTimeout(resolve, 60));

async function setup(count = 2) {
    const world = createElectron();
    const tabs = new TabManager({ electron: world.electron, preload: 'p', blankUrl: () => 'blank' });
    const first = await tabs.open('url-0');
    const group = tabs.groups[0];
    const ids = [ first ];
    for (let i = 1; i < count; i++)
        ids.push(await tabs.open(`url-${ i }`, { group }));
    const tab = (id) => tabs._locate(id).tab;
    const bar = (group, command, id) =>
        world.ipcMain.emit('tab-bar', { sender: group.bar.webContents }, { command, id });
    return { world, tabs, group, ids, tab, bar };
}

test('one document is shown, the others wait at their size, out of the way', async () => {
    const { group, ids, tab } = await setup(3);
    assert.equal(group.active, ids[2]);
    assert.deepEqual(tab(ids[2]).view.bounds, { x: 0, y: BAR_HEIGHT, width: 1280, height: 800 - BAR_HEIGHT });
    assert.equal(tab(ids[0]).view.visible, false);
    assert.equal(tab(ids[0]).view.bounds.width, 1280);
    assert.ok(tab(ids[0]).view.bounds.x < -10000);
});

test('forty moves between two windows keep the same view', async () => {
    const { world, tabs, group, ids, tab } = await setup(2);
    const { view } = tab(ids[1]);
    await tabs.open('other');
    const other = tabs.groups.find((x) => x !== group);
    for (let i = 0; i < 40; i++) {
        const target = i % 2 ? group : other;
        tabs.move(ids[1], target, 0);
        assert.equal(tabs.windowOf(view.webContents), target.win);
        assert.ok(target.win.contentView.children.includes(view));
        assert.equal(view.visible, true);
    }
    assert.equal(tab(ids[1]).view, view);
    assert.equal(view.webContents.url, 'url-1');
    assert.equal(world.windows.length, 2);
});

test('a failed move leaves the tab where it was and drops the new window', async () => {
    const { world, tabs, group, ids, tab } = await setup(2);
    world.failMove = { source: group.win, view: tab(ids[0]).view };
    assert.throws(() => tabs.detach(ids[0], { x: 500, y: 500 }));
    assert.equal(tabs.groups.length, 1);
    assert.deepEqual(group.tabs.map((t) => t.id), ids);
    assert.ok(group.win.contentView.children.includes(tab(ids[0]).view));
    assert.equal(world.windows[1].destroyed, true);
    assert.equal(world.windows[0].destroyed, undefined);
});

test('windows torn off one from another do not grow by what the system adds', async () => {
    const { world, tabs, group, ids } = await setup(1);
    const { width, height } = group.win.bounds;
    world.grow = 3;
    for (let i = 0; i < 5; i++) {
        const { win } = tabs.detach(ids[0], { x: 500, y: 500 });
        assert.deepEqual([ win.bounds.width, win.bounds.height ], [ width, height ]);
    }
});

test('dropping outside detaches, dropping on a bar joins and closes the empty window', async () => {
    const { world, tabs, group, ids, tab, bar } = await setup(2);
    world.cursor = { x: 700, y: 600 };
    bar(group, 'drop', ids[0]);
    await settle();
    assert.equal(tabs.groups.length, 2);
    const detached = tabs._locate(ids[0]).group;
    assert.deepEqual(detached.win.bounds, { x: 600, y: 600 - BAR_HEIGHT / 2, width: 1280, height: 800 });

    group.bar.webContents.slot = 1;
    world.cursor = { x: 300, y: 110 };
    bar(detached, 'drop', ids[0]);
    await settle();
    assert.equal(tabs.groups.length, 1);
    assert.deepEqual(group.tabs.map((t) => t.id), [ ids[1], ids[0] ]);
    assert.equal(detached.win.destroyed, true);
    assert.equal(detached.bar.webContents.closed, true);
    assert.equal(tab(ids[0]).view.webContents.closed, false);
});

test('the only tab of a window dropped outside stays', async () => {
    const { world, tabs, group, ids, bar } = await setup(1);
    world.cursor = { x: 900, y: 900 };
    bar(group, 'drop', ids[0]);
    await settle();
    assert.equal(world.windows.length, 1);
    assert.equal(tabs.groups[0], group);
});

test('discard then cancel on a window closes nothing', async () => {
    const { tabs, group, ids, tab } = await setup(2);
    tab(ids[1]).view.webContents.doc = { state: 'dirty', answer: 'discard' };
    tab(ids[0]).view.webContents.doc = { state: 'dirty', answer: 'cancel' };
    let prevented = false;
    group.win.emit('close', { preventDefault: () => prevented = true });
    await settle();
    assert.equal(prevented, true);
    assert.equal(group.tabs.length, 2);
    assert.equal(tabs.plan, null);
    for (const id of ids) {
        assert.equal(tab(id).view.webContents.closed, false);
        assert.ok(tab(id).view.webContents.sent.some(([ , m ]) => m.type === 'close-release'));
    }
});

test('closing a window leaves the other one', async () => {
    const { tabs, group, ids, tab } = await setup(2);
    const views = ids.map((id) => tab(id).view.webContents);
    const other = await tabs.open('other');
    assert.equal(await tabs.requestClose({ type: 'window', id: group.id }), true);
    assert.ok(views.every((webContents) => webContents.closed));
    assert.equal(group.win.destroyed, true);
    assert.equal(tabs.groups.length, 1);
    assert.equal(tab(other).view.webContents.closed, false);
});

test('quitting waits for every document of every window', async () => {
    const { world, tabs, ids, tab } = await setup(2);
    const other = await tabs.open('other');
    tab(other).view.webContents.doc = { state: 'dirty', answer: 'save', saves: false };
    assert.equal(tabs.canQuit(), false);
    await settle();
    assert.equal(tabs.groups.length, 2);
    tab(other).view.webContents.doc.saves = true;
    assert.equal(tabs.canQuit(), false);
    await settle();
    assert.equal(tabs.canQuit(), true);
    assert.ok(world.windows.every((win) => win.destroyed));
});

test('closing a tab shows its neighbour; closing the last one, the window goes', async () => {
    const { tabs, group, ids, tab } = await setup(3);
    await tabs.requestClose({ type: 'tab', id: ids[2] });
    assert.equal(group.active, ids[1]);
    assert.equal(tab(ids[1]).view.visible, true);
    await tabs.requestClose({ type: 'tab', id: ids[0] });
    assert.equal(group.active, ids[1]);
    await tabs.requestClose({ type: 'tab', id: ids[1] });
    assert.equal(tabs.groups.length, 0);
    assert.equal(group.win.destroyed, true);
});

test('a crashed document can be closed after a warning', async () => {
    const { world, tabs, ids, tab } = await setup(2);
    tab(ids[0]).view.webContents.crashed = true;
    assert.equal(await tabs.requestClose({ type: 'tab', id: ids[0] }), false);
    world.messageBox = 1;
    assert.equal(await tabs.requestClose({ type: 'tab', id: ids[0] }), true);
});

test('a document that can\'t be loaded is taken away and the error reported', async () => {
    const { tabs, group, ids } = await setup(2);
    await assert.rejects(tabs.open('broken', { group }));
    assert.deepEqual(group.tabs.map((t) => t.id), ids);
    assert.equal(group.active, ids[1]);
});

test('opening a document calls off a pending question', async () => {
    const { tabs, group, ids, tab } = await setup(1);
    const { webContents } = tab(ids[0]).view;
    webContents.doc.state = 'dirty';
    const send = webContents.send;
    webContents.send = function(channel, message) {
        if (message.type !== 'close-ask')
            send.call(this, channel, message);
    };
    const closing = tabs.requestClose({ type: 'tab', id: ids[0] });
    await settle();
    await tabs.open('new', { group });
    assert.equal(await closing, false);
    assert.equal(group.tabs.length, 2);
});

test('state reported by a document reaches the bar and the window', async () => {
    const { tabs, group, ids, tab } = await setup(1);
    tabs.setState(tab(ids[0]).view.webContents, { title: 'plony', tone: 'dim', edited: true });
    const [ , state ] = group.bar.webContents.sent.at(-1);
    assert.deepEqual(state.tabs, [ { id: ids[0], title: 'plony', edited: true } ]);
    assert.equal(state.tone, 'dim');
    assert.equal(group.win.title, 'LOS-stat - plony');
    tabs.setState(tab(ids[0]).view.webContents, { title: '', tone: 'x"><', edited: 'yes' });
    assert.equal(tab(ids[0]).tone, 'paper');
    assert.equal(tab(ids[0]).edited, false);
});

test('an iconic size is not passed on to the documents', async () => {
    const { group, ids, tab } = await setup(1);
    const before = tab(ids[0]).view.bounds;
    group.win.bounds = { ...group.win.bounds, width: 144, height: 32 };
    group.win.emit('resize');
    assert.deepEqual(tab(ids[0]).view.bounds, before);
});
