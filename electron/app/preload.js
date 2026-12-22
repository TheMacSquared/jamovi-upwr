
const APP_NAME = 'LOS-stat';


let dialogProvider;
let listeners = [ ];

function on(name, callback) {
    listeners.push({ name, callback });
}

let os;
if (navigator.platform === 'Win32')
    os = 'win64';
else if (navigator.platform === 'MacIntel')
    os = 'macos';
else if (navigator.platform.startsWith('Linux'))
    os = 'linux';
else
    os = 'other';

const electron = require('electron');
const shell = electron.shell;
const contextBridge = electron.contextBridge;
const webUtils = electron.webUtils;

const ipc = electron.ipcRenderer;

const version = new Promise(async (resolve) => {
    let config = await ipc.invoke('get-config');
    resolve(config.version);
});

const nameAndVersion = version.then((version) => {
    return `${ APP_NAME } ${ version }`;
});

// Requests of the tab manager (tabs/manager.js) about this document. The
// questions are drawn here, over the page; its state and saving are answered
// by the client, through on(). A page that hasn't got as far as listening
// holds no changes yet.
ipc.on('document-request', async (event, { requestId, type, args }) => {
    let value = null;
    switch (type) {
    case 'close-prepare':
        await _ask(type);
        freeze();
        break;
    case 'close-freeze':
        freeze();
        break;
    case 'close-release':
        release();
        return;
    case 'close-ask':
        value = await showQuestion(args.title, args.detail, args.buttons);
        break;
    case 'close-failed':
        value = await showQuestion(args.title, args.detail, [ { value: 'cancel', label: args.ok } ]);
        break;
    case 'close-state':
        value = await _ask(type) ?? 'clean';
        break;
    case 'close-save':
        release();
        value = await _ask(type) ?? 'failed';
        break;
    }
    ipc.send('document-reply', { requestId, value });
});

async function _ask(name) {
    const listener = listeners.find((listener) => listener.name === name);
    if ( ! listener)
        return undefined;
    try {
        return await listener.callback();
    }
    catch (e) {
        console.log(e);
        return 'failed';
    }
}

let frozen = false;
let question = null;

function freeze() {
    closeQuestion();
    if (document.body && ! document.body.inert) {
        document.body.inert = true;
        frozen = true;
    }
}

function release() {
    closeQuestion();
    if (frozen)
        document.body.inert = false;
    frozen = false;
}

function closeQuestion() {
    if (question === null)
        return;
    const { dialog, resolve } = question;
    question = null;
    dialog.close();
    dialog.remove();
    resolve('cancel');
}

const QUESTION_CSS = `
.los-question { width: min(480px, 85vw); box-sizing: border-box; padding: 24px;
    border: 1px solid var(--jupwr-line, #ddd); border-radius: 12px;
    background: var(--jupwr-warm-surface, #faf8f7); color: #333;
    box-shadow: 0 12px 42px #24151a38; font: 14px system-ui; }
.los-question::backdrop { background: #21151a50; }
.los-question h2 { color: #832034; font: 600 18px system-ui; margin: 0 0 12px; overflow-wrap: anywhere; }
.los-question p { margin: 0 0 22px; line-height: 1.55; }
.los-question footer { display: flex; gap: 8px; flex-wrap: wrap; justify-content: flex-end; }
.los-question button { font: 500 13px system-ui; padding: 8px 11px; border: 1px solid #d6cfcc;
    border-radius: 6px; cursor: pointer; background: white; color: #393434; }
.los-question button:last-child { background: #832034; color: white; border-color: #832034; }
.los-question button[value=discard] { color: #832034; margin-inline-end: auto; }
.los-question button:hover { filter: brightness(.94); }
.los-question button:focus-visible { outline: 2px solid #e6ac41; outline-offset: 1px; }`;

// resolves with the value of the button pressed; the last one is the default,
// and escape is 'cancel'
function showQuestion(title, detail, buttons) {
    release();
    return new Promise((resolve) => {
        const create = (name, properties) => Object.assign(document.createElement(name), properties);

        const dialog = create('dialog', { className: 'los-question' });
        dialog.setAttribute('aria-labelledby', 'los-question-title');
        const footer = create('footer');
        dialog.append(
            create('style', { textContent: QUESTION_CSS }),
            create('h2', { id: 'los-question-title', textContent: title }),
            create('p', { textContent: detail }),
            footer);

        question = { dialog, resolve };
        const finish = (value) => {
            question = null;
            dialog.close();
            dialog.remove();
            resolve(value);
        };
        for (const { value, label } of buttons) {
            const button = create('button', { type: 'button', value, textContent: label });
            button.addEventListener('click', () => finish(value));
            footer.append(button);
        }
        dialog.addEventListener('cancel', (event) => {
            event.preventDefault();
            finish('cancel');
        });
        // the shortcuts of the page underneath listen on the document
        dialog.addEventListener('keydown', (event) => event.stopPropagation());

        document.body.append(dialog);
        dialog.showModal();
        footer.lastElementChild.focus();
    });
}

function minimizeWindow() {
    ipc.send('request', { type: 'minimize' });
}

function maximizeWindow() {
    ipc.send('request', { type: 'maximize' });
}

function closeWindow(force) {
    if (force)
        closing = true;
    ipc.send('request', { type: 'close' });
}

function navigate(instanceId) {
    ipc.send('request', { type: 'navigate', data: instanceId });
}

// resolves once the document has been opened in a tab
async function openWindow(instanceId) {
    await ipc.invoke('open-tab', instanceId);
}

function toggleDevTools() {
    ipc.send('request', { type: 'toggleDevTools' });
}

function openUrl(url) {
    ipc.send('request', { type: 'openUrl', data: { url } });
}

function openFile(url, filename) {
    ipc.send('request', { type: 'openFile', data: { url, filename } });
}

async function exportFile(url, filename) {
    return await ipc.invoke('export-file', { url, filename });
}

const zoomLevels = [ 30, 50, 67, 80, 90, 100, 110, 120, 133, 150, 170, 200, 240, 300 ];
let zoomLevel = 5;

function zoomIn() {
    if (zoomLevel < zoomLevels.length - 1) {
        zoomLevel++;
        const z = zoomLevels[zoomLevel];
        zoom(z);
    }
}

function zoomOut() {
    if (zoomLevel > 0) {
        zoomLevel--;
        const z = zoomLevels[zoomLevel];
        zoom(z);
    }
}

function zoom(z) {
    zoomLevel = zoomLevels.indexOf(z);
    if (zoomLevel === -1) {
        zoomLevel = 5;
        z = 100;
    }
    ipc.send('request', { type: 'zoom', data: { zoom: z / 100 } });
}

function currentZoom() {
    return zoomLevels[zoomLevel];
}

async function showMessageBox(options) {
    return await ipc.invoke('show-message-box', options);
}

window.onkeydown = function(event) {
    if (os === 'macos') {
        if (event.key === '_' && event.metaKey && event.shiftKey) {
            zoomOut();
            event.preventDefault();
        }
        else if (event.key === '+' && event.metaKey && event.shiftKey) {
            zoomIn();
            event.preventDefault();
        }
    }
    else {
        if (event.key === '_' && event.ctrlKey && event.shiftKey) {
            zoomOut();
            event.preventDefault();
        }
        else if (event.key === '+' && event.ctrlKey && event.shiftKey) {
            zoomIn();
            event.preventDefault();
        }
    }
}

// what the tab bar shows for this document: its title, whether it's edited,
// and the interface style
function setTabState(state) {
    ipc.send('request', { type: 'setTabState', data: state });
}

function constructMenu(template) {
    ipc.send('request', { type: 'setMenu', data: { template } });
}

async function copyToClipboard(content) {
    await ipc.invoke('copy-to-clipboard', { content });
}

async function pasteFromClipboard() {
    const { text, html } = await ipc.invoke('paste-from-clipboard');
    return {
        text,
        html: html === text ? '' : html
    };
}

async function setLanguage(code) {
    await ipc.invoke('set-language', code);
}

function setDialogProvider(provider) {
    dialogProvider = provider;
}

function getPathForFile(file) {
    return webUtils.getPathForFile(file).replace(/\\/g, '/');
}

async function showSaveDialog(options) {
    return await dialogProvider.showDialog('export', options);
}

async function showSaveDialogExternal(options) {
    options = options || { };
    let result = await ipc.invoke('show-save-dialog', options);
    if (result.canceled) {
        return { cancelled: true };
    }
    else {
        let file = result.filePath.replace(/\\/g, '/');
        // On linux we don't get an extension, so here we add the default one
        // https://github.com/electron/electron/issues/21935
        let hasExtension = /\.[^\/\\]+$/.test(file);
        if (hasExtension === false && options.filters) {
            let defaultExt = options.filters[0].extensions[0];
            file = `${ file }.${ defaultExt }`;
        }
        return { cancelled: false, file };
    }
}

async function showOpenDialog(options) {

    options.properties = options.properties || [ 'openFile' ];
    if (options.multiple)
        options.properties.push('multiSelections');

    let result = await ipc.invoke('show-open-dialog', options);
    if (result.canceled) {
        return { cancelled: true };
    }
    else {
        const paths = result.filePaths.map(x => x.replace(/\\/g, '/'));
        return { cancelled: false, paths };
    }
}

contextBridge.exposeInMainWorld(
    'electronAPI',
    {
        isElectron: true,
        version,
        nameAndVersion,
        minimizeWindow,
        maximizeWindow,
        closeWindow,
        openWindow,
        toggleDevTools,
        zoom,
        zoomIn,
        zoomOut,
        currentZoom,
        on,
        showMessageBox,
        setTabState,
        navigate,
        constructMenu,
        copyToClipboard,
        setLanguage,
        pasteFromClipboard,
        showSaveDialog,
        showSaveDialogExternal,
        showOpenDialog,
        getPathForFile,
        os,
        openUrl,
        openFile,
        exportFile,
        setDialogProvider
    });
