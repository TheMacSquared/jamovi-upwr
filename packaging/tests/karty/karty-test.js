'use strict';

// Automatic test of the document tabs, run inside the real application: the
// real main process, tab manager, client and server. It drives the pages from
// the main process. What it doesn't cover is the operating system's part of a
// gesture: the mouse button held across windows, the native window buttons and
// the native menu (instrukcja.md lists what to try by hand).

const { app, BaseWindow, screen } = require('electron');
const fs = require('fs');
const path = require('path');

const OUT = process.env.LOS_KARTY_WYNIKI;
const FILES = path.join(OUT, 'pliki');
fs.mkdirSync(FILES, { recursive: true });

const logPath = path.join(OUT, 'wynik.log');
const log = (text) => { fs.appendFileSync(logPath, text + '\n'); process.stdout.write(text + '\n'); };
const counts = { ok: 0, failed: 0 };
const check = (condition, text) => {
    counts[condition ? 'ok' : 'failed']++;
    log(`${ condition ? 'OK   ' : 'BŁĄD ' } ${ text }`);
    return condition;
};
const slashes = (file) => file.replace(/\\/g, '/');
const delay = (ms) => new Promise((resolve) => setTimeout(resolve, ms));
// a page that doesn't answer mustn't stop the test without a word
const withTimeout = (promise, ms) => {
    let timer;
    return Promise.race([
        promise,
        new Promise((resolve, reject) => { timer = setTimeout(() => reject(new Error('brak odpowiedzi')), ms); }),
    ]).finally(() => clearTimeout(timer));
};
const until = async (what, probe, timeout = 20000) => {
    const deadline = Date.now() + timeout;
    let last;
    while (Date.now() < deadline) {
        try {
            last = await withTimeout(probe(), deadline - Date.now());
            if (last)
                return last;
        }
        catch (e) {
            last = e;
        }
        await delay(100);
    }
    throw new Error(`Nie doczekano się: ${ what } (${ last })`);
};

// The documents' preload, preceded by a count of the page's web sockets. The
// debugger can't be used for it: its commands aren't answered before the first
// page has loaded
const preload = path.join(OUT, 'preload.js');
fs.writeFileSync(preload, `{
    const { contextBridge } = require('electron');
    contextBridge.executeInMainWorld({ func: () => {
        window.testLoadId = Math.random();
        window.testSockets = [];
        window.WebSocket = class extends WebSocket {
            constructor(...args) { super(...args); window.testSockets.push(this); }
        };
    } });
}
` + fs.readFileSync(path.join(__dirname, 'preload.js'), 'utf8'));

// the manager main.js creates
let tabs;
const manager = require('./tabs/manager');
manager.TabManager = class extends manager.TabManager {
    constructor(options) {
        super({ ...options, preload });
        tabs = this;
    }
    async _load(tab, url) {
        const { webContents } = tab.view;
        if ( ! webContents.testWatched) {
            webContents.testWatched = true;
            const note = (text) => console.log(`[karta ${ tab.id }] ${ text }`);
            webContents.on('did-finish-load', () => note('strona wczytana'));
            webContents.on('did-fail-load', (event, code, reason) => note(`nie wczytano: ${ code } ${ reason }`));
            webContents.on('preload-error', (event, file, error) => note(`preload: ${ error.stack }`));
            webContents.on('render-process-gone', (event, { reason }) => note(`proces zakończony: ${ reason }`));
            webContents.on('console-message', ({ level, message }) => {
                if (level === 'error')
                    note(message);
            });
        }
        return super._load(tab, url);
    }
};

process.on('unhandledRejection', (e) => log(`! ${ e && e.stack || e }`));
const messageBoxes = [];
const { dialog } = require('electron');
dialog.showErrorBox = (title, text) => { log(`BŁĄD  ${ title }: ${ text }`); app.exit(2); };
dialog.showMessageBox = async (win, options) => {
    messageBoxes.push(options);
    return { response: options.cancelId ?? 0 };
};

const contents = (id) => tabs._locate(id).tab.view.webContents;
const page = (id, source) => withTimeout(contents(id).executeJavaScript(`(async () => { ${ source } })()`), 60000);
const COMMON = `
    const table = document.querySelector('#spreadsheet');
    const model = table.model;
    const backstage = document.querySelector('#backstage').model;
    const instance = backstage.instance;
    const read = async (column, row) => Number((await model.requestCells(
        { left: column, right: column, top: row, bottom: row })).data[0].values[0][0].value);
    const write = (text, column, row, height = 1) => model.changeCells(text, null,
        { left: column, right: column, top: row, bottom: row + height - 1 }, []);`;

const ready = (id) => until(`arkusz ${ id }`, () => contents(id).executeJavaScript(
    `!! document.querySelector('#spreadsheet')?.model?.get('instanceId')
     && ( ! document.getElementById('jupwr-splash') || document.getElementById('jupwr-splash').classList.contains('done'))`));

const newTab = async (group) => {
    const id = await tabs.open(tabs.blankUrl(), { group });
    await ready(id);
    await delay(300);
    return id;
};

const resultsText = async (id) => {
    let text = '';
    for (const frame of contents(id).mainFrame.framesInSubtree) {
        if (frame !== contents(id).mainFrame)
            text += await frame.executeJavaScript('document.body ? document.body.innerText : ""').catch(() => '') + '\n';
    }
    return text;
};
// the row of the table: variable, N, missing, mean
const hasMean = (id, mean) => until(`średnia ${ mean }`, async () =>
    new RegExp(`\\bA\\s+4\\s+0\\s+${ mean }([.,]0+)?\\s`).test(await resultsText(id)), 60000);

// --- 1. forty moves -----------------------------------------------------------

const START = `
    if ( ! model.get('instanceId') || model.get('edited') || model.get('rowCount')) throw Error('arkusz nie jest pusty');
    await write(String(value - 1), 0, 0);
    await write(String(value), 0, 0);
    window.testState = {
        table, model, id: model.get('instanceId'), load: testLoadId,
        socket: testSockets.at(-1), sockets: testSockets.length,
        position: model.get('changesPosition'), edited: model.get('edited'),
    };`;
const VERIFY = `
    const s = window.testState;
    if ( ! s || s.load !== testLoadId || s.table !== table || s.model !== model) throw Error('strona została przeładowana');
    if (s.id !== model.get('instanceId')) throw Error('inna instancja');
    if (s.socket.readyState !== 1 || testSockets.length !== s.sockets) throw Error('inne połączenie');
    if (s.position !== model.get('changesPosition') || s.edited !== model.get('edited')) throw Error('inna historia');
    if (await read(0, 0) !== value) throw Error('inna wartość A1 na serwerze');`;
const UNDO = `
    await model.undo();
    if (await read(0, 0) !== value - 1) throw Error('cofnięcie');
    await model.redo();
    if (await read(0, 0) !== value) throw Error('ponowienie');`;

async function testTransfer(still, moving, home) {
    log('\n== 1. Czterdzieści przeniesień jednego dokumentu, drugi jako kontrola');
    const other = tabs.detach(moving, { x: 300, y: 200 });
    tabs.move(moving, home, 1);  // detaching emptied nothing; its window is gone again
    check( ! tabs.groups.includes(other), 'puste okno znika po powrocie karty');

    // a window torn off from a torn-off window, and so on, keeps its size
    const size = home.win.getContentSize();
    const sizes = [];
    for (let n = 0; n < 8; n++) {
        sizes.push(tabs.detach(moving, { x: 300 + 37 * n, y: 200 + 23 * n }).win.getContentSize());
        await delay(150);
    }
    tabs.move(moving, home, 1);
    log(`      rozmiary: ${ JSON.stringify([ size, ...sizes ]) }`);
    check(sizes.every((s) => s.every((v, i) => Math.abs(v - size[i]) <= ROUNDING)), 'osiem kolejnych wyciągnięć nie zmienia rozmiaru okna');

    const anchor = await newTab(undefined);
    const away = tabs._locate(anchor).group;
    away.win.setSize(1000, 760);

    let passed = 0;
    for (let n = 0; n <= 40; n++) {
        if (n > 0)
            tabs.move(moving, n % 2 ? away : home, 0);
        await delay(150);
        for (const [ id, value ] of [ [ still, 137 ], [ moving, 284 ] ]) {
            const source = (n === 0 ? START : '') + VERIFY + (n === 40 ? UNDO : '');
            try {
                await page(id, `const value = ${ value };` + COMMON + source);
                passed++;
            }
            catch (e) {
                log(`BŁĄD  przeniesienie ${ n }, dokument ${ value }: ${ e.message }`);
            }
        }
    }
    check(passed === 82, `PRZENIESIENIA 40, KONTROLE ${ passed }/82`);
    await tabs.requestClose({ type: 'tab', id: anchor });
    return passed === 82;
}

// --- 2. data, analyses, gestures on the bar --------------------------------------

const fillAndAnalyse = async (id, values) => {
    await page(id, COMMON + `
        await write(${ JSON.stringify(values.join('\n')) }, 0, 0, ${ values.length });
        const column = model.attributes.columns[0];
        await model.changeColumn(column.id, { measureType: 'continuous' });
        await instance.createAnalysis({ ns: 'jmv', name: 'descriptives', title: 'Statystyki opisowe' });
        const analysis = [ ...instance._analyses ].at(-1);
        await analysis.ready;
        analysis.setOptions({ vars: [ model.attributes.columns[0].name ] });`);
};

const snapshot = (id) => page(id, COMMON + `
    return JSON.stringify({
        load: testLoadId,
        cells: await Promise.all([ 0, 1, 2, 3 ].map((row) => read(0, row))),
        selection: [ table.selection.rowNo, table.selection.colNo ],
        scroll: Math.max(0, ...[ ...table.querySelectorAll('*') ].map((x) => x.scrollTop)),
        split: getComputedStyle(document.querySelector('#main-view')).gridTemplateColumns,
        analyses: [ ...instance._analyses ].length,
        page: [ innerWidth, innerHeight, devicePixelRatio ],
    });`);

const geometry = (id) => {
    const { win } = tabs._locate(id).group;
    const { scaleFactor, workArea } = screen.getDisplayMatching(win.getBounds());
    return { bounds: win.getBounds(), normal: win.getNormalBounds(), content: win.getContentSize(), scaleFactor, workArea };
};

// The document must be the same in everything. Only the panes may differ, by the
// rounding of a window's size to whole pixels (windows, scales such as 125%):
// up to 2 units each, and only if the page itself is that close in size and
// 'rounding' is given. Whatever differs is logged
const ROUNDING = 2;
async function same(id, before, name, { rounding = false } = {}) {
    const a = JSON.parse(before);
    const b = JSON.parse(await snapshot(id));
    const differing = Object.keys(a).filter((key) => JSON.stringify(a[key]) !== JSON.stringify(b[key]));
    for (const key of differing)
        log(`      różnica: ${ key } ${ JSON.stringify(a[key]) } → ${ JSON.stringify(b[key]) }`);
    if (differing.length > 0)
        log(`      okno: ${ JSON.stringify(geometry(id)) }`);
    const near = (x, y) => x.length === y.length && x.every((v, i) => Math.abs(v - y[i]) <= ROUNDING);
    const columns = (state) => state.split.split(' ').map(parseFloat);
    const excused = rounding && near(a.page, b.page) && near(columns(a), columns(b)) ? [ 'split', 'page' ] : [ 'page' ];
    check(differing.every((key) => excused.includes(key)), name);
}

// clicks and drags go through the page of the bar, as from a mouse. Only the
// position on the screen, which electron takes from the system, is supplied
async function gesture(group, id, to) {
    const { webContents } = group.bar;
    const from = await webContents.executeJavaScript(`(() => {
        const r = document.querySelector('.pick[data-id="${ id }"]').getBoundingClientRect();
        return { x: Math.round(r.left + 12), y: Math.round(r.top + r.height / 2) }; })()`);
    const { x, y } = group.win.getContentBounds();
    const point = to ? { x: to.x - x, y: to.y - y } : from;
    tabs._cursor = () => to || { x: x + from.x, y: y + from.y };
    // a move without the button held ends the drag, as if the mouse had been
    // released outside the window
    const send = (type, p, held = false) => webContents.sendInputEvent({
        type, x: Math.round(p.x), y: Math.round(p.y), button: 'left', clickCount: 1,
        modifiers: held ? [ 'leftButtonDown' ] : [],
    });
    await webContents.executeJavaScript(`(() => {
        window.testEvents = [];
        if ( ! window.testListening) {
            window.testListening = true;
            for (const type of [ 'pointerdown', 'pointermove', 'pointerup', 'lostpointercapture', 'pointercancel' ])
                document.addEventListener(type, (e) => testEvents.push(type + ':' + e.buttons + '@' + e.clientX + ',' + e.clientY), true);
        }
    })()`);
    send('mouseMove', from);
    send('mouseDown', from, true);
    if (to) {
        send('mouseMove', { x: (from.x + point.x) / 2, y: (from.y + point.y) / 2 }, true);
        await delay(60);
        send('mouseMove', point, true);
        await delay(60);
    }
    send('mouseUp', point);
    await delay(500);
    if ( ! webContents.isDestroyed())
        console.log(`[gest] ${ await withTimeout(webContents.executeJavaScript('testEvents.join(" ")'), 2000).catch(String) }`);
}

async function testDocuments(first, second, home) {
    log('\n== 2. Dane, analizy i gesty na pasku');
    await fillAndAnalyse(first, [ 2, 4, 6, 8 ]);
    await fillAndAnalyse(second, [ 10, 20, 30, 40 ]);
    tabs._select(home, first);
    check(await hasMean(first, 5), 'średnia pierwszego dokumentu 5');
    tabs._select(home, second);
    check(await hasMean(second, 25), 'średnia drugiego dokumentu 25');
    const before = await snapshot(second);
    log(`      okno przed: ${ JSON.stringify(geometry(second)) }`);

    await gesture(home, first);
    check(home.active === first, 'kliknięcie przełącza kartę');
    await gesture(home, second);
    check(home.active === second, 'kliknięcie przełącza z powrotem');
    check(tabs._locate(second).tab.edited, 'pasek pokazuje niezapisane zmiany');

    const bounds = home.win.getContentBounds();
    const order = home.tabs.map((tab) => tab.id);
    await gesture(home, order.at(-1), { x: bounds.x + 92, y: bounds.y + 12 });
    check(home.tabs[0].id === order.at(-1), 'przeciągnięcie zmienia kolejność');

    await gesture(home, second, { x: bounds.x + 400, y: bounds.y + 400 });
    const own = tabs._locate(second).group;
    check(own !== home && own.tabs.length === 1, 'wyciągnięcie poza pasek tworzy okno');
    await same(second, before, 'dane, zaznaczenie, przewinięcie i podział bez zmian po wyciągnięciu', { rounding: true });
    check(contents(second).isFocused(), 'dokument w nowym oknie ma fokus klawiatury');
    const focused = BaseWindow.getFocusedWindow();
    console.log(`[fokus] okno ${ focused === own.win ? 'nowe' : focused ? 'inne' : 'żadne' }, pasek ${ own.bar.webContents.isFocused() }, dokument ${ contents(second).isFocused() }`);

    await gesture(own, second, { x: bounds.x + 300, y: bounds.y + 12 });
    check(tabs._locate(second).group === home && ! tabs.groups.includes(own), 'upuszczenie na pasku łączy i zamyka puste okno');
    await same(second, before, 'dane, zaznaczenie, przewinięcie i podział bez zmian po powrocie');
    check(await hasMean(first, 5) && await hasMean(second, 25), 'obie średnie zachowane');

    // the results keep their share of the width as the window changes size. With
    // the options open, a narrow window has no room for it and the results give way
    await page(second, COMMON + `instance.set('selectedAnalysis', null);`);
    await delay(1500);
    const share = async () => {
        const columns = JSON.parse(await snapshot(second)).split.split(' ').map(parseFloat);
        return columns.at(-1) / columns.reduce((sum, x) => sum + x, 0);
    };
    const [ width, height ] = home.win.getContentSize();
    const shares = [ await share() ];
    for (const w of [ width - 250, width ]) {
        home.win.setContentSize(w, height);
        await new Promise((resolve) => setTimeout(resolve, 1000));
        shares.push(await share());
    }
    check(shares.every((x) => Math.abs(x - shares[0]) < 0.005),
        `stała proporcja danych i wyników przy zmianie szerokości okna (${ shares.map((x) => x.toFixed(3)).join(', ') })`);

    await page(first, COMMON + `await write('100', 0, 0);`);
    await page(second, COMMON + `await write('200', 0, 0); await model.undo();`);
    const a = JSON.parse(await snapshot(first)).cells[0];
    const b = JSON.parse(await snapshot(second)).cells[0];
    check(a === 100 && b === 10, `cofanie jest niezależne (${ a }, ${ b })`);
    await page(first, COMMON + `await model.undo();`);
}

// --- 3. the bar's appearance --------------------------------------------------------

const save = async (webContents, name) =>
    fs.writeFileSync(path.join(OUT, name + '.png'), (await withTimeout(webContents.capturePage(), 10000)).toPNG());

async function testBar(home) {
    log('\n== 3. Pasek: układy i motywy');
    const { webContents } = home.bar;
    const compact = () => webContents.executeJavaScript(`document.querySelector('nav').classList.contains('compact')`);
    const extra = [];
    while (home.tabs.length < 7)
        extra.push(await newTab(home));

    home.win.setSize(1400, 800);
    await until('pełny układ', async () => ! await compact());
    const full = await compact();
    await save(webContents, 'pasek-pelny');
    home.win.setSize(800, 700);
    await until('zwarty układ', compact);
    await save(webContents, 'pasek-zwarty');
    home.win.setSize(1400, 800);
    await until('powrót', async () => ! await compact());
    check( ! full, 'pasek przechodzi pełny → zwarty → pełny');

    const active = home.active;
    for (const [ style, tone, name ] of [
        [ 'classic', null, 'kamien' ], [ 'a', null, 'papier' ], [ 'a', 'dim', 'grafit' ],
        [ 'a', 'steinhaus', 'steinhaus' ], [ 'a', 'academia', 'akademia' ],
    ]) {
        await page(active, `
            const root = document.documentElement;
            root.dataset.uiStyle = '${ style }';
            ${ tone ? `root.dataset.uiTone = '${ tone }'` : 'delete root.dataset.uiTone' };`);
        await until(name, async () => await webContents.executeJavaScript('document.documentElement.dataset.tone')
            === (style === 'classic' ? 'classic' : tone || 'paper'));
        await delay(200);
        await save(webContents, `motyw-${ name }-pasek`);
        await save(contents(active), `motyw-${ name }-dokument`);
    }
    check(true, 'pasek przejmuje pięć motywów (zrzuty do obejrzenia)');

    await webContents.executeJavaScript(`document.querySelector('#add').click()`);
    await until('nowa karta', () => home.tabs.length === 8);
    extra.push(home.active);
    await ready(home.active);
    await webContents.executeJavaScript(`document.querySelector('.close').click()`);
    await until('zamknięta karta', () => home.tabs.length === 7);
    check(true, '+ dodaje arkusz, × zamyka czysty bez pytania');
    for (const id of extra) {
        if (tabs._locate(id))
            await tabs.requestClose({ type: 'tab', id });
    }
}

// --- 4. closing -------------------------------------------------------------------

const question = (id) => until('pytanie', () => contents(id).executeJavaScript(
    `document.querySelector('.los-question')?.innerText`), 15000);
const answer = async (id, value) => {
    await contents(id).executeJavaScript(`document.querySelector('.los-question button[value=${ value }]').click()`);
    await delay(500);
};
const chooseFile = (id, file) => page(id, COMMON + `
    await backstage.requestSave({ path: ${ JSON.stringify(slashes(file)) }, overwrite: true });`);
const inFileMenu = (id) => until('wybór miejsca zapisu', () => page(id, COMMON + `return backstage.get('activated')`));
const idle = () => until('koniec pytań', () => tabs.plan === null, 15000);

async function testClosing(first, second, home) {
    log('\n== 4. Zamykanie i zapis');
    const control = await newTab(undefined);
    const files = [ first, second ].map((id, i) => path.join(FILES, `karty-${ i + 1 }.omv`));
    const both = () => home.tabs.some((t) => t.id === first) && home.tabs.some((t) => t.id === second);
    tabs._select(home, first);

    home.win.close();
    const text = await question(first);
    check([ 'saveAll', 'save', 'discard', 'cancel' ].every((name) => text.includes(tabs._strings()[name])), 'pytanie z czterema decyzjami');
    await save(contents(first), 'pytanie');
    await answer(first, 'discard');
    await question(second);
    await answer(second, 'cancel');
    await idle();
    check(both(), 'Odrzuć → Anuluj zachowuje obie karty');
    check(JSON.parse(await snapshot(first)).cells[0] === 2, 'odrzucona wcześniej karta ma swoje dane');
    check( ! await page(first, 'return document.body.inert'), 'odrzucona wcześniej karta daje się edytować');

    tabs._select(home, first);  // the active tab is asked about first
    home.win.close();
    await question(first);
    await answer(first, 'all');
    await inFileMenu(first);
    await chooseFile(first, files[0]);
    await inFileMenu(second);
    await page(second, COMMON + `backstage.set('activated', false)`);
    await idle();
    check(both() && fs.existsSync(files[0]) && ! fs.existsSync(files[1]),
        'Zapisz wszystkie → rezygnacja z drugiej ścieżki zachowuje obie karty i pierwszy plik');

    home.win.close();
    await question(second);
    await answer(second, 'save');
    await inFileMenu(second);
    await chooseFile(second, path.join(FILES, 'nie-ma-takiego-katalogu', 'x.omv')).catch(() => {});
    await delay(500);
    check(both() && tabs._locate(second).tab.edited, 'błąd zapisu nie zamyka karty');
    await page(second, COMMON + `backstage.set('activated', false)`);
    await idle();

    // a file that can no longer be written
    await page(first, COMMON + `await write('3', 0, 0);`);
    const [ locked, usual ] = process.platform === 'win32' ? [ files[0], 0o666 ] : [ FILES, 0o700 ];
    fs.chmodSync(locked, usual & 0o555);
    const closing = tabs.requestClose({ type: 'tab', id: first });
    await question(first);
    await answer(first, 'save');
    const failure = await until('komunikat o błędzie', async () => {
        const text = await contents(first).executeJavaScript(`document.querySelector('.los-question')?.innerText`);
        return text && text.includes(tabs._strings().staysOpen) && text;
    });
    fs.chmodSync(locked, usual);
    const left = fs.readdirSync(FILES).filter((name) => name.endsWith('.tmp'));
    check(left.length === 0, `nieudany zapis nie zostawia pliku tymczasowego ${ left.join(', ') }`);
    await answer(first, 'cancel');
    check(await closing === false && both(), `nieudany zapis istniejącego pliku: „${ failure.split('\n')[0] }”`);
    await page(first, COMMON + `await write('2', 0, 0);`);

    // a cell still being typed into belongs to the document
    tabs._select(home, first);
    const typing = contents(first);
    await page(first, COMMON + `
        table.selection.setSelection(5, 0);
        await new Promise((resolve) => setTimeout(resolve, 300));
        table._beginEditing(false, '7');
        table._focusCell.value = '77';`);
    check(await typing.executeJavaScript(`document.querySelector('#spreadsheet')._editing`), 'komórka w trakcie edycji');
    const interrupted = tabs.requestClose({ type: 'tab', id: first });
    await question(first);
    await answer(first, 'cancel');
    await interrupted;
    check(await page(first, COMMON + `return ! table._editing && await read(0, 5) === 77`), 'rozpoczęta edycja komórki trafia do dokumentu przed pytaniem');
    await page(first, COMMON + `await model.undo();`);
    check(await page(first, COMMON + `return model.get('rowCount')`) === 4, 'jedno cofnięcie usuwa tę edycję');

    home.win.close();
    await question(first);
    await answer(first, 'all');
    await inFileMenu(second);
    await chooseFile(second, files[1]);
    await until('zamknięte okno', () => ! tabs.groups.includes(home), 15000);
    check(files.every((file) => fs.existsSync(file)), 'Zapisz wszystkie zapisuje oba dokumenty i zamyka okno');
    check(tabs._locate(control) !== null, 'drugie okno pozostaje otwarte');
    return { control, files };
}

async function testReopening({ control, files }) {
    log('\n== 5. Otwieranie z systemu i z menu Plik');
    const { group } = tabs._locate(control);
    const means = [ 5, 25 ];
    for (const [ i, file ] of files.entries()) {
        app.emit('open-file', { preventDefault() {} }, file);
        await until('otwarta karta', () => group.tabs.length === i + 2);
        const id = group.active;
        await ready(id);
        await until('wczytane dane', async () => (await page(id, COMMON + `return model.get('rowCount')`)) >= 4);
        await hasMean(id, means[i]);
        check(true, `ponownie otwarty plik ${ path.basename(file) }, średnia ${ means[i] }`);
        check( ! tabs._locate(id).tab.edited, 'otwarty plik nie ma niezapisanych zmian');
    }

    const [ , source ] = group.tabs.map((tab) => tab.id);
    tabs._select(group, source);
    await page(source, COMMON + `await write('6', 0, 0); await backstage.requestOpen({ path: ${ JSON.stringify(slashes(files[1])) } });`);
    await until('karta z menu Plik', () => group.tabs.length === 4);
    await ready(group.active);
    await gesture(group, source);
    const alert = await contents(source).executeJavaScript(`(() => {
        const alert = document.querySelector('jmv-headeralert');
        return !! alert && getComputedStyle(alert).display !== 'none' && alert.getBoundingClientRect().height > 0; })()`);
    check(group.active === source && ! alert, 'powrót do karty źródłowej bez fałszywego alarmu');

    // a document with analyses, analysed further without saving, moved
    await page(source, COMMON + `
        await instance.createAnalysis({ ns: 'jmv', name: 'descriptives', title: 'Druga' });
        const analysis = [ ...instance._analyses ].at(-1);
        await analysis.ready;
        analysis.setOptions({ vars: [ model.attributes.columns[0].name ] });`);
    await delay(3000);
    const before = await snapshot(source);
    log(`      okno przed: ${ JSON.stringify(geometry(source)) }`);
    const own = tabs.detach(source, { x: 500, y: 400 });
    await delay(300);
    await same(source, before, 'plik .omv z dodaną analizą przeniesiony bez zmian', { rounding: true });
    tabs.move(source, group, 0);
    await delay(300);
    await same(source, before, 'plik .omv wraca bez zmian');
    check( ! tabs.groups.includes(own), 'okno po przeniesionym pliku zamknięte');
    return source;
}

async function testQuit(source) {
    log('\n== 6. Zakończenie programu');
    app.quit();
    await question(source);
    await answer(source, 'cancel');
    await idle();
    check(tabs._locate(source) !== null, 'Zakończ → Anuluj zostawia program otwarty');
    check(messageBoxes.length === 0, 'bez systemowych okien z ostrzeżeniami');
    log(`\nWYNIK: ${ counts.ok } OK, ${ counts.failed } BŁĘDÓW`);
    fs.writeFileSync(path.join(OUT, 'wynik.json'), JSON.stringify(counts));
    process.on('exit', (code) => log(`Program zakończony (${ code })`));
    app.quit();
    await question(source);
    await answer(source, 'discard');
}

(async () => {
    log(`Electron ${ process.versions.electron }, ${ process.platform } ${ process.arch }, ${ new Date().toISOString() }`);
    await app.whenReady();
    for (const { bounds, workArea, scaleFactor } of screen.getAllDisplays())
        log(`      ekran: ${ JSON.stringify({ bounds, workArea, scaleFactor }) }`);
    const deadline = setTimeout(() => { log('BŁĄD  przekroczony czas 10 minut'); app.exit(3); }, 600000);
    deadline.unref();
    try {
        await until('pierwsza karta', () => tabs && tabs.groups.length === 1 && tabs.groups[0].tabs.length === 1, 60000);
        app.focus({ steal: true });
        const home = tabs.groups[0];
        const first = home.tabs[0].id;
        await ready(first);
        check(true, 'program startuje z jednym pustym arkuszem');
        const second = await newTab(home);
        // two sheets of their own for the moves, so that the rest starts blank
        const still = await newTab(home);
        const moving = await newTab(home);
        if ( ! await testTransfer(still, moving, home))
            throw new Error('Przenoszenie nie zachowuje dokumentu, dalsze próby pominięte');
        for (const id of [ still, moving ])
            tabs._removeTab(id);
        await testDocuments(first, second, home);
        await testBar(home);
        await testQuit(await testReopening(await testClosing(first, second, home)));
    }
    catch (e) {
        log(`BŁĄD  test przerwany: ${ e.stack }`);
        for (const [ i, group ] of (tabs ? tabs.groups : []).entries()) {
            await save(group.bar.webContents, `przerwany-${ i }-pasek`).catch(() => {});
            const tab = tabs._activeTab(group);
            if (tab)
                await save(tab.view.webContents, `przerwany-${ i }-dokument`).catch(() => {});
        }
        app.exit(1);
    }
})();
