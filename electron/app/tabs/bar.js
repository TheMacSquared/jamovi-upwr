'use strict';

// The page of the tab bar. It draws the state it is sent (render) and reports
// what the user did; the documents and windows belong to manager.js

const { widths, insertionIndex } = window.tabLogic;
const $ = (selector) => document.querySelector(selector);

const root = document.documentElement;
const nav = $('nav');
const grip = $('#grip');
const DRAG_THRESHOLD = 7;

let state = null;
let drag = null;

function fit() {
    if (state === null || drag || nav.children.length === 0)
        return;
    const space = window.innerWidth - nav.offsetLeft - $('#controls').offsetWidth
        - $('#add').offsetWidth - parseFloat(getComputedStyle(grip).minWidth);
    const { compact, wide, narrow } = widths(space, nav.children.length);
    nav.classList.toggle('compact', compact);
    for (const tab of nav.children) {
        const selected = tab.getAttribute('aria-selected') === 'true';
        tab.style.width = `${ (compact && ! selected ? narrow : wide) - 3 }px`;
    }
    const current = nav.querySelector('[aria-selected=true]');
    if (current)
        current.scrollIntoView({ block: 'nearest', inline: 'nearest' });
}

// asked by the main process when a tab is dropped on this bar
function insertion(x) {
    return insertionIndex([ ...nav.children ].map((tab) => tab.getBoundingClientRect()), x);
}
window.insertion = insertion;

function endDrag() {
    drag = null;
    $('#hint').style.display = 'none';
    render(state);
}

function createTab({ id, title, edited }, index) {
    const { strings, active } = state;

    const tab = document.createElement('div');
    tab.className = edited ? 'tab dirty' : 'tab';

    const pick = document.createElement('button');
    pick.className = 'pick';
    pick.dataset.id = id;
    pick.title = edited ? `${ title } • ${ strings.unsaved }` : title;
    pick.setAttribute('aria-label', pick.title);
    pick.setAttribute('role', 'tab');
    pick.setAttribute('aria-selected', id === active);
    tab.setAttribute('aria-selected', id === active);

    const number = document.createElement('span');
    number.className = 'num';
    number.textContent = index + 1;
    const name = document.createElement('span');
    name.className = 'name';
    name.textContent = title;
    pick.append(number, name);
    tab.append(pick);

    if (id === active) {
        const close = document.createElement('button');
        close.className = 'close';
        close.title = strings.closeTab;
        close.setAttribute('aria-label', strings.closeTab);
        close.textContent = '×';
        close.onclick = () => window.tabBar.send('close', id);
        tab.append(close);
    }

    const moved = (event) => Math.hypot(event.clientX - drag.x, event.clientY - drag.y) >= DRAG_THRESHOLD;

    pick.onpointerdown = (event) => {
        if (event.button !== 0 || drag)
            return;
        pick.setPointerCapture(event.pointerId);
        drag = { id, x: event.clientX, y: event.clientY, moved: false };
    };
    pick.onpointermove = (event) => {
        if (drag?.id !== id || ( ! drag.moved && ! moved(event)))
            return;
        drag.moved = true;
        pick.style.transform = `translateX(${ event.clientX - drag.x }px)`;
        pick.style.zIndex = 1;
        pick.classList.add('dragged');
        const outside = event.clientY >= window.innerHeight || event.clientY < 0;
        $('#hint').style.display = outside ? 'flex' : 'none';
    };
    pick.onpointerup = (event) => {
        if (drag?.id !== id)
            return;
        // the main process reads the pointer's position on the screen itself,
        // which holds across displays of a different scale
        window.tabBar.send(drag.moved || moved(event) ? 'drop' : 'select', id);
        endDrag();
    };
    pick.onpointercancel = pick.onlostpointercapture = () => {
        if (drag?.id === id)
            endDrag();
    };
    pick.onclick = (event) => {
        if (event.detail === 0)  // keyboard
            window.tabBar.send('select', id);
    };
    return tab;
}

function render(next) {
    state = next;
    if (state === null || drag)
        return;
    const { strings } = state;

    root.lang = state.language;
    root.dataset.tone = state.tone;
    root.dataset.os = state.os;
    root.dataset.fullscreen = state.fullscreen;
    root.dataset.maximized = state.maximized;

    nav.setAttribute('aria-label', strings.documents);
    for (const [ selector, text ] of [
        [ '#add', strings.newTab ],
        [ '#minimize', strings.minimize ],
        [ '#maximize', strings.maximize ],
        [ '#close-window', strings.closeWindow ],
    ]) {
        $(selector).title = text;
        $(selector).setAttribute('aria-label', text);
    }
    $('#hint').textContent = strings.dropHint;
    $('#alert span').textContent = strings.stateUnknown;
    $('#alert button').textContent = strings.ok;

    nav.replaceChildren(...state.tabs.map(createTab));
    fit();
}

$('#add').onclick = () => window.tabBar.send('new');
$('#minimize').onclick = () => window.tabBar.send('minimize');
$('#maximize').onclick = () => window.tabBar.send('maximize');
$('#close-window').onclick = () => window.tabBar.send('close-window');
$('#alert button').onclick = () => $('#alert').style.display = 'none';

window.onkeydown = (event) => {
    if (event.key !== 'Escape')
        return;
    if (drag)
        endDrag();
    $('#alert').style.display = 'none';
};
window.onresize = fit;
nav.onwheel = (event) => {
    if (Math.abs(event.deltaY) > Math.abs(event.deltaX))
        nav.scrollLeft += event.deltaY;
};
document.oncontextmenu = () => false;

window.tabBar.onRender(render);
window.tabBar.onUnavailable(() => $('#alert').style.display = 'flex');
window.tabBar.send('ready');
