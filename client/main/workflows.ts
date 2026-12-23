// Results, options, annotations and saving belong to the document.
import { h } from '../common/htmlelementcreator';
import type Instance from './instance';
import type { Analysis } from './analyses';
import type { RibbonView } from './ribbon';
import type { SplitPanel } from './splitpanel';
import type { ResultsView } from './results';
import type { ReviewPanel } from './review/panel';
import { addBlocks, itemParts, itemText, noteKey, splitItem, splitText, withComment, type FlowItem } from './flow';

function button(text: string, action: () => void, style = '') {
    const el = h('button', { type: 'button', class: style }, text);
    el.onclick = action;
    return el;
}

export function setupWorkflows(instance: Instance, ribbon: RibbonView, split: SplitPanel, results: ResultsView,
        review: ReviewPanel) {
    const analyses = instance.analyses();
    const body = h('div', { class: 'los-panel-body' });
    const panel = h('aside', { id: 'los-workflow', 'aria-label': 'Tryb pracy' },
        h('div', { class: 'los-panel-header' }, h('h2', {}, 'Notatnik')), body);
    split.before(panel);
    const launcher = h('div', { class: 'los-launch', role: 'group', 'aria-label': 'Tryb pracy' });
    const modes = ['', 'Notatnik'];
    const items = modes.map(value => {
        const item = button(value || 'Standardowy', () => switchMode(value));
        item.setAttribute('aria-pressed', String(!value));
        launcher.append(item);
        return item;
    });
    ribbon.$header.querySelector('.jmv-ribbon-help')!.before(launcher);
    let mode = '';
    let previous = split.mode;
    // key of an analysis or a block of text
    let current: string | undefined;
    // Only the current item can show its options, directly below its title.
    let expanded = true;
    const drafts = new WeakMap<Analysis, string>();
    // Refreshes the marks in place, as a full render would take the focus from the text field.
    let updateMarks: (() => void)[] = [];
    const refreshMarks = () => updateMarks.forEach(update => update());
    const flow = () => analyses.flow();
    const keyOf = (a: unknown) => a && typeof a === 'object' && 'id' in a ? 'a' + a.id : undefined;
    // Text for new blocks, kept while the panel is rebuilt.
    let adding = false;
    let newText = '';
    let everyLine: boolean | undefined;
    const title = (a: Analysis) => a.options?.getHeading() || a.results?.title || a.name;
    // Tells apart analyses of the same type. Columns created by the analysis are left out.
    const variables = (a: Analysis): string[] => {
        const outputs = new Set(a.options?.getAssignedOutputs());
        return (a.options?.getAssignedColumns() || []).filter(name => name && !outputs.has(name));
    };
    const note = (a: Analysis) => a.dependents.find(child => child.name === 'empty');
    const label = (item: FlowItem) => item.analysis ? title(item.analysis) : itemText(item);
    // Blocks of text stored below the analysis are not its comment.
    const hasNote = (a: Analysis) => !!itemText(flow().find(item => item.analysis === a)!) || [a, note(a)].some(item =>
        Object.entries(item?.options?.getValues() || {}).some(([key, value]) =>
            !(item !== a && key === noteKey) && /^results\/.*\/(topText|bottomText)$/.test(key) &&
            (value as any)?.ops?.some((op: { insert: unknown }) => typeof op.insert === 'string' && op.insert.trim())));

    function locate(a?: Analysis) {
        if (a)
            results.richView.resources[a.id]?.$container.scrollIntoView({ block: 'start' });
    }

    // Keep a title where it was clicked although the options above it have closed,
    // then bring as much of its own options into view as fits.
    function reveal(top?: number) {
        const item = panel.querySelector('[aria-current]')?.closest('.los-toc-item');
        if (!item)
            return;
        if (top !== undefined)
            body.scrollTop += item.getBoundingClientRect().top - top;
        const view = body.getBoundingClientRect();
        const box = item.getBoundingClientRect();
        if (box.top < view.top)
            body.scrollTop += box.top - view.top;
        else if (box.bottom > view.bottom)
            body.scrollTop += Math.min(box.bottom - view.bottom, box.top - view.top);
    }

    function switchMode(next: string) {
        if (next === mode)
            return;
        if (!mode)
            previous = split.mode;
        mode = next;
        items.forEach((item, index) => item.setAttribute('aria-pressed', String(modes[index] === mode)));
        document.body.classList.toggle('los-working', !!mode);
        if (!mode) {
            body.replaceChildren();
            split.setMode(previous);
            return;
        }
        const selected = instance.get('selectedAnalysis');
        instance.set('selectedAnalysis', null);
        ribbon.model.set('selectedTab', 'analyses');
        split.setMode('results');
        const list = flow();
        current = (list.find(item => item.key === keyOf(selected)) || list.find(item => item.key === current) || list[0])?.key;
        expanded = true;
        render();
        reveal();
        locateItem(list.find(item => item.key === current));
    }

    const locateItem = (item?: FlowItem) => locate(item?.analysis || item?.slot);

    function entry(entryItem: FlowItem, index: number, count: number, numbered: boolean) {
        const { key, analysis: a } = entryItem;
        const name = label(entryItem);
        const row = h('div', { class: 'los-toc-row' });
        const item = h('div', { class: a ? 'los-toc-item' : 'los-toc-item los-toc-text' }, row);
        const open = current === key && expanded;
        let moved = false;
        const select = button(numbered ? (index + 1) + '. ' + name : name, () => {
            if (moved) {
                moved = false;
                return;
            }
            const top = item.getBoundingClientRect().top;
            expanded = !open;
            current = key;
            render();
            reveal(top);
            panel.querySelector<HTMLButtonElement>('[aria-current]')?.focus({ preventScroll: true });
            if (expanded)
                locateItem(entryItem);
        }, 'los-toc-title');
        select.setAttribute('aria-expanded', String(open));
        if (current === key)
            select.setAttribute('aria-current', 'true');
        const marks = h('span');
        const mark = (icon: string, label: string) => h('span', { title: label, role: 'img', 'aria-label': label }, ' ' + icon);
        const update = () => a && marks.replaceChildren(
            ...hasNote(a) ? [mark('✓', 'Analiza ma komentarz')] : [],
            ...drafts.get(a)?.trim() ? [mark('✎', 'Szkic niedopisany do raportu')] : []);
        update();
        updateMarks.push(update);
        select.append(marks);
        const names = a ? variables(a).join(', ') : '';
        if (names)
            select.append(h('span', { class: 'los-toc-variables', title: names }, names));
        const move = (offset: number, icon: string, label: string) => {
            const control = button(icon, () => instance.moveItem(key, index + offset));
            control.title = label;
            control.setAttribute('aria-label', label + ' — ' + name.slice(0, 80));
            control.disabled = index + offset < 0 || index + offset >= count;
            return control;
        };
        if (count > 1) {
            select.title = 'Kliknij, aby rozwinąć lub zwinąć opcje. Przeciągnij, aby zmienić kolejność.';
            let startY = 0;
            let target: HTMLElement | null = null;
            select.onpointerdown = event => {
                if (event.button !== 0 || !event.isPrimary)
                    return;
                moved = false;
                startY = event.clientY;
                select.setPointerCapture(event.pointerId);
            };
            select.onpointermove = event => {
                if (!select.hasPointerCapture(event.pointerId) || Math.abs(event.clientY - startY) < 4 && !moved)
                    return;
                moved = true;
                const bounds = body.getBoundingClientRect();
                if (event.clientY < bounds.top + 32)
                    body.scrollTop -= 14;
                if (event.clientY > bounds.bottom - 32)
                    body.scrollTop += 14;
                target?.classList.remove('drop-target');
                target = document.elementFromPoint(event.clientX, event.clientY)?.closest<HTMLElement>('.los-toc-item') || null;
                if (target !== item)
                    target?.classList.add('drop-target');
            };
            select.onpointerup = event => {
                if (!select.hasPointerCapture(event.pointerId) || !moved)
                    return;
                const hit = document.elementFromPoint(event.clientX, event.clientY)?.closest('.los-toc-item');
                if (!hit) return;
                const destination = Array.from(panel.querySelectorAll('.los-toc-item')).indexOf(hit);
                if (destination >= 0 && destination !== index)
                    instance.moveItem(key, destination);
            };
            select.onlostpointercapture = () => {
                target?.classList.remove('drop-target');
                target = null;
            };
        }
        row.append(select, move(-1, '↑', 'Przenieś wyżej'), move(1, '↓', 'Przenieś niżej'));
        if (open)
            item.append(details(entryItem));
        body.append(item);
    }

    function details(item: FlowItem) {
        const a = item.analysis;
        const box = h('div', { class: 'los-toc-details', role: 'group', 'aria-label': label(item).slice(0, 80) });
        if (a && a.isReady && !a.missingModule && (!a.arbitraryCode || a.enabled)) {
            const rename = button('Zmień tytuł', () => {
                const field = h('input', { type: 'text', 'aria-label': 'Tytuł analizy' });
                field.value = title(a);
                const save = button('Zapisz tytuł', () => {
                    const name = field.value.trim();
                    if (!name || name === title(a)) {
                        render();
                        return;
                    }
                    a.setOptions({ 'results//heading': name });
                    a.annotationChanged(panel, 'results//heading');
                    a.updateHeading();
                });
                field.onkeydown = event => {
                    if (event.key === 'Enter')
                        save.click();
                    if (event.key === 'Escape')
                        render();
                };
                rename.replaceWith(field, save, button('Anuluj', render));
                field.select();
            });
            box.append(rename);
        }
        if (a) {
            conclusion(a, box);
            box.append(button('Otwórz ustawienia analizy', () => {
                switchMode('');
                instance.set('selectedAnalysis', a);
            }));
        }
        box.append(button('Dodaj analizę poniżej', () => {
            switchMode('');
            instance.set('insertBelow', item.key);
        }));
        const parts = itemParts(item);
        if (a ? parts > 0 : parts > 1) {
            const split = button(a ? 'Zamień komentarz na bloki tekstu' : 'Podziel na bloki', () => instance.arrange(splitItem(item.key)));
            split.title = 'Każdy akapit stanie się osobnym blokiem, pod którym można umieścić analizę.';
            box.append(split);
        }
        return box;
    }

    function textForm() {
        const open = button('Dodaj tekst', () => {
            adding = true;
            render();
            const field = panel.querySelector<HTMLTextAreaElement>('.los-toc-add textarea');
            field?.focus();
            field?.scrollIntoView({ block: 'nearest' });
        });
        if (!adding)
            return open;
        const input = h('textarea', { rows: '7', placeholder: 'Wklej lub wpisz tekst, na przykład treść zadań…' });
        input.value = newText;
        const lines = h('input', { type: 'checkbox' });
        const count = h('p', { role: 'status' });
        const close = () => {
            adding = false;
            newText = '';
            everyLine = undefined;
            render();
        };
        const add = button('Dodaj do raportu', async () => {
            const texts = splitText(newText, lines.checked);
            add.disabled = true;
            if (await instance.arrange(addBlocks(texts)))
                close();
            else
                update();
        }, 'primary');
        const update = () => {
            newText = input.value;
            // Until chosen by hand: text without blank lines is split at every line.
            lines.checked = everyLine ?? !/\n[^\S\n]*\n/.test(newText.replace(/\r\n?/g, '\n').trim());
            const blocks = splitText(newText, lines.checked).length;
            count.textContent = 'Liczba bloków: ' + blocks + '. Analizę można umieścić pod każdym z nich.';
            add.disabled = !blocks;
        };
        input.oninput = update;
        lines.onchange = () => {
            everyLine = lines.checked;
            update();
        };
        update();
        return h('div', { class: 'los-toc-add' }, h('label', {}, 'Nowy tekst', input),
            h('label', { class: 'los-toc-check' }, lines, 'Każda linia to osobny blok'), count, add, button('Anuluj', close));
    }

    function conclusion(a: Analysis, box: HTMLElement) {
        // The trailing annotation travels with the result. Legacy files
        // without one can still use the analysis-level annotation.
        const target = note(a) || a;
        if (!target.isReady || target.missingModule || (target.arbitraryCode && !target.enabled))
            return;
        const input = h('textarea', { rows: '5', placeholder: 'Wpisz własną interpretację…' });
        input.value = drafts.get(a) || '';
        const save = button('Dopisz do raportu', () => {
            const text = input.value.trim();
            if (!text || analyses.get(target.id) !== target)
                return;
            drafts.delete(a);
            target.setOptions({ [noteKey]: withComment(target, text) });
            target.annotationChanged(panel, noteKey);
            render();
            locate(target);
            panel.querySelector('[role=status]')!.textContent = 'Dopisano. Zapisz dokument .omv, aby zachować wniosek.';
        }, 'primary');
        save.disabled = !input.value.trim();
        input.oninput = () => {
            drafts.set(a, input.value);
            refreshMarks();
            save.disabled = !input.value.trim();
        };
        box.append(h('label', {}, 'Wniosek do analizy', input), save,
            h('p', { role: 'status' }, 'Szkic pozostaje w tej karcie do chwili dopisania do raportu.'));
    }

    function render() {
        if (!mode)
            return;
        updateMarks = [];
        body.replaceChildren();
        const list = flow();
        if (current && !list.some(item => item.key === current)) {
            current = undefined;
            expanded = false;
        }
        current ||= list[0]?.key;
        if (!current)
            body.append(h('p', {}, 'Wróć do analiz, aby utworzyć pierwszy wynik, lub dodaj tekst.'));
        else {
            body.append(h('h3', {}, 'Spis treści'));
            // Text often has numbers of its own.
            const numbered = list.every(item => item.analysis);
            list.forEach((item, i) => entry(item, i, list.length, numbered));
            const shown = list.find(item => item.key === current)?.analysis;
            if (shown)
                review.follow(shown);
        }
        body.append(textForm(), h('hr'), button('Wróć do analiz', () => switchMode('')));
    }

    // The review and the table of contents show the same analysis.
    review.onPick = a => {
        if (!mode)
            return false;
        if (flow().some(item => item.analysis === a)) {
            current = keyOf(a);
            expanded = true;
            render();
            reveal();
        }
        locate(a);
        return true;
    };

    analyses.on('analysisCreated analysisDeleted analysisHeadingChanged', render);
    // Text written in the results can arrive after the notebook has been opened.
    analyses.on('analysisAnnotationChanged analysisOptionsChanged', refreshMarks);
    analyses.on('analysesReordered', (id: number) => {
        if (!mode)
            return;
        const moved = keyOf(analyses.get(id)) || current;
        // Moving another analysis keeps the list compact. Drafts are kept.
        if (moved !== current)
            expanded = false;
        current = moved;
        render();
        panel.querySelector<HTMLButtonElement>('[aria-current]')?.focus();
        locateItem(flow().find(item => item.key === current));
    });
    ribbon.addEventListener('tabSelected', event => {
        if (mode && event instanceof CustomEvent && event.detail.tabName !== 'file')
            switchMode('');
    });
    // Shows where the next analysis goes, as it is chosen in the ribbon.
    const target = h('span');
    const insertion = h('div', { class: 'los-insert', role: 'status', hidden: '' }, target);
    const cancel = button('×', () => instance.set('insertBelow', null));
    cancel.title = 'Anuluj wybór miejsca';
    cancel.setAttribute('aria-label', cancel.title);
    insertion.append(cancel);
    launcher.before(insertion);
    instance.on('change:insertBelow', () => {
        const item = flow().find(item => item.key === instance.get('insertBelow'));
        insertion.hidden = !item;
        target.textContent = item ? 'Nowa analiza pod: ' + label(item) : '';
        target.title = target.textContent;
    });
    instance.on('change:selectedAnalysis', () => {
        if (mode && instance.get('selectedAnalysis'))
            switchMode('');
    });
}
