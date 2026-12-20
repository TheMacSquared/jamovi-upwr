// Docker pilot. Results, options, annotations and saving belong to the document.
import { h } from '../common/htmlelementcreator';
import type Instance from './instance';
import type { Analysis } from './analyses';
import type { RibbonView } from './ribbon';
import type { SplitPanel } from './splitpanel';
import type { ResultsView } from './results';

const noteKey = 'results//topText';

function button(text: string, action: () => void, style = '') {
    const el = h('button', { type: 'button', class: style }, text);
    el.onclick = action;
    return el;
}

export function setupWorkflows(instance: Instance, ribbon: RibbonView, split: SplitPanel, results: ResultsView,
        reviewButton: HTMLButtonElement, showReview: (open: boolean) => void) {
    const analyses = instance.analyses();
    const panel = h('aside', { id: 'los-workflow', 'aria-label': 'Tryb pracy' });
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
    let current: Analysis | undefined;
    const drafts = new WeakMap<Analysis, string>();
    const blocks = () => analyses.movable();
    const title = (a: Analysis) => a.options?.getHeading() || a.results?.title || a.name;
    const note = (a: Analysis) => a.dependents.find(child => child.name === 'empty');
    const hasNote = (a: Analysis) => [a, note(a)].some(item =>
        Object.entries(item?.options?.getValues() || {}).some(([key, value]) =>
            /^results\/.*\/(topText|bottomText)$/.test(key) &&
            (value as any)?.ops?.some((op: { insert: unknown }) => typeof op.insert === 'string' && op.insert.trim())));

    function locate(a?: Analysis) {
        if (a)
            results.richView.resources[a.id]?.$container.scrollIntoView({ block: 'start' });
    }

    function switchMode(next: string) {
        if (next === mode)
            return;
        if (!mode)
            previous = split.mode;
        if (next)
            showReview(false);
        reviewButton.hidden = !!next;
        mode = next;
        items.forEach((item, index) => item.setAttribute('aria-pressed', String(modes[index] === mode)));
        document.body.classList.toggle('los-working', !!mode);
        if (!mode) {
            panel.replaceChildren();
            split.setMode(previous);
            return;
        }
        const selected = instance.get('selectedAnalysis');
        instance.set('selectedAnalysis', null);
        ribbon.model.set('selectedTab', 'analyses');
        split.setMode('results');
        const list = blocks();
        current = list.find(a => a === selected) || list.find(a => a === current) || list[0];
        render();
        if (current)
            locate(current);
    }

    function entry(a: Analysis, index: number, count: number) {
        const row = h('div', { class: 'los-toc-row' });
        let moved = false;
        const select = button((index + 1) + '. ' + title(a), () => {
            if (moved) {
                moved = false;
                return;
            }
            current = a;
            render();
            locate(a);
        }, 'los-toc-title');
        if (current === a)
            select.setAttribute('aria-current', 'true');
        if (hasNote(a)) {
            const mark = h('span', { title: 'Analiza ma komentarz', 'aria-label': 'Analiza ma komentarz' }, ' ✓');
            select.append(mark);
        }
        const move = (offset: number, icon: string, label: string) => {
            const control = button(icon, () => {
                current = a;
                instance.moveAnalysis(a.id, index + offset);
            });
            control.title = label;
            control.setAttribute('aria-label', label + ' — ' + title(a));
            control.disabled = index + offset < 0 || index + offset >= count;
            return control;
        };
        if (count > 1) {
            select.title = 'Wybierz analizę lub przeciągnij, aby zmienić kolejność';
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
                const bounds = panel.getBoundingClientRect();
                if (event.clientY < bounds.top + 32)
                    panel.scrollTop -= 14;
                if (event.clientY > bounds.bottom - 32)
                    panel.scrollTop += 14;
                target?.classList.remove('drop-target');
                target = document.elementFromPoint(event.clientX, event.clientY)?.closest<HTMLElement>('.los-toc-row') || null;
                if (target !== row)
                    target?.classList.add('drop-target');
            };
            select.onpointerup = event => {
                if (!select.hasPointerCapture(event.pointerId) || !moved)
                    return;
                const hit = document.elementFromPoint(event.clientX, event.clientY)?.closest('.los-toc-row');
                if (!hit) return;
                const destination = Array.from(panel.querySelectorAll('.los-toc-row')).indexOf(hit);
                if (destination >= 0 && destination !== index)
                    instance.moveAnalysis(a.id, destination);
            };
            select.onlostpointercapture = () => {
                target?.classList.remove('drop-target');
                target = null;
            };
        }
        row.append(select, move(-1, '↑', 'Przenieś wyżej'), move(1, '↓', 'Przenieś niżej'));
        panel.append(row);
    }

    function conclusion(a: Analysis) {
        // The trailing annotation travels with the result. Legacy files
        // without one can still use the analysis-level annotation.
        const target = note(a) || a;
        if (!target.isReady || target.missingModule || (target.arbitraryCode && !target.enabled))
            return;
        const input = h('textarea', { rows: '5', 'aria-label': 'Wniosek', placeholder: 'Wpisz własną interpretację…' });
        input.value = drafts.get(a) || '';
        const save = button('Dopisz do raportu', () => {
            const text = input.value.trim();
            if (!text || analyses.get(target.id) !== target)
                return;
            const old = target.options.getValues()[noteKey]?.ops || [];
            drafts.delete(a);
            target.setOptions({ [noteKey]: { ops: [...old, { insert: text + '\n' }] } });
            target.annotationChanged(panel, noteKey);
            render();
            locate(target);
            panel.querySelector('[role=status]')!.textContent = 'Dopisano. Zapisz dokument .omv, aby zachować wniosek.';
        }, 'primary');
        save.disabled = !input.value.trim();
        input.oninput = () => {
            drafts.set(a, input.value);
            save.disabled = !input.value.trim();
        };
        panel.append(h('h3', {}, 'Wniosek do analizy'), h('label', {}, title(a), input), save,
            h('p', { role: 'status' }, 'Szkic pozostaje w tej karcie do chwili dopisania do raportu.'));
    }

    function render() {
        if (!mode)
            return;
        panel.replaceChildren(h('h2', {}, 'Notatnik'));
        const list = blocks();
        if (!current || !list.includes(current))
            current = list[0];
        if (!current)
            panel.append(h('p', {}, 'Wróć do analiz, aby utworzyć pierwszy wynik.'));
        else {
            panel.append(h('h3', {}, 'Spis treści'));
            list.forEach((a, i) => entry(a, i, list.length));
            const selected = current;
            if (selected.isReady && !selected.missingModule && (!selected.arbitraryCode || selected.enabled)) {
                const rename = button('Zmień tytuł', () => {
                    const field = h('input', { type: 'text', 'aria-label': 'Tytuł analizy' });
                    field.value = title(selected);
                    const save = button('Zapisz tytuł', () => {
                        const name = field.value.trim();
                        if (!name || name === title(selected)) {
                            render();
                            return;
                        }
                        selected.setOptions({ 'results//heading': name });
                        selected.annotationChanged(panel, 'results//heading');
                        selected.updateHeading();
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
                panel.append(rename);
            }
            conclusion(selected);
            panel.append(button('Otwórz ustawienia analizy', () => {
                switchMode('');
                instance.set('selectedAnalysis', selected);
            }));
        }
        panel.append(h('hr'), button('Wróć do analiz', () => switchMode('')));
    }

    analyses.on('analysisCreated analysisDeleted analysisHeadingChanged', render);
    analyses.on('analysesReordered', (id: number) => {
        if (!mode)
            return;
        current = analyses.get(id) || current;
        render();
        panel.querySelector<HTMLButtonElement>('[aria-current]')?.focus();
        locate(current);
    });
    ribbon.addEventListener('tabSelected', event => {
        if (mode && event instanceof CustomEvent && event.detail.tabName !== 'file')
            switchMode('');
    });
    instance.on('change:selectedAnalysis', () => {
        if (mode && instance.get('selectedAnalysis'))
            switchMode('');
    });
}
