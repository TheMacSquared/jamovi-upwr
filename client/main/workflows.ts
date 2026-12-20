// Docker pilot. Results, options, annotations and saving belong to the document.
import { h } from '../common/htmlelementcreator';
import type Instance from './instance';
import type { Analysis } from './analyses';
import type { RibbonView } from './ribbon';
import type { SplitPanel } from './splitpanel';
import type { ResultsView } from './results';
import { setupReview } from './review/panel';
import './workflows.css';

const examples = [
    ['Pszenica', 'Notatnik', '72 poletka · plon i wysokość'],
    ['Woda', 'Przewodnik', '60 pomiarów · dwa stanowiska'],
];
const steps = ['Pytanie', 'Zmienne', 'Wynik', 'Wniosek'];
const noteKey = 'results/desc/bottomText';

function button(text: string, action: () => void, style = '') {
    const el = h('button', { type: 'button', class: style }, text);
    el.onclick = action;
    return el;
}

function choice(label: string, items: string[], selected: string, change: (value: string) => void) {
    const select = h('select', { 'aria-label': label });
    for (const name of items)
        select.add(new Option(name || 'Bez podziału', name));
    select.value = selected;
    select.onchange = () => change(select.value);
    return h('label', {}, label, select);
}

export function setupWorkflows(instance: Instance, ribbon: RibbonView, split: SplitPanel, results: ResultsView) {
    const data = instance.dataSetModel();
    const analyses = instance.analyses();
    const panel = h('aside', { id: 'los-workflow', 'aria-label': 'Tryb pracy' });
    split.before(panel);
    const launcher = button('Tryby pracy', () => picker.showModal(), 'los-launch');
    ribbon.$header.querySelector('.jmv-ribbon-help')!.before(launcher);
    const reviewButton = h('button', { type: 'button', class: 'los-launch' }, 'Autorecenzja');
    launcher.after(reviewButton);
    const showReview = setupReview(instance, results, reviewButton);
    const picker = h('dialog', { id: 'los-picker', 'aria-label': 'Tryby pracy' },
        button('Zamknij', () => picker.close(), 'close'),
        h('small', {}, 'LOS-stat　 /　 Test w Dockerze'),
        h('h2', {}, 'Tryby pracy'),
        h('p', {}, 'Bieżący dokument'),
        button('Standardowy', () => switchMode('')),
        button('Notatnik', () => switchMode('Notatnik')),
        button('Przewodnik', () => switchMode('Przewodnik')),
        h('p', {}, 'Gotowe przykłady · dane symulowane · nowa karta'));
    for (const [file, mode, description] of examples) {
        picker.append(h('a', { href: '/#open?path=/usr/lib/jamovi/test-data/los-demo-' + file + '.omv&temp=true&title=los-demo-' + file,
            target: '_blank', rel: 'noopener' }, h('strong', {}, mode + ' · ' + file + '　↗'), description));
    }
    for (const [file, description] of [['Pszenica', 'ANOVA i korelacja Spearmana'], ['Woda', 'Dwie grupy i korelacja Pearsona']]) {
        const name = 'los-review-' + file;
        picker.append(h('a', { href: '/#open?path=/usr/lib/jamovi/test-data/' + name + '.omv&temp=true&title=' + name,
            target: '_blank', rel: 'noopener' }, h('strong', {}, 'Autorecenzja · ' + file + '　↗'), description));
    }
    document.body.append(picker);

    let mode = '';
    let previous = split.mode;
    let current: Analysis | undefined;
    let step = 0;
    let compare = true;
    let variable = '';
    let group = '';
    let busy = false;
    let follow: ResizeObserver | undefined;
    const drafts = new WeakMap<Analysis, string>();
    const blocks = () => Array.from(analyses).filter(a => a.hasUserOptions());
    const simple = (a?: Analysis): a is Analysis => {
        if (a?.ns !== 'jEksplor' || a.name !== 'ilosciowe' || !a.isReady || a.missingModule)
            return false;
        const values = a.options.getValues();
        return (values.vars?.length || 0) <= 1 && (values.splitBy?.length || 0) <= 1;
    };
    const columns = () => (data.attributes.columns || []).filter(c => !c.hidden && c.columnType !== 'none'
        && c.columnType !== 'filter' && c.measureType !== 'id');
    const measures = () => columns().filter(c => c.dataType === 'decimal' || c.dataType === 'integer').map(c => c.name);
    const factors = () => columns().filter(c => ['nominal', 'ordinal'].includes(c.measureType)).map(c => c.name);

    function locate(a?: Analysis) {
        follow?.disconnect();
        if (a)
            results.richView.resources[a.id]?.$container.scrollIntoView({ block: 'start' });
    }

    function choose(a?: Analysis) {
        current = a;
        const opts = simple(a) ? a.options.getValues() : {};
        variable = opts.vars?.[0] || measures()[0] || '';
        group = opts.splitBy?.[0] || factors().find(c => c !== variable) || '';
        compare = opts.vars?.length ? !!opts.splitBy?.length : !!group;
        step = 0;
    }

    function switchMode(next: string) {
        picker.close();
        if (next === mode)
            return;
        if (!mode)
            previous = split.mode;
        if (next)
            showReview(false);
        reviewButton.hidden = !!next;
        mode = next;
        launcher.textContent = mode || 'Tryby pracy';
        document.body.classList.toggle('los-working', !!mode);
        if (!mode) {
            follow?.disconnect();
            panel.replaceChildren();
            split.setMode(previous);
            return;
        }
        instance.set('selectedAnalysis', null);
        ribbon.model.set('selectedTab', 'analyses');
        split.setMode('results');
        const list = blocks();
        choose(list.find(simple) || (mode === 'Notatnik' ? list[0] : undefined));
        render();
        if (current)
            locate(current);
    }

    async function addBlock() {
        if (busy || !measures().includes(variable) || (compare && (!factors().includes(group) || variable === group)))
            return;
        const options = { vars: [variable], splitBy: compare ? [group] : [], box: compare, hist: !compare };
        busy = true;
        render();
        try {
            const a = await analyses.create({ name: 'ilosciowe', ns: 'jEksplor', title: 'Zmienne ilościowe',
                enabled: true, options: {} });
            await a.ready;
            // setOptions sends the first request with the whole specification.
            a.setOptions(options);
            current = a;
            if (mode === 'Przewodnik')
                step = 2;
            if (mode) {
                locate(a);
                // The placeholder is much shorter than the R plot.
                const container = results.richView.resources[a.id]?.$container;
                if (container) {
                    const observer = new ResizeObserver(() => {
                        if (current === a && mode)
                            container.scrollIntoView({ block: 'start' });
                        if (a.results?.status === 3)
                            observer.disconnect();
                    });
                    observer.observe(container);
                    follow = observer;
                }
            }
        }
        finally {
            busy = false;
            render();
        }
    }

    function fields() {
        const vars = measures();
        if (!vars.includes(variable))
            variable = vars[0] || '';
        const groups = factors().filter(c => c !== variable);
        if (!groups.includes(group))
            group = groups[0] || '';
        panel.append(choice('Pomiar', vars, variable, value => {
            variable = value;
            render();
        }));
        if (compare || mode === 'Notatnik')
            panel.append(choice('Podziel według', mode === 'Notatnik' ? ['', ...groups] : groups,
                compare ? group : '', value => { group = value; compare = !!value; render(); }));
        if (!variable || (compare && !group)) {
            panel.append(h('p', {}, 'Potrzebna jest zmienna liczbowa, a do porównania także osobna zmienna grupująca.'));
            return;
        }
        const original = simple(current) ? current.options.getValues() : {};
        const same = original.vars?.[0] === variable && (original.splitBy?.[0] || '') === (compare ? group : '');
        if (mode === 'Przewodnik' && same)
            panel.append(button('Pokaż wynik →', () => { step = 2; render(); locate(current); }, 'primary'));
        else {
            panel.append(button(busy ? 'Dodawanie…' : 'Dodaj analizę →', addBlock, 'primary'));
            if (!same && current)
                panel.append(h('p', {}, 'Nowa analiza pojawi się pod dotychczasowymi wynikami.'));
        }
    }

    function conclusion(a: Analysis) {
        const input = h('textarea', { rows: '4', 'aria-label': 'Wniosek', placeholder: 'Co pokazują dane?' });
        input.value = drafts.get(a) || '';
        input.oninput = () => drafts.set(a, input.value);
        const save = button('Dopisz pod tabelą', () => {
            const text = input.value.trim();
            if (!text || analyses.get(a.id) !== a)
                return;
            const old = a.options.getValues()[noteKey]?.ops || [];
            a.setOptions({ [noteKey]: { ops: [...old, { insert: text + '\n' }] } });
            a.annotationChanged(panel, noteKey);
            drafts.delete(a);
            input.value = '';
            locate(a);
            save.textContent = 'Dopisano ✓';
        });
        panel.append(h('label', {}, 'Wniosek', input), save, h('p', {}, 'Aby zachować raport z wnioskami, wybierz ☰ → Zapisz jako i format .omv.'));
    }

    function render() {
        if (!mode)
            return;
        panel.replaceChildren(h('small', {}, 'LOS-stat　 /　 Test w Dockerze'), h('h2', {}, mode));
        panel.dataset.mode = mode;
        const list = blocks();
        if (current && !list.includes(current))
            choose(list.find(simple));
        if (mode === 'Notatnik') {
            panel.append(h('p', {}, 'Spis analiz'));
            list.forEach((a, i) => {
                const values = a.options?.getValues();
                const title = a.options?.getHeading() || (simple(a) && values.vars?.[0]) || a.results?.title || a.name;
                panel.append(button(/^\d+ · /.test(title) ? title : (i + 1) + '.　' + title, () => {
                    choose(a); render(); locate(a);
                }, current === a ? 'active' : ''));
            });
            if (simple(current)) {
                const a = current;
                const opts = a.options.getValues();
                panel.append(h('h3', {}, 'Wykresy w tym bloku'));
                for (const [key, title] of [['box', 'Pudełkowy'], ['hist', 'Histogram']]) {
                    const check = h('input', { type: 'checkbox' });
                    check.checked = !!opts[key];
                    check.onchange = () => { a.setOptions({ [key]: check.checked }); locate(a); };
                    panel.append(h('label', {}, check, title));
                }
                conclusion(a);
            }
            panel.append(h('h3', {}, 'Nowy blok opisowy'));
            fields();
        }
        else {
            panel.append(h('small', {}, 'Krok ' + (step + 1) + ' z 4　·　' + steps[step]),
                h('div', { class: 'los-steps' }, ...steps.map((title, i) =>
                    h('span', { class: i <= step ? 'done' : '', title }, String(i + 1)))));
            if (step === 0) {
                panel.append(h('h3', {}, 'Co chcesz opisać?'));
                for (const [i, title] of ['Całą próbę', 'Różnice między grupami'].entries())
                    panel.append(button(title, () => { compare = !!i; step = 1; render(); }, compare === !!i ? 'active' : ''));
                panel.append(h('p', {}, 'Ćwiczenie dotyczy opisu próby. Nie rozstrzyga o istotności różnic w populacji.'));
            }
            else if (step === 1)
                fields();
            else if (simple(current)) {
                panel.append(h('h3', {}, variable + (compare ? ' · grupy wg zmiennej „' + group + '”' : ' · cała próba')));
                if (step === 2) {
                    panel.append(h('p', {}, compare ? 'Porównaj położenie i rozrzut wyników w grupach. Czy zakresy obserwacji się pokrywają?' :
                        'Porównaj średnią z medianą. Jak wygląda rozkład obserwacji?'),
                        button('Przejdź do wyniku', () => locate(current)),
                        button('Sformułuj wniosek →', () => { step = 3; render(); }, 'primary'));
                }
                else
                    conclusion(current);
            }
            if (step)
                panel.append(button('← Wstecz', () => { step--; render(); }));
        }
        panel.append(h('hr'), button('Arkusz i pełne opcje', () => switchMode('')), button('Zmień tryb lub przykład', () => picker.showModal()));
    }

    analyses.on('analysisDeleted', render);
    data.on('columnsChanged columnsInserted columnsDeleted', render);
    ribbon.addEventListener('tabSelected', event => {
        if (mode && event instanceof CustomEvent && event.detail.tabName !== 'file')
            switchMode('');
    });
    instance.on('change:selectedAnalysis', () => {
        if (mode && instance.get('selectedAnalysis'))
            switchMode('');
    });

    const demo = examples.find(([name]) => instance.get('title') === 'los-demo-' + name);
    if (['los-review-Pszenica', 'los-review-Woda'].includes(instance.get('title') || ''))
        Promise.all(blocks().map(a => a.ready)).then(() => showReview(true));
    if (demo)
        Promise.all(blocks().map(a => a.ready)).then(() => switchMode(demo[1]));
}
