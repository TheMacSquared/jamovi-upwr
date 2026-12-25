// @vitest-environment jsdom

import { beforeEach, describe, expect, it, vi } from 'vitest';
import { setupWorkflows } from '../workflows';
import { readFlow } from '../flow';

function analysis(id: number, name: string) {
    const values: Record<string, any> = {};
    return {
        id, name, isReady: true, dependents: [], columns: [] as string[], outputs: [] as string[],
        options: { getHeading: () => values['results//heading'] || name, getValues: () => values,
            getAssignedColumns(): string[] { return list.find(a => a.id === id)!.columns; },
            getAssignedOutputs(): string[] { return list.find(a => a.id === id)!.outputs; } },
        setOptions: (changes: object) => Object.assign(values, changes),
        annotationChanged: vi.fn(),
        updateHeading: vi.fn(),
    };
}

let list: ReturnType<typeof analysis>[];
let handlers: Record<string, (...args: any[]) => void>;
let selected: unknown;
let insertBelow: unknown;
let arranged: any[];
let review: { follow: ReturnType<typeof vi.fn>, onPick?: (a: any) => boolean };

const panel = () => document.getElementById('los-workflow')!;
const titles = () => Array.from(panel().querySelectorAll<HTMLButtonElement>('.los-toc-title'));
const items = () => Array.from(panel().querySelectorAll('.los-toc-item'));
const openItems = () => items().flatMap((item, i) => item.querySelector('.los-toc-details') ? [i] : []);
const action = (text: string) =>
    Array.from(document.querySelectorAll('button')).find(b => b.textContent === text)!;

function write(text: string) {
    const input = panel().querySelector<HTMLTextAreaElement>('.los-toc-add textarea') || panel().querySelector('textarea')!;
    input.value = text;
    input.dispatchEvent(new Event('input'));
}

beforeEach(() => {
    Element.prototype.scrollIntoView = vi.fn();
    document.body.innerHTML = '<header><button class="jmv-ribbon-help"></button></header><div id="split"></div>';
    list = ['A', 'B', 'C'].map((name, i) => analysis(i + 1, name));
    handlers = {};
    selected = null;
    const analyses = {
        flow: () => readFlow(list as any),
        get: (id: number) => list.find(a => a.id === id),
        on: (names: string, fn: () => void) => names.split(' ').forEach(name => handlers[name] = fn),
    };
    const instance = {
        analyses: () => analyses,
        get: () => selected,
        set: (name: string, value: unknown) => name === 'insertBelow' ? insertBelow = value : selected = value,
        on: vi.fn(),
        moveItem: (key: string, target: number) => {
            const id = Number(key.slice(1));
            const from = list.findIndex(a => a.id === id);
            list.splice(target, 0, ...list.splice(from, 1));
            handlers.analysesReordered(id);
        },
        arrange: async (change: (items: any[]) => any[]) => {
            arranged = change(readFlow(list as any));
            return true;
        },
    };
    const ribbon = { $header: document.querySelector('header'), model: { set: vi.fn() }, addEventListener: vi.fn() };
    const split = Object.assign(document.getElementById('split')!, { mode: 'mixed', setMode: vi.fn() });
    review = { follow: vi.fn() };
    setupWorkflows(instance as any, ribbon as any, split as any, { richView: { resources: {} } } as any,
        review as any);
    action('Notatnik').click();
});

describe('notebook table of contents', () => {

    it('opens the options directly below the clicked title', () => {
        expect(openItems()).toEqual([0]);
        titles()[1].click();
        expect(openItems()).toEqual([1]);
        expect(panel().querySelectorAll('textarea')).toHaveLength(1);
        expect(titles().map(t => t.getAttribute('aria-expanded'))).toEqual(['false', 'true', 'false']);
        expect(document.activeElement).toBe(titles()[1]);
    });

    it('collapses on a second click and keeps the draft', () => {
        titles()[1].click();
        write('Szkic B');
        titles()[1].click();
        expect(openItems()).toEqual([]);
        titles()[2].click();
        expect(panel().querySelector('textarea')!.value).toBe('');
        titles()[1].click();
        expect(panel().querySelector('textarea')!.value).toBe('Szkic B');
    });

    it('adds the conclusion to the analysis it is shown under', () => {
        titles()[2].click();
        write('Wniosek C');
        action('Dopisz do raportu').click();
        expect(list[2].options.getValues()['results//topText'].ops).toEqual([{ insert: 'Wniosek C\n' }]);
        expect(list[0].options.getValues()).toEqual({});
        expect(openItems()).toEqual([2]);
        expect(panel().querySelector('[role=status]')!.textContent).toMatch(/^Dopisano/);
    });

    it('opens the settings of the expanded analysis', () => {
        titles()[1].click();
        action('Otwórz ustawienia analizy').click();
        expect(selected).toBe(list[1]);
    });

    it('keeps the options with a moved analysis, and closes them when another one moves', () => {
        panel().querySelectorAll<HTMLButtonElement>('[aria-label^="Przenieś niżej"]')[0].click();
        expect(list.map(a => a.name)).toEqual(['B', 'A', 'C']);
        expect(openItems()).toEqual([1]);
        panel().querySelectorAll<HTMLButtonElement>('[aria-label^="Przenieś wyżej"]')[2].click();
        expect(list.map(a => a.name)).toEqual(['B', 'C', 'A']);
        expect(openItems()).toEqual([]);
    });

    it('lists the variables of an analysis, without the columns it creates', () => {
        list[1].columns = ['Plon', 'Odmiana', 'Reszty'];
        list[1].outputs = ['Reszty'];
        titles()[1].click();
        expect(items().map(item => item.querySelector('.los-toc-variables')?.textContent)).toEqual([undefined, 'Plon, Odmiana', undefined]);
    });

    it('marks a draft while it is written, and the comment once it is added', () => {
        const marks = () => Array.from(titles()[1].querySelectorAll('[role=img]')).map(m => m.textContent!.trim());
        titles()[1].click();
        const input = panel().querySelector('textarea')!;
        write('Szkic B');
        expect(marks()).toEqual(['✎']);
        expect(panel().querySelector('textarea')).toBe(input);
        write('  ');
        expect(marks()).toEqual([]);
        write('Wniosek B');
        action('Dopisz do raportu').click();
        expect(marks()).toEqual(['✓']);
    });

    it('marks a comment written in the results without rebuilding the panel', () => {
        titles()[1].click();
        const input = panel().querySelector('textarea')!;
        list[0].setOptions({ 'results//topText': { ops: [{ insert: 'Tekst z wyników' }] } });
        handlers.analysisAnnotationChanged();
        expect(titles()[0].querySelector('[role=img]')!.textContent).toBe(' ✓');
        expect(panel().querySelector('textarea')).toBe(input);
    });

    it('does not open another analysis when the expanded one is deleted', () => {
        titles()[1].click();
        list.splice(1, 1);
        handlers.analysisDeleted();
        expect(openItems()).toEqual([]);
    });

    it('keeps the self-review on the analysis chosen in the table of contents', () => {
        expect(review.follow).toHaveBeenLastCalledWith(list[0]);
        titles()[2].click();
        expect(review.follow).toHaveBeenLastCalledWith(list[2]);
    });

    it('expands the analysis picked in the self-review and stays open', () => {
        write('Szkic A');
        expect(review.onPick!(list[1])).toBe(true);
        expect(openItems()).toEqual([1]);
        expect(selected).toBeNull();
        titles()[0].click();
        expect(panel().querySelector('textarea')!.value).toBe('Szkic A');
    });

    it('leaves the choice to the self-review once the notebook is closed', () => {
        action('Standardowy').click();
        expect(review.onPick!(list[1])).toBe(false);
        expect(panel().querySelector('.los-toc-item')).toBeNull();
    });

    it('shows blocks of text between the analyses, without numbering them', () => {
        const note = Object.assign(analysis(9, 'empty'), { ns: 'jmv' });
        note.setOptions({ 'results//topText': { ops: [{ insert: '1. Zadanie' }, { insert: '\n', attributes: { 'los-block': '1' } }] } });
        list[0].dependents.push(note as never);
        handlers.analysisCreated();
        expect(titles().map(t => t.textContent)).toEqual(['A', '1. Zadanie', 'B', 'C']);
        titles()[1].click();
        expect(panel().querySelector('.los-toc-details textarea')).toBeNull();
        action('Dodaj analizę poniżej').click();
        expect(insertBelow).toBe('b1');
        expect(panel().querySelector('.los-toc-item')).toBeNull();
    });

    it('adds pasted text as blocks and says how many', async () => {
        action('Dodaj tekst').click();
        write('1. Raz\n2. Dwa');
        expect(panel().querySelector('.los-toc-add [role=status]')!.textContent).toMatch(/^Liczba bloków: 2\./);
        write('1. Raz\n2. Dwa\n\n3. Trzy');
        expect(panel().querySelector<HTMLInputElement>('.los-toc-check input')!.checked).toBe(false);
        titles()[1].click();
        expect(panel().querySelector<HTMLTextAreaElement>('.los-toc-add textarea')!.value).toMatch(/Trzy$/);
        action('Dodaj do raportu').click();
        await Promise.resolve();
        await Promise.resolve();
        expect(arranged.map(i => i.key)).toEqual(['a1', 'a2', 'a3', 'b1', 'b2']);
        expect(panel().querySelector('.los-toc-add')).toBeNull();
    });
});
