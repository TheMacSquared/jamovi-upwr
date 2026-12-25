// @vitest-environment jsdom

import { beforeEach, describe, expect, it } from 'vitest';
import { addBlocks, itemText, moveBelow, moveTo, noteKey, planFlow, readFlow, splitItem, splitText, withComment, type FlowItem } from '../flow';

function item(id: number, name: string, ns = 'jmv') {
    const values: Record<string, any> = {};
    return { id, name, ns, dependents: [] as any[], options: { getValues: () => values } };
}

let analyses: any[];
let nextId: number;

function add(name: string, comment?: string) {
    const a = item(nextId++, name);
    const note = item(nextId++, 'empty');
    if (comment)
        note.options.getValues()[noteKey] = { ops: [{ insert: comment + '\n' }] };
    a.dependents.push(note);
    analyses.push(a, note);
    return a;
}

// Stores a plan the way the server and the annotations do.
function apply(change: (items: FlowItem[]) => FlowItem[]) {
    const plan = planFlow(analyses, change)!;
    const pinned = analyses.filter(a => a.name === 'weights');
    analyses = [analyses[0], ...[...pinned, ...plan.order].flatMap((a: any) => [a, ...a.dependents])];
    for (const [note, value] of plan.texts)
        note.options.getValues()[noteKey] = value;
    return plan;
}

const report = () => readFlow(analyses).map(i => (i.analysis ? '[' + i.analysis.name + ']' : '') + itemText(i));
const index = (text: string) => readFlow(analyses).findIndex(i => (i.analysis?.name || itemText(i)) === text);
const key = (text: string) => readFlow(analyses)[index(text)].key;

beforeEach(() => {
    nextId = 1;
    analyses = [item(nextId++, 'empty')];
});

describe('report as a sequence of analyses and text', () => {

    it('puts analyses between blocks of a pasted text', () => {
        add('A');
        add('B');
        apply(addBlocks(splitText('1. Jeden\n2. Dwa\n3. Trzy', true)));
        expect(report()).toEqual(['[A]', '[B]', '1. Jeden', '2. Dwa', '3. Trzy']);
        apply(moveBelow(key('A'), key('1. Jeden')));
        apply(moveBelow(key('B'), key('2. Dwa')));
        expect(report()).toEqual(['1. Jeden', '[A]', '2. Dwa', '[B]', '3. Trzy']);
    });

    it('moves the comment with its analysis and leaves the other text in place', () => {
        add('A', 'Komentarz A');
        add('B', 'Komentarz B');
        apply(addBlocks(['X', 'Y']));
        apply(moveTo(key('X'), 1));
        expect(report()).toEqual(['[A]Komentarz A', 'X', '[B]Komentarz B', 'Y']);
        apply(moveTo(key('A'), 3));
        expect(report()).toEqual(['X', '[B]Komentarz B', 'Y', '[A]Komentarz A']);
        apply(moveTo(key('A'), 0));
        expect(report()).toEqual(['[A]Komentarz A', 'X', '[B]Komentarz B', 'Y']);
    });

    it('does not touch any text when only analyses move', () => {
        add('A', 'Komentarz A');
        add('B');
        const plan = apply(moveTo(key('A'), 1));
        expect(plan.order.map(a => a.name)).toEqual(['B', 'A']);
        expect(plan.texts).toEqual([]);
    });

    it('does not turn the introduction into a comment', () => {
        analyses[0].options.getValues()[noteKey] = { ops: [{ insert: 'Wstęp\n' }] };
        add('A');
        expect(report()).toEqual(['Wstęp', '[A]']);
        apply(moveTo(key('A'), 0));
        expect(report()).toEqual(['[A]', 'Wstęp']);
    });

    it('keeps multi-line blocks and formatting', () => {
        add('A');
        analyses[2].options.getValues()[noteKey] = { ops: [
            { insert: 'Gruby', attributes: { bold: true } }, { insert: '\n', attributes: { header: 2, 'los-block': '4' } },
            { insert: 'dalej\n\n' }] };
        apply(addBlocks(['Raz\n\ndwa']));
        expect(report()).toEqual(['[A]', 'Gruby\ndalej', 'Raz\n\ndwa']);
        apply(moveTo(key('A'), 2));
        expect(report()).toEqual(['Gruby\ndalej', 'Raz\n\ndwa', '[A]']);
        expect(analyses[0].options.getValues()[noteKey].ops.slice(0, 2)).toEqual([
            { insert: 'Gruby', attributes: { bold: true } }, { insert: '\n', attributes: { header: 2, 'los-block': '4' } }]);
    });

    it('tells apart blocks copied together with their mark', () => {
        const mark = { 'los-block': '1' };
        analyses[0].options.getValues()[noteKey] = { ops: [
            { insert: 'X' }, { insert: '\n', attributes: mark }, { insert: 'Y' }, { insert: '\n', attributes: { 'los-block': '2' } },
            { insert: 'X' }, { insert: '\n', attributes: mark }] };
        const keys = readFlow(analyses).map(i => i.key);
        expect(new Set(keys).size).toBe(3);
        apply(moveTo(keys[2], 1));
        expect(report()).toEqual(['X', 'X', 'Y']);
    });

    it('splits a formatted list and keeps its numbers', () => {
        const list = { list: 'ordered' };
        analyses[0].options.getValues()[noteKey] = { ops: [
            { insert: 'Zadania\nJeden' }, { insert: '\n', attributes: list },
            { insert: 'szczegół' }, { insert: '\n', attributes: { list: 'bullet', indent: 1 } },
            { insert: 'Dwa' }, { insert: '\n', attributes: list }] };
        apply(splitItem('b0'));
        expect(report()).toEqual(['Zadania', '1. Jeden\nszczegół', '2. Dwa']);
    });

    it('turns a comment into blocks', () => {
        add('A', 'Raz\nDwa');
        add('B');
        apply(splitItem(key('A')));
        expect(report()).toEqual(['[A]', 'Raz', 'Dwa', '[B]']);
    });

    it('adds a comment above the text that follows the analysis', () => {
        const a = add('A', 'Stary');
        apply(addBlocks(['X']));
        a.dependents[0].options.getValues()[noteKey] = withComment(a.dependents[0], 'Nowy');
        expect(report()).toEqual(['[A]Stary\nNowy', 'X']);
    });

    it('keeps data weights first', () => {
        add('weights', 'Wagi');
        add('A');
        apply(addBlocks(['X']));
        apply(moveTo(key('A'), 1));
        expect(report()).toEqual(['X', '[A]']);
        expect(analyses[1].name).toBe('weights');
        expect(analyses[2].options.getValues()[noteKey].ops[0].insert).toMatch(/^Wagi\n/);
    });

    it('refuses to lose text when an annotation is missing', () => {
        analyses.push(item(nextId++, 'A'));
        expect(planFlow(analyses, addBlocks(['X']))).toBeNull();
        expect(planFlow(analyses, items => items)).toEqual({ order: [analyses[1]], texts: [] });
    });

    it('splits pasted text at blank lines or at every line', () => {
        expect(splitText('Raz\r\ndwa\r\n \r\n\r\nTrzy\n', false)).toEqual(['Raz\ndwa', 'Trzy']);
        expect(splitText('1.\tRaz\n\n2.\tDwa\n', true)).toEqual(['1. Raz', '2. Dwa']);
    });
});
