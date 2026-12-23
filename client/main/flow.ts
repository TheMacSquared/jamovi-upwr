// The report as one sequence of analyses and blocks of text.
//
// Text between analyses is stored in the annotation that follows an analysis
// (or in the report heading, for text above the first one). Lines marked with
// BLOCK_FORMAT form blocks which stand on their own; unmarked lines directly
// below an analysis are its comment, and travel with it.
import Delta from 'quill-delta';
import type { Analysis } from './analyses';
import { BLOCK_FORMAT } from '../common/textblocks';

export const noteKey = 'results//topText';

type Op = { insert?: any, attributes?: Record<string, any> };
type Line = { ops: Op[], attributes: Record<string, any> };

export interface FlowItem {
    key: string;
    analysis?: Analysis;
    lines: Line[];
    // the annotation holding the text
    slot?: Analysis;
}

const isNote = (a: Analysis) => a.ns === 'jmv' && a.name === 'empty';
const isPinned = (a?: Analysis) => !!a && a.ns === 'jmv' && a.name === 'weights';
const noteOf = (a: Analysis) => a.dependents.find(child => child.name === 'empty');
const opsOf = (a?: Analysis): Op[] => a?.options?.getValues()[noteKey]?.ops || [];

function toLines(ops: Op[]): Line[] {
    const lines: Line[] = [];
    new Delta(ops as any).eachLine((line, attributes) => {
        lines.push({ ops: line.ops, attributes });
    });
    return lines;
}

function toOps(lines: Line[]): Op[] {
    const delta = new Delta();
    for (const line of lines) {
        line.ops.forEach(op => delta.push(op as any));
        delta.insert('\n', line.attributes);
    }
    return delta.ops;
}

const lineText = (line: Line) => line.ops.map(op => typeof op.insert === 'string' ? op.insert : op.insert?.formula || '').join('');
const isBlank = (line: Line) => !line.ops.some(op => typeof op.insert !== 'string' || op.insert.trim());

export const itemText = (item: FlowItem) => item.lines.map(lineText).join('\n').trim();
export const itemParts = (item: FlowItem) => item.lines.filter(line => !isBlank(line) && !line.attributes.indent).length;

function nextId(items: FlowItem[]) {
    return Math.max(0, ...items.map(item => item.analysis ? 0 : Number(item.key.slice(1)))) + 1;
}

function readAll(analyses: Iterable<Analysis>): FlowItem[] {
    const items: FlowItem[] = [];
    const repeated: FlowItem[] = [];
    const read = (slot: Analysis | undefined, owner?: FlowItem) => {
        let current = owner;
        let id: string | undefined;
        for (const line of toLines(opsOf(slot))) {
            const mark = line.attributes[BLOCK_FORMAT];
            // An empty line never starts a block.
            if (!isBlank(line) && (mark && mark !== id || !current)) {
                current = { key: 'b' + (mark || 0), lines: [], slot };
                id = mark;
                // Copied text can carry the mark of its source.
                if (items.some(item => item.key === current!.key))
                    repeated.push(current);
                items.push(current);
            }
            current?.lines.push(line);
        }
    };
    let first = true;
    for (const a of analyses) {
        if (isNote(a)) {
            if (first)
                read(a);
        }
        else {
            const note = noteOf(a);
            const item: FlowItem = { key: 'a' + a.id, analysis: a, lines: [], slot: note };
            items.push(item);
            read(note, item);
        }
        first = false;
    }
    for (const item of repeated)
        item.key = 'b' + nextId(items);
    return items;
}

export function readFlow(analyses: Iterable<Analysis>): FlowItem[] {
    return readAll(analyses).filter(item => !isPinned(item.analysis));
}

export interface FlowChange {
    order: Analysis[];
    texts: [Analysis, { ops: Op[] } | null][];
}

// What has to be stored for the report to follow the new sequence. Returns
// null when an annotation needed for the text does not exist yet.
export function planFlow(analyses: Iterable<Analysis>, arrange: (items: FlowItem[]) => FlowItem[]): FlowChange | null {
    const all = Array.from(analyses);
    const before = readAll(all);
    const next = arrange(before.filter(item => !isPinned(item.analysis))).slice();
    // Data weights keep their place above the analyses.
    before.forEach((item, index) => {
        if (isPinned(item.analysis)) {
            const firstAnalysis = next.findIndex(other => other.analysis);
            next.splice(firstAnalysis < 0 ? index : Math.min(index, firstAnalysis), 0, item);
        }
    });

    const slots = new Map<Analysis | undefined, Line[]>();
    let slot = all[0] && isNote(all[0]) ? all[0] : undefined;
    slots.set(slot, []);
    next.forEach((item, index) => {
        let lines = item.lines;
        if (item.analysis) {
            slot = noteOf(item.analysis);
            if (!slots.has(slot))
                slots.set(slot, []);
        }
        else if (index > 0 || item.key !== 'b0') {
            const mark = item.key === 'b0' ? nextId(next) : item.key.slice(1);
            lines = lines.map(line => ({ ...line, attributes: { ...line.attributes, [BLOCK_FORMAT]: String(mark) } }));
        }
        slots.get(slot)!.push(...lines);
    });

    const texts: FlowChange['texts'] = [];
    for (const [note, lines] of slots) {
        if (!note) {
            if (lines.length)
                return null;
            continue;
        }
        const ops = toOps(lines);
        if (JSON.stringify(ops) !== JSON.stringify(toOps(toLines(opsOf(note)))))
            texts.push([note, ops.length ? { ops } : null]);
    }
    return { order: next.flatMap(item => item.analysis && !isPinned(item.analysis) ? [item.analysis] : []), texts };
}

export function moveTo(key: string, target: number) {
    return (items: FlowItem[]) => {
        const from = items.findIndex(item => item.key === key);
        if (from < 0 || target < 0 || target >= items.length)
            return items;
        items.splice(target, 0, ...items.splice(from, 1));
        return items;
    };
}

export function moveBelow(key: string, anchor: string) {
    return (items: FlowItem[]) => {
        const from = items.findIndex(item => item.key === key);
        if (from < 0 || key === anchor || !items.some(item => item.key === anchor))
            return items;
        const [item] = items.splice(from, 1);
        items.splice(items.findIndex(other => other.key === anchor) + 1, 0, item);
        return items;
    };
}

// A blank line separates blocks; without one, or on request, every line does.
export function splitText(text: string, everyLine: boolean): string[] {
    return text.replace(/\r\n?/g, '\n').split(everyLine ? /\n/ : /\n[^\S\n]*\n/)
        .map(part => part.replace(/\t/g, ' ').trim()).filter(Boolean);
}

export function addBlocks(texts: string[]) {
    return (items: FlowItem[]) => {
        for (const text of texts) {
            items.push({
                key: 'b' + nextId(items),
                lines: text.split('\n').map(line => ({ ops: line ? [{ insert: line }] : [], attributes: {} })),
            });
        }
        return items;
    };
}

// Every paragraph of a block, or of the comment of an analysis, becomes a
// block. List numbers become text, as numbering would restart in each part.
export function splitItem(key: string) {
    return (items: FlowItem[]) => {
        const index = items.findIndex(item => item.key === key);
        if (index < 0)
            return items;
        const source = items[index];
        const parts: Line[][] = [];
        let number = 0;
        for (const line of source.lines) {
            const { list, [BLOCK_FORMAT]: _, ...attributes } = line.attributes;
            if (attributes.indent && parts.length) {
                parts.at(-1)!.push({ ...line, attributes: { ...line.attributes, [BLOCK_FORMAT]: undefined } });
                continue;
            }
            number = list === 'ordered' ? number + 1 : 0;
            if (isBlank(line))
                continue;
            const prefix = list === 'ordered' ? number + '. ' : list ? '• ' : '';
            parts.push([{ ops: prefix ? [{ insert: prefix }, ...line.ops] : line.ops, attributes }]);
        }
        const id = nextId(items);
        const blocks = parts.map((lines, i): FlowItem => ({ key: 'b' + (id + i), lines }));
        items.splice(index, 1, ...source.analysis ? [{ ...source, lines: [] }] : [], ...blocks);
        return items;
    };
}

// The comment goes above the blocks of text that follow the analysis.
export function withComment(note: Analysis, text: string) {
    const lines = toLines(opsOf(note));
    const first = lines.findIndex(line => line.attributes[BLOCK_FORMAT] && !isBlank(line));
    lines.splice(first < 0 ? lines.length : first, 0, ...toLines([{ insert: text + '\n' }]));
    return { ops: toOps(lines) };
}
