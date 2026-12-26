// @vitest-environment jsdom

import { afterEach, beforeAll, beforeEach, describe, expect, it, vi } from 'vitest';

beforeAll(() => {
    // the module is part of the app UI and uses the global gettext stub
    (globalThis as any)._ = (s: string) => s;
});

async function mod() {
    return await import('../recodedvarwidget');
}

describe('isTransformShared', () => {

    const columns = [
        { id: 1, transform: 0 },
        { id: 2, transform: 7 },
        { id: 3, transform: 7 },
        { id: 4, transform: 9 },
    ];

    it('is shared when another column uses the transform', async () => {
        const { isTransformShared } = await mod();
        expect(isTransformShared(columns, 7, [ 2 ])).toBe(true);
    });

    it('is not shared when only the edited column uses it', async () => {
        const { isTransformShared } = await mod();
        expect(isTransformShared(columns, 9, [ 4 ])).toBe(false);
    });

    it('is not shared when every user of it is being edited together', async () => {
        const { isTransformShared } = await mod();
        expect(isTransformShared(columns, 7, [ 2, 3 ])).toBe(false);
    });
});

describe('chooseSource', () => {

    const columns = [
        { id: 1, columnType: 'filter' },
        { id: 2, columnType: 'recoded' },
        { id: 3, columnType: 'recoded' },
        { id: 4, columnType: 'computed' },
        { id: 5, columnType: 'data' },
    ] as any[];

    it('takes a column with data first', async () => {
        const { chooseSource } = await mod();
        expect(chooseSource(columns, [ 2 ], 0)).toBe(5);
        expect(chooseSource(columns.slice(0, 4), [ 2 ], 0)).toBe(4);
    });

    it('never takes another transformed variable, which could make a loop', async () => {
        const { chooseSource } = await mod();
        expect(chooseSource(columns.slice(0, 3), [ 2 ], 0)).toBeNull();
    });

    it('keeps a source that is there, but not the variable itself', async () => {
        const { chooseSource } = await mod();
        expect(chooseSource(columns, [ 2 ], 3)).toBeNull();
        expect(chooseSource(columns, [ 2 ], 2)).toBe(5);
        expect(chooseSource(columns, [ 2 ], 99)).toBe(5);
    });
});

describe('saving rules', () => {

    let requests: { pairs: any[], answer: () => Promise<void> }[];
    let dataset: any;
    let model: any;
    let widget: any;

    const rule = (value: string) => `IF(wiek > ${ value }, 1, 2)`;
    const type = (value: string) => {
        widget.builder.chain = { rows: [ { clauses: [ { variable: 'wiek', op: '>', value } ], joins: [ ], value: '1' } ], elseValue: '2' };
        widget.builder._commit();
    };
    const shown = () => widget.builder.chain.rows[0].clauses[0].value;

    beforeEach(async () => {
        vi.stubGlobal('ResizeObserver', class { observe() {} unobserve() {} disconnect() {} });
        const { EventMap } = await import('../../../common/eventmap');
        const { default: Widget } = await mod();
        const columns = [
            { id: 1, name: 'wiek', columnType: 'data', transform: 0, levels: [ ] },
            { id: 2, name: 'T1', columnType: 'recoded', transform: 0, levels: [ ] },
            { id: 3, name: 'T2', columnType: 'recoded', transform: 0, levels: [ ] },
        ];
        requests = [ ];
        dataset = new EventMap<any>({ columns, transforms: [ ] });
        dataset.getColumnById = (id: number) => columns.find(c => c.id === id);
        dataset.getTransformById = (id: number) => dataset.get('transforms').find((t: any) => t.id === id);
        dataset.changeColumns = vi.fn(async () => {});
        dataset.setTransforms = (pairs: any[]) => new Promise<void>((resolve) => {
            requests.push({ pairs, answer: async () => {
                const { id, values } = pairs[0];
                if (id === 0)
                    dataset.get('transforms').push({ id: 7, colourIndex: 0, formulaMessage: [ '' ], ...values });
                else
                    Object.assign(dataset.getTransformById(id), values);
                dataset.trigger('transformsChanged', { changes: [ ] });
                resolve();
                await new Promise(r => setTimeout(r));
            } });
        });
        model = new EventMap<any>({ ids: [ 2 ], name: 'T1', transform: 0, parentId: 0, measureType: 'nominal', formulaMessage: '' });
        model.dataset = dataset;
        widget = new Widget(model);
        document.body.append(widget);
        widget.attach();
    });

    afterEach(() => {
        widget.remove();
        vi.unstubAllGlobals();
    });

    it('creates one transform, however quick the edits', async () => {
        type('1');
        type('2');
        type('3');
        expect(requests).toHaveLength(1);
        expect(requests[0].pairs[0]).toMatchObject({ id: 0, values: { name: 'T1', formula: [ rule('1') ], measureType: 'nominal' } });

        await requests[0].answer();
        expect(shown()).toBe('3');      // not put back to the state just saved
        expect(requests).toHaveLength(2);
        expect(requests[1].pairs[0]).toEqual({ id: 7, values: { formula: [ rule('3') ] } });

        await requests[1].answer();
        expect(requests).toHaveLength(2);
        expect(dataset.get('transforms')).toHaveLength(1);
        expect(model.get('transform')).toBe(7);
        expect(model.get('parentId')).toBe(1);
        expect(shown()).toBe('3');
    });

    it('gives the new transform to its own variable when another is selected meanwhile', async () => {
        type('1');
        model.set({ ids: [ 3 ], name: 'T2' });
        widget.attach();
        await requests[0].answer();
        expect(model.get('transform')).toBe(0);
        expect(dataset.changeColumns).toHaveBeenCalledWith([ { id: 2, values: { transform: 7 } } ]);
    });

    it('does not carry an unfinished rule over to another variable', () => {
        widget.builder.chain.rows[0].clauses[0].variable = 'wiek';
        widget.builder._commit();
        expect(requests).toHaveLength(0);
        model.set({ ids: [ 3 ], name: 'T2' });
        widget.attach();
        expect(widget.builder.chain.rows[0].clauses[0].variable).toBe('');
    });

    it('leaves the source of a transform from the old editor alone when only the type changes', async () => {
        dataset.get('transforms').push({ id: 5, name: 'stare', colourIndex: 0, formulaMessage: [ '' ], formula: [ '> 5', '1', '0' ], measureType: 'nominal' });
        dataset.getColumnById(2).transform = 5;
        model.set('transform', 5);
        widget._save({ measureType: 'ordinal' });
        expect(model.get('parentId')).toBe(0);
        expect(requests[0].pairs[0]).toEqual({ id: 5, values: { measureType: 'ordinal' } });
    });

    it('survives a transform or a variable which is no longer there', () => {
        model.set('transform', 99);
        expect(() => widget.attach()).not.toThrow();
        model.set('ids', [ 42 ]);
        expect(() => widget.attach()).not.toThrow();
    });
});
