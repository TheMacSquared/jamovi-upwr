import { describe, it, expect, vi, afterEach } from 'vitest';
import { datasetFinder, findDataset, matchVariables } from '../datasetdocs';

const citation = { type: 'article', author: 'A', year: 2000, title: 'T', publisher: 'P' };

function dataset(name: string, variables: string[], citations: any[] = [ citation ]) {
    return { dataset: {
        name,
        path: `${ name }.csv`,
        documentation: { summary: '', citations, variables: variables.map(name => ({ name })) },
    } as any };
}

const letters = (n: number) => 'abcdefghijklmnop'.slice(0, n).split('');

describe('matchVariables', () => {
    const match = (names: string[], ...sets: any[]) => matchVariables(new Set(names), sets)?.dataset.name;

    it('recognises a data set by all of its variables, also among added ones', () => {
        expect(match([ 'x', ...letters(3) ], dataset('three', letters(3)))).toBe('three');
    });

    it('does not guess from two variables', () => {
        expect(match(letters(2), dataset('two', letters(2)))).toBeUndefined();
    });

    it('allows for deleted variables only in a larger set', () => {
        expect(match(letters(6), dataset('eight', letters(8)))).toBe('eight');
        expect(match(letters(5), dataset('six', letters(6)))).toBeUndefined();
        expect(match(letters(6), dataset('nine', letters(9)))).toBeUndefined();
    });

    it('takes the better match, and neither of two equal ones', () => {
        expect(match(letters(5), dataset('three', letters(3)), dataset('five', letters(5)))).toBe('five');
        expect(match(letters(4), dataset('one', letters(4)), dataset('other', letters(4)))).toBeUndefined();
    });

    it('leaves out data sets with nothing to cite', () => {
        expect(match(letters(4), dataset('own', letters(4), [ ]))).toBeUndefined();
    });
});

describe('findDataset', () => {
    afterEach(() => vi.unstubAllGlobals());

    const instance = (path: string, title: string, importNames: string[]) => ({
        attributes: { path, title },
        dataSetModel: () => ({ attributes: { columns: importNames.map((importName, i) => ({ name: `v${ i }`, importName })) } }),
        modules: () => ({ get: () => [ { name: 'jDane' } ] }),
    }) as any;

    it('recognises a saved copy, and knows that it is a file of its own', async () => {
        const module = JSON.stringify({ datasets: [ dataset('pingwiny', letters(4)).dataset ] });
        vi.stubGlobal('fetch', vi.fn(async () => new Response(module)));

        const copy = await findDataset(instance('/home/me/projekt.omv', 'projekt', letters(4)));
        expect(copy?.dataset.name).toBe('pingwiny');
        expect(copy?.ownFile).toBe(true);

        const original = await findDataset(instance('', 'pingwiny', letters(4)));
        expect(original?.ownFile).toBeUndefined();

        expect(await findDataset(instance('/home/me/inne.omv', 'inne', [ 'x', 'y', 'z' ]))).toBeNull();
    });

    it('asks again after a failure', async () => {
        // a module of its own, as definitions are kept for the whole session
        const file = instance('/x/modules/jProba/data/proba.csv', 'proba', [ ]);
        const definition = { ...dataset('proba', letters(3)).dataset };
        const module = JSON.stringify({ datasets: [ definition ] });
        const fetch = vi.fn(async () => new Response('', { status: 503 }));
        vi.stubGlobal('fetch', fetch);
        expect(await findDataset(file)).toBeNull();
        fetch.mockImplementation(async () => new Response(module));
        expect((await findDataset(file))?.dataset.name).toBe('proba');
        await findDataset(file);
        expect(fetch).toHaveBeenCalledTimes(2);
    });

    it('drops an answer overtaken by a later question', async () => {
        const answers: ((response: Response) => void)[] = [ ];
        vi.stubGlobal('fetch', vi.fn(() => new Promise(resolve => answers.push(resolve))));
        const find = datasetFinder(instance('/x/modules/jWolny/data/a.csv', 'a', [ ]));
        const first = find();
        const second = find();
        answers.forEach(answer => answer(new Response('{}')));
        expect(await first).toBeUndefined();
        expect(await second).toBeNull();
    });
});
