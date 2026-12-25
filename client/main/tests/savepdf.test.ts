// @vitest-environment jsdom

import { beforeEach, describe, expect, it, vi } from 'vitest';

const host = vi.hoisted(() => ({ printsToPdf: false, nameAndVersion: Promise.resolve('LOS-stat') }));
vi.hoisted(() => { (globalThis as any)._ = (text: string) => text; });
vi.mock('../host', () => ({ default: host }));

import { Instance } from '../instance';

// _save() on its own, with the results and the server stood in for
function save(options: any) {
    const getAsHtml2 = vi.fn(async () => '<p></p>');
    const self = { attributes: { resultsSupplier: { getAsHtml2 } }, _requestPDF: vi.fn(async () => new ArrayBuffer(1)) };
    const stream = (Instance.prototype as any)._save.call(self, { export: true, ...options });
    return { stream, self };
}

describe('exporting a pdf', () => {
    beforeEach(() => {
        vi.stubGlobal('fetch', vi.fn(async () => { throw new Error('saving'); }));
    });

    it('fails at once in a browser, rather than waiting for a desktop shell', async () => {
        host.printsToPdf = false;
        const { stream, self } = save({ path: 'x.pdf' });
        await expect(stream).rejects.toThrow('Eksport do PDF');
        expect(self._requestPDF).not.toHaveBeenCalled();
    });

    it('is printed by the desktop shell', async () => {
        host.printsToPdf = true;
        const { stream, self } = save({ path: 'x.pdf' });
        await expect(stream).rejects.toThrow('saving');
        expect(self._requestPDF).toHaveBeenCalled();
    });

    it('leaves the pdf of a single image to the engine', async () => {
        host.printsToPdf = false;
        const { stream } = save({ path: 'x.pdf', partType: 'image' });
        await expect(stream).rejects.toThrow('saving');
    });
});
