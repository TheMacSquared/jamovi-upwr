// @vitest-environment jsdom

import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import '../splitpanel';
import type { SplitPanel } from '../splitpanel';

// jsdom has no layout, so the widths of the columns are given here
let columns: string;
let panel: SplitPanel;

const opacity = (i: number) => panel.getSection(i).style.opacity;

beforeEach(() => {
    columns = '500px 0px 0px 12px 500px';
    const original = window.getComputedStyle.bind(window);
    vi.spyOn(window, 'getComputedStyle').mockImplementation((el: Element) =>
        el === panel ? { gridTemplateColumns: columns } as CSSStyleDeclaration : original(el));
    // parsed and upgraded, as in index.html: the constructor sets attributes
    document.body.innerHTML = '<jmv-splitpanel></jmv-splitpanel>';
    panel = document.querySelector('jmv-splitpanel') as SplitPanel;
    panel.addPanel('main-table', { adjustable: true, fixed: false, anchor: 'left' });
    panel.addPanel('main-options', { adjustable: false, fixed: true, anchor: 'right', visible: false });
    panel.addPanel('results', { adjustable: true, fixed: true, anchor: 'right' });
});

afterEach(() => vi.restoreAllMocks());

describe('panes and the size of the window', () => {
    it('shows the data again when a wider window gives it its width back', async () => {
        columns = '0px 12px 640px 12px 236px';
        await panel.checkDockConditions(false);
        expect(opacity(0)).toBe('0');
        expect(opacity(-1)).toBe('');

        columns = '676px 12px 640px 12px 530px';
        panel.onWindowResize();
        expect(opacity(0)).toBe('');
        expect(opacity(-1)).toBe('');
    });

    it('hides the data when a narrower window leaves no room for it', () => {
        columns = '0px 12px 640px 12px 236px';
        panel.onWindowResize();
        expect(opacity(0)).toBe('0');
    });
});
