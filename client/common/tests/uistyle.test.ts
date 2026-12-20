// @vitest-environment jsdom

import { describe, expect, it } from 'vitest';
import { applyUiStyle, sanitizeUiStyle } from '../uistyle';

describe('interface preferences', () => {
    it.each([undefined, null, '', 'unknown', 'laboratorium', 'constructor'])('falls back to Papier for %s', value => {
        expect(sanitizeUiStyle(value)).toBe('a');
    });

    it('sets the card tone and clears it when switching to an older style', () => {
        const root = document.documentElement;
        for (const style of ['steinhaus', 'academia', 'a-dim']) {
            applyUiStyle(style);
            expect(root.dataset.uiStyle).toBe('a');
            expect(root.dataset.uiTone).toBe(style === 'a-dim' ? 'dim' : style);
            for (const previous of ['classic', 'a']) {
                applyUiStyle(style);
                applyUiStyle(previous);
                expect(root.dataset.uiStyle).toBe(previous);
                expect(root.dataset.uiTone).toBeUndefined();
            }
        }
    });
});
