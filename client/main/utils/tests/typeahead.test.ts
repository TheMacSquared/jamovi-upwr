// @vitest-environment jsdom

import { describe, expect, it } from 'vitest';
import { TypeAhead, isTextKey } from '../typeahead';

const key = (name: string, init: KeyboardEventInit = {}) => new KeyboardEvent('keydown', { key: name, ...init });

describe('TypeAhead', () => {
    it('leaves keys alone until told to hold them', () => {
        const typeAhead = new TypeAhead();
        expect(typeAhead.take(key('1'))).toBe(false);
        typeAhead.hold();
        expect(typeAhead.take(key('1'))).toBe(true);
    });

    it('handles the keys in order and waits again when a key asks for it', () => {
        const typeAhead = new TypeAhead();
        const handled: string[] = [];
        const handle = (event: KeyboardEvent) => {
            handled.push(event.key);
            if (event.key === 'Enter')
                typeAhead.hold();
        };
        typeAhead.hold();
        for (const name of ['1', '2', 'Enter', '3'])
            typeAhead.take(key(name));
        typeAhead.release(handle);
        expect(handled).toEqual(['1', '2', 'Enter']);
        expect(typeAhead.holding).toBe(true);
        typeAhead.take(key('4'));
        typeAhead.release(handle);
        expect(handled).toEqual(['1', '2', 'Enter', '3', '4']);
        expect(typeAhead.holding).toBe(false);
    });

    it('drops the keys after a refused edit', () => {
        const typeAhead = new TypeAhead();
        typeAhead.hold();
        typeAhead.take(key('1'));
        typeAhead.discard();
        typeAhead.release(() => { throw new Error('nothing to handle'); });
        expect(typeAhead.take(key('2'))).toBe(false);
    });

    it('leaves shortcuts, modifiers and input methods alone', () => {
        const typeAhead = new TypeAhead();
        typeAhead.hold();
        expect(typeAhead.take(key('s', { ctrlKey: true }))).toBe(false);
        expect(typeAhead.take(key('v', { metaKey: true }))).toBe(false);
        expect(typeAhead.take(key('Enter', { ctrlKey: true }))).toBe(false);
        for (const name of ['Shift', 'F1', 'Dead', 'Process'])
            expect(typeAhead.take(key(name))).toBe(false);
        expect(typeAhead.take(key('a', { isComposing: true }))).toBe(false);
    });

    it('treats AltGr letters as text', () => {
        expect(isTextKey(key('ą', { ctrlKey: true, altKey: true, modifierAltGraph: true }))).toBe(true);
        expect(isTextKey(key('a', { ctrlKey: true, altKey: true }))).toBe(false);
    });
});
