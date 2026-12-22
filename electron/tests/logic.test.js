'use strict';

const test = require('node:test');
const assert = require('node:assert/strict');
const { widths, insertionIndex, reorder, closeTargets, shortcut } = require('../app/tabs/logic');

test('the bar turns compact when a tab would get less than 145px, and back', () => {
    assert.equal(widths(145 * 5, 5).compact, false);
    assert.equal(widths(145 * 5 - 1, 5).compact, true);
    assert.equal(widths(145 * 5, 5).wide, 145);
});

test('a single tab is never compact and never wider than 200px', () => {
    assert.deepEqual(widths(100, 1), { compact: false, wide: 100, narrow: 30 });
    assert.equal(widths(2000, 1).wide, 200);
});

test('the active tab of a compact bar keeps its name', () => {
    assert.equal(widths(300, 20).wide, 145);
    assert.equal(widths(500, 4).wide, 205);
});

test('a tab falls before the first tab whose middle is to its right', () => {
    const rects = [ { left: 88, width: 100 }, { left: 191, width: 100 } ];
    assert.equal(insertionIndex(rects, 100), 0);
    assert.equal(insertionIndex(rects, 150), 1);
    assert.equal(insertionIndex(rects, 260), 2);
    assert.equal(insertionIndex([], 10), 0);
});

test('reordering counts slots before the tab is taken out', () => {
    assert.deepEqual(reorder([ 1, 2, 3 ], 0, 3), [ 2, 3, 1 ]);
    assert.deepEqual(reorder([ 1, 2, 3 ], 2, 0), [ 3, 1, 2 ]);
    assert.deepEqual(reorder([ 1, 2, 3 ], 1, 1), [ 1, 2, 3 ]);
    assert.deepEqual(reorder([ 1, 2, 3 ], 1, 2), [ 1, 2, 3 ]);
});

test('a close command covers a tab, a window or everything, active tab first', () => {
    const groups = [
        { id: 1, active: 12, tabs: [ { id: 11 }, { id: 12 } ] },
        { id: 2, active: 21, tabs: [ { id: 21 }, { id: 22 } ] },
    ];
    assert.deepEqual(closeTargets(groups, { type: 'tab', id: 22 }), [ 22 ]);
    assert.deepEqual(closeTargets(groups, { type: 'window', id: 1 }), [ 12, 11 ]);
    assert.deepEqual(closeTargets(groups, { type: 'quit' }), [ 12, 11, 21, 22 ]);
});

test('only ctrl+tab and ctrl+shift+tab are taken from the documents', () => {
    const key = (key, extra) => ({ type: 'keyDown', key, control: true, ...extra });
    assert.equal(shortcut(key('Tab')), 'next');
    assert.equal(shortcut(key('Tab', { shift: true })), 'previous');
    assert.equal(shortcut(key('Tab', { control: false })), null);
    assert.equal(shortcut(key('Tab', { alt: true })), null);
    assert.equal(shortcut({ ...key('Tab'), type: 'keyUp' }), null);
    assert.equal(shortcut(key('w')), null);
});
