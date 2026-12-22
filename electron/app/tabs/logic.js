'use strict';

// LOS-stat document tabs: the rules shared by the main process (manager.js),
// the tab bar page (bar.html loads this file as a plain script) and the tests.
// Nothing here may depend on electron or on the DOM.
(function(root) {

    const COMPACT_TAB = 30;     // an inactive tab reduced to its number
    const FULL_TAB = 145;       // the narrowest tab that still shows its name
    const WIDEST_TAB = 200;
    const WIDEST_ACTIVE = 205;  // the only named tab in the compact layout

    // Widths of the tabs in the space left by the buttons and the grip
    function widths(space, count) {
        const compact = count > 1 && space < count * FULL_TAB;
        const wide = compact
            ? Math.min(WIDEST_ACTIVE, Math.max(FULL_TAB, space - COMPACT_TAB * (count - 1)))
            : Math.min(WIDEST_TAB, Math.floor(space / count));
        return { compact, wide, narrow: COMPACT_TAB };
    }

    // Slot (0..n) a tab dropped at x falls into, given the tabs' rectangles
    function insertionIndex(rects, x) {
        const index = rects.findIndex((r) => x < r.left + r.width / 2);
        return index === -1 ? rects.length : index;
    }

    // Moves an item to a slot counted before the item was taken out
    function reorder(items, from, slot) {
        const result = items.slice();
        const [ item ] = result.splice(from, 1);
        result.splice(slot > from ? slot - 1 : slot, 0, item);
        return result;
    }

    // Documents a close command applies to: the active tab of each window
    // first, as that is the one the user is looking at
    function closeTargets(groups, scope) {
        const targets = [];
        for (const group of groups) {
            if (scope.type === 'window' && scope.id !== group.id)
                continue;
            const active = group.tabs.filter((tab) => tab.id === group.active);
            const others = group.tabs.filter((tab) => tab.id !== group.active);
            for (const tab of [ ...active, ...others ]) {
                if (scope.type !== 'tab' || scope.id === tab.id)
                    targets.push(tab.id);
            }
        }
        return targets;
    }

    // Keyboard shortcuts of the tabs, from electron's before-input-event.
    // cmd+w, shift+cmd+w and cmd+q belong to the macOS menu; ctrl+f4 is
    // registered by the client
    function shortcut(input) {
        if (input.type !== 'keyDown' || input.alt || input.meta)
            return null;
        if (input.control && input.key === 'Tab')
            return input.shift ? 'previous' : 'next';
        return null;
    }

    const logic = { widths, insertionIndex, reorder, closeTargets, shortcut };

    if (typeof module !== 'undefined' && module.exports)
        module.exports = logic;
    else
        root.tabLogic = logic;

})(typeof window !== 'undefined' ? window : globalThis);
