
// LOS-stat: a cell edit is sent to the server before the cursor moves on.
// Keys pressed meanwhile (fast typing, bar code readers, a busy server) are
// kept here and handled, in order, once the cursor is in the next cell.

const NAMED_KEYS = [
    'Enter', 'Tab', 'Escape', 'Backspace', 'Delete', 'F2', 'Home', 'End',
    'PageUp', 'PageDown', 'ArrowLeft', 'ArrowRight', 'ArrowUp', 'ArrowDown',
];

export function isTextKey(event: KeyboardEvent): boolean {
    if (event.key.length !== 1 || event.isComposing)
        return false;
    // AltGr (Polish letters) is reported as Ctrl+Alt on Windows
    if (event.getModifierState('AltGraph'))
        return true;
    return ! event.ctrlKey && ! event.metaKey && ! event.altKey;
}

export class TypeAhead {

    _keys: KeyboardEvent[] = [];
    _holding = false;

    get holding(): boolean {
        return this._holding;
    }

    hold() {
        this._holding = true;
    }

    /** Keeps the key for later. Shortcuts and IME input are left alone. */
    take(event: KeyboardEvent): boolean {
        if ( ! this._holding)
            return false;
        let shortcut = event.ctrlKey || event.metaKey || event.altKey;
        if ( ! isTextKey(event) && (shortcut || ! NAMED_KEYS.includes(event.key)))
            return false;
        this._keys.push(event);
        return true;
    }

    /** Handles the kept keys, until one of them starts another wait. */
    release(handle: (event: KeyboardEvent) => void) {
        this._holding = false;
        while ( ! this._holding && this._keys.length > 0)
            handle(this._keys.shift());
    }

    /** The edit was refused: the keys were meant for cells further on. */
    discard() {
        this._holding = false;
        this._keys = [];
    }
}
