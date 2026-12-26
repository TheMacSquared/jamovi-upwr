// @vitest-environment jsdom

// Ported from upstream jamovi (branch svg-ftw, client/resultsview/test/resize.test.ts);
// jUPWR: without the Svg adapter and the role changes, plus the scroll guard

import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import interactionManager from '../../common/interactionmanager';
import { showResizeDialog } from '../resize';
import { Model as ImageModel, View as ImageView, manualImageResize, isManualImageResize } from '../image';

beforeEach(() => {
    vi.stubGlobal('_', (text: string) => text);
    vi.stubGlobal('setParam', vi.fn());
    vi.stubGlobal('ResizeObserver', class {
        observe() {} unobserve() {} disconnect() {}
    });
    vi.spyOn(interactionManager, 'announce').mockImplementation(() => {});
    // jsdom does not implement native dialog opening/closing.
    Object.defineProperty(HTMLDialogElement.prototype, 'show', {
        configurable: true, value: function () {
            this.open = true;
            // Native dialog.show() runs the dialog focusing steps.
            (this.querySelector('[autofocus]') ?? this.querySelector('select, input, button'))?.focus();
        },
    });
    Object.defineProperty(HTMLDialogElement.prototype, 'close', {
        configurable: true, value: function () { this.open = false; },
    });
    vi.spyOn(HTMLElement.prototype, 'offsetWidth', 'get').mockReturnValue(100);
    vi.spyOn(HTMLElement.prototype, 'offsetHeight', 'get').mockReturnValue(30);
    vi.spyOn(Element.prototype, 'getClientRects').mockReturnValue([new DOMRect(0, 0, 400, 300)] as unknown as DOMRectList);
});

afterEach(() => {
    document.querySelector<HTMLButtonElement>('.resize-image-buttons button')?.click();
    document.body.replaceChildren();
    vi.restoreAllMocks();
    vi.unstubAllGlobals();
});

function open() {
    const focus = vi.fn();
    const apply = vi.fn();
    const dialog = showResizeDialog({ size: () => ({ width: 400, height: 300 }), apply, focus });
    const [width, height] = Array.from(dialog.querySelectorAll('input'));
    const form = dialog.querySelector<HTMLButtonElement>('.resize-image-apply')!;
    return { dialog, width, height, form, apply, focus };
}

describe('shared resize controls', () => {
    it.each([true, false])('uses explicit context-menu input source (withMouse=%s)', withMouse => {
        interactionManager.setMode('keyboard', { noTransfer: true });
        const dialog = showResizeDialog({
            size: () => ({ width: 400, height: 300 }), apply: vi.fn(), focus: vi.fn(),
        }, document.body, withMouse);
        expect(document.activeElement).toBe(dialog.querySelector('input'));
        if (withMouse)
            expect(['default', 'hover']).toContain(interactionManager.getMode());
        else
            expect(interactionManager.getMode()).toBe('keyboard');
        dialog.querySelector<HTMLButtonElement>('.resize-image-buttons button')!.click();
        interactionManager.setMode('default', { noTransfer: true });
    });

    it('applies with Enter without requesting native form submission', () => {
        const { dialog, width, height, apply } = open();
        expect(dialog.querySelector('form')).toBeNull();
        expect(dialog.querySelector<HTMLButtonElement>('.resize-image-apply')!.type).toBe('button');
        width.value = '640'; height.value = '480';
        const enter = new KeyboardEvent('keydown', { key: 'Enter', code: 'Enter', bubbles: true, cancelable: true });
        width.dispatchEvent(enter);
        expect(enter.defaultPrevented).toBe(true);
        expect(apply).toHaveBeenCalledExactlyOnceWith(640, 480);
        expect(dialog.isConnected).toBe(false);
    });

    it('labels and focuses the size fields and applies exact dimensions', () => {
        const { dialog, width, height, form, apply, focus } = open();
        expect(dialog.getAttribute('aria-labelledby')).toBe(dialog.querySelector('h2')!.id);
        expect(width.labels![0].textContent).toBe('Width');
        expect(height.labels![0].textContent).toBe('Height');
        expect(width.value).toBe('400');
        expect(height.value).toBe('300');
        expect(document.activeElement).toBe(width);
        width.value = '641';
        height.value = '479';
        form.click();
        expect(apply).toHaveBeenCalledExactlyOnceWith(641, 479);
        expect(dialog.isConnected).toBe(false);
        expect(focus).toHaveBeenCalledOnce();
    });

    it.each(['', '49', '2001', '100.5'])('rejects invalid dimensions (%s)', value => {
        const { dialog, width, form, apply } = open();
        width.value = value;
        form.click();
        expect(apply).not.toHaveBeenCalled();
        expect(dialog.open).toBe(true);
    });

    it.each(['button', 'Escape', 'cancel'])('cancels with %s without applying changes', action => {
        const { dialog, width, apply, focus } = open();
        width.value = '640';
        if (action === 'button') dialog.querySelector<HTMLButtonElement>('button')!.click();
        else if (action === 'Escape') width.dispatchEvent(new KeyboardEvent('keydown', { key: 'Escape', code: 'Escape', bubbles: true, cancelable: true }));
        else dialog.dispatchEvent(new Event('cancel', { cancelable: true }));
        expect(apply).not.toHaveBeenCalled();
        expect(dialog.isConnected).toBe(false);
        expect(focus).toHaveBeenCalledOnce();
    });

    it('keeps arrow keys in the numeric field and traps Tab in the dialog', () => {
        const { dialog, width, height } = open();
        const arrow = new KeyboardEvent('keydown', { key: 'ArrowUp', code: 'ArrowUp', bubbles: true, cancelable: true });
        width.dispatchEvent(arrow);
        expect(arrow.defaultPrevented).toBe(false);
        expect(document.activeElement).toBe(width);
        interactionManager.setMode('keyboard', { noTransfer: true });
        width.dispatchEvent(new KeyboardEvent('keydown', { key: 'Tab', code: 'Tab', bubbles: true, cancelable: true }));
        expect(document.activeElement).toBe(height);
        const apply = dialog.querySelector<HTMLButtonElement>('.resize-image-apply')!;
        apply.focus();
        apply.dispatchEvent(new KeyboardEvent('keydown', { key: 'Tab', code: 'Tab', bubbles: true, cancelable: true }));
        expect(document.activeElement).toBe(dialog.querySelector('select'));
    });

    it.each([['in', '2', '3', 192, 288], ['cm', '2.54', '5.08', 96, 192], ['mm', '25.4', '50.8', 96, 192]])(
        'converts %s dimensions to pixels', (unit, w, h, pixelWidth, pixelHeight) => {
            const { dialog, width, height, form, apply } = open();
            const select = dialog.querySelector('select')!;
            select.value = unit as string;
            select.dispatchEvent(new Event('change'));
            width.value = w as string; height.value = h as string;
            form.click();
            expect(apply).toHaveBeenCalledWith(pixelWidth, pixelHeight);
        });

    it('preserves exact dimensions when switching units without editing', () => {
        const { dialog, width, height, form, apply } = open();
        width.value = '641'; height.value = '479';
        const select = dialog.querySelector('select')!;
        for (const unit of ['in', 'mm', 'cm', 'px']) {
            select.value = unit;
            select.dispatchEvent(new Event('change'));
        }
        expect(width.value).toBe('641');
        expect(height.value).toBe('479');
        form.click();
        expect(apply).toHaveBeenCalledWith(641, 479);
    });

    it('leaves other results usable and dismisses without stealing their focus', () => {
        const container = document.createElement('div');
        const other = document.createElement('button');
        document.body.append(container, other);
        const focus = vi.fn();
        const apply = vi.fn();
        const dialog = showResizeDialog({ size: () => ({ width: 400, height: 300 }), apply, focus }, container);
        expect(dialog.parentElement).toBe(container);
        expect(dialog.getAttribute('aria-modal')).toBe('false');
        expect(interactionManager.getFocusLoop(dialog).modal).toBe(false);
        other.dispatchEvent(new MouseEvent('pointerdown', { bubbles: true }));
        other.focus();
        expect(document.activeElement).toBe(other);
        expect(dialog.isConnected).toBe(false);
        expect(focus).not.toHaveBeenCalled();
        expect(apply).not.toHaveBeenCalled();
    });
});

describe('result resize adapters', () => {
    const data = { update: () => true, level: 1, parent: null, mode: 'rich', fmt: {} };

    it('converts image dimensions into the existing scale options', () => {
        const model = new ImageModel({
            name: 'plot', title: 'Plot', refs: [], refTable: document.createElement('div'),
            error: null, status: 3, stale: false, options: {},
            element: { path: '', width: 400, height: 300, widthM: 200, widthB: 20, heightM: 100, heightB: 10 },
        });
        const view = new ImageView(model, data as any);
        document.body.append(view);
        view.getResizeTarget().apply(641, 479);
        expect(window.setParam).toHaveBeenCalledWith([], { widthScale: 3.105, heightScale: 4.69 });
        expect(view.$image.style.width).toBe('641px');
        expect(view._menuOptions().some(item => item.name === 'resize')).toBe(true);
    });

    const imageView = () => {
        const model = new ImageModel({
            name: 'plot', title: 'Plot', refs: [], refTable: document.createElement('div'),
            error: null, status: 3, stale: false, options: {},
            element: { path: '', width: 400, height: 300, widthM: 400, widthB: 0, heightM: 300, heightB: 0 },
        });
        const view = new ImageView(model, data as any);
        document.body.append(view);
        return view;
    };

    it('opens Set size through the context-menu entry point and persists the size', () => {
        const view = imageView();
        vi.spyOn(view.$image, 'getBoundingClientRect').mockReturnValue(new DOMRect(0, 0, 400, 300));
        view.resizeImage(true);
        const dialog = document.querySelector('dialog')!;
        expect(dialog.parentElement).toBe(view);
        const [width, height] = Array.from(dialog.querySelectorAll('input'));
        expect(width.value).toBe('400');
        expect(height.value).toBe('300');
        width.value = '600'; height.value = '450';
        dialog.querySelector<HTMLButtonElement>('.resize-image-apply')!.click();
        expect(window.setParam).toHaveBeenCalledWith([], { widthScale: 1.5, heightScale: 1.5 });
        expect(view.$image.style.height).toBe('450px');
        expect(document.querySelector('dialog')).toBeNull();
    });

    it('offers Set size only for an element that has a size to set', () => {
        const names = (view: any) => view._menuOptions().map((option: any) => option.name);
        const view = imageView();
        expect(names(view)).toContain('resize');
        vi.spyOn(view, 'getResizeTarget').mockReturnValue(null as any);
        expect(names(view)).not.toContain('resize');
    });

    it('suppresses scroll-into-view during and shortly after a manual resize', () => {
        vi.useFakeTimers();
        try {
            manualImageResize.active = false;
            manualImageResize.last = 0;
            expect(isManualImageResize()).toBe(false);
            const view = imageView();
            view.imagePointerDown();
            expect(isManualImageResize()).toBe(true);
            // a click which has not changed the size
            view.applyScaleValues();
            expect(manualImageResize.active).toBe(false);
            expect(isManualImageResize()).toBe(false);
            // a resize, also when another plot hears of the release first
            view.imagePointerDown();
            view.updating = true;
            imageView().applyScaleValues();
            view.applyScaleValues();
            expect(isManualImageResize()).toBe(true);
            vi.advanceTimersByTime(2000);
            expect(isManualImageResize()).toBe(false);
            view.getResizeTarget().apply(500, 400);
            expect(isManualImageResize()).toBe(true);
        } finally {
            vi.useRealTimers();
        }
    });
});

describe('images in annotations', () => {
    const picture = 'data:image/png;base64,iVBORw0KGgo=';

    async function annotate(attributes?: Record<string, string>) {
        // quill needs these, and jsdom has neither
        Range.prototype.getBoundingClientRect ??= () => new DOMRect();
        vi.stubGlobal('getParam', () => null);
        document.execCommand ??= () => false;
        const { default: Annotation } = await import('../annotation');
        const annotation = new Annotation([], 'topText', 'Annotation');
        document.body.append(annotation);
        annotation.setContents({ ops: [
            { insert: 'before ' },
            { insert: { image: picture }, ...(attributes && { attributes }) },
            { insert: '\n' },
        ] });
        const image = annotation.querySelector<HTMLImageElement>('.ql-editor img')!;
        const resizer = annotation.imageResizer;
        const stored = () => annotation.getContents().ops.find(op => op.insert.image)!.attributes;
        return { annotation, image, resizer, stored };
    }

    it('stores only the width, which can exceed that of the text', async () => {
        const { image, resizer, stored } = await annotate({ width: '900', height: '450' });
        resizer.select(image);
        resizer.setWidth(300);
        expect(stored()).toEqual({ width: '300' });
        resizer.setWidth(900);
        expect(stored()).toEqual({ width: '900' });
        resizer.setWidth(5000);
        expect(stored()).toEqual({ width: '2000' });
        resizer.setWidth(-20);
        expect(stored()).toEqual({ width: '40' });
    });

    it('returns to the automatic size, and undoes one change at a time', async () => {
        const { annotation, image, resizer, stored } = await annotate();
        resizer.select(image);
        resizer.setWidth(300);
        resizer.setWidth(200);
        annotation.editor.history.undo();
        expect(stored()).toEqual({ width: '300' });
        resizer.setWidth(null);
        expect(stored()).toBeUndefined();
    });

    it('leaves out a pasted size wider than the text', async () => {
        const { annotation } = await annotate();
        vi.spyOn(annotation.ql_editor, 'clientWidth', 'get').mockReturnValue(580);
        const pasted = (size: string) => annotation.editor.clipboard
            .convert(`<p><img src="${ picture }" ${ size }></p>`).ops.find(op => op.insert.image)!.attributes ?? {};
        expect(pasted('width="1400" height="700"')).toEqual({});
        expect(pasted('width="100%"')).toEqual({});
        expect(pasted('width="300"')).toEqual({ width: '300' });
    });

    it('drops the frame when the image goes', async () => {
        const { annotation, image, resizer } = await annotate();
        resizer.select(image);
        expect(annotation.querySelector('.image-resize-frame')).not.toBeNull();
        annotation.setContents(null);
        expect(annotation.querySelector('.image-resize-frame')).toBeNull();
    });
});
