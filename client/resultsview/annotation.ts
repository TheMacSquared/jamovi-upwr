
'use strict';

import katex from 'katex';
window.katex = katex;

import Quill from 'quill';
import hljs from 'highlight.js';

const Parchment = Quill.import('parchment');
const Delta = Quill.import('delta');
const TextBlot = Quill.import('blots/text');

import { QuillDeltaToHtmlConverter } from 'quill-delta-to-html';
import interactionManager from '../common/interactionmanager';
import { h } from '../common/htmlelementcreator';
import { AnnotationAction, IAnnotation } from './annotations';
import { BLOCK_FORMAT } from '../common/textblocks';

//////////////////////////////////////////////////////////////////////////////
// Needed to fix an issue with how quill interacts with highlightjs
// the issue meant that the highlightjs stylings wouldn't work properly,
// and line spacing became problematic for code-blocks.
let _get = function get(object, property, receiver) { if (object === null) object = Function.prototype; var desc = Object.getOwnPropertyDescriptor(object, property); if (desc === undefined) { var parent = Object.getPrototypeOf(object); if (parent === null) { return undefined; } else { return get(parent, property, receiver); } } else if ("value" in desc) { return desc.value; } else { var getter = desc.get; if (getter === undefined) { return undefined; } return getter.call(receiver); } };
const CodeBlock = Quill.import('formats/code-block');
class NewCodeBlock extends CodeBlock {
    static className = 'ql-syntax';

    replaceWith(block) {
        this.domNode.textContent = this.domNode.textContent;
        this.attach();
        let newItem = _get(Object.getPrototypeOf(CodeBlock.prototype), 'replaceWith', this).call(this, block);
        newItem.domNode.textContent = newItem.domNode.textContent;
        this.scroll.update('silent');
    }
}
Quill.register(NewCodeBlock, true);
///////////////////////////////////////////////////////////////////////////////

const Embed = Quill.import('blots/embed');
class FormulaBlot extends Embed {
    static blotName = 'formula';
    static className = 'ql-formula';
    static tagName = 'SPAN';

    static create(value) {
        let node = super.create(value);
        if (typeof value === 'string') {
            window.katex.render(value, node, {
                throwOnError: false,
                errorColor: '#f00'
            });
            node.setAttribute('data-value', value);
        }
        return node;
    }

    static value(domNode) {
        return domNode.getAttribute('data-value');
    }

    constructor(domNode) {
        super(domNode);

        // Bind our click handler to the class.
        this.clickHandler = this.clickHandler.bind(this);
        domNode.addEventListener('click', this.clickHandler);
    }

    clickHandler(event: MouseEvent) {
        this.domNode.dispatchEvent(new CustomEvent('formula-clicked', { detail: this, bubbles: true }));
    }
}
Quill.register(FormulaBlot, true);

// Keeps the marks of text blocks (see main/flow.ts) while the text is edited.
Quill.register(new Parchment.Attributor.Class(BLOCK_FORMAT, 'ql-' + BLOCK_FORMAT, { scope: Parchment.Scope.BLOCK }), true);

const MIN_IMAGE_WIDTH = 40;
const MAX_IMAGE_WIDTH = 2000;  // as for the plots
const IMAGE_KEY_STEP = 10;

// LOS-stat: the frame around the image clicked in an annotation, with a handle
// for changing its width. Only the width is stored, as quill's own image
// format, so the proportions are always kept and older versions can read it;
// an image without a width takes its natural size, up to that of the text
// (see annotation.css). An image given a width can be wider than the text.
class ImageResizer {

    image: HTMLImageElement | null = null;
    frame: HTMLElement;
    handle: HTMLElement;
    size: HTMLElement;
    observer: ResizeObserver;

    constructor(private editor: Quill, private container: HTMLElement) {
        this.handle = h('div', {
            class: 'image-resize-handle',
            title: 'Przeciągnij, aby zmienić rozmiar. Dwukrotne kliknięcie przywraca dopasowanie automatyczne.',
        });
        this.size = h('div', { class: 'image-resize-size' });
        this.frame = h('div', { class: 'image-resize-frame ignore-html' }, this.size, this.handle);

        // the editor has to keep the focus, or the annotation closes
        this.handle.addEventListener('mousedown', event => event.preventDefault());
        this.handle.addEventListener('click', event => event.stopPropagation());
        this.handle.addEventListener('dblclick', () => this.setWidth(null));
        this.handle.addEventListener('pointerdown', event => this.startDrag(event));

        editor.root.addEventListener('click', event => {
            if (event.target instanceof HTMLImageElement)
                this.select(event.target);
            else
                this.deselect();
        });
        editor.root.addEventListener('keydown', event => this.keyDown(event));
        editor.on('text-change', () => this.place());
    }

    select(image: HTMLImageElement) {
        this.deselect();
        this.image = image;
        this.editor.setSelection(this.index(), 1, Quill.sources.USER);
        this.container.append(this.frame);
        this.observer = new ResizeObserver(() => this.place());
        this.observer.observe(image);
        this.place();
    }

    deselect() {
        if (this.image === null)
            return;
        this.observer.disconnect();
        this.image.style.width = '';
        this.image.style.maxWidth = '';
        this.image = null;
        this.frame.remove();
    }

    index(): number {
        return Quill.find(this.image).offset(this.editor.scroll);
    }

    block(): Element {
        return this.image.closest('p, li, h1, h2, h3, h4, h5, h6, blockquote') ?? this.editor.root;
    }

    textWidth(): number {
        const block = this.block();
        const style = getComputedStyle(block);
        return Math.floor(block.clientWidth - (parseFloat(style.paddingLeft) || 0) - (parseFloat(style.paddingRight) || 0));
    }

    maxWidth(): number {
        // right-to-left text would push the image out past the left edge of
        // the results, where it can't be scrolled to
        if (getComputedStyle(this.block()).direction === 'rtl')
            return this.textWidth();
        return MAX_IMAGE_WIDTH;
    }

    // where the handle is: the image grows away from the side it's aligned to,
    // but once as wide as the text, only to the right, whatever its alignment
    side(): 'left' | 'right' | 'centre' {
        const { textAlign, direction } = getComputedStyle(this.block());
        const rtl = direction === 'rtl';
        if ( ! rtl && Math.round(this.image.getBoundingClientRect().width) >= this.textWidth())
            return textAlign === 'center' ? 'centre' : 'right';
        if (textAlign === 'center')
            return 'centre';
        return textAlign === 'right' || textAlign === (rtl ? 'start' : 'end') ? 'left' : 'right';
    }

    place() {
        if (this.image === null)
            return;
        if ( ! this.editor.root.contains(this.image)) {
            this.deselect();
            return;
        }
        const image = this.image.getBoundingClientRect();
        const container = this.container.getBoundingClientRect();
        this.frame.style.left = `${ image.left - container.left }px`;
        this.frame.style.top = `${ image.top - container.top }px`;
        this.frame.style.width = `${ image.width }px`;
        this.frame.style.height = `${ image.height }px`;
        this.frame.classList.toggle('at-left', this.side() === 'left');
        this.size.textContent = `${ Math.round(image.width) } × ${ Math.round(image.height) }`;
        this.container.dispatchEvent(new CustomEvent('annotation-image-resized', { bubbles: true }));
    }

    clamp(width: number): number {
        const max = this.maxWidth();
        return Math.round(Math.max(Math.min(MIN_IMAGE_WIDTH, max), Math.min(max, width)));
    }

    // null returns the image to its automatic size
    setWidth(width: number | null) {
        if (this.image === null)
            return;
        this.image.style.width = '';
        // a step of its own for undo
        this.editor.history.cutoff();
        this.editor.formatText(this.index(), 1, {
            width: width === null ? false : String(this.clamp(width)),
            height: false,
        }, Quill.sources.USER);
        this.editor.history.cutoff();
        this.place();
    }

    startDrag(event: PointerEvent) {
        if (event.button !== 0 || this.image === null)
            return;
        const image = this.image;
        const startX = event.clientX;
        const startWidth = image.getBoundingClientRect().width;
        const side = this.side();
        const text = this.textWidth();
        // a centred image grows to both sides until it's as wide as the text
        const edge = side === 'centre' && startWidth < text ? (startWidth + text) / 2 : startWidth;
        const widthAt = (x: number) => {
            if (side === 'centre')
                return x < text ? 2 * x - text : x;
            return side === 'left' ? Math.min(x, text) : x;
        };
        let width: number | null = null;

        const move = (event: PointerEvent) => {
            if (this.image !== image || event.clientX === startX && width === null)
                return;
            width = this.clamp(widthAt(edge + (event.clientX - startX) * (side === 'left' ? -1 : 1)));
            image.style.width = `${ width }px`;
            image.style.maxWidth = 'none';
            this.place();
            this.frame.classList.toggle('at-left', side === 'left');
        };
        const end = (event: PointerEvent) => {
            this.handle.removeEventListener('pointermove', move);
            this.handle.removeEventListener('pointerup', end);
            this.handle.removeEventListener('pointercancel', end);
            this.frame.classList.remove('resizing');
            if (this.image !== image)
                return;
            image.style.width = '';
            image.style.maxWidth = '';
            if (width !== null && event.type === 'pointerup')
                this.setWidth(width);
            this.place();
        };
        this.handle.addEventListener('pointermove', move);
        this.handle.addEventListener('pointerup', end);
        this.handle.addEventListener('pointercancel', end);
        this.handle.setPointerCapture(event.pointerId);
        this.frame.classList.add('resizing');
    }

    keyDown(event: KeyboardEvent) {
        if (this.image === null || ['Control', 'Shift', 'Alt', 'Meta'].includes(event.key))
            return;
        // as for the plots (see image.ts)
        if (event.ctrlKey && (event.key === 'ArrowLeft' || event.key === 'ArrowRight')) {
            const step = event.key === 'ArrowRight' ? IMAGE_KEY_STEP : -IMAGE_KEY_STEP;
            this.setWidth(this.image.getBoundingClientRect().width + step);
            event.preventDefault();
            event.stopPropagation();
        }
        else if ( ! event.ctrlKey && ! event.metaKey) {
            this.deselect();
        }
    }
}

class Annotation extends HTMLElement implements IAnnotation {

    path: string;
    address: string[];
    suffix: string;
    isFocused: boolean;
    attached: boolean;

    _editor: HTMLElement;
    _editorBox: HTMLElement;
    ql_editor: HTMLElement;
    _transferElement: HTMLElement;

    finaliseBlur: NodeJS.Timeout;
    selectionClearTimeOut: NodeJS.Timeout;

    lastSelection: {index: number,  length: number };
    level: number;

    blotToRemove: any;

    editor: Quill;
    imageResizer: ImageResizer;

    constructor(address, suffix, title) {
        super();

        this.initialise(address, suffix, title);
    }

    initialise(address: string[], suffix: string, title: string) {
        this.path = address.join('/') + ':' + suffix;
        this.address = address;
        this.suffix = suffix;
        this.isFocused = false;
        this.lastSelection = null;

        this.classList.add('jmv-annotation', 'body');
        this.tabIndex = 0;
        this.role = 'region';
        this.ariaRoleDescription = title;
        this.ariaDescription = _('Press enter to edit');
        
        this.replaceChildren(h('div', { class: 'editor-box' },
            h('div', { class: 'editor jmv-note-theme' })));

        this.addEventListener('formula-clicked', (event: CustomEvent) => {
            let blot = event.detail;
            let index = blot.offset(this.editor.scroll);
            this.editor.setSelection(index);
            let $blot = blot.domNode;
            this.blotToRemove = blot;
            this.editor.theme.tooltip.edit('formula', $blot.getAttribute('data-value'));
        });

        this._editor = this.querySelector('.editor');
        this._editorBox = this.querySelector('.editor-box');

        this.editor = new Quill(this._editor, {
            modules: {
                formula: true,
                syntax: { highlight: text => hljs.highlightAuto(text).value },
                toolbar: [],
                history: {
                  delay: 1000,
                  maxStack: 500,
                  userOnly: true
                },
                clipboard: { }
            },
            placeholder: '>',
            theme: 'snow'
        });

        this.editor.format('direction', document.body.dir);
        this.editor.format('align', 'start');


        this.editor.keyboard.addBinding({
            key: 'Escape'
        }, (range, context) => {
            this.focus();
        });
        

        let saveFunction = this.editor.theme.tooltip.save;
        this.editor.theme.tooltip.save = () => {
            if (this.blotToRemove)
                this.blotToRemove.remove();
            saveFunction.call(this.editor.theme.tooltip);
            this.blotToRemove = null;
            this.editor.focus();
        };

        let cancelFunction = this.editor.theme.tooltip.cancel;
        this.editor.theme.tooltip.cancel = () => {
            cancelFunction.call(this.editor.theme.tooltip);
            this.blotToRemove = null;
            this.editor.focus();
        };

        this.editor.theme.tooltip.preview.addEventListener('click', (event) => {
            window.openUrl(event.currentTarget.href);
            event.stopPropagation();
            event.preventDefault();
        });

        let $formulaHelp = h('a', {
            class: 'ql-help',
            rel: 'noopener noreferrer',
            target: '_blank',
            href: 'https://katex.org/docs/supported.html',
            style: 'margin-inline-start: 20px;'
        }, _('Help'));
        $formulaHelp.addEventListener('click', (event) => {
            window.openUrl('https://katex.org/docs/supported.html');
            event.stopPropagation();
            event.preventDefault();
        });

        this.editor.theme.tooltip.root.append($formulaHelp);

        this.editor.theme.tooltip.textbox.addEventListener('focus', (event) => this.cancelBlur());
        this.editor.theme.tooltip.textbox.setAttribute('placeholder', _('Enter your URL here'));

        this.addEventListener('keydown', (event) => {
            if (event.code === 'Enter') {
                this.ql_editor.focus();
                event.preventDefault();
            }
        });

        this.ql_editor = this.querySelector('.ql-editor');
        this.imageResizer = new ImageResizer(this.editor, this._editor);
        this.editor.clipboard.addMatcher('IMG', (node: HTMLElement, delta) => {
            // a size brought along from elsewhere mustn't exceed the text:
            // that's only for images widened here
            const width = node.getAttribute('width') ?? '';
            if ( ! /^\d+(px)?$/.test(width) || parseInt(width) > this.ql_editor.clientWidth) {
                for (const op of delta.ops) {
                    if (op.attributes) {
                        delete op.attributes.width;
                        delete op.attributes.height;
                    }
                }
            }
            return delta;
        });
        this.ql_editor.setAttribute('tabindex', '-1');
        this.ql_editor.setAttribute('role', 'document');
        this.ql_editor.setAttribute('aria-label', `${_('Annotation')}`);
        this.ql_editor.addEventListener('keydown', (event: KeyboardEvent) => {
            if (event.code === 'Tab') {
                event.stopPropagation();
            }
        });

        this.ql_editor.addEventListener('focusout', (event) => {
            if (event.relatedTarget instanceof HTMLElement)
                this._transferElement = event.relatedTarget;
        });
        this.ql_editor.addEventListener('focusin', (event) => {
            this._transferElement = null;
        });



        this._backgroundClicked = this._backgroundClicked.bind(this);
        this._event = this._event.bind(this);

        this._focused = this._focused.bind(this);
        this._pointerDown = this._pointerDown.bind(this);
        this._blur = this._blur.bind(this);

        this.attach();
    }

    compareAddress(address: string[], suffix: string) {
        let path = address.join('/') + ':' + suffix;
        return this.path === path;
    }

    _pointerDown(event) {
        if (event.button !== 0)
            event.preventDefault();
    }

    _blur(event) {
        if (!this.selectionClearTimeOut) {
            this.selectionClearTimeOut = setTimeout(() => {
                interactionManager.pauseFocusRestore(this._transferElement);
                this.editor.setSelection(null);
                this.selectionClearTimeOut = null;
                interactionManager.resumeFocusRestore();
            }, 10);
        }
    }

    attach() {
        if (this.attached)
            return;

        this.ql_editor.addEventListener('focus', this._focused);
        this.ql_editor.addEventListener('pointerdown', this._pointerDown);
        this.addEventListener('click', this._backgroundClicked);

        this.editor.on('editor-change', this._event);
        this.editor.root.addEventListener('blur', this._blur);

        this.attached = true;
    }

    detach() {
        if ( ! this.attached)
            return;

        this.ql_editor.removeEventListener('focus', this._focused);
        this.ql_editor.removeEventListener('pointerdown', this._pointerDown);
        this.removeEventListener('click', this._backgroundClicked);

        this.editor.off('editor-change', this._event);

        this.editor.root.removeEventListener('blur', this._blur);

        this.imageResizer.deselect();

        if (this.isFocused) {
            this.isFocused = false;
            this.classList.remove('focused');
            let length = this.editor.getLength();
            if (length <= 1)
                this.classList.remove('edited');
            else
                this.classList.add('edited');

            this.finaliseBlur = null;
            this._fireEvent('annotation-lost-focus');
        }

        this.remove();
        this.setup(0);
        this.attached = false;
    }

    setup(level: number) {
        this.setAttribute('level', level.toString());

        this.level = level;
    }

    getContents() {
        return this.editor.getContents();
    }

    setContents(contents) {
        if (contents === null)
            this.editor.setContents([]);
        else
            this.editor.setContents(contents);

        let length = this.editor.getLength();
        if (length <= 1)
            this.classList.remove('edited');
        else
             this.classList.add('edited');
    }

    isEmpty() {
        let length = this.editor.getLength();
        return length <= 1;
    }

    _event(eventName, range, oldRange, source) {
        if (eventName === 'selection-change') {

            if (range === null) {
                this._blurred();
            }
            else {
                this.lastSelection = this.editor.getSelection();
                this._fireEvent('annotation-format-changed', this.editor.getFormat());
            }
        }

        if (eventName === 'text-change' && source === 'user') {
            this._fireEvent('annotation-changed');
        }
    }

    _blurred() {
        if (this.isFocused === false || this.finaliseBlur)
            return;

        this.finaliseBlur = setTimeout(() => {
            this.isFocused = false;
            this.imageResizer.deselect();
            let length = this.editor.getLength();
            if (length <= 1) {
                this.classList.remove('edited');
                this.addEventListener('click', this._backgroundClicked);
            }
            else
                this.classList.add('edited');

            this.storeContents();

            this.finaliseBlur = null;
            this.classList.remove('focused');
            this._fireEvent('annotation-lost-focus');
        }, 300);
    }

    storeContents() {
        let contents = null;
        if (this.isEmpty() === false)
            contents = this.getContents();

        let data = { };
        data[this.suffix] = contents;
        window.setParam(this.address, data);
    }

    deactivate() {
        this.detach();
        return false;
    }

    activate() {
        this.attach();
    }

    update() {
        if (this.isFocused)
            return true;

        let delta = window.getParam(this.address, this.suffix);
        if (delta)
            this.setContents(delta);
        else
            this.setContents(null);

        return true;
    }

    _focused(e) {
        this.cancelBlur();

        if (this.isFocused === true)
            return;

        this.isFocused = true;
        let focusedList = document.getElementsByClassName('had-focus');
        for (let focused of focusedList)
            focused.classList.remove('had-focus');
        this.classList.add('had-focus');
        this.classList.add('focused');
        this.classList.add('edited');
        this._fireEvent('annotation-editing');
    }

    _backgroundClicked(e) {
        this.setFocus();
    }

    setFocus(text?: string) {

        this.removeEventListener('click', this._backgroundClicked);
        this.classList.add('edited');
        this.editor.focus();

        if (text !== undefined && text !== '' && this.isEmpty())
            this.editor.insertText(0, text, { });
    }

    refocus() {
        if (this.hasFocus() === false)
            this.setFocus();

        this.editor.setSelection(this.lastSelection);
    }

    blur() {
        this.editor.blur();
    }

    hasFocus() {
        return this.editor.hasFocus() || (this.isFocused === true && this.finaliseBlur === null);
    }

    _fireEvent(name: string, data?: any) {
        let annotationId = this.getAttribute('aid');
        let event = new CustomEvent(name, {
          bubbles: true,
          detail: { annotationId: this.id, annotationType: 'standard', isEditable: true, annotationData: data }
        });
        this.dispatchEvent(event);
    }

    cancelBlur() {
        if (this.finaliseBlur) {
            clearTimeout(this.finaliseBlur);
            this.finaliseBlur = null;
        }

        if (this.selectionClearTimeOut) {
            clearTimeout(this.selectionClearTimeOut);
            this.selectionClearTimeOut = null;
        }
    }

    // content is the clipboard, as read by the host (see textPaste in
    // main/results.ts). this replaces the selection as quill's own paste
    // handler would (see onPaste in quill/modules/clipboard.js)
    paste(content: { text: string, html: string }) {
        if ( ! content || ! (content.html || content.text))
            return;
        const range = this.editor.getSelection(true);
        let pasted;
        if (content.html)
            pasted = this.editor.clipboard.convert(content.html);
        else
            pasted = new Delta().insert(content.text);
        const delta = new Delta().retain(range.index).concat(pasted).delete(range.length);
        this.editor.updateContents(delta, 'user');
        this.editor.setSelection(range.index + pasted.length(), 0, 'user');
    }

    getHTML() {

        if (this.isEmpty())
            return '';

        let deltaOps = this.editor.getContents().ops;

        let cfg = {};

        let converter = new QuillDeltaToHtmlConverter(deltaOps, cfg);

        let html = converter.convert();

        return html;
    }

    processToolbarAction(action: AnnotationAction) {
        if (action.type === 'authentication') {
            this.cancelBlur();
            return;
        }

        if (action.type === 'release') {
            // whatever held up the blur is done: finish it, unless the
            // focus has come back
            if ( ! this.editor.hasFocus())
                this._blur(null);
            return;
        }

        this.editor.focus();
        if (this.lastSelection)
            this.editor.setSelection(this.lastSelection.index, this.lastSelection.length);
        this.cancelBlur();

        switch (action.type) {
            case 'copy':
                document.execCommand("copy");
            break;
            case 'paste':
                this.paste(action.value);
            break;
            case 'cut':
                document.execCommand("cut");
            break;
            case 'undo':
                this.editor.history.undo();
            break;
            case 'redo':
                this.editor.history.redo();
            break;
            case 'format':
                if (action.name === 'formula') {
                    this.editor.theme.tooltip.edit('formula');
                }
                else if (action.name === 'link') {
                    let range = this.editor.getSelection();
                    if (range == null || range.length === 0)
                        return;
                    this.editor.theme.tooltip.edit('link');
                }
                else {
                    this.editor.format(action.name, action.value, 'user');
                    this._fireEvent('annotation-format-changed', this.editor.getFormat());
                }

            break;
            case 'insert': {
                // jUPWR: symbol palette; typed text keeps the inline formats
                // at the cursor and replaces the selection, so does this
                let range = this.editor.getSelection();
                if (range == null || typeof action.value !== 'string' || action.value === '')
                    return;
                let formats = this.editor.getFormat(range);
                let inline = {};
                for (let name of Object.keys(formats)) {
                    if (Parchment.query(name, Parchment.Scope.INLINE) != null)
                        inline[name] = formats[name];
                }
                if (range.length > 0)
                    this.editor.deleteText(range.index, range.length, Quill.sources.USER);
                this.editor.insertText(range.index, action.value, inline, Quill.sources.USER);
                this.editor.setSelection(range.index + action.value.length, 0, Quill.sources.USER);
                break;
            }
            case 'clean':
                let range = this.editor.getSelection();
                if (range == null)
                    return;
                if (range.length == 0) {
                    let formats = this.editor.getFormat();
                    Object.keys(formats).forEach((name) => {
                        // Clean functionality in existing apps only clean inline formats
                        if (Parchment.query(name, Parchment.Scope.INLINE) != null) {
                            this.editor.format(name, false);
                        }
                    });
                } else {
                    this.editor.removeFormat(range, Quill.sources.USER);
                }
                break;
        }
    }

}

customElements.define('jmv-annotation', Annotation);

export default Annotation;
