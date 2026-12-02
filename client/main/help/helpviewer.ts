'use strict';

// jUPWR: the help window (task 34), opened by the "Pomoc" button beside the
// ribbon tabs and by F1. A list of sections and pages with a search field on
// the left, the page on the right. The pages are the application's own
// Markdown files (helpfiles.ts), so they are trusted content.

import { Marked } from 'marked';
import { h } from '../../common/htmlelementcreator';
import * as host from '../host';
import { HELP_PICTURES, HELP_SECTIONS } from './helpfiles';
import { HelpPage, HelpSection, modulePictureUrl, resolveLink, searchPages, slug, withoutFirstHeading } from './helpcontent';
import type { Modules } from '../modules';
import { fetchModuleSections } from './modulehelp';
import { renderWithMath } from './helpmath';

// the help is written in Polish only, so its own labels are Polish as well
const LABELS = {
    title: 'Pomoc',
    search: 'Szukaj w pomocy',
    noResults: 'Nic nie znaleziono. Spróbuj innego słowa.',
    contents: 'Spis treści',
};

const marked = new Marked({ gfm: true, breaks: false });

class HelpViewer {
    el: HTMLElement;
    $window: HTMLElement;
    $search: HTMLInputElement;
    $toc: HTMLElement;
    $page: HTMLElement;
    $close: HTMLButtonElement;
    builtIn: HelpSection[];
    sections: HelpSection[] = [ ];
    pages: Map<string, HelpPage> = new Map();
    modules: Modules | null = null;
    moduleRequest = 0;
    currentId: string | null = null;
    returnFocus: HTMLElement | null = null;

    constructor(sections: HelpSection[]) {
        this.builtIn = sections;
        this.setSections(sections);

        this.$search = h('input', { type: 'search', class: 'jupwr-help-search', placeholder: LABELS.search, 'aria-label': LABELS.search });
        this.$toc = h('div', { class: 'jupwr-help-toc', role: 'navigation', 'aria-label': LABELS.contents });
        this.$page = h('article', { class: 'jupwr-help-page', tabindex: '-1' });
        this.$close = h('button', { class: 'jupwr-help-close', 'aria-label': _('Close'), title: _('Close') });

        this.$window = h('div', { class: 'jupwr-help-window', role: 'dialog', 'aria-modal': 'true', 'aria-label': LABELS.title },
            h('div', { class: 'jupwr-help-header' },
                h('span', { class: 'jupwr-help-header-icon', 'aria-hidden': 'true' }),
                h('h1', { class: 'jupwr-help-title' }, LABELS.title),
                this.$close),
            h('div', { class: 'jupwr-help-body' },
                h('div', { class: 'jupwr-help-nav' }, this.$search, this.$toc),
                this.$page));

        let $backdrop = h('div', { class: 'jupwr-help-backdrop' });
        this.el = h('div', { class: 'jupwr-help', hidden: 'true' }, $backdrop, this.$window);

        $backdrop.addEventListener('click', () => this.close());
        this.$close.addEventListener('click', () => this.close());
        this.$search.addEventListener('input', () => this.renderToc());
        this.$search.addEventListener('keydown', (event) => {
            if (event.key === 'Enter') {
                let first = this.$toc.querySelector<HTMLElement>('.jupwr-help-toc-page');
                if (first && first.dataset.id)
                    this.show(first.dataset.id);
            }
        });
        this.$page.addEventListener('click', (event) => this.onPageClick(event));

        // the app listens for keys on the window (shortcuts, key tips, the
        // spreadsheet), so keys typed in the help stay in the help
        for (let type of [ 'keydown', 'keyup', 'keypress' ]) {
            this.el.addEventListener(type, (e: Event) => {
                let event = e as KeyboardEvent;
                if (type === 'keydown' && event.key === 'Escape') {
                    if (this.$search.value !== '' && event.target === this.$search) {
                        this.$search.value = '';
                        this.renderToc();
                    }
                    else
                        this.close();
                    event.preventDefault();
                }
                else if (type === 'keydown' && event.key === 'Tab')
                    this.keepFocusInside(event);
                event.stopPropagation();
            });
        }
    }

    setSections(sections: HelpSection[]) {
        this.sections = sections;
        this.pages = new Map(sections.flatMap(section => section.pages).map(page => [ page.id, page ]));
    }

    // the sections of installed add-on modules follow the built-in ones;
    // they are fetched again when the window opens and when modules change
    attachModules(modules: Modules) {
        if (this.modules === modules)
            return;
        this.modules = modules;
        modules.on('modulesChanged', () => this.refreshModules());
        this.refreshModules();
    }

    async refreshModules() {
        if ( ! this.modules)
            return;
        let request = ++this.moduleRequest;
        let moduleSections = await fetchModuleSections(this.modules);
        if (request !== this.moduleRequest)
            return;
        this.setSections([ ...this.builtIn, ...moduleSections ]);
        if ( ! this.isOpen)
            return;
        this.renderToc();
        if (this.currentId && ! this.pages.has(this.currentId)) {
            this.currentId = null;
            let first = this.sections[0]?.pages[0];
            if (first)
                this.show(first.id);
        }
    }

    get isOpen(): boolean {
        return ! this.el.hidden;
    }

    open(pageId?: string) {
        if ( ! this.el.isConnected)
            document.body.append(this.el);
        if ( ! this.isOpen) {
            this.returnFocus = document.activeElement as HTMLElement;
            this.el.hidden = false;
            document.body.classList.add('jupwr-help-open');
            this.renderToc();
            this.refreshModules();
        }
        let first = this.sections[0]?.pages[0];
        let id = pageId ?? this.currentId ?? first?.id;
        if (id)
            this.show(id);
        this.$search.focus();
    }

    close() {
        if ( ! this.isOpen)
            return;
        this.el.hidden = true;
        document.body.classList.remove('jupwr-help-open');
        if (this.returnFocus && this.returnFocus.isConnected)
            this.returnFocus.focus();
        this.returnFocus = null;
    }

    toggle() {
        if (this.isOpen)
            this.close();
        else
            this.open();
    }

    renderToc() {
        let query = this.$search.value;
        let items: HTMLElement[] = [ ];
        if (query.trim() === '') {
            for (let section of this.sections) {
                items.push(h('div', { class: 'jupwr-help-toc-section' }, section.title));
                for (let page of section.pages)
                    items.push(this.tocItem(page));
            }
        }
        else {
            let found = searchPages(this.sections, query);
            if (found.length === 0)
                items.push(h('div', { class: 'jupwr-help-toc-empty' }, LABELS.noResults));
            for (let page of found) {
                let section = this.sections.find(s => s.id === page.section);
                items.push(this.tocItem(page, section?.title));
            }
        }
        this.$toc.replaceChildren(...items);
    }

    tocItem(page: HelpPage, sectionTitle?: string): HTMLElement {
        let $item = h('button', { class: 'jupwr-help-toc-page', 'data-id': page.id },
            h('span', { class: 'jupwr-help-toc-page-title' }, page.title));
        if (sectionTitle)
            $item.append(h('span', { class: 'jupwr-help-toc-page-section' }, sectionTitle));
        if (page.id === this.currentId) {
            $item.classList.add('selected');
            $item.setAttribute('aria-current', 'page');
        }
        $item.addEventListener('click', () => this.show(page.id));
        return $item;
    }

    show(id: string, anchor: string = '') {
        let page = this.pages.get(id);
        if ( ! page)
            return;
        if (id !== this.currentId) {
            this.currentId = id;
            this.renderPage(page);
            for (let $item of this.$toc.querySelectorAll<HTMLElement>('.jupwr-help-toc-page')) {
                let selected = $item.dataset.id === id;
                $item.classList.toggle('selected', selected);
                if (selected)
                    $item.setAttribute('aria-current', 'page');
                else
                    $item.removeAttribute('aria-current');
            }
        }
        let target = anchor ? this.$page.querySelector<HTMLElement>(`[id="${ CSS.escape(anchor) }"]`) : null;
        if (target)
            target.scrollIntoView({ block: 'start' });
        else
            this.$page.scrollTop = 0;
    }

    renderPage(page: HelpPage) {
        let section = this.sections.find(s => s.id === page.section);
        let html = renderWithMath(withoutFirstHeading(page.markdown),
            text => marked.parse(text, { async: false }) as string);
        let $content = h('div', { class: 'jupwr-help-content' });
        $content.innerHTML = html;  // trusted: the application's own files

        for (let $heading of $content.querySelectorAll<HTMLElement>('h2, h3, h4'))
            $heading.id = slug($heading.textContent ?? "");

        for (let $img of $content.querySelectorAll<HTMLImageElement>('img')) {
            let link = resolveLink(page.id, $img.getAttribute('src') + '.md');
            let picture = link ? (HELP_PICTURES[link.id] ?? modulePictureUrl(link.id)) : undefined;
            if (picture)
                $img.src = picture;
            $img.loading = 'lazy';
        }

        for (let $table of $content.querySelectorAll<HTMLElement>('table'))
            $table.replaceWith(h('div', { class: 'jupwr-help-table' }, $table.cloneNode(true)));

        this.$page.replaceChildren(
            h('div', { class: 'jupwr-help-breadcrumb' }, section ? section.title : ''),
            h('h1', { class: 'jupwr-help-page-title' }, page.title),
            $content);
    }

    onPageClick(event: MouseEvent) {
        let $link = (event.target as HTMLElement).closest('a');
        if ( ! $link)
            return;
        let href = $link.getAttribute('href') ?? '';
        event.preventDefault();
        let link = this.currentId ? resolveLink(this.currentId, href) : null;
        if (link)
            this.show(link.id, link.anchor);
        else if (/^(https?|mailto):/i.test(href))
            host.openUrl(href);
    }

    keepFocusInside(event: KeyboardEvent) {
        let focusable = Array.from(this.$window.querySelectorAll<HTMLElement>('button, input, a[href], [tabindex="-1"].jupwr-help-page'))
            .filter(el => el.offsetParent !== null);
        if (focusable.length === 0)
            return;
        let first = focusable[0];
        let last = focusable[focusable.length - 1];
        if (event.shiftKey && document.activeElement === first) {
            last.focus();
            event.preventDefault();
        }
        else if ( ! event.shiftKey && document.activeElement === last) {
            first.focus();
            event.preventDefault();
        }
    }
}

let viewer: HelpViewer | null = null;

export function helpViewer(): HelpViewer {
    if (viewer === null)
        viewer = new HelpViewer(HELP_SECTIONS);
    return viewer;
}

// called once the modules are known, so their help can join the contents
export function attachHelpModules(modules: Modules) {
    helpViewer().attachModules(modules);
}
