'use strict';

// jUPWR: the built-in help (task 34). The pages are Markdown files in
// ./tresc/<NN-section>/<NN-page>.md, bundled into the client at build time,
// so the help works offline and needs no server. Order comes from the
// numeric prefixes; a section's title is the first heading of its
// _sekcja.md, a page's title the first heading of the page. Links between
// pages are ordinary relative Markdown links to the .md files, so they also
// work when the files are read in an editor or on GitHub.

export interface HelpPage {
    id: string;          // path inside tresc/ without the .md, e.g. '02-analizy/04-testy-t'
    section: string;     // section folder, e.g. '02-analizy'
    title: string;
    markdown: string;
    searchText: string;  // title and text, lower case, without diacritics
}

export interface HelpSection {
    id: string;
    title: string;
    intro: string;
    pages: HelpPage[];
}

const SECTION_FILE = '_sekcja.md';

// 'Zmienne ilościowe' -> 'zmienne ilosciowe' (ł has no decomposition)
export function normaliseText(text: string): string {
    return text.toLowerCase()
        .normalize('NFD')
        .replace(/[̀-ͯ]/g, '')
        .replace(/ł/g, 'l');
}

// first level-1 heading, or the fallback
export function firstHeading(markdown: string, fallback: string): string {
    let match = /^#\s+(.+?)\s*#*\s*$/m.exec(markdown);
    return match ? match[1].trim() : fallback;
}

// the text without the first level-1 heading
export function withoutFirstHeading(markdown: string): string {
    return markdown.replace(/^#\s+.+$/m, '').replace(/^\s+/, '');
}

// '02-analizy' -> 'analizy', used only when a section has no _sekcja.md
function labelFromName(name: string): string {
    let label = name.replace(/^\d+[-_ ]*/, '').replace(/[-_]+/g, ' ');
    return label.charAt(0).toUpperCase() + label.slice(1);
}

// files: path relative to tresc/ ('02-analizy/04-testy-t.md') -> Markdown
export function buildSections(files: Record<string, string>): HelpSection[] {
    let sections = new Map<string, HelpSection>();
    let paths = Object.keys(files).sort((a, b) => a.localeCompare(b, 'en'));

    for (let path of paths) {
        let parts = path.split('/');
        if (parts.length !== 2 || ! parts[1].endsWith('.md'))
            continue;
        let [ sectionId, fileName ] = parts;
        let section = sections.get(sectionId);
        if ( ! section) {
            section = { id: sectionId, title: labelFromName(sectionId), intro: '', pages: [] };
            sections.set(sectionId, section);
        }
        let markdown = files[path];
        if (fileName === SECTION_FILE) {
            section.title = firstHeading(markdown, section.title);
            section.intro = withoutFirstHeading(markdown).trim();
            continue;
        }
        let id = path.replace(/\.md$/, '');
        let title = firstHeading(markdown, labelFromName(fileName.replace(/\.md$/, '')));
        section.pages.push({
            id,
            section: sectionId,
            title,
            markdown,
            searchText: normaliseText(title + '\n' + markdown),
        });
    }

    return [...sections.values()].filter(section => section.pages.length > 0);
}

// resolves a relative link of a page ('../02-analizy/04-testy-t.md#hipotezy')
// to a page id and an anchor; null for links outside the help
export function resolveLink(fromId: string, href: string): { id: string, anchor: string } | null {
    if (/^[a-z][a-z0-9+.-]*:/i.test(href) || href.startsWith('//'))
        return null;
    let [ path, anchor = '' ] = href.split('#', 2);
    if (path === '')
        return { id: fromId, anchor };
    if ( ! path.endsWith('.md'))
        return null;
    let parts = fromId.split('/').slice(0, -1);
    for (let part of path.replace(/\.md$/, '').split('/')) {
        if (part === '..')
            parts.pop();
        else if (part !== '.' && part !== '')
            parts.push(part);
    }
    return { id: parts.join('/'), anchor };
}

// pages whose title or text contains every word of the query
export function searchPages(sections: HelpSection[], query: string): HelpPage[] {
    let words = normaliseText(query).split(/\s+/).filter(word => word !== '');
    let pages = sections.flatMap(section => section.pages);
    if (words.length === 0)
        return pages;
    return pages.filter(page => words.every(word => page.searchText.includes(word)));
}

// the slug used for heading anchors: 'Hipotezy i założenia' -> 'hipotezy-i-zalozenia'
export function slug(text: string): string {
    return normaliseText(text)
        .replace(/[^a-z0-9\s-]/g, '')
        .trim()
        .replace(/\s+/g, '-');
}

// jUPWR: help shipped by an installed module. The module keeps a folder of
// pages (inst/pomoc) that becomes one section, placed after the built-in
// ones. Its id 'modul-<name>' keeps page ids two levels deep, so links to
// the built-in pages ('../02-dane/01-biblioteka.md') resolve as usual.
const MODULE_SECTION_PREFIX = 'modul-';

export function moduleSectionId(moduleName: string): string {
    return MODULE_SECTION_PREFIX + moduleName;
}

// files: name in the module's help folder ('01-przeglad.md') -> Markdown
export function buildModuleSection(moduleName: string, files: Record<string, string>): HelpSection | null {
    let sectionId = moduleSectionId(moduleName);
    let prefixed: Record<string, string> = { };
    for (let [ name, markdown ] of Object.entries(files)) {
        if (name.includes('/') || ! name.endsWith('.md'))
            continue;
        prefixed[`${ sectionId }/${ name }`] = markdown;
    }
    let section = buildSections(prefixed)[0];
    if ( ! section)
        return null;
    if (section.title === labelFromName(sectionId))
        section.title = moduleName;
    return section;
}

// 'modul-jRISK/obrazy/drzewo.png' -> the module's picture URL; null for
// pictures of the built-in help
export function modulePictureUrl(pictureId: string): string | null {
    let match = /^modul-([0-9a-zA-Z]+)\/obrazy\/([^/]+)$/.exec(pictureId);
    if ( ! match)
        return null;
    return `../modules/${ match[1] }/help/obrazy/${ encodeURIComponent(match[2]) }`;
}
