import { readdirSync, readFileSync, statSync } from 'fs';
import { join, resolve } from 'path';
import { describe, expect, it } from 'vitest';
import { buildModuleSection, buildSections, firstHeading, modulePictureUrl, normaliseText, resolveLink, searchPages, slug } from '../helpcontent';

const files = {
    '02-analizy/_sekcja.md': '# Analizy\n',
    '02-analizy/02-testy-t.md': '# Testy t\n\nTest Welcha.',
    '02-analizy/01-eksploracja.md': '# Eksploracja\n\nZmienne ilościowe.',
    '01-pierwsze-kroki/01-o-programie.md': '# O programie\n\nŁódź i żółw.',
    'README.md': '# not a page',
};

describe('buildSections', () => {
    it('orders sections and pages by their numeric prefixes', () => {
        let sections = buildSections(files);
        expect(sections.map(s => s.id)).toEqual([ '01-pierwsze-kroki', '02-analizy' ]);
        expect(sections[1].pages.map(p => p.id)).toEqual([ '02-analizy/01-eksploracja', '02-analizy/02-testy-t' ]);
    });

    it('takes titles from the first heading, or from the folder name', () => {
        let sections = buildSections(files);
        expect(sections[1].title).toBe('Analizy');
        expect(sections[0].title).toBe('Pierwsze kroki');
        expect(sections[1].pages[1].title).toBe('Testy t');
    });

    it('skips files outside a section folder', () => {
        let ids = buildSections(files).flatMap(s => s.pages.map(p => p.id));
        expect(ids).not.toContain('README');
    });
});

describe('links and search', () => {
    it('resolves relative links between pages', () => {
        expect(resolveLink('02-analizy/02-testy-t', '01-eksploracja.md')).toEqual({ id: '02-analizy/01-eksploracja', anchor: '' });
        expect(resolveLink('02-analizy/02-testy-t', '../01-pierwsze-kroki/01-o-programie.md#uklad-okna'))
            .toEqual({ id: '01-pierwsze-kroki/01-o-programie', anchor: 'uklad-okna' });
        expect(resolveLink('02-analizy/02-testy-t', '#hipoteza')).toEqual({ id: '02-analizy/02-testy-t', anchor: 'hipoteza' });
        expect(resolveLink('02-analizy/02-testy-t', 'https://example.org/a.md')).toBeNull();
    });

    it('searches without diacritics and requires every word', () => {
        let sections = buildSections(files);
        expect(searchPages(sections, 'ilosciowe').map(p => p.title)).toEqual([ 'Eksploracja' ]);
        expect(searchPages(sections, 'lodz ZOLW').map(p => p.title)).toEqual([ 'O programie' ]);
        expect(searchPages(sections, 'welcha eksploracja')).toEqual([ ]);
    });

    it('makes heading anchors', () => {
        expect(slug('Układ okna')).toBe('uklad-okna');
        expect(slug('Hipoteza (2 kategorie)')).toBe('hipoteza-2-kategorie');
        expect(normaliseText('Śćżół')).toBe('sczol');
        expect(firstHeading('tekst\n# Tytuł #\n', 'x')).toBe('Tytuł');
    });
});

describe('module help', () => {
    const moduleFiles = {
        '_sekcja.md': '# jRISK — Ryzyko\n\nWstęp.',
        '02-drzewo.md': '# Drzewo błędów\n\nBramki AND i OR.',
        '01-przeglad.md': '# Przegląd\n\nZob. [Biblioteka](../02-dane/01-biblioteka.md).',
        'obrazy/x.md': '# ignored',
    };

    it('makes one section after the module, with its pages in order', () => {
        let section = buildModuleSection('jRISK', moduleFiles)!;
        expect(section.id).toBe('modul-jRISK');
        expect(section.title).toBe('jRISK — Ryzyko');
        expect(section.intro).toBe('Wstęp.');
        expect(section.pages.map(p => p.id)).toEqual([ 'modul-jRISK/01-przeglad', 'modul-jRISK/02-drzewo' ]);
        expect(section.pages.every(p => p.section === 'modul-jRISK')).toBe(true);
    });

    it('uses the module name without _sekcja.md and gives nothing without pages', () => {
        expect(buildModuleSection('jSpace', { '01-a.md': '# A' })!.title).toBe('jSpace');
        expect(buildModuleSection('jSpace', { '_sekcja.md': '# Kosmos' })).toBeNull();
        expect(buildModuleSection('jSpace', { })).toBeNull();
    });

    it('links module pages to each other and to the built-in pages', () => {
        expect(resolveLink('modul-jRISK/01-przeglad', '../02-dane/01-biblioteka.md'))
            .toEqual({ id: '02-dane/01-biblioteka', anchor: '' });
        expect(resolveLink('modul-jRISK/01-przeglad', '02-drzewo.md#bramki'))
            .toEqual({ id: 'modul-jRISK/02-drzewo', anchor: 'bramki' });
    });

    it('finds module pages in the search and serves their pictures from the module', () => {
        let sections = [ ...buildSections(files), buildModuleSection('jRISK', moduleFiles)! ];
        expect(searchPages(sections, 'bramki').map(p => p.id)).toEqual([ 'modul-jRISK/02-drzewo' ]);
        expect(modulePictureUrl('modul-jRISK/obrazy/drzewo błędów.png')).toBe('../modules/jRISK/help/obrazy/drzewo%20b%C5%82%C4%99d%C3%B3w.png');
        expect(modulePictureUrl('02-dane/obrazy/a.png')).toBeNull();
    });
});

// the real pages: every section has a title, every page a heading, and every
// link to another page or picture points at a file that exists
describe('help pages in tresc/', () => {
    const root = resolve(__dirname, '../tresc');
    const real: Record<string, string> = { };
    for (let dir of readdirSync(root)) {
        if ( ! statSync(join(root, dir)).isDirectory())
            continue;
        for (let file of readdirSync(join(root, dir)))
            if (file.endsWith('.md'))
                real[`${ dir }/${ file }`] = readFileSync(join(root, dir, file), 'utf-8');
    }
    const sections = buildSections(real);
    const pages = sections.flatMap(s => s.pages);

    it('has sections with titles and pages with headings', () => {
        expect(sections.length).toBeGreaterThan(0);
        for (let section of sections)
            expect(real[`${ section.id }/_sekcja.md`], section.id).toBeDefined();
        for (let page of pages)
            expect(page.markdown, page.id).toMatch(/^# /m);
    });

    it('has no broken links between pages', () => {
        let ids = new Set(pages.map(p => p.id));
        for (let page of pages) {
            for (let match of page.markdown.matchAll(/\]\(([^)\s]+)\)/g)) {
                let href = match[1];
                if (/^(https?|mailto):/.test(href))
                    continue;
                if (/\.(png|jpe?g|svg|gif|webp)$/i.test(href)) {
                    expect(() => statSync(join(root, page.section, href)), `${ page.id }: ${ href }`).not.toThrow();
                    continue;
                }
                let link = resolveLink(page.id, href)!;
                expect(link, `${ page.id }: ${ href }`).not.toBeNull();
                expect(ids.has(link.id), `${ page.id }: ${ href }`).toBe(true);
                if (link.anchor) {
                    let target = pages.find(p => p.id === link.id)!;
                    let anchors = [...target.markdown.matchAll(/^#{2,4}\s+(.+)$/gm)].map(m => slug(m[1]));
                    expect(anchors, `${ page.id }: ${ href }`).toContain(link.anchor);
                }
            }
        }
    });
});

// help folders of the add-on modules in this repository (<module>/inst/pomoc):
// every page has a heading and every link leads to a page of the module
// or of the built-in help
describe('help pages of add-on modules', () => {
    const repo = resolve(__dirname, '../../../..');
    const tresc = resolve(__dirname, '../tresc');
    const builtIn: Record<string, string> = { };
    for (let dir of readdirSync(tresc)) {
        if ( ! statSync(join(tresc, dir)).isDirectory())
            continue;
        for (let file of readdirSync(join(tresc, dir)))
            if (file.endsWith('.md'))
                builtIn[`${ dir }/${ file }`] = readFileSync(join(tresc, dir, file), 'utf-8');
    }
    const modules = readdirSync(repo).filter(name => {
        try { return statSync(join(repo, name, 'inst', 'pomoc')).isDirectory(); }
        catch (e) { return false; }
    });

    it('finds at least one module with help', () => {
        expect(modules).toContain('jRISK');
    });

    for (let name of modules) {
        it(`${ name }: has a section title and no broken links`, () => {
            let dir = join(repo, name, 'inst', 'pomoc');
            let files: Record<string, string> = { };
            for (let file of readdirSync(dir))
                if (file.endsWith('.md'))
                    files[file] = readFileSync(join(dir, file), 'utf-8');
            expect(files['_sekcja.md'], name).toMatch(/^# /m);
            let section = buildModuleSection(name, files)!;
            expect(section, name).not.toBeNull();
            let pages = [ ...buildSections(builtIn).flatMap(s => s.pages), ...section.pages ];
            let ids = new Set(pages.map(p => p.id));
            for (let page of section.pages) {
                expect(page.markdown, page.id).toMatch(/^# /m);
                for (let match of page.markdown.matchAll(/\]\(([^)\s]+)\)/g)) {
                    let href = match[1];
                    if (/^(https?|mailto):/.test(href))
                        continue;
                    if (/\.(png|jpe?g|svg|gif|webp)$/i.test(href)) {
                        expect(href, `${ page.id }: ${ href }`).toMatch(/^obrazy\/[^/]+$/);
                        expect(() => statSync(join(dir, href)), `${ page.id }: ${ href }`).not.toThrow();
                        continue;
                    }
                    let link = resolveLink(page.id, href)!;
                    expect(link, `${ page.id }: ${ href }`).not.toBeNull();
                    expect(ids.has(link.id), `${ page.id }: ${ href }`).toBe(true);
                }
            }
        });
    }
});
