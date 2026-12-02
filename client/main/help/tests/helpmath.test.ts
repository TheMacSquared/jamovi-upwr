import { describe, expect, it } from 'vitest';
import { Marked } from 'marked';
import { renderWithMath } from '../helpmath';

const marked = new Marked({ gfm: true });
const render = (md: string) => renderWithMath(md, text => marked.parse(text, { async: false }) as string);

describe('renderWithMath', () => {
    it('renders inline formulas inside a paragraph', () => {
        let html = render('Średnia $\\bar{x}_1 - \\bar{x}_2$ w tekście.');
        expect(html).toContain('class="katex"');
        expect(html).toMatch(/^<p>Średnia <span class="katex">/);
        expect(html).not.toContain('<em>');
    });

    it('renders display formulas as a block', () => {
        let html = render('Tekst\n\n$$\nt = \\frac{a_1}{b_1}\n$$\n\nDalej');
        expect(html).toContain('<div class="jupwr-help-math"><span class="katex-display">');
        expect(html).not.toContain('<p><div');
    });

    it('keeps formulas with | inside table cells', () => {
        let html = render('| a | b |\n|---|---|\n| $\\lvert x \\rvert$ | $|y|$ |');
        expect(html.match(/<td>/g)?.length).toBe(2);
        expect(html.match(/class="katex"/g)?.length).toBe(2);
    });

    it('leaves code and lone dollar signs alone', () => {
        let html = render('Kod `$x$` i kwota 5 $ oraz $ 3.');
        expect(html).not.toContain('katex');
        expect(html).toContain('<code>$x$</code>');
    });

    it('does not throw on invalid TeX', () => {
        expect(() => render('$\\frac{a$')).not.toThrow();
    });
});
