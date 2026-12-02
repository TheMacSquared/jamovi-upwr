// jUPWR: formulas in the help pages (task 34). TeX between $…$ (inline)
// or $$…$$ (display) is set aside before Markdown is parsed, so that
// marked does not read _ or * inside it, and is put back as KaTeX output.

import katex from 'katex';

const TOKEN = (n: number) => `JUPWRMATH${ n }X`;

function renderTex(tex: string, display: boolean): string {
    return katex.renderToString(tex.trim(), {
        displayMode: display,
        throwOnError: false,
        output: 'html',
    });
}

// leave code spans and fenced code untouched
const CODE = /(```[\s\S]*?```|`[^`\n]*`)/;
const DISPLAY = /\$\$([\s\S]+?)\$\$/g;
const INLINE = /(?<![\\$\w])\$(?![\s$])([^$\n]+?)(?<![\s\\])\$(?![\w$])/g;

export function renderWithMath(markdown: string, parse: (text: string) => string): string {
    let formulas: string[] = [];
    let keep = (html: string) => {
        formulas.push(html);
        return TOKEN(formulas.length - 1);
    };

    let text = markdown.split(CODE).map((part, i) => {
        if (i % 2 === 1)
            return part;
        part = part.replace(DISPLAY, (_m, tex: string) => `\n\n${ keep(renderTex(tex, true)) }\n\n`);
        return part.replace(INLINE, (_m, tex: string) => keep(renderTex(tex, false)));
    }).join('');

    let html = parse(text);
    return html.replace(/(<p>)?JUPWRMATH(\d+)X(<\/p>)?/g, (_m, open, n: string, close) => {
        let formula = formulas[Number(n)];
        if (open && close)
            return `<div class="jupwr-help-math">${ formula }</div>`;
        return (open ?? '') + formula + (close ?? '');
    });
}
