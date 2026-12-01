'use strict';

// jUPWR: Greek letters and mathematical symbols inserted from the Edit tab
// into the results text (annotations and headings). Characters are plain
// Unicode text, so they keep the formatting of the text around them and
// export like any other text; .omv files need no new format.

export interface JupwrSymbol {
    char: string;
    latex: string;  // shown as the tooltip; the same command works in Formula
}

const s = (char: string, latex: string): JupwrSymbol => ({ char, latex });

export const JUPWR_SYMBOL_ROWS: ReadonlyArray<ReadonlyArray<JupwrSymbol>> = [
    // Greek, lower case
    [ s('α', '\\alpha'), s('β', '\\beta'), s('γ', '\\gamma'), s('δ', '\\delta'),
      s('ε', '\\varepsilon'), s('η', '\\eta'), s('θ', '\\theta'), s('λ', '\\lambda') ],
    [ s('μ', '\\mu'), s('ν', '\\nu'), s('π', '\\pi'), s('ρ', '\\rho'),
      s('σ', '\\sigma'), s('τ', '\\tau'), s('φ', '\\varphi'), s('χ', '\\chi') ],
    // Greek, upper case
    [ s('ω', '\\omega'), s('Γ', '\\Gamma'), s('Δ', '\\Delta'), s('Θ', '\\Theta'),
      s('Λ', '\\Lambda'), s('Σ', '\\Sigma'), s('Φ', '\\Phi'), s('Ω', '\\Omega') ],
    // relations and operators
    [ s('≤', '\\leq'), s('≥', '\\geq'), s('≠', '\\neq'), s('≈', '\\approx'),
      s('±', '\\pm'), s('×', '\\times'), s('·', '\\cdot'), s('÷', '\\div') ],
    [ s('√', '\\sqrt{}'), s('∞', '\\infty'), s('∑', '\\sum'), s('∏', '\\prod'),
      s('∼', '\\sim'), s('∝', '\\propto'), s('→', '\\to'), s('⇒', '\\Rightarrow') ],
    // sets
    [ s('∈', '\\in'), s('∉', '\\notin'), s('∩', '\\cap'), s('∪', '\\cup'),
      s('⊂', '\\subset'), s('∅', '\\emptyset'), s('∀', '\\forall'), s('∃', '\\exists') ],
    // estimators, powers, units
    [ s('x̄', '\\bar{x}'), s('ȳ', '\\bar{y}'), s('p̂', '\\hat{p}'), s('β̂', '\\hat{\\beta}'),
      s('²', '^2'), s('³', '^3'), s('°', '^\\circ'), s('‰', '\\textperthousand') ],
];

export const JUPWR_SYMBOL_ICON = '<svg viewBox="0 0 18 18"><text x="9" y="14.5" text-anchor="middle" font-size="16" font-family="serif" class="ql-fill">Ω</text></svg>';

const PREFIX = 'textSymbol_';

// Ribbon names must be plain identifiers, so the characters (some symbols
// are a letter with a combining mark) travel as hex code points.
export function symbolItemName(char: string): string {
    return PREFIX + Array.from(char).map((c) => (c.codePointAt(0) ?? 0).toString(16)).join('_');
}

export function symbolFromItemName(name: string): string | null {
    if ( ! name || ! name.startsWith(PREFIX))
        return null;
    let codes = name.substring(PREFIX.length).split('_').map((hex) => parseInt(hex, 16));
    if (codes.length === 0 || codes.some((code) => ! Number.isInteger(code) || code <= 0))
        return null;
    return String.fromCodePoint(...codes);
}
