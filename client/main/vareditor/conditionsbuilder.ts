'use strict';

// jUPWR: structured "if / else use" builder for computed variables.
// Rows of clauses are rendered as a form and serialised to a plain
// nested IF(...) formula, so nothing changes server-side or in the
// file format. A formula in that canonical shape is parsed back into
// rows when the editor is opened.

import { h } from '../../common/htmlelementcreator';
import { Column, ColumnType } from '../dataset';

export type Join = 'and' | 'or';

export interface Clause {
    variable: string;
    op: string;
    value: string;
}

// a parenthesised sub-condition; nesting lets the user override the
// default precedence ("and" binds tighter than "or") explicitly
export interface Group {
    terms: Term[];
    joins: Join[];
}

export type Term = Clause | Group;

export function isGroup(term: Term): term is Group {
    return (term as Group).terms !== undefined;
}

export interface Row {
    clauses: Term[];
    joins: Join[];       // joins[i] sits between clauses[i] and clauses[i + 1]
    value: string;
}

export interface Chain {
    rows: Row[];
    elseValue: string;
}

const OPERATORS = ['==', '!=', '<', '<=', '>', '>='];

// only what the server reads as a number: no leading zero ("01" is a code,
// kept as text), no exponent and no trailing point (read as a column name)
function isNumeric(text: string): boolean {
    return /^[-+]?((0|[1-9]\d*)(\.\d+)?|\.\d+)$/.test(text.trim());
}

function isCommaNumber(text: string): boolean {
    return /^[-+]?((0|[1-9]\d*),\d+|,\d+)$/.test(text.trim());
}

// numbers are typed with the decimal symbol of the settings, strictly (unlike
// the spreadsheet, which takes either): with a comma "125,5" is the number
// 125.5; a fraction written with the other symbol is refused rather than
// silently saved as text, which would match nothing
export function wrongDecimal(value: string, decSymbol: string): boolean {
    let t = value.trim();
    if (decSymbol === ',')
        return /^[-+]?(\d+\.\d*|\.\d+)([eE][-+]?\d+)?$/.test(t);
    return isCommaNumber(t);
}

// one quoted text: the server ends it at the first matching quote, so
// "M" or "K" is not one (it used to pass verbatim and match every row)
function isQuoted(text: string): boolean {
    let t = text.trim();
    let q = t[0];
    return t.length >= 2 && (q === '"' || q === "'") && t[t.length - 1] === q
        && t.slice(1, -1).indexOf(q) === -1;
}

// a value that starts with a quote but is not one quoted text, or a text
// with both kinds of quotes (which no quoting can hold)
export function badQuotes(value: string): boolean {
    let t = value.trim();
    if (t === '' || isQuoted(t))
        return false;
    if (t[0] === '"' || t[0] === "'")
        return true;
    return t.indexOf('"') !== -1 && t.indexOf("'") !== -1;
}

function quoteName(name: string): string {
    if (/^[A-Za-z_][A-Za-z0-9_.]*$/.test(name) && ! ['and', 'or', 'not'].includes(name))
        return name;
    return '`' + name + '`';
}

function unquoteName(name: string): string {
    let t = name.trim();
    if (t.length >= 2 && t[0] === '`' && t[t.length - 1] === '`')
        return t.slice(1, -1);
    return t;
}

// split `text` on top-level occurrences of any of `seps` (ignoring content
// inside quotes, backticks and parentheses)
function splitTopLevel(text: string, seps: string[]): { parts: string[], seps: string[] } {
    let parts: string[] = [];
    let found: string[] = [];
    let depth = 0;
    let quote: string | null = null;
    let start = 0;
    let i = 0;
    while (i < text.length) {
        let c = text[i];
        if (quote !== null) {
            if (c === quote)
                quote = null;
            i++;
            continue;
        }
        if (c === '"' || c === "'" || c === '`') {
            quote = c;
            i++;
            continue;
        }
        if (c === '(') depth++;
        else if (c === ')') depth--;
        else if (depth === 0) {
            let matched = false;
            for (let sep of seps) {
                if (text.substr(i, sep.length) === sep) {
                    parts.push(text.slice(start, i));
                    found.push(sep.trim());
                    i += sep.length;
                    start = i;
                    matched = true;
                    break;
                }
            }
            if (matched)
                continue;
        }
        i++;
    }
    parts.push(text.slice(start));
    return { parts, seps: found };
}

export function formatValue(value: string, columnNames: string[], decSymbol = '.'): string {
    let t = value.trim();
    if (t === '')
        return 'NA';
    if (decSymbol === ',' && isCommaNumber(t))
        return t.replace(',', '.');
    if (t === 'NA' || isNumeric(t) || isQuoted(t))
        return t;
    if (columnNames.includes(t))
        return quoteName(t);
    if (t[0] === '`' && t[t.length - 1] === '`')
        return t;
    // the server takes quoted text literally, without escapes
    return t.indexOf('"') === -1 ? '"' + t + '"' : "'" + t + "'";
}

// the quotes are dropped only when formatValue would put them back, so
// that "b" (text) does not come back as the column b, "NA" as a missing
// value or "3" as a number; numbers are shown with the decimal symbol of
// the settings
function displayValue(value: string, columnNames: string[], decSymbol = '.'): string {
    let t = value.trim();
    if (t === 'NA')
        return '';
    if (decSymbol === ',' && isNumeric(t))
        return t.replace('.', ',');
    if (isQuoted(t)) {
        let inner = t.slice(1, -1);
        let back = formatValue(inner, columnNames, decSymbol);
        if (isQuoted(back) && back.slice(1, -1) === inner)
            return inner;
    }
    return t;
}

// a value the builder can show only if saving it writes the same thing back;
// anything else (an expression such as 2 + 3, a function call, an unknown
// name) would be turned into text on the next save. Text in single quotes
// comes back in double quotes, which means the same.
function roundTrips(value: string, columnNames: string[], decSymbol = '.'): boolean {
    let t = value.trim();
    let back = formatValue(displayValue(t, columnNames, decSymbol), columnNames, decSymbol);
    if (back === t)
        return true;
    return isQuoted(t) && isQuoted(back) && t.slice(1, -1) === back.slice(1, -1);
}

// serialise a list of terms joined by `joins`; returns '' when nothing in the
// list is complete enough to contribute. `wrap` parenthesises a multi-term
// result, which is what makes an explicit group override precedence.
function termsToText(terms: Term[], joins: Join[], columnNames: string[], wrap: boolean, decSymbol: string): string {
    let pieces: string[] = [];
    let count = 0;
    for (let i = 0; i < terms.length; i++) {
        let term = terms[i];
        let text: string;
        if (isGroup(term))
            text = termsToText(term.terms, term.joins, columnNames, true, decSymbol);
        else if (term.variable === '' || term.value.trim() === '')
            text = '';
        else
            text = quoteName(term.variable) + ' ' + term.op + ' ' + formatValue(term.value, columnNames, decSymbol);
        if (text === '')
            continue;
        if (count > 0)
            pieces.push(joins[i - 1] || 'and');
        pieces.push(text);
        count++;
    }
    if (count === 0)
        return '';
    let text = pieces.join(' ');
    return (wrap && count > 1) ? '(' + text + ')' : text;
}

export function chainToFormula(chain: Chain, columnNames: string[], decSymbol = '.'): string {
    let conds: string[] = [];
    let vals: string[] = [];
    for (let row of chain.rows) {
        let cond = termsToText(row.clauses, row.joins, columnNames, false, decSymbol);
        if (cond === '')
            continue;
        conds.push(cond);
        vals.push(formatValue(row.value, columnNames, decSymbol));
    }
    let formula = formatValue(chain.elseValue, columnNames, decSymbol);
    if (conds.length === 0)
        return chain.elseValue.trim() === '' ? '' : formula;
    for (let i = conds.length - 1; i >= 0; i--)
        formula = 'IF(' + conds[i] + ', ' + vals[i] + ', ' + formula + ')';
    return formula;
}

function parseClause(text: string, columnNames: string[], decSymbol = '.'): Clause | null {
    let m = /^\s*(`[^`]+`|[A-Za-z_][A-Za-z0-9_.]*)\s*(==|!=|<=|>=|<|>)\s*(.+?)\s*$/.exec(text);
    if (m === null)
        return null;
    if (m[1] === 'NA')
        return null;
    if ( ! roundTrips(m[3], columnNames, decSymbol))
        return null;
    // a comparison with NA shows NA (an empty value would drop the clause)
    let value = m[3].trim() === 'NA' ? 'NA' : displayValue(m[3], columnNames, decSymbol);
    return { variable: unquoteName(m[1]), op: m[2], value };
}

// strip one layer of redundant wrapping parentheses, e.g. "(a == 1 or b == 2)"
function unwrap(text: string): string | null {
    let t = text.trim();
    if (t.length < 2 || t[0] !== '(' || t[t.length - 1] !== ')')
        return null;
    // make sure the leading '(' actually closes at the very end, so that
    // "(a == 1) or (b == 2)" is not mistaken for one wrapped group
    let inner = t.slice(1, -1);
    let depth = 0;
    let quote: string | null = null;
    for (let i = 0; i < inner.length; i++) {
        let c = inner[i];
        if (quote !== null) {
            if (c === quote) quote = null;
            continue;
        }
        if (c === '"' || c === "'" || c === '`') quote = c;
        else if (c === '(') depth++;
        else if (c === ')') { depth--; if (depth < 0) return null; }
    }
    return depth === 0 ? inner : null;
}

function parseCondition(text: string, columnNames: string[], decSymbol = '.'): { clauses: Term[], joins: Join[] } | null {
    let split = splitTopLevel(text, [' and ', ' or ']);
    let terms: Term[] = [];
    for (let part of split.parts) {
        let inner = unwrap(part);
        if (inner !== null) {
            let sub = parseCondition(inner, columnNames, decSymbol);
            if (sub === null)
                return null;
            // a group of one is just the clause itself
            if (sub.clauses.length === 1 && ! isGroup(sub.clauses[0]))
                terms.push(sub.clauses[0]);
            else
                terms.push({ terms: sub.clauses, joins: sub.joins });
            continue;
        }
        let cl = parseClause(part, columnNames, decSymbol);
        if (cl === null)
            return null;
        terms.push(cl);
    }
    return { clauses: terms, joins: split.seps as Join[] };
}

// returns null when the formula is not a plain IF chain; `columnNames` tells
// a quoted text apart from a reference to a column of the same name
export function formulaToChain(formula: string, columnNames: string[] = [], decSymbol = '.'): Chain | null {
    let rows: Row[] = [];
    let text = formula.trim();
    if (text === '')
        return { rows: [], elseValue: '' };
    while (true) {
        if (/^IF\s*\(/i.test(text) && text[text.length - 1] === ')') {
            let inner = text.slice(text.indexOf('(') + 1, -1);
            let args = splitTopLevel(inner, [',']).parts;
            if (args.length !== 3)
                return null;
            let cond = parseCondition(args[0], columnNames, decSymbol);
            if (cond === null)
                return null;
            if ( ! roundTrips(args[1], columnNames, decSymbol))
                return null;
            rows.push({ clauses: cond.clauses, joins: cond.joins, value: displayValue(args[1], columnNames, decSymbol) });
            text = args[2].trim();
        }
        else {
            // (an else value alone, with no rules, is fine too)
            let cond = parseCondition(text, columnNames);
            if (cond !== null)
                return null; // a bare comparison is a formula, not an else value
            // function calls and expressions do not round-trip; a quoted
            // text may well contain parentheses
            if ( ! roundTrips(text, columnNames, decSymbol))
                return null;
            return { rows, elseValue: displayValue(text, columnNames, decSymbol) };
        }
    }
}

function wrongDecimalMessage(): string {
    return _('Invalid decimal symbol');
}

// why a value cannot be saved, or ''
function valueProblem(value: string, decSymbol: string): string {
    if (wrongDecimal(value, decSymbol))
        return wrongDecimalMessage();
    if (badQuotes(value))
        return _('Invalid quotation marks');
    // "M or K" would be saved as that one text and match nothing; a real
    // text like that can still be typed in quotes
    if ( ! isQuoted(value) && /\s(or|and)\s/i.test(value.trim()))
        return _('Use a separate condition with or / and');
    return '';
}

function termsProblem(terms: Term[], decSymbol: string): string {
    for (let t of terms) {
        let problem = isGroup(t) ? termsProblem(t.terms, decSymbol) : valueProblem(t.value, decSymbol);
        if (problem !== '')
            return problem;
    }
    return '';
}

// whether anything has been entered in the terms, and whether any clause
// lacks its variable or its value
function termsState(terms: Term[]): { started: boolean, incomplete: boolean } {
    let state = { started: false, incomplete: terms.length === 0 };
    for (let t of terms) {
        if (isGroup(t)) {
            let sub = termsState(t.terms);
            state.started = state.started || sub.started;
            state.incomplete = state.incomplete || sub.incomplete;
        }
        else {
            let hasVariable = t.variable !== '';
            let hasValue = t.value.trim() !== '';
            state.started = state.started || hasVariable || hasValue;
            state.incomplete = state.incomplete || ! hasVariable || ! hasValue;
        }
    }
    return state;
}

// A rule that has been started but whose condition is not complete. Such a
// rule used to be left out of the formula without a word, while still shown
// in the editor: every row then got the "else" value. An untouched empty
// row (as after "Add rule") is not a rule yet. To compare with a missing
// value the user types NA.
export function rowIncomplete(row: Row): boolean {
    let state = termsState(row.clauses);
    return (state.started || row.value.trim() !== '') && state.incomplete;
}

// why the rules cannot be saved (the first problem found), or ''
export function chainProblem(chain: Chain, decSymbol: string): string {
    for (let r of chain.rows) {
        let problem = termsProblem(r.clauses, decSymbol) || valueProblem(r.value, decSymbol);
        if (problem !== '')
            return problem;
    }
    let problem = valueProblem(chain.elseValue, decSymbol);
    if (problem !== '')
        return problem;
    if (chain.rows.some(rowIncomplete))
        return _('Incomplete rule: choose a variable and enter a value');
    return '';
}

export class ConditionsBuilder extends HTMLElement {

    chain: Chain = { rows: [], elseValue: '' };
    columns: () => Column[];
    currentName: () => string;
    onChange: (formula: string) => void;
    $rows: HTMLElement;
    $addRow: HTMLButtonElement;
    $elseRow: HTMLElement;
    $else: HTMLInputElement;
    lastFormula: string | null = null;
    lastRepresentable = true;
    decSymbol: () => string;
    lastDecSymbol = '.';
    owner: string | null = null;
    // called whenever validationMessage() may have changed
    onValidity: () => void = () => {};

    // decSymbol: the decimal symbol of the settings, for typing and showing numbers
    constructor(columns: () => Column[], currentName: () => string, onChange: (formula: string) => void,
            decSymbol: () => string = () => '.') {
        super();
        this.columns = columns;
        this.currentName = currentName;
        this.onChange = onChange;
        this.decSymbol = decSymbol;
        this.classList.add('jmv-conditions-builder');
        this.setAttribute('data-warning', _('The current formula cannot be shown as conditions; editing here will replace it.'));

        // the host places this in the mode bar, so it costs no vertical space here
        this.$addRow = h('button', { class: 'add-row' }, h('span', { class: 'plus' }), _('Add rule')) as HTMLButtonElement;
        this.$addRow.addEventListener('click', () => {
            this.chain.rows.push(this._emptyRow());
            this.render();
            this._commit();
        });

        this.$rows = h('div', { class: 'rows' });
        this.append(this.$rows);

        // the else row scrolls with the conditions rather than being pinned
        this.$elseRow = h('div', { class: 'row else-row' });
        this.$elseRow.append(h('span', { class: 'tag' }, _('else use')));
        this.$else = h('input', { type: 'text', class: 'value', placeholder: _('e.g. "other"') }) as HTMLInputElement;
        this.$else.addEventListener('change', () => { this.chain.elseValue = this.$else.value; this._check(this.$else); this._commit(); });
        this.$else.addEventListener('keydown', (e: KeyboardEvent) => { if (e.key === 'Enter') this.$else.blur(); });
        this.$elseRow.append(this.$else);
    }

    _emptyRow(): Row {
        return { clauses: [ { variable: '', op: '==', value: '' } ], joins: [], value: '' };
    }

    _columnNames(): string[] {
        return this.columns().map(c => c.name);
    }

    // which variable the rules belong to. Another one with the same formula
    // (none yet, most often) is not to inherit rows that were never finished.
    setOwner(owner: string) {
        if (owner !== this.owner)
            this.lastFormula = null;
        this.owner = owner;
    }

    // load a formula; returns false when it could not be represented as rows
    // (also on a reload of the same formula, which keeps the warning up)
    setFormula(formula: string): boolean {
        let decSymbol = this.decSymbol();
        if (formula === this.lastFormula && decSymbol === this.lastDecSymbol)
            return this.lastRepresentable;
        let chain = formulaToChain(formula, this._columnNames(), decSymbol);
        if (chain === null) {
            this.setUnrepresentable(formula);
            return false;
        }
        if (chain.rows.length === 0)
            chain.rows.push(this._emptyRow());
        this.chain = chain;
        this.lastFormula = formula;
        this.lastDecSymbol = decSymbol;
        this.lastRepresentable = true;
        this.render();
        return true;
    }

    // show an empty builder for something that is not an IF chain at all
    // (e.g. a multi-element transform from the old editor); `key` stands in
    // for its formula, so that editing here replaces it
    setUnrepresentable(key: string) {
        if (key === this.lastFormula && ! this.lastRepresentable)
            return;
        this.chain = { rows: [ this._emptyRow() ], elseValue: '' };
        this.lastFormula = key;
        this.lastRepresentable = false;
        this.render();
    }

    // why the rules cannot be saved, or '' (shown by the host)
    validationMessage(): string {
        return chainProblem(this.chain, this.decSymbol());
    }

    // marks a value that cannot be saved
    _check($input: HTMLInputElement) {
        let problem = valueProblem($input.value, this.decSymbol());
        $input.classList.toggle('invalid', problem !== '');
        if (problem !== '')
            $input.title = problem;
        else
            $input.removeAttribute('title');
    }

    _commit() {
        this.onValidity();
        // nothing is saved while a value is invalid
        let decSymbol = this.decSymbol();
        if (chainProblem(this.chain, decSymbol) !== '')
            return;
        let formula = chainToFormula(this.chain, this._columnNames(), decSymbol);
        if (formula === this.lastFormula)
            return;
        this.lastFormula = formula;
        this.lastRepresentable = true;
        this.onChange(formula);
    }

    render() {
        this.$rows.replaceChildren();
        this.chain.rows.forEach((row, ri) => this.$rows.append(this._renderRow(row, ri)));
        this.$rows.append(this.$elseRow);
        this.$else.value = this.chain.elseValue;
        this._check(this.$else);
        this.onValidity();
    }

    // renders one term list (a row body, or the inside of a group) with its
    // join selectors; `path` keeps datalist ids unique across nesting levels
    _renderTerms(terms: Term[], joins: Join[], path: string, isRoot: boolean): HTMLElement {
        let $terms = h('div', { class: 'clauses' });

        let removeAt = (i: number) => {
            terms.splice(i, 1);
            joins.splice(Math.max(i - 1, 0), 1);
            this.render();
            this._commit();
        };

        terms.forEach((term, ti) => {
            let $lead = h('div', { class: 'lead' });
            if (ti === 0)
                $lead.append(h('span', { class: 'tag' }, isRoot ? _('if') : ''));
            else {
                let $join = h('select', { class: 'join' }) as HTMLSelectElement;
                for (let j of ['and', 'or']) {
                    let $o = h('option', { value: j }, j) as HTMLOptionElement;
                    if (joins[ti - 1] === j) $o.selected = true;
                    $join.append($o);
                }
                $join.addEventListener('change', () => { joins[ti - 1] = $join.value as Join; this._commit(); });
                $lead.append($join);
            }

            if (isGroup(term)) {
                let $group = h('div', { class: 'group' });
                $group.append($lead);
                let $inner = h('div', { class: 'group-body' });
                $inner.append(this._renderTerms(term.terms, term.joins, path + '-' + ti, false));
                $group.append($inner);
                let $ungroup = h('button', { class: 'remove-clause', title: _('Remove bracket (keep its parts)') }, '⌦');
                $ungroup.addEventListener('click', () => {
                    // splice the group's terms back into the parent list
                    let args: any[] = [ti, 1, ...term.terms];
                    terms.splice.apply(terms, args);
                    joins.splice(ti, 0, ...term.joins);
                    this.render();
                    this._commit();
                });
                $group.append($ungroup);
                let $rm = h('button', { class: 'remove-clause', title: _('Remove condition part') }, '×');
                $rm.addEventListener('click', () => removeAt(ti));
                $group.append($rm);
                $terms.append($group);
                return;
            }

            let clause = term as Clause;
            let $line = h('div', { class: 'clause' });
            $line.append($lead);

            let $var = h('select', { class: 'variable' }) as HTMLSelectElement;
            $var.append(h('option', { value: '' }, _('variable…')));
            let selected: Column | null = null;
            for (let col of this.columns()) {
                if ( ! col.name || col.columnType === ColumnType.FILTER || col.name === this.currentName())
                    continue;
                let $o = h('option', { value: col.name }, col.name) as HTMLOptionElement;
                if (col.name === clause.variable) { $o.selected = true; selected = col; }
                $var.append($o);
            }
            if (clause.variable !== '' && selected === null) {
                let $o = h('option', { value: clause.variable }, clause.variable) as HTMLOptionElement;
                $o.selected = true;
                $var.append($o);
            }
            $line.append($var);

            let $op = h('select', { class: 'op' }) as HTMLSelectElement;
            for (let op of OPERATORS) {
                let $o = h('option', { value: op }, op) as HTMLOptionElement;
                if (op === clause.op) $o.selected = true;
                $op.append($o);
            }
            $line.append($op);

            let listId = 'jmv-cond-levels-' + path + '-' + ti;
            let $val = h('input', { type: 'text', class: 'value', placeholder: _('value'), list: listId }) as HTMLInputElement;
            $val.value = clause.value;
            this._check($val);
            let $list = h('datalist', { id: listId });
            let fillLevels = (col: Column | null) => {
                $list.replaceChildren();
                if (col && col.levels)
                    for (let lvl of col.levels)
                        $list.append(h('option', { value: lvl.label }));
            };
            fillLevels(selected);
            $line.append($val, $list);

            $var.addEventListener('change', () => {
                clause.variable = $var.value;
                fillLevels(this.columns().find(c => c.name === $var.value) || null);
                this._commit();
            });
            $op.addEventListener('change', () => { clause.op = $op.value; this._commit(); });
            $val.addEventListener('change', () => { clause.value = $val.value; this._check($val); this._commit(); });
            $val.addEventListener('keydown', (e: KeyboardEvent) => { if (e.key === 'Enter') $val.blur(); });

            if (terms.length > 1) {
                let $rm = h('button', { class: 'remove-clause', title: _('Remove condition part') }, '×');
                $rm.addEventListener('click', () => removeAt(ti));
                $line.append($rm);
            }
            $terms.append($line);
        });

        let $actions = h('div', { class: 'term-actions' });
        let $addClause = h('button', { class: 'add-clause' }, '+ ' + _('and / or condition'));
        $addClause.addEventListener('click', () => {
            terms.push({ variable: '', op: '==', value: '' });
            joins.push('and');
            this.render();
        });
        $actions.append($addClause);

        let $addGroup = h('button', { class: 'add-clause' }, '+ ' + _('bracket'));
        $addGroup.addEventListener('click', () => {
            terms.push({ terms: [ { variable: '', op: '==', value: '' }, { variable: '', op: '==', value: '' } ], joins: [ 'or' ] });
            joins.push('and');
            this.render();
        });
        $actions.append($addGroup);
        $terms.append($actions);
        return $terms;
    }

    _renderRow(row: Row, ri: number): HTMLElement {
        let $row = h('div', { class: 'row' });
        $row.append(this._renderTerms(row.clauses, row.joins, String(ri), true));

        let $use = h('div', { class: 'use' });
        $use.append(h('span', { class: 'tag' }, _('use')));
        let $useVal = h('input', { type: 'text', class: 'value', placeholder: _('e.g. "high"') }) as HTMLInputElement;
        $useVal.value = row.value;
        this._check($useVal);
        $useVal.addEventListener('change', () => { row.value = $useVal.value; this._check($useVal); this._commit(); });
        $useVal.addEventListener('keydown', (e: KeyboardEvent) => { if (e.key === 'Enter') $useVal.blur(); });
        $use.append($useVal);
        let $rmRow = h('button', { class: 'remove-row', title: _('Remove rule') }, '×');
        $rmRow.addEventListener('click', () => {
            this.chain.rows.splice(ri, 1);
            this.render();
            this._commit();
        });
        $use.append($rmRow);
        $row.append($use);
        return $row;
    }
}

customElements.define('jmv-conditions-builder', ConditionsBuilder);

export default ConditionsBuilder;
