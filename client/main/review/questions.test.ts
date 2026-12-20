import { readdirSync, readFileSync, statSync } from 'node:fs';
import { join } from 'node:path';
import { describe, expect, it } from 'vitest';
import source from './PYTANIA.md?raw';
import { parseQuestions, reviewFor } from './questions';

const general = '### Pytania `ogólne`\n- Pytanie wspólne\n';
const sample = (key: string, lines: string) => parseQuestions(general + '### Test `' + key + '`\n' + lines);

describe('Autorecenzja', () => {
    it('validates the edited file without fixing the wording or question count', () => {
        expect(parseQuestions(source).errors).toEqual([]);
    });

    it('lists every repository analysis except the empty annotation block', () => {
        const name = (file: string) => readFileSync(file, 'utf8').match(/^name:\s*([\w.]+)/m)![1];
        const expected = new Set<string>();
        const root = join(import.meta.dirname, '../../..');
        for (const dir of readdirSync(root, { withFileTypes: true })) {
            if (!dir.isDirectory())
                continue;
            const path = join(root, dir.name, 'jamovi');
            if (!statSync(path, { throwIfNoEntry: false })?.isDirectory())
                continue;
            const files = readdirSync(path).filter(f => f.endsWith('.a.yaml'));
            if (!files.length)
                continue;
            const ns = name(join(path, '0000.yaml'));
            for (const file of files)
                expected.add(ns + '::' + name(join(path, file)));
        }
        expected.delete('jmv::empty');
        const keys = [...parseQuestions(source).bank.keys()].filter(k => k !== 'ogólne');
        expect(keys.filter(k => !/^\w+::\w+$/.test(k))).toEqual([]);
        expect([...expected].filter(k => !keys.includes(k))).toEqual([]);
    });

    it('accepts a new set, preserves order and ignores editorial notes', () => {
        const { bank } = sample('jCI::cionemean', '- A\n> Komentarz\n- B\n');
        expect(reviewFor('jCI::cionemean', {}, bank)).toMatchObject({ specific: true, questions: ['A', 'B'] });
        expect(reviewFor('external::anova', {}, bank).questions).toEqual(['Pytanie wspólne']);
        expect(reviewFor('jCI::cionemean', {}, sample('jCI::cionemean', '').bank).questions).toEqual(['Pytanie wspólne']);
    });

    it('reports the line of an invalid label or repeated key', () => {
        const { errors } = sample('jRegr::korelacja', '- [literówka] A\n### Inny `jRegr::korelacja`');
        expect(errors[0]).toContain('wiersz 4');
        expect(errors[1]).toContain('wiersz 5');
    });

    it.each(['jANOVA::anova', 'jTestyT::ttesttwo', 'jRegr::korelacja', 'jEksplor::ilosciowe'])('waits for the specification of %s', key => {
        expect(reviewFor(key, {}).questions).toEqual([]);
    });

    it('changes questions when a plot or method changes', () => {
        const key = 'jRegr::korelacja';
        const { bank } = sample(key, '- [bez wykresu] A\n- [Spearman] B\n- [para z przedziałem] C');
        const questions = (plot: boolean, method: string) => reviewFor(key, {
            vars: ['A', 'B'], plot, method, ci: true,
        }, bank).questions;
        expect(questions(false, 'pearson')).toEqual(['A', 'C']);
        expect(questions(true, 'spearman')).toEqual(['B', 'C']);
        expect(questions(true, 'kendall')).toEqual(['Pytanie wspólne']);
    });

    it('separates the omnibus question from effect size and diagnostics', () => {
        const key = 'jANOVA::anova';
        const { bank } = sample(key, '- A\n- [jednorodność włączona] B\n- [bez porównań] C\n- [miara efektu] D');
        const spec = { dep: 'X', factors: ['A'], postHoc: 'none' };
        expect(reviewFor(key, spec, bank).questions).toEqual(['A', 'C']);
        expect(reviewFor(key, { ...spec, eta: true, homog: true }, bank).questions).toEqual(['A', 'B', 'C', 'D']);
    });

    it('distinguishes tests for two groups', () => {
        const key = 'jTestyT::ttesttwo';
        const { bank } = sample(key, '- [tylko Welch] A\n- [Mann–Whitney] B');
        const base = { vars: ['X'], group: 'G' };
        expect(reviewFor(key, { ...base, welch: true }, bank).questions).toEqual(['A']);
        expect(reviewFor(key, { ...base, nonpar: true }, bank).questions).toEqual(['B']);
    });
});
