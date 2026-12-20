import { readdirSync, readFileSync, statSync } from 'node:fs';
import { join } from 'node:path';
import { describe, expect, it } from 'vitest';
import { inputRule } from './readiness';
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
        expect(reviewFor('jCI::cionemean', { dep: 'X' }, bank)).toMatchObject({ specific: true, questions: ['A', 'B'] });
        expect(reviewFor('external::anova', {}, bank).questions).toEqual(['Pytanie wspólne']);
        expect(reviewFor('jCI::cionemean', { dep: 'X' }, sample('jCI::cionemean', '').bank).questions).toEqual(['Pytanie wspólne']);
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
        expect(questions(true, 'kendall')).toEqual([]);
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

describe('Dobór pytań do wykonanej analizy', () => {
    function labels(key: string, options: Record<string, unknown>, names: string[]) {
        const { bank, errors } = sample(key, names.map(n => '- [' + n + '] ' + n).join('\n'));
        expect(errors).toEqual([]);
        return reviewFor(key, options, bank).questions;
    }

    it('checks required inputs throughout the catalog, except parameter-only modes', () => {
        const custom = ['jANOVA::anova', 'jTestyT::ttesttwo', 'jRegr::korelacja', 'jEksplor::ilosciowe'];
        const standalone = ['jRISK::lifetime', 'jRISK::relsystem', 'jSpace::rasterstats', 'jSpace::tleorbit',
            'jRol::plan', 'jPomiar::budzet', 'jPomiar::propagacja'];
        for (const key of parseQuestions(source).bank.keys()) {
            if (key === 'ogólne' || custom.includes(key))
                continue;
            expect(inputRule(key), key).toBeDefined();
            expect(inputRule(key)!({}), key).toBe(standalone.includes(key) || key.startsWith('distrACTION::'));
        }
    });

    it('waits for all inputs and follows changes of data layout', () => {
        expect(reviewFor('jRegr::liniowa', { dep: 'Y' }).questions).toEqual([]);
        expect(reviewFor('jRISK::lifetime', { mode: 'data' }).questions).toEqual([]);
        expect(reviewFor('jmv::pca', { vars: ['X'] }).questions).toEqual([]);
        expect(reviewFor('jTestyT::ttestpaired', { pairs: [{ i1: 'X' }] }).questions).toEqual([]);
        expect(inputRule('scatr::dens')!({ var: 'X', mode: 'wide' })).toBe(false);
        expect(inputRule('scatr::dens')!({ vars: ['X', 'Y'], mode: 'wide' })).toBe(true);
    });

    const anova = (o: Record<string, unknown>) => labels('jANOVA::anova',
        { dep: 'Y', factors: ['A'], postHoc: 'tukey', ...o },
        ['rangowy', 'Dunn', 'ART', 'porównania ART', 'Welch', 'interakcje', 'porównania', 'bez porównań', 'bez miary efektu']);

    it('uses Dunn and epsilon squared even with ordinary comparisons disabled', () => {
        expect(anova({ nonpar: true, postHoc: 'none' })).toEqual(['rangowy', 'Dunn']);
    });
    it.each(['blocks', 'covs'])('ignores unavailable tests with %s', field => {
        expect(anova({ [field]: ['Z'], nonpar: true, welch: true })).toEqual(['porównania', 'bez miary efektu']);
    });
    it('distinguishes factorial Welch, ordinary comparisons and ART', () => {
        const factors = ['A', 'B'];
        expect(anova({ factors, welch: true, interactions: false })).toEqual(['Welch', 'bez miary efektu']);
        expect(anova({ factors })).toEqual(['interakcje', 'porównania', 'bez miary efektu']);
        expect(anova({ factors, nonpar: true })).toContain('porównania ART');
        expect(anova({ factors, nonpar: true, postHoc: 'none' })).not.toContain('porównania ART');
    });
    it.each(['hist', 'box', 'qq', 'ecdf', 'lorenz'])('recognizes the plot %s', plot => {
        expect(labels('jEksplor::ilosciowe', { vars: ['X'], [plot]: true }, ['bez wykresów'])).toEqual([]);
    });
    it.each(['jRegr::liniowa', 'jRegr::logistyczna'])('matches the information criteria switch in %s', key => {
        const model = { dep: 'Y', covs: ['X'] };
        expect(labels(key, model, ['AIC i BIC'])).toEqual([]);
        expect(labels(key, { ...model, ic: true }, ['AIC i BIC'])).toEqual(['AIC i BIC']);
    });
    it.each(['jmv::linReg', 'jmv::logRegBin', 'jmv::logRegMulti', 'jmv::logRegOrd'])('separates criteria in %s', key => {
        const selected = (aic: boolean, bic: boolean) => labels(key,
            { dep: 'Y', blocks: [['X']], aic, bic }, ['tylko AIC', 'tylko BIC', 'AIC i BIC']);
        expect(selected(false, false)).toEqual([]);
        expect(selected(true, false)).toEqual(['tylko AIC']);
        expect(selected(false, true)).toEqual(['tylko BIC']);
        expect(selected(true, true)).toEqual(['AIC i BIC']);
    });
    it('matches probability, quantile and empirical data options independently', () => {
        const names = ['prawdopodobieństwo', 'kwantyle', 'dane empiryczne'];
        const key = 'distrACTION::Normaldistribution';
        expect(labels(key, {}, names)).toEqual([]);
        expect(labels(key, { DistributionFunction: true }, names)).toEqual([names[0]]);
        expect(labels(key, { QuantileFunction: true, empVar: 'X' }, names)).toEqual(names.slice(1));
    });
    it('matches diagnostics to the selected test and available plots', () => {
        const base = { vars: ['X'], group: 'G' };
        const check = (options: object) => labels('jTestyT::ttesttwo', { ...base, ...options },
            ['test t', 'normalność', 'Shapiro–Wilk', 'Q–Q', 'wykres grup']);
        expect(check({ nonpar: true })).toEqual([]);
        expect(check({ welch: true })).toEqual(['test t', 'normalność']);
        expect(check({ student: true, norm: true })).toEqual(['test t', 'Shapiro–Wilk']);
        expect(check({ student: true, norm: true, qq: true, plot: true })).toEqual(['test t', 'Q–Q', 'wykres grup']);
        expect(labels('jTestyT::ttestpaired', { pairs: [{ i1: 'X', i2: 'Y' }], sign: true },
            ['test t', 'Wilcoxon', 'test znaków'])).toEqual(['test znaków']);
    });
    it('shows only requested contingency table statistics', () => {
        const options = { rows: 'X', cols: 'Y', pc: 'none', fisher: true, exp: true };
        expect(labels('jCzest::tabela', options, ['procenty', 'chi-kwadrat', 'oczekiwane', 'Fisher', 'V Craméra']))
            .toEqual(['oczekiwane', 'Fisher']);
    });
    it('matches measures, model inputs and plot types', () => {
        for (const [stat, name] of [['mean', 'średnia'], ['median', 'mediana'], ['trimmed', 'średnia ucięta']])
            expect(labels('jCI::cionemean', { dep: 'X', stat }, ['średnia', 'mediana', 'średnia ucięta'])).toEqual([name]);
        expect(labels('jRegr::liniowa', { dep: 'Y', factors: ['A'] }, ['ilościowe', 'jakościowe'])).toEqual(['jakościowe']);
        expect(labels('jRISK::lifetime', {}, ['dane', 'parametry'])).toEqual(['parametry']);
        expect(labels('scatr::area', { x: 'X', y: 'Y', stacked: true }, ['jedna seria', 'skumulowany'])).toEqual(['jedna seria']);
        expect(labels('scatr::stackbar', { x: 'X', barType: 'percentDodge' }, ['segmenty', 'obok siebie'])).toEqual(['obok siebie']);
    });
});
