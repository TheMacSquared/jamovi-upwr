// Minimum input for a review, independent of optional output and plot settings.
type Options = Record<string, any>;
type Rule = (o: Options) => boolean;
const has = (value: unknown) => Array.isArray(value) ? value.some(Boolean) : !!value;
const needs = (...fields: string[]): Rule => o => fields.every(field => has(o[field]));
const variables = (min: number): Rule => o => (o.vars?.filter(Boolean).length ?? 0) >= min;
const regression: Rule = o => !!o.dep && (has(o.covs) || has(o.factors));
const model: Rule = o => !!o.dep && has(o.blocks?.[0]);
const pair: Rule = o => !!o.pairs?.some(p => p?.i1 && p.i2 && p.i1 !== p.i2);
const distribution: Rule = o => o.mode === 'wide' ? has(o.vars) : !!o.var;
const parameters: Rule = () => true;
const xy = needs('x', 'y');
const two = needs('var1', 'var2');
const grouped = needs('dep', 'group');
const flow = needs('date', 'value');

const modules: Record<string, Record<string, Rule>> = {
    jEksplor: { jakosciowe: variables(1), szereg: needs('var') },
    jCI: {
        cibootstrap: needs('dep'), cicorrelation: two, cidiffprop: grouped, cionemean: needs('dep'),
        cipairedmeans: two, ciproportion: needs('dep'), ciregression: needs('dep', 'pred'), citwomeans: grouped,
    },
    jTestyT: { ttestone: variables(1), ttestpaired: pair },
    jANOVA: { anovarm: needs('dep', 'subject', 'within') },
    jRegr: { liniowa: regression, logistyczna: regression },
    jCzest: { tabela: needs('rows', 'cols'), zalezne: variables(2), zgodnosc: needs('var') },
    jperm: { permtestone: variables(1), permtestpaired: pair, permtesttwo: needs('vars', 'group') },
    scatr: {
        dens: distribution, discbar: needs('var'), jmvhist: needs('var'), qq: needs('var'),
        raincloud: distribution, mosaic: xy, stackbar: needs('x'), treemap: needs('group'),
        waffle: needs('group'), jmvbox: distribution, stripmean: distribution, violin: distribution,
        circbar: needs('x'), lollipop: needs('x'), wordcloud: needs('words'),
        jmvbar: o => has(o.mode === 'categorical' ? o.catvar : o.mode === 'counts' ? o.counts : o.convar),
        dumbbell: needs('label', 'start', 'end'), meanprofile: variables(2), radar: variables(3),
        slope: needs('start', 'end'), bubble: needs('x', 'y', 'size'), corrgram: variables(2),
        heatmap: xy, hexbin: xy, scat: xy, area: xy, jmvline: xy, pareto: needs('x'),
        parcoord: variables(2), ridge: needs('var', 'group'),
    },
    jRISK: {
        bernoulli: needs('outcomeVar'), eventtables: needs('varA', 'varB'),
        fta: o => !!o.probVar && (o.inputMode !== 'nodes' || needs('labelVar', 'parentVar', 'gateVar')(o)),
        lifetime: o => o.mode !== 'data' || !!o.timeVar,
        relsystem: o => o.mode !== 'data' || !!o.relVar,
    },
    jSpace: {
        autokorelacja: needs('x', 'y', 'wartosc'),
        geomap: needs('lon', 'lat'), satclassify: needs('klasa', 'predyktory'), satgroups: grouped,
        rasterstats: o => o.zrodlo !== 'kolumny' || needs('xKol', 'yKol', 'wartoscKol')(o),
        tleorbit: parameters,
    },
    jRol: {
        plan: parameters, crd: needs('dep', 'factorA'), latin: needs('dep', 'factorA', 'row', 'col'),
        rcbd: needs('dep', 'factorA', 'block'), splitplot: needs('dep', 'factorA', 'factorB', 'block'),
    },
    jPomiar: { budzet: parameters, elipsa: xy, powtorzenia: needs('dep'), propagacja: parameters },
    jWody: { hydrocheck: flow, hydroflow: flow, hydrolow: flow, hydroregime: flow, hydrotrend: flow },
    jmv: {
        mancova: o => o.deps?.length >= 2 && (has(o.factors) || has(o.covs)),
        corrPart: o => variables(2)(o) && has(o.controls),
        logRegMulti: model, logRegOrd: model, logLinear: o => has(o.blocks?.[0]),
        cfa: o => !!o.factors?.length && o.factors.every(f => has(f?.vars)),
        efa: variables(2), pca: variables(2), reliability: variables(2),
        ancova: needs('dep', 'factors', 'covs'), anova: needs('dep', 'factors'),
        anovaNP: needs('deps', 'group'), anovaOneW: needs('deps', 'group'),
        anovaRM: o => o.rmCells?.length >= 2 && o.rmCells.every(cell => !!cell?.measure),
        anovaRMNP: o => o.measures?.length >= 2,
        contTables: needs('rows', 'cols'), contTablesPaired: needs('rows', 'cols'),
        corrMatrix: variables(2), descriptives: variables(1), linReg: model, logRegBin: model,
        propTest2: variables(1), propTestN: needs('var'), qualitative: variables(1), simpleCorr: two,
        ttestIS: needs('vars', 'group'), ttestOneS: variables(1), ttestPS: pair, weights: needs('weights'),
    },
};

export function inputRule(key: string): Rule | undefined {
    const [ns, name] = key.split('::');
    return ns === 'distrACTION' ? parameters : modules[ns]?.[name];
}
