import { inputRule } from './readiness';
import source from './PYTANIA.md?raw';

interface Question {
    when?: string;
    text: string;
}

type Bank = Map<string, Question[]>;
type Options = Record<string, any>;

export interface Review {
    subject: string;
    questions: string[];
    specific?: boolean;
}

// Only the labels below are interpreted. Markdown never runs as code or HTML.
function conditions(key: string, o: Options): Record<string, boolean> {
    if (key.startsWith('distrACTION::'))
        return {
            'prawdopodobieństwo': !!o.DistributionFunction,
            'kwantyle': !!o.QuantileFunction,
            'dane empiryczne': !!o.empVar,
        };
    const spread = (active: boolean) => ({
        'jednorodność włączona': active && !!o.homog,
        'jednorodność wyłączona': active && !o.homog,
    });
    switch (key) {
        case 'jCzest::tabela':
            return {
                'procenty': !!o.pc && o.pc !== 'none',
                'oczekiwane': !!o.exp,
                'chi-kwadrat': !!(o.chiSq || o.chiSqCorr),
                'Fisher': !!o.fisher,
                'V Craméra': !!o.effSize,
            };
        case 'jANOVA::anova': {
            const plain = !o.blocks?.length && !o.covs?.length;
            const multiple = o.factors?.length > 1;
            const kw = plain && !!o.nonpar && !multiple;
            const art = plain && !!o.nonpar && multiple;
            const welch = plain && !!o.welch;
            const comparisons = !kw && !(welch && multiple);
            const effect = !!(o.eta || o.partEta || o.omega);
            return {
                'rangowy': kw,
                'Dunn': kw,
                'ART': art,
                'porównania ART': art && o.postHoc !== 'none',
                'Welch': welch,
                ...spread(!kw && !welch),
                'interakcje': multiple && o.interactions !== false,
                'bez porównań': comparisons && o.postHoc === 'none',
                'porównania': comparisons && o.postHoc !== 'none',
                'miara efektu': !kw && effect,
                'bez miary efektu': !kw && !effect,
            };
        }
        case 'jCI::cionemean':
            return {
                'średnia': !o.stat || o.stat === 'mean',
                'mediana': o.stat === 'median',
                'średnia ucięta': o.stat === 'trimmed',
            };
        case 'jRISK::lifetime':
            return { 'parametry': o.mode !== 'data', 'dane': o.mode === 'data' };
        case 'jmv::linReg':
        case 'jmv::logRegBin':
        case 'jmv::logRegMulti':
        case 'jmv::logRegOrd':
            return {
                ...(key === 'jmv::linReg' ? { 'R²': !!o.r2, 'RMSE': !!o.rmse } : {}),
                'tylko AIC': !!o.aic && !o.bic,
                'tylko BIC': !!o.bic && !o.aic,
                'AIC i BIC': !!o.aic && !!o.bic,
            };
        case 'jRegr::logistyczna':
            return { 'AIC i BIC': !!o.ic };
        case 'jRegr::liniowa': {
            const multiple = (o.covs?.length || 0) + (o.factors?.length || 0) > 1;
            return {
                'AIC i BIC': !!o.ic,
                'ilościowe': !!o.covs?.length,
                'jakościowe': !!o.factors?.length,
                'tylko ilościowe': !o.factors?.length && !!o.covs?.length,
                'tylko jakościowe': !o.covs?.length && !!o.factors?.length,
                'kilka predyktorów': multiple,
                'wykres reszt': !!o.resPlot,
                'VIF': multiple && !!o.vif,
            };
        }
        case 'scatr::area':
            return {
                'jedna seria': !o.group,
                'skumulowany': !!o.group && o.stacked !== false,
                'nakładany': !!o.group && o.stacked === false,
            };
        case 'scatr::stackbar':
            return {
                'liczebności': o.barType === 'count',
                'procenty': o.barType !== 'count',
                'segmenty': !o.barType || o.barType === 'percent',
                'obok siebie': o.barType === 'percentDodge' || o.barType === 'count',
            };
        case 'jTestyT::ttestpaired':
        case 'jTestyT::ttestone':
            return { 'test t': !!o.student, 'Wilcoxon': !!o.nonpar, 'test znaków': !!o.sign };
        case 'jTestyT::ttesttwo':
            return {
                'test t': !!(o.student || o.welch),
                'normalność': !!(o.student || o.welch) && !o.norm && !o.qq,
                'Shapiro–Wilk': !!o.norm && !o.qq,
                'Q–Q': !!o.qq,
                'wykres grup': !!o.plot,
                'oba testy t': !!o.student && !!o.welch,
                ...spread(!!o.student && !o.welch),
                'tylko Welch': !o.student && !!o.welch,
                'Mann–Whitney': !!o.nonpar,
                'jednostronny': !!o.hypothesis && o.hypothesis !== 'different',
            };
        case 'jRegr::korelacja': {
            const interval = o.ci && o.method !== 'kendall';
            return {
                'Pearson': o.method === 'pearson',
                'Kendall': o.method === 'kendall',
                'Spearman': o.method === 'spearman',
                'wykres': !!o.plot,
                'bez wykresu': !o.plot,
                'macierz': o.vars?.length > 2,
                'para z przedziałem': o.vars?.length === 2 && !!interval,
                'para bez przedziału': o.vars?.length === 2 && !interval,
            };
        }
        case 'jEksplor::ilosciowe':
            return {
                'braki': !!o.missing,
                'grupy': !!o.splitBy?.length,
                'cała próba': !o.splitBy?.length,
                'histogram': !!o.hist,
                'pudełkowy bez histogramu': !o.hist && !!o.box,
                'bez wykresów': !o.hist && !o.box && !o.qq && !o.ecdf && !o.lorenz,
            };
        default:
            return {};
    }
}

export function parseQuestions(markdown: string) {
    const bank: Bank = new Map();
    const errors: string[] = [];
    let key = '';
    for (const [index, raw] of markdown.split('\n').entries()) {
        const line = raw.trim();
        const error = (reason: string) => errors.push('PYTANIA.md, wiersz ' + (index + 1) + ' — ' + reason);
        if (line.startsWith('## ')) {
            key = '';
            continue;
        }
        if (line.startsWith('### ')) {
            key = line.match(/`([^`]+)`$/)?.[1] || '';
            if (!key || bank.has(key)) {
                error(key ? 'powtórzony klucz ' + key : 'brak klucza w nagłówku');
                key = '';
            }
            else
                bank.set(key, []);
            continue;
        }
        if (!key || !line || line.startsWith('>'))
            continue;
        const match = line.match(/^-\s+(?:\[([^\]]+)\]\s+)?(.+)$/);
        if (!match || match[2].startsWith('[')) {
            error('oczekiwano „- Pytanie” lub „- [warunek] Pytanie”');
            continue;
        }
        const [, when, text] = match;
        if (when && !Object.hasOwn(conditions(key, {}), when)) {
            error('nieznany warunek [' + when + '] dla ' + key);
            continue;
        }
        bank.get(key)!.push({ when, text });
    }
    if (!bank.get('ogólne')?.length)
        errors.push('PYTANIA.md — brakuje pytań ogólnych');
    return { bank, errors };
}

const catalog = parseQuestions(source);
if (catalog.errors.length)
    console.error(catalog.errors.join('\n'));

export function reviewFor(key: string, o: Options, bank = catalog.bank): Review {
    const vars: string[] = o.vars || [];
    const factors: string[] = o.factors || [];
    const incomplete = (subject: string) => ({ subject, questions: [] });
    const ready = inputRule(key);
    if (ready && !ready(o))
        return incomplete('Wybierz wymagane zmienne w opcjach analizy.');
    let subject = 'Pytania do analizy';
    switch (key) {
        case 'jANOVA::anova':
            if (!o.dep || !factors.length)
                return incomplete('Wybierz zmienną zależną i czynnik.');
            subject = [o.dep, ...factors].join(' · ');
            break;
        case 'jTestyT::ttesttwo':
            if (!vars.length || !o.group || !(o.student || o.welch || o.nonpar))
                return incomplete('Wybierz pomiar, grupę i test.');
            subject = [...vars, o.group].join(' · ');
            break;
        case 'jRegr::korelacja':
            if (vars.length < 2)
                return incomplete('Wybierz przynajmniej dwie zmienne.');
            subject = vars.join(' · ');
            break;
        case 'jEksplor::ilosciowe':
            if (!vars.length)
                return incomplete('Wybierz zmienną ilościową.');
            subject = [...vars, ...(o.splitBy || [])].join(' · ');
            break;
    }
    const active = conditions(key, o);
    const own = bank.get(key);
    const questions = (own || []).filter(q => !q.when || active[q.when]).map(q => q.text);
    if (own?.length)
        return { subject, questions, specific: true };
    return { subject: 'Pytania ogólne', questions: (bank.get('ogólne') || []).map(q => q.text) };
}
