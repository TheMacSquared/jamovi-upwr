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
    const spread = (active: boolean) => ({
        'jednorodność włączona': active && !!o.homog,
        'jednorodność wyłączona': active && !o.homog,
    });
    switch (key) {
        case 'jANOVA::anova': {
            const interaction = o.factors?.length > 1 && o.interactions;
            const effect = !o.nonpar && (o.eta || o.partEta || o.omega);
            return {
                'rangowy': !!o.nonpar,
                'Welch': !o.nonpar && !!o.welch,
                ...spread(!o.nonpar && !o.welch),
                'interakcje': !o.nonpar && !!interaction,
                'bez porównań': !o.nonpar && !interaction && o.postHoc === 'none',
                'porównania': !o.nonpar && !interaction && o.postHoc !== 'none',
                'miara efektu': !!effect,
                'bez miary efektu': !effect,
            };
        }
        case 'jTestyT::ttesttwo':
            return {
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
                'grupy': !!o.splitBy?.length,
                'cała próba': !o.splitBy?.length,
                'histogram': !!o.hist,
                'pudełkowy bez histogramu': !o.hist && !!o.box,
                'bez wykresów': !o.hist && !o.box,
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
    const questions = (bank.get(key) || []).filter(q => !q.when || active[q.when]).map(q => q.text);
    if (questions.length)
        return { subject, questions, specific: true };
    return { subject: 'Pytania ogólne', questions: (bank.get('ogólne') || []).map(q => q.text) };
}
