import { h } from '../../common/htmlelementcreator';
import type { Analysis } from '../analyses';
import type Instance from '../instance';
import type { ResultsView } from '../results';
import { reviewFor, type Review } from './questions';
import type { RibbonView } from '../ribbon';
import '../workflows.css';
import './panel.css';

export interface ReviewPanel {
    // Shows the questions for an analysis chosen elsewhere, without selecting it.
    follow: (a: Analysis) => void;
    // Set by the notebook, where selecting an analysis would open its options.
    // Returns false when the notebook is closed.
    onPick?: (a: Analysis) => boolean;
}

export function installReview(instance: Instance, ribbon: RibbonView, results: ResultsView): ReviewPanel {
    const reviewButton = h('button', { type: 'button', class: 'jupwr-card-button los-review-toggle' }, 'Autorecenzja');
    const firstAction = document.querySelector('#results .jupwr-card-header .jupwr-card-button')!;
    const review = setupReview(instance, results, reviewButton);
    // Classic has no results header, so keep the action next to Help.
    const placeReview = () => {
        if (document.documentElement.dataset.uiStyle === 'classic')
            ribbon.$header.querySelector('.jmv-ribbon-help')!.before(reviewButton);
        else
            firstAction.before(reviewButton);
    };
    placeReview();
    new MutationObserver(placeReview).observe(document.documentElement, { attributeFilter: ['data-ui-style'] });
    return review;
}

function setupReview(instance: Instance, results: ResultsView, launcher: HTMLButtonElement): ReviewPanel {
    const analyses = instance.analyses();
    const panel = h('aside', { id: 'los-review', 'aria-label': 'Autorecenzja' });
    const close = h('button', { type: 'button', class: 'los-panel-close', 'aria-label': 'Zamknij autorecenzję' }, '×');
    const select = h('select', { 'aria-label': 'Recenzowana analiza' });
    const content = h('div');
    const status = h('p', { role: 'status' });
    panel.append(h('div', { class: 'los-panel-header' }, h('h2', {}, 'Autorecenzja'), close),
        h('div', { class: 'los-panel-body' }, select, content, status));
    document.getElementById('main')!.append(panel);
    launcher.setAttribute('aria-controls', panel.id);
    let current: Analysis | undefined;
    let last = '';
    const drafts = new WeakMap<Analysis, Map<string, string>>();
    const list = () => Array.from(analyses).filter(a => a.hasUserOptions());

    function render() {
        const items = list();
        if (panel.hidden)
            return;
        if (!current || !items.includes(current))
            current = items.at(-1);
        const a = current;
        const titles = items.map(item => item.options?.getHeading() || item.results?.title || item.name);
        let review: Review = { subject: 'Utwórz analizę na wstążce lub otwórz dokument z wynikami.', questions: [] as string[] };
        if (a) {
            if (!a.isReady || a.missingModule || (a.arbitraryCode && !a.enabled))
                review.subject = 'Analiza jest wyłączona lub jeszcze niedostępna.';
            else if (a.results?.error?.message || a.results?.status === 4)
                review.subject = 'Sprawdź komunikat błędu w wynikach przed interpretacją.';
            else
                review = reviewFor(a.ns + '::' + a.name, a.options.getValues());
        }
        // Repeated engine updates must not steal focus while a student writes.
        const identity = JSON.stringify([items.map(item => item.id), titles, a?.id, review]);
        if (last === identity)
            return;
        last = identity;
        status.textContent = '';
        select.hidden = !a;
        select.replaceChildren(...items.map((item, i) => new Option((i + 1) + '. ' + titles[i], String(item.id))));
        content.replaceChildren(h('p', { class: 'subject' }, review.subject));
        if (!a)
            return;
        select.value = String(a.id);
        if (!review.questions.length)
            return;
        const answers = drafts.get(a) || new Map<string, string>();
        drafts.set(a, answers);
        const save = h('button', { type: 'button', class: 'primary' }, 'Dopisz odpowiedzi do raportu');
        const entries = review.questions.map((question, i) => {
            const key = JSON.stringify([review.subject, question]);
            const input = h('textarea', { rows: '2', placeholder: 'Twoje uzasadnienie…' });
            input.value = answers.get(key) || '';
            input.oninput = () => {
                answers.set(key, input.value);
                status.textContent = '';
            };
            content.append(h('label', {}, h('b', {}, String(i + 1)), question, input));
            return { input, key, question };
        });
        if (review.specific) {
            content.append(save, h('p', {}, 'Szkice pozostają w tej karcie. Po dopisaniu odpowiedzi zapisz dokument .omv.'));
            save.onclick = () => {
                const filled = entries.filter(e => e.input.value.trim());
                if (!filled.length) {
                    status.textContent = 'Wpisz przynajmniej jedną odpowiedź.';
                    return;
                }
                const address = 'results//topText';
                const old = a.options.getValues()[address]?.ops || [];
                const text = filled.map(e => e.question + '\n' + e.input.value.trim()).join('\n\n');
                a.setOptions({ [address]: { ops: [...old, { insert: 'Autorecenzja · ' + review.subject + '\n' + text + '\n' }] } });
                a.annotationChanged(panel, address);
                for (const e of filled) {
                    answers.delete(e.key);
                    e.input.value = '';
                }
                status.textContent = 'Dopisano do raportu pod tytułem analizy.';
                results.richView.resources[a.id]?.$container.scrollIntoView({ block: 'start' });
            };
        }
        else
            content.append(h('p', {}, 'Dla tej metody dostępne są tylko pytania ogólne. Szkice pozostają w tej karcie.'));
    }

    function show(open: boolean) {
        panel.hidden = !open;
        document.body.classList.toggle('los-reviewing', open);
        launcher.setAttribute('aria-expanded', String(open));
        render();
        window.dispatchEvent(new Event('resize'));
    }
    const review: ReviewPanel = {
        follow: a => {
            current = a;
            render();
        },
    };
    select.onchange = () => {
        current = analyses.get(Number(select.value)) || undefined;
        if (current && !review.onPick?.(current)) {
            instance.set('selectedAnalysis', current);
            results.richView.resources[current.id]?.$container.scrollIntoView({ block: 'start' });
        }
        render();
    };
    instance.on('change:selectedAnalysis', () => {
        const selected = instance.get('selectedAnalysis');
        if (selected && typeof selected !== 'string' && selected.hasUserOptions()) {
            current = selected;
            render();
        }
    });
    analyses.on('analysisCreated', (a: Analysis) => {
        if (a.hasUserOptions()) {
            current = a;
            a.ready.then(render);
            render();
        }
    });
    analyses.on('analysesReordered analysisDeleted analysisOptionsChanged analysisResultsChanged analysisHeadingChanged', render);
    launcher.onclick = () => show(!!panel.hidden);
    close.onclick = () => { show(false); launcher.focus(); };
    current = list()[0];
    panel.hidden = true;
    launcher.setAttribute('aria-expanded', 'false');
    render();
    return review;
}
