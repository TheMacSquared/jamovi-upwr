// The native coordinator polls this document. Never infer success from a click.
(() => {
    if (window !== top || location.origin !== 'http://localhost:41337') return;
    const model = () => document.querySelector('#spreadsheet')?.model;
    const backstage = () => document.querySelector('#backstage')?.model;
    let token, result, dialog, frozen = false;
    function dirty() {
        if (document.querySelector('#spreadsheet')?._editing) return -1;
        const edited = model()?.get('edited');
        return edited === true ? 1 : edited === false ? 0 : -1;
    }
    function removeDialog() {
        if (dialog) {
            dialog.close();
            dialog.remove();
            dialog = null;
        }
    }
    function release() {
        removeDialog();
        if (frozen) document.body.inert = false;
        frozen = false;
        token = null;
    }
    function message(text) {
        removeDialog();
        dialog = document.createElement('dialog');
        dialog.setAttribute('aria-labelledby', 'lab-question');
        dialog.innerHTML = `<style>
        dialog.lab-question{width:min(480px,85vw);box-sizing:border-box;border:1px solid var(--jupwr-line,#ddd);
          background:var(--jupwr-warm-surface,#faf8f7);color:#333;padding:24px;
          border-radius:12px;box-shadow:0 12px 42px #24151a38;font:14px system-ui}
        dialog.lab-question::backdrop{background:#21151a50}
        .lab-question h2{color:#832034;font:600 18px system-ui;margin:0 0 12px;overflow-wrap:anywhere}
        .lab-question p{margin:0 0 22px;line-height:1.55}
        .lab-question footer{display:flex;gap:8px;flex-wrap:wrap;justify-content:flex-end}
        .lab-question button{font:500 13px system-ui;padding:8px 11px;border:1px solid #d6cfcc;border-radius:6px;cursor:pointer;background:white;color:#393434}
        .lab-question button.primary{background:#832034;color:white;border-color:#832034}
        .lab-question button.discard{color:#832034;margin-right:auto}
        .lab-question button:hover{filter:brightness(.94)}
        </style><h2 id="lab-question"></h2><p></p><footer></footer>`;
        dialog.className = 'lab-question';
        dialog.querySelector('h2').textContent = text;
        document.body.append(dialog);
        dialog.oncancel = e => { e.preventDefault(); finish('cancel'); };
    }
    function button(label, action, kind = '') {
        const b = document.createElement('button');
        b.textContent = label;
        b.type = 'button';
        b.className = kind;
        b.onclick = action;
        dialog.querySelector('footer').append(b);
        return b;
    }
    function finish(choice) {
        removeDialog();
        if (choice !== 'cancel') window.labClose.freeze();
        result = choice;
    }
    function failed(reason) {
        message('Dokument pozostaje otwarty');
        dialog.querySelector('p').textContent = reason;
        const ok = button('OK', () => finish('cancel'), 'primary');
        dialog.showModal();
        ok.focus();
    }
    async function save(all) {
        removeDialog();
        const bs = backstage();
        if (!bs || bs.get('activated')) {
            failed('Zakończ operację w menu pliku i spróbuj ponownie.');
            return;
        }
        const instance = bs.instance;
        const original = instance.save;
        const current = token;
        let download = false;
        // A temporary download is not proof that the file reached the computer.
        const wrapped = async function(...args) {
            const status = await original.apply(this, args);
            if (status?.download) download = true;
            return status;
        };
        instance.save = wrapped;
        try {
            if (instance.attributes.saveFormat) await bs.requestSave();
            else await bs.externalRequestSave();
            if (current !== token) return;
            if (download) {
                model().set('edited', true);
                failed('Sprawdź pobrany plik. Lab nie może potwierdzić pobrania. Aby zapisać przed zamknięciem, wybierz „Ten komputer”.');
            } else if (dirty() === 0) finish(all ? 'all' : 'saved');
            else finish('cancel');
        } catch (error) {
            if (current !== token) return;
            if (error) failed('Zapis nie powiódł się. Sprawdź miejsce zapisu i spróbuj ponownie.');
            else finish('cancel');
        } finally {
            if (instance.save === wrapped) instance.save = original;
        }
    }
    function begin(id, count, auto, scope, number) {
        release();
        token = id;
        result = 'pending';
        if (dirty() !== 1) return finish('cancel');
        if (auto) return void save(true);
        const title = document.querySelector('.header-file-name')?.textContent?.trim() || 'Bez nazwy';
        message('Zapisać zmiany w „' + title + '”?');
        const context = {tab:'Zamykanie karty',window:'Zamykanie okna',quit:'Zamykanie LOS-stat Lab'};
        dialog.querySelector('p').textContent = context[scope] + ' · Karta ' + number +
            (count > 1 ? ' · Niezapisane dokumenty: ' + count + '. „Odrzuć” dotyczy tylko tej karty.' :
            '. Jeśli odrzucisz zmiany, nie zostaną zapisane.');
        button('Odrzuć', () => finish('discard'), 'discard');
        button('Anuluj', () => finish('cancel'));
        if (count > 1) button('Zapisz wszystkie', () => save(true));
        const first = button('Zapisz', () => save(false), 'primary');
        dialog.showModal();
        first.focus();
    }
    window.labClose = {
        dirty, begin, release,
        prepare() {
            document.activeElement?.blur();
            window.labClose.freeze();
        },
        poll(id) { return token === id ? result : 'cancel'; },
        freeze() {
            if (!document.body.inert) {
                document.body.inert = true;
                frozen = true;
            }
        }
    };
})();
