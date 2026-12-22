'use strict';

// Texts of the tab bar and of the questions asked on closing. They belong to
// the main process, which has no access to the client's catalogues.

const pl = {
    untitled: 'Bez nazwy',
    documents: 'Dokumenty',
    newTab: 'Nowy arkusz',
    closeTab: 'Zamknij kartę',
    closeWindow: 'Zamknij okno',
    minimize: 'Minimalizuj',
    maximize: 'Maksymalizuj lub przywróć',
    unsaved: 'Niezapisane zmiany',
    dropHint: 'Upuść na pasku innego okna lub poza paskiem',
    stateUnknown: 'Nie można sprawdzić stanu karty. Spróbuj ponownie.',
    ok: 'OK',
    save: 'Zapisz',
    saveAll: 'Zapisz wszystkie',
    discard: 'Odrzuć',
    cancel: 'Anuluj',
    question: 'Zapisać zmiany w „{title}”?',
    scopeTab: 'Zamykanie karty',
    scopeWindow: 'Zamykanie okna',
    scopeQuit: 'Zamykanie LOS-stat',
    tabNumber: 'Karta {n}',
    one: 'Jeśli odrzucisz zmiany, nie zostaną zapisane.',
    many: 'Niezapisane dokumenty: {count}. „Odrzuć” dotyczy tylko tej karty.',
    staysOpen: 'Dokument pozostaje otwarty',
    busy: 'Zakończ operację w menu pliku i spróbuj ponownie.',
    download: 'Nie można potwierdzić pobrania pliku. Aby zapisać dokument przed zamknięciem, wybierz „Ten komputer”.',
    changed: 'Dokument zmienił się podczas zapisywania. Zapisz go ponownie.',
    failed: 'Zapis nie powiódł się. Sprawdź miejsce zapisu i spróbuj ponownie.',
    dead: 'Karta „{title}” nie odpowiada',
    deadDetail: 'Można ją zamknąć, ale niezapisane zmiany zostaną utracone.',
    deadClose: 'Zamknij kartę bez zapisywania',
};

const en = {
    untitled: 'Untitled',
    documents: 'Documents',
    newTab: 'New data set',
    closeTab: 'Close Tab',
    closeWindow: 'Close Window',
    minimize: 'Minimise',
    maximize: 'Maximise or restore',
    unsaved: 'Unsaved changes',
    dropHint: 'Drop on the bar of another window, or outside the bar',
    stateUnknown: 'The state of this tab can\'t be determined. Try again.',
    ok: 'OK',
    save: 'Save',
    saveAll: 'Save All',
    discard: 'Discard',
    cancel: 'Cancel',
    question: 'Save changes to “{title}”?',
    scopeTab: 'Closing a tab',
    scopeWindow: 'Closing a window',
    scopeQuit: 'Closing LOS-stat',
    tabNumber: 'Tab {n}',
    one: 'If you discard the changes, they will not be saved.',
    many: 'Unsaved documents: {count}. “Discard” applies to this tab only.',
    staysOpen: 'The document stays open',
    busy: 'Finish what you were doing in the file menu and try again.',
    download: 'The download can\'t be confirmed. To save the document before closing, choose “This PC”.',
    changed: 'The document changed while it was being saved. Save it again.',
    failed: 'The document could not be saved. Check the location and try again.',
    dead: 'The tab “{title}” is not responding',
    deadDetail: 'It can be closed, but unsaved changes will be lost.',
    deadClose: 'Close Without Saving',
};

function strings(language) {
    return /^pl\b/i.test(language || 'pl') ? pl : en;
}

function fill(text, values) {
    return text.replace(/{(\w+)}/g, (match, name) => name in values ? values[name] : match);
}

module.exports = { strings, fill, pl, en };
