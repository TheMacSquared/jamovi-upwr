(() => {
    if (location.origin !== '__LAB_ORIGIN__') return;
    let failed = false;
    function report(error) {
        if (failed) return;
        failed = true;
        const message = String(error) + ' ' + (error?.stack || '');
        document.title = '[Lab] ' + message.slice(0, 1200);
    }
    window.addEventListener('error', e => report(e.error || e.message));
    window.addEventListener('unhandledrejection', e => report(e.reason));

    // Enable the existing Safari button fallback in client/main/utils/buttonelement.ts.
    const ua = navigator.userAgent;
    if (/Macintosh.*AppleWebKit/.test(ua) && !/Safari|Chrome/.test(ua))
        Object.defineProperty(navigator, 'userAgent', { value: ua + ' Safari/605.1.15', configurable: true });

    document.addEventListener('DOMContentLoaded', () => {
        const style = document.createElement('style');
        style.id = 'los-lab-engine';
        style.textContent = __ENGINE_CSS__;
        document.head.append(style);
    }, { once: true });

    setTimeout(() => {
        if (!failed && !document.getElementById('spreadsheet'))
            report('Brak arkusza po 12 s. ' + navigator.userAgent);
    }, 12000);
})();
