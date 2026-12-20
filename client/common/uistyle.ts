'use strict';

// jUPWR: interface style chosen in the preferences. The style is exposed as
// html[data-ui-style] in the main window and in the options and results
// iframes; each style lives in its own stylesheet scoped by that attribute
// (main/jupwr-ui-a.css, analysisui/jupwr-ui-a.css, resultsview/jupwr-ui-a.css)
// so the classic look stays the untouched jamovi CSS

export const UI_STYLE_CLASSIC = 'classic';
// Card layouts share style A. Their tone is applied in all three documents.
const tones: Record<string, string> = {
    'a-dim': 'dim',
    steinhaus: 'steinhaus',
    academia: 'academia',
    laboratorium: 'laboratorium',
};
export const UI_STYLES = [ UI_STYLE_CLASSIC, 'a', ...Object.keys(tones) ];

// Style used until the user picks one in the preferences (LOS-stat 1.5.0:
// light, was classic). An explicit choice, classic included, is stored in the
// settings and wins; an unknown stored value also falls back to this.
export const UI_STYLE_DEFAULT = 'a';

export function sanitizeUiStyle(style: unknown): string {
    return typeof style === 'string' && UI_STYLES.includes(style) ? style : UI_STYLE_DEFAULT;
}

export function applyUiStyle(style: unknown) {
    const sanitized = sanitizeUiStyle(style);
    const root = document.documentElement;
    const tone = tones[sanitized];
    root.setAttribute('data-ui-style', tone ? 'a' : sanitized);
    if (tone)
        root.setAttribute('data-ui-tone', tone);
    else
        root.removeAttribute('data-ui-tone');
}
