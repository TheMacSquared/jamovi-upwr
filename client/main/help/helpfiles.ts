/// <reference types="vite/client" />
'use strict';

// jUPWR: the help pages and their pictures, bundled by vite (task 34).
// Kept apart from helpcontent.ts so the parsing can be tested without vite.

import { buildSections, HelpSection } from './helpcontent';

const markdown = import.meta.glob('./tresc/*/*.md', { query: '?raw', import: 'default', eager: true }) as Record<string, string>;
const pictures = import.meta.glob('./tresc/*/obrazy/*.{png,jpg,jpeg,svg,gif,webp}', { query: '?url', import: 'default', eager: true }) as Record<string, string>;

function relativeToTresc(files: Record<string, string>): Record<string, string> {
    let result: Record<string, string> = { };
    for (let [ path, value ] of Object.entries(files))
        result[path.replace(/^\.\/tresc\//, '')] = value;
    return result;
}

export const HELP_SECTIONS: HelpSection[] = buildSections(relativeToTresc(markdown));

// '02-analizy/obrazy/panel.png' -> the bundled URL
export const HELP_PICTURES: Record<string, string> = relativeToTresc(pictures);
