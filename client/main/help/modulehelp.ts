'use strict';

// jUPWR: fetches the help pages of the installed add-on modules (task 34).
// Modules bundled with the application (isSystem) are described in tresc/,
// so only modules the user installed are asked. A module without help, or
// a failed request, gives no section and no message.

import type { Modules } from '../modules';
import { buildModuleSection, HelpSection } from './helpcontent';

async function fetchModuleSection(name: string): Promise<HelpSection | null> {
    try {
        let response = await fetch(`../modules/${ encodeURIComponent(name) }/help`, { cache: 'no-store' });
        if ( ! response.ok)
            return null;
        let files = await response.json();
        if (typeof files !== 'object' || files === null)
            return null;
        return buildModuleSection(name, files);
    }
    catch (e) {
        return null;
    }
}

export async function fetchModuleSections(modules: Modules): Promise<HelpSection[]> {
    let names = (modules.get('modules') ?? [ ])
        .filter(module => ! module.isSystem && ! module.incompatible)
        .map(module => module.name)
        .sort((a, b) => a.localeCompare(b, 'en'));
    let sections = await Promise.all(names.map(fetchModuleSection));
    return sections.filter((section): section is HelpSection => section !== null);
}
