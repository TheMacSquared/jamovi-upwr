'use strict';

// jUPWR: documentation of the data sets shipped in module libraries
// (`datasets:` with `documentation:` in a module's 0000.yaml), shared by the
// "O zbiorze" panel and the bibliography.

import * as yaml from 'js-yaml';

import type Instance from './instance';
import type { IReference } from './references';

export interface VariableDocumentation {
    name: string;
    description: string;
}

export interface DatasetLicense {
    name: string;
    notice: string;
    url?: string;
    // ids of the full license texts shipped with the program (client/public/assets/licenses/<id>.txt)
    texts?: string[];
}

// a bibliography entry, in the format of a module's 00refs.yaml
export interface DatasetCitation {
    type: string;
    author: string;
    year: number | string;
    title: string;
    publisher: string;
    url?: string;
    volume?: string | number;
    issue?: string | number;
    pages?: string;
}

export interface DatasetDocumentation {
    summary: string;
    details?: string;
    variables?: VariableDocumentation[];
    source?: string;
    license?: DatasetLicense;
    references?: string[];
    citations?: DatasetCitation[];
    provenance?: {
        package?: string;
        version?: string;
        dataset?: string;
        url?: string;
        note?: string;
        extraUrl?: string;
        extraUrlLabel?: string;
    };
    changes?: string[];
    changesDate?: string;
}

export interface DatasetDefinition {
    name: string;
    path: string;
    documentation?: DatasetDocumentation;
}

interface ModuleDefinition {
    datasets?: DatasetDefinition[];
}

export interface FoundDataset {
    module: string;
    dataset: DatasetDefinition;
    // recognised by its variables: the file has a name of its own
    ownFile?: boolean;
}

const LIBRARY_PATH = /^\{\{Examples\}\}\/([^/]+)\/([^/]+)$/;
const INSTALLED_PATH = /(?:^|\/)modules\/([^/]+)\/data\/([^/]+)$/;

// data sets saved elsewhere are recognised by their title, only those of jDane
// (as before other modules had documented data sets), or by their variables
const TITLE_MODULE = 'jDane';
const MIN_VARIABLES = 3;
const MIN_VARIABLES_PARTIAL = 6;
const MIN_SHARE = 0.75;

const modules = new Map<string, Promise<ModuleDefinition | null>>();

function loadModule(name: string): Promise<ModuleDefinition | null> {
    let module = modules.get(name);
    if (module === undefined) {
        module = fetch('../modules/' + encodeURIComponent(name))
            .then(async (response) => {
                if ( ! response.ok)
                    return null;
                return yaml.load(await response.text()) as ModuleDefinition;
            })
            .catch(() => null);
        modules.set(name, module);
        // a failure may be passing, so the next call tries again
        module.then((definition) => {
            if (definition === null)
                modules.delete(name);
        });
    }
    return module;
}

// The names the columns had when they were imported: these are kept in a .omv,
// and survive renaming.
function importNames(instance: Instance): Set<string> {
    const names = new Set<string>();
    for (const column of instance.dataSetModel().attributes.columns) {
        if (column.importName)
            names.add(column.importName);
    }
    return names;
}

// The data set a file was made from, by the variables it holds. All of them,
// or most in a larger set (some may have been deleted). A wrong citation is
// worse than a missing one, so only data sets which have something to cite are
// considered, and when two fit equally well, neither is taken.
export function matchVariables<T extends { dataset: DatasetDefinition }>(names: Set<string>, candidates: T[]): T | null {
    let best: T | null = null;
    let bestCount = 0;
    for (const candidate of candidates) {
        const documentation = candidate.dataset.documentation;
        if ( ! documentation?.citations?.length || ! documentation.variables)
            continue;
        const total = documentation.variables.length;
        const count = documentation.variables.filter(variable => names.has(variable.name)).length;
        const fits = count === total ? count >= MIN_VARIABLES
            : count >= MIN_VARIABLES_PARTIAL && count >= MIN_SHARE * total;
        if ( ! fits || count < bestCount)
            continue;
        best = count === bestCount ? null : candidate;
        bestCount = count;
    }
    return best;
}

async function matchPathOrTitle(instance: Instance): Promise<FoundDataset | null> {
    const filePath = (instance.attributes.path || '').replace(/\\/g, '/');
    const title = instance.attributes.title || '';
    const match = LIBRARY_PATH.exec(filePath) || INSTALLED_PATH.exec(filePath);

    const moduleName = match ? match[1] : TITLE_MODULE;
    const module = await loadModule(moduleName);
    const dataset = module?.datasets?.find(item =>
        (match !== null && item.path === match[2])
        || (title !== '' && item.name === title));

    if ( ! dataset?.documentation)
        return null;
    return { module: moduleName, dataset };
}

async function installedModules(instance: Instance): Promise<string[]> {
    const modules = instance.modules();
    if (modules.get('modules').length === 0)
        await new Promise<void>(resolve => modules.once('change:modules', () => resolve()));
    return modules.get('modules').map(module => module.name);
}

export async function findDataset(instance: Instance): Promise<FoundDataset | null> {
    const found = await matchPathOrTitle(instance);
    if (found !== null || importNames(instance).size < MIN_VARIABLES)
        return found;

    // a file of the user's own
    const candidates: FoundDataset[] = [ ];
    for (const name of await installedModules(instance)) {
        const module = await loadModule(name);
        for (const dataset of module?.datasets ?? [ ])
            candidates.push({ module: name, dataset, ownFile: true });
    }

    // another file may have been opened in the meantime
    return await matchPathOrTitle(instance)
        ?? matchVariables(importNames(instance), candidates);
}

// findDataset for something that is kept up to date: resolves to undefined when
// it was called again in the meantime, as an earlier answer can arrive later
// than the current one.
export function datasetFinder(instance: Instance): () => Promise<FoundDataset | null | undefined> {
    let latest = 0;
    return async () => {
        const call = ++latest;
        const found = await findDataset(instance);
        return call === latest ? found : undefined;
    };
}

export function datasetReferences(found: FoundDataset | null): IReference[] {
    if (found === null)
        return [ ];
    const citations = found.dataset.documentation?.citations ?? [];
    const key = found.dataset.path.replace(/\.[^.]*$/, '').replace(/[^A-Za-z0-9]+/g, '-');
    return citations.map((citation, i) => {
        const year = String(citation.year);
        const ref: IReference = {
            name: `${ found.module }-${ key }-${ i + 1 }`,
            type: citation.type,
            authors: { complete: citation.author },
            year: /^[0-9]+$/.test(year) ? parseInt(year) : 0,
            year2: year,
            title: citation.title,
            publisher: citation.publisher,
            url: citation.url ?? '',
        };
        if (citation.volume !== undefined)
            ref.volume = String(citation.volume);
        if (citation.issue !== undefined)
            ref.issue = String(citation.issue);
        if (citation.pages !== undefined)
            ref.pages = citation.pages;
        return ref;
    });
}
