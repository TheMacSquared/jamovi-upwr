'use strict';

// Single source of truth for the jUPWR distribution version.
// Independent of the upstream jamovi version (which lives in the root `version`
// file, for checking modules and .omv files, and isn't shown in the UI: only
// selected upstream fixes are ported, so one number wouldn't describe the
// base). Bump on each jUPWR release:
//   MAJOR — curriculum-defining / breaking changes
//   MINOR — new modules or features
//   PATCH — fixes
export const JUPWR_VERSION = '1.6.0';

// The distribution's visible name (task 31: jUPWR became LOS-stat in 1.5.0).
// Internal identifiers keep the jupwr/JUPWR prefix on purpose: palette and
// theme keys are stored in .omv files and in the user's settings.
export const APP_NAME = 'LOS-stat';

// Shown on the loading screen and in the settings menu, and named as the
// generator in exported documents.
export const APP_VERSION_TEXT = `${ APP_NAME } ${ JUPWR_VERSION }`;

// Upstream jmv analyses hidden from the ribbon menus in jUPWR. The analyses
// still exist (files saved elsewhere open and re-run), they are only not
// offered from the menu because a jUPWR module replaces them:
//   jANOVA (ANOVA, ANOVA powtórzonych pomiarów) replaces the jmv ANOVA family,
//   including the non-parametric one-way (Kruskal-Wallis) and repeated-measures
//   (Friedman) analyses, which jANOVA offers as switches in the same panels.
// Key: `${ns}::${name}`.
export const JUPWR_HIDDEN_ANALYSES: ReadonlySet<string> = new Set([
    // NB: jmv analysis names are camelCase (name: in the .a.yaml), not file names.
    'jmv::anovaOneW',
    'jmv::anova',
    'jmv::ancova',
    'jmv::anovaRM',
    'jmv::anovaNP',
    'jmv::anovaRMNP',
    // jTestyT replaces the jmv t-tests.
    'jmv::ttestIS',
    'jmv::ttestPS',
    'jmv::ttestOneS',
    // jCzest replaces the jmv frequency analyses. jCzest uses menuGroup
    // 'Frequencies' (like jANOVA uses 'ANOVA'), so its analyses join the
    // existing menu instead of creating a second one with a translated name.
    // jmv::logLinear stays visible there as the only tool for 3+ dimensional
    // tables (the MANCOVA case) and is pushed to the end by JUPWR_MENU_LAST.
    'jmv::contTables',
    'jmv::contTablesPaired',
    'jmv::propTest2',
    'jmv::propTestN',
    // jEksplor replaces the jmv descriptives and the jUPWR 'qualitative'
    // analysis added to jmv earlier (menuGroup 'Exploration').
    'jmv::descriptives',
    'jmv::qualitative',
    // jRegr replaces the basic-course regression analyses (menuGroup
    // 'Regression'); partial, multinomial and ordinal stay visible at the end.
    'jmv::simpleCorr',
    'jmv::corrMatrix',
    'jmv::linReg',
    'jmv::logRegBin',
    // jSpace: comparing groups of satellites is an ordinary one-way ANOVA,
    // which jANOVA does with post-hoc tests (decision 2026-12-26).
    'jSpace::satgroups',
    // Plots tab (scatr): the parallel coordinates plot is hard to read in the
    // basic course; the means profile and the slope chart cover its uses
    // (decision 2026-10-22). The analysis stays, so saved files still open.
    'scatr::parcoord',
    // the density plot split by group (densFacet) shows the same as the
    // ridgeline plot (decision 2026-10-26)
    'scatr::ridge',
]);

// Upstream analyses kept in the menu but listed after the jUPWR ones in the
// same submenu (the ribbon builds menus in module order, jmv first).
export const JUPWR_MENU_LAST: ReadonlySet<string> = new Set([
    'jmv::mancova',
    'jmv::logLinear',
]);

// Menu labels replacing the module's own (title, subtitle) — jmv labels that
// read badly in Polish next to the jUPWR analyses ("N wartości" for the
// multinomial regression comes from jmv's menuTitle "N Outcomes").
export const JUPWR_MENU_LABELS: ReadonlyMap<string, { title: string, subtitle: string }> = new Map([
    ['jmv::corrPart', { title: 'Korelacja cząstkowa', subtitle: 'przy kontroli innych zmiennych' }],
    ['jRegr::logistyczna', { title: 'Dwie kategorie', subtitle: 'zmienna zależna dwupoziomowa' }],
    ['jmv::logRegOrd', { title: 'Porządkowa', subtitle: 'kategorie uporządkowane' }],
    ['jmv::logRegMulti', { title: 'Wielomianowa', subtitle: 'wiele kategorii bez kolejności' }],
]);

// Explicit order inside a submenu (lower first; unlisted = 500, MENU_LAST = 1000).
// Module load order would otherwise put jmv analyses before jUPWR ones.
export const JUPWR_MENU_ORDER: ReadonlyMap<string, number> = new Map([
    // Regresja: korelacja → cząstkowa → liniowa, potem podgrupa logistyczna
    ['jRegr::korelacja', 10],
    ['jmv::corrPart', 20],
    ['jRegr::liniowa', 30],
    // podgrupa „Regresja logistyczna": dwupoziomowa → porządkowa → wielomianowa
    ['jRegr::logistyczna', 10],
    ['jmv::logRegOrd', 20],
    ['jmv::logRegMulti', 30],
]);
