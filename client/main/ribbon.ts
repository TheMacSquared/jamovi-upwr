
'use strict';

import AppMenu from './ribbon/appmenu';
import DataTab from './ribbon/datatab';
import VariablesTab from './ribbon/variablestab';
import AnnotationTab from './ribbon/annotationtab';
import AnalyseTab from './ribbon/analysetab';
import { EventDistributor, EventMap } from '../common/eventmap';
import PlotsTab from './ribbon/plotstab';
import RibbonTab from './ribbon/ribbontab';
import SelectionLoop from '../common/selectionloop';
import Notifs, { NotifData } from './ribbon/notifs';
import interactionManager, { keyTips } from '../common/interactionmanager';
import { h }  from '../common/htmlelementcreator';
import { Modules } from './modules';
import Settings from './settings';
import Store from './store';
import { attachHelpModules, helpViewer } from './help/helpviewer';
 

type AnyTab = DataTab | VariablesTab | AnnotationTab | AnalyseTab | PlotsTab;

export type TabTypes = {
  analyses: AnalyseTab;
  annotation: AnnotationTab;
  data: DataTab;
  plots: PlotsTab;
  variables: VariablesTab;
  file: null;
};

interface IRibbonModelData {
    tabs : AnyTab[ ];
    selectedTab: keyof TabTypes;
}

export class RibbonModel extends EventMap<IRibbonModelData>{

    _variablesTab: VariablesTab;
    _dataTab: DataTab;
    _analysesTab: AnalyseTab;
    _plotsTab: PlotsTab;
    _editTab: AnnotationTab;
    appMenu: AppMenu;
    _modules: Modules;
    _settings: Settings;

    constructor(modules: Modules, settings: Settings, store: Store) {
        super({
            tabs: [],
            selectedTab: 'analyses'
        });
        this._modules = modules;
        attachHelpModules(modules);
        this._settings = settings;

        this._variablesTab = new VariablesTab();
        this._dataTab = new DataTab();
        this._analysesTab = new AnalyseTab(this._modules, settings, store);
        this._plotsTab = new PlotsTab(this._modules, this, store);
        this._editTab = new AnnotationTab();
        

        this.set('tabs', [
            this._variablesTab,
            this._dataTab,
            this._analysesTab,
            this._plotsTab,
            this._editTab,
        ]);

        this.onAnalysisSelected = this.onAnalysisSelected.bind(this);

        this._analysesTab.on('analysisSelected', this.onAnalysisSelected);
        this._dataTab.on('analysisSelected', this.onAnalysisSelected);
        this._plotsTab.on('analysisSelected', this.onAnalysisSelected);
    };

    onAnalysisSelected(analysis) {
        this.trigger('analysisSelected', analysis);
    }

    modules() {
        return this._modules;
    }

    settings() {
        return this._settings;
    }

    getTabName(index: number): string {
        let tabs = this.get('tabs');
        return tabs[index].name;
    }

    getSelectedTab() {
        let currentTabName = this.get('selectedTab');
        return this.getTab(currentTabName);
    }

    getTab<T extends keyof TabTypes>(key: T): TabTypes[T];
    getTab(index: number): AnyTab;
    getTab(index: number | string): RibbonTab | null {
        let tabs = this.get('tabs');
        if (typeof index === 'number')
            return tabs[index];

        for (let i = 0; i < tabs.length; i++) {
            let tab = tabs[i];
            if (tab.name === index)
                return tab;
        }

        return null;
    }
}

export class RibbonView extends EventDistributor {
    model: RibbonModel;
    selectedTab: RibbonTab;

    $header: HTMLElement;
    $ribbonTabs: HTMLElement;
    $body: HTMLElement;
    $scrollLeft: HTMLElement;
    $scrollRight: HTMLElement;
    _scrollTarget = 0;
    _scrollTargetTime = 0;
    $fileButton: HTMLElement;
    $fullScreen: HTMLElement;
    $help: HTMLElement;
    tabSelection: SelectionLoop;
    $tabs: NodeListOf<HTMLElement>;
    appMenu: AppMenu;
    notifs: Notifs;

    constructor(model: RibbonModel) {
        super();

        this.model = model;

        this.model.settings().on('change:mode', (events) => {
            let mode = this.model.settings().getSetting('mode', 'normal');
            this.setAttribute('mode', mode);
            let $checkboxes = this.querySelectorAll<HTMLElement>('.display-in-menu > input');
            $checkboxes.forEach(el => {
                if (mode === 'cloud')
                    el.setAttribute("disabled", 'true');
                else
                    el.removeAttribute("disabled");
            });
            
        });


        this.model.on('change:selectedTab', async () => {
            await this._refresh();
            if (this.selectedTab) {
                this.selectedTab.el.classList.remove('selected');
                this.selectedTab.el.setAttribute('aria-selected', 'false');
            }

            let tab = this.model.getSelectedTab();
            let changed = tab !== this.selectedTab;
            this.selectedTab = tab;

            if (this.tabSelection.selectedElement != this.selectedTab.el)
                this.tabSelection.selectElement(this.selectedTab.el, false, true);

            if (this.selectedTab) {
                this.selectedTab.el.classList.add('selected');
                this.selectedTab.el.setAttribute('aria-selected', 'true');
                this.$fullScreen.setAttribute('data-tabname', this.selectedTab.name);
            }

            if (changed) {
                let newEvent = new CustomEvent<{tabName: keyof TabTypes, withMouse: boolean}>('tabSelected', { detail: { tabName: tab.name, withMouse: true }});
                this.dispatchEvent(newEvent);
            }
        }, this);

        this.classList.add('jmv-ribbon');
        this.appMenu = new AppMenu(this.model);

        this.append(h('div', { class: 'jmv-ribbon-header app-dragable', role: 'group', 'aria-orientation': 'horizontal' },
            h('button', { class: 'jmv-ribbon-tab file-tab', 'data-tabname': 'file', role: 'toolbaritem', 'aria-label': _('File'), 'aria-haspopup': 'true', 'aria-expanded': 'false' },
                h('span', { style: 'font-size: 150%; pointer-events: none;', class: 'mif-menu' })),
            h('div', { class: 'ribbon-tabs', role: 'tablist' }),
            // jUPWR: the built-in help (task 34)
            h('button', { class: 'jmv-ribbon-help', 'aria-label': _('Help'), title: `${ _('Help') } (F1)` },
                h('span', { class: 'jmv-ribbon-help-icon', 'aria-hidden': 'true' }),
                h('span', { class: 'jmv-ribbon-help-label' }, _('Help'))),
            h('div', { id: 'jmv-user-button' }),
            h('button', { class: 'jmv-ribbon-fullscreen', 'aria-label': _('Enable/disable full screen mode') })));
        // jUPWR: the body sits in a frame which carries the scroll arrows; they
        // overlay the body, so the body's own layout is unchanged (style A only)
        this.$scrollLeft = this._createScroller('left');
        this.$scrollRight = this._createScroller('right');
        this.append(h('div', { class: 'jmv-ribbon-body-frame' },
            h('div', { id: 'ribbon-body', class: 'jmv-ribbon-body jmv-ribbon-group-body-horizontal', hloop: 'true', role: 'tabpanel', 'aria-roledescription': '' }),
            this.$scrollLeft,
            this.$scrollRight));

        this.notifs = new Notifs();
        this.append(this.notifs);

        interactionManager.registerLoop(this);

        this.$header = this.querySelector<HTMLElement>('.jmv-ribbon-header');
        this.$header.append(this.appMenu);
        this.$ribbonTabs = this.querySelector<HTMLElement>('.ribbon-tabs');
        this.tabSelection = new SelectionLoop('ribbon-tabs', this.$ribbonTabs);
        this.$ribbonTabs.classList.add('block-focus-left', 'block-focus-right');

        this.$body   = this.querySelector<HTMLElement>('.jmv-ribbon-body');
        this.$fileButton = this.querySelector<HTMLElement>('.jmv-ribbon-tab[data-tabname="file"]');
        this.$fullScreen = this.querySelector<HTMLElement>('.jmv-ribbon-fullscreen');
        this.$help = this.querySelector<HTMLElement>('.jmv-ribbon-help');
        this.$help.addEventListener('click', () => helpViewer().open());
        keyTips.register(this.$help, {
                key: 'H',
                position: { x: '50%', y: '75%' },
                action: () => helpViewer().open(),
                label: _('Help')
            }
        );

        const updateScrollers = () => this._updateScrollers();
        this.$body.addEventListener('scroll', updateScrollers, { passive: true });
        new ResizeObserver(updateScrollers).observe(this.$body);
        this.$body.addEventListener('wheel', (event) => this._wheelScroll(event), { passive: false });
        new MutationObserver(updateScrollers).observe(this.$body, { childList: true, subtree: true });

        this.$fileButton.addEventListener('click', (event) => {
            let newEvent = new CustomEvent<{tabName: keyof TabTypes, withMouse: boolean}>('tabSelected', { detail: { tabName: 'file', withMouse: event.detail > 0 }});
            this.dispatchEvent(newEvent);
            //this.trigger('tabSelected', 'file', event.detail > 0);
        });

        this.$fileButton.addEventListener('keydown', (event) => {
            switch (event.code) {
                case "ArrowDown":
                    let newEvent = new CustomEvent<{tabName: keyof TabTypes, withMouse: boolean}>('tabSelected', { detail: { tabName: 'file', withMouse: false }});
                    this.dispatchEvent(newEvent);
                    //this.trigger('tabSelected', 'file', false);
                    event.stopPropagation();
                    event.preventDefault();
                    break;
            }
        });

        keyTips.register(this.$fileButton, {
                key: 'F',
                position: { x: '50%', y: '75%' },
                action: (event) => {
                    let newEvent = new CustomEvent<{tabName: keyof TabTypes, withMouse: boolean}>('tabSelected', { detail: { tabName: 'file', withMouse: false }});
                    this.dispatchEvent(newEvent);
                    //this.trigger('tabSelected', 'file', false);
                },
                label: _('File menu')
            } 
        );

        this.tabSelection.on('selected-index-changed', (data) => {
            let tabs = Array.from(this.$tabs); // Convert NodeList object to array
            let index = tabs.indexOf(data.target);
            let tab = this.model.getTab(index);

            this.$body.setAttribute('aria-labelledby', `tab-${tab.name.toLowerCase()}`);

            this.model.set('selectedTab', tab.name);
        });

        this.$fullScreen.addEventListener('click', () => {
            let event = new CustomEvent('toggle-screen-state');
            this.dispatchEvent(event);
            //this.trigger('toggle-screen-state');
        });
        keyTips.register(this.$fullScreen, {
                key: 'S',
                position: { x: '50%', y: '75%' },
                action: (event) => {
                    let newEvent = new CustomEvent('toggle-screen-state');
                    this.dispatchEvent(newEvent);
                        //this.trigger('toggle-screen-state');
                },
                label: _('Toggle screen state')
            }
        );

        let tabShortcutAction = (event) => {
            this.tabSelection.selectElement(event.target);
        };

        

        let currentTabName = this.model.get('selectedTab');
        let tabs = this.model.get('tabs');
        for (let i = 0; i < tabs.length; i++) {
            let tab = tabs[i];
            tab.on('notification', note => {
                let newEvent = new CustomEvent('notification', {detail: note });
                this.dispatchEvent(newEvent);
                //this.trigger('notification', note);
            });
            let isSelected = tab.name === currentTabName;
            let classes = 'jmv-ribbon-tab focus-loop-ignore ribbon-tabs-list-item ribbon-tabs-auto-select';
            if (isSelected) {
                classes += ' selected';
                this.selectedTab = tab;
                this.$body.setAttribute('aria-labelledby', `tab-${tab.name.toLowerCase()}`);
            }

            let $tab = h('div', {
                class: classes,
                'data-tabname': tab.name.toLowerCase(),
                tabindex: isSelected ? '0' : '-1',
                role: 'tab',
                'aria-selected': isSelected ? 'true' : 'false',
                'aria-controls': 'ribbon-body',
                id: `tab-${tab.name.toLowerCase()}`
            }, tab.title);

            if (tab.keyTipPath) {
                keyTips.register($tab, {
                    key: tab.keyTipPath.toUpperCase(),
                    position: { x: '50%', y: '75%' },
                    action: tabShortcutAction,
                    label: tab.title
                    }
                );
            }

            this.$ribbonTabs.append($tab);
            tab.el = $tab;
        }

        this.$tabs = this.$header.querySelectorAll<HTMLElement>('.jmv-ribbon-tab:not(.file-tab)');

        keyTips.register(this.appMenu, {
            key: 'M',
            position: { x: '50%', y: '75%' },
            action: (event) => {
                    this.appMenu.toggleMenu(false);
                }
            }
        );

        

        this._refresh();
    }

    openFileMenu(usingMouse?: boolean) {
        let newEvent = new CustomEvent<{tabName: keyof TabTypes, withMouse: boolean}>('tabSelected', { detail: { tabName: 'file', withMouse: usingMouse }});
        this.dispatchEvent(newEvent);
        //this.trigger('tabSelected', 'file', usingMouse);
    }

    notify(options: Partial<NotifData>) {
        return this.notifs.notify(options);
    }

    async _refresh() {

        if (this.selectedTab)
            this.selectedTab.detachItems();

        let tab = this.model.getSelectedTab();

        if (tab.ribbon) {
            this.$body.append(tab.ribbon);
            keyTips.update({ silent: true});
        }
    }

    _createScroller(side: 'left' | 'right') {
        let $button = h('button', { class: 'jmv-ribbon-scroll-button', tabindex: '-1', 'aria-hidden': 'true' });
        $button.addEventListener('mousedown', (event) => event.preventDefault());
        $button.addEventListener('click', () => this._scrollByItem(side));
        return h('div', { class: `jmv-ribbon-scroll jmv-ribbon-scroll-${ side }` }, $button);
    }

    // the sticky modules button stays at the end of the row; its width is the
    // part of the body the items scroll under
    _stickyEnd(): HTMLElement | null {
        return this.$body.querySelector<HTMLElement>('.jmv-modules-menu-item');
    }

    _ribbonItems(): HTMLElement[] {
        let $menu = this.$body.querySelector<HTMLElement>('.jmv-ribbon-menu');
        if ( ! $menu)
            return [];
        let $sticky = this._stickyEnd();
        return Array.from($menu.children).filter((el) => {
            return el !== $sticky
                && ! el.classList.contains('jmv-ribbon-button-separator')
                && (el as HTMLElement).offsetWidth > 0;
        }) as HTMLElement[];
    }

    _updateScrollers() {
        let body = this.$body;
        const style = getComputedStyle(body);
        const vertical = style.getPropertyValue('--los-menu-side').trim() === 'inline';
        if (vertical)
            body.setAttribute('vloop', 'true');
        else
            body.removeAttribute('vloop');
        let rtl = style.direction === 'rtl';
        let max = body.scrollWidth - body.clientWidth;
        let pos = Math.abs(body.scrollLeft);
        let canLeft = ! rtl && pos > 1;
        let canRight = ! rtl && pos < max - 1;

        let end = 0;
        let $sticky = this._stickyEnd();
        if ($sticky && canRight)
            end = body.getBoundingClientRect().right - $sticky.getBoundingClientRect().left;

        this.$scrollRight.style.width = canRight ? `calc(${ end }px + var(--jupwr-scroll-size))` : '';
        this.$scrollLeft.classList.toggle('visible', canLeft);
        this.$scrollRight.classList.toggle('visible', canRight);
    }

    // a vertical mouse wheel scrolls the categories sideways when they do not
    // fit; horizontal gestures (trackpad) are left to the browser
    _wheelScroll(event: WheelEvent) {
        let body = this.$body;
        if (document.documentElement.dataset.uiStyle !== 'a')
            return;
        if (body.scrollWidth <= body.clientWidth || Math.abs(event.deltaY) <= Math.abs(event.deltaX))
            return;
        let delta = event.deltaY * (event.deltaMode === WheelEvent.DOM_DELTA_LINE ? 16 : 1);
        this._scrollTargetTime = 0;
        body.scrollLeft += delta;
        event.preventDefault();
    }

    // bring the next item hidden under an arrow fully into view; positions are
    // taken at the end of a smooth scroll still running, so quick clicks add up
    _scrollByItem(side: 'left' | 'right') {
        let body = this.$body;
        let pending = performance.now() - this._scrollTargetTime < 500;
        let shift = pending ? this._scrollTarget - body.scrollLeft : 0;
        let leftEdge = this.$scrollLeft.getBoundingClientRect().right + shift;
        let rightEdge = this.$scrollRight.getBoundingClientRect().left + shift;
        let items = this._ribbonItems();
        let delta = 0;

        if (side === 'right') {
            let next = items.find((el) => el.getBoundingClientRect().right > rightEdge + 1);
            if (next)
                delta = next.getBoundingClientRect().right - rightEdge;
        }
        else {
            let previous = items.reverse().find((el) => el.getBoundingClientRect().left < leftEdge - 1);
            if (previous)
                delta = previous.getBoundingClientRect().left - leftEdge;
        }

        if (delta !== 0) {
            let max = body.scrollWidth - body.clientWidth;
            this._scrollTarget = Math.min(max, Math.max(0, body.scrollLeft + shift + delta));
            this._scrollTargetTime = performance.now();
            body.scrollTo({ left: this._scrollTarget, behavior: 'smooth' });
        }
    }

    _menuClosed() {
        this.style.zIndex = '';

        this.appMenu.hide();

        this.focus();
    }
}

customElements.define('jmv-ribbon', RibbonView);
