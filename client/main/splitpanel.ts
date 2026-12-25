'use strict';

import { EventDistributor } from '../common/eventmap';
import SplitPanelSection from './splitpanelsection';

const smallestPane = 200;

export class SplitPanel extends EventDistributor {

    _resizing: boolean = false;
    _allData: boolean = false;
    _allResults: boolean = false;
    mode: ('mixed' | 'data' | 'results') = 'mixed';
    _optionsVisible: boolean = false;
    _allowDocking: { left: boolean, right: boolean, both: boolean } = { left: false, right: false, both: false };
    _transition: Promise<void>;
    _initialWidthsSaved: boolean = false;
    firstSection: SplitPanelSection;
    _sections: { [name: string]: SplitPanelSection } = {};
    _sectionsList: SplitPanelSection[] = [];
    widths: number[];
    optionsChanging: 'opening' | 'closing' | null;
    _resultsWidth: string | null;
    _otherWidth: number;
    transitionCheckActive: boolean;
    _startPosX: number;
    _startPosY: number;
    _dataWidth: number;
    _splittersMoved: boolean;
    _resultsShare: number | null = null;

    constructor() {
        super();

        this.classList.add('splitpanel');

        this.classList.add("silky-splitpanel");
        this.style.position = "relative";
        this.style.overflow = "hidden";

        this._transition = Promise.resolve();
    }

    getSection(i: number | string) {
        if (typeof i === 'number') {
            if (i < 0)
                return this._sectionsList[this._sectionsList.length + i];
            else
                return this._sectionsList[i];
        }

        return this._sections[i];
    }

    onWindowResize() {
        this._applyShare();
        this._updateOpacity();
        this._saveWidths();
    }

    // LOS-stat: a pane squeezed to nothing is made transparent, and has to be
    // shown again whenever it gets its width back, not only after a splitter
    // was dragged: a wider window gives the data its share back too
    _updateOpacity() {
        const columns = getComputedStyle(this).gridTemplateColumns.split(' ').map(x => parseInt(x));
        this.getSection(0).style.opacity = columns[0] <= 40 ? '0' : '';
        this.getSection(-1).style.opacity = columns[columns.length - 1] <= 40 ? '0' : '';
    }

    // LOS-stat: the results keep their share of the width when the window
    // changes size (jamovi keeps the width of the data in pixels). The share
    // is the one the user set with the splitter, so it isn't worn away by
    // rounding, by a spell in a window too narrow for both panes, or by a
    // document tab moving between windows of different widths
    _measure() {
        const columns = getComputedStyle(this).gridTemplateColumns.split(' ').map(parseFloat);
        const total = Math.min(columns.reduce((sum, x) => sum + x, 0), this.clientWidth);
        const results = columns[columns.length - 1];
        const between = columns.slice(1, -1).reduce((sum, x) => sum + x, 0);
        return { total, results, between };
    }

    _saveShare() {
        const { total, results } = this._measure();
        if (this.mode === 'mixed' && results >= smallestPane && total - results >= smallestPane)
            this._resultsShare = results / total;
    }

    _shareOut() {
        const { total, between } = this._measure();
        if (this._resultsShare === null || total < smallestPane * 2 + between && ! this._optionsVisible)
            return null;
        let results = this._resultsShare * total;
        if ( ! this._optionsVisible)
            results = Math.min(Math.max(results, smallestPane), total - between - smallestPane);
        return { data: Math.max(0, total - between - results), results };
    }

    _applyShare() {
        if (this.mode !== 'mixed' || this._resizing || this.optionsChanging || this._allData || this._allResults)
            return;
        const widths = this._shareOut();
        if (widths === null)
            return;
        const columnTemplates = getComputedStyle(this).gridTemplateColumns.split(' ');
        columnTemplates[0] = `${ widths.data }px`;
        if (this._resultsWidth) {
            // the width to return to when the options close
            this._resultsWidth = `${ widths.results }px`;
        }
        if (this.resetState())
            this._applyColumnTemplates(columnTemplates, true);
        if (this._resultsWidth) {
            const columns = getComputedStyle(this).gridTemplateColumns.split(' ');
            this._otherWidth = parseInt(columns[0]) + parseInt(columns[1]) + parseInt(columns[2]);
        }
        this._updateOpacity();
        this.onTransitioning();
    }

    addPanel(name: string, properties) {
        let section = new SplitPanelSection(this._sectionsList.length, name, {}, this);
        this._sectionsList[section.listIndex] = section;
        this._sections[section.name] = section;

        section.addEventListener("splitpanel-hide", (event) => {
            this.setVisibility(section, false);
        });

        this.append(section);

        if (this.firstSection === undefined)
            this.firstSection = section;

        if (section.listIndex > 0) {
            let prevSection = this.getSection(section.listIndex - 1);
            prevSection.setNextSection("right", section);
            section.setNextSection("left", prevSection);
         }

         section.initalise(properties);

         if (this.resetState())
            this.normalise();

        return section;
    }

    async setVisibility(i, value) {

        let callId = Math.floor(Math.random() * 1000);

        if (this._optionsVisible === value)
            return;

        this._optionsVisible = value;

        this._transition = this._transition.then(() => {
            return new Promise(async (resolve) => {

                let optionsSection = this.getSection(1);
                if (optionsSection.getVisibility() === value) {
                    resolve();
                    return;
                }

                optionsSection.classList.add('initialised');

                this.optionsChanging = value ? 'opening' : 'closing';

                if (value) {
                    let columnTemplates = getComputedStyle(this).gridTemplateColumns.split(' ');
                    this._resultsWidth = columnTemplates[columnTemplates.length - 1];
                    this._otherWidth = parseInt(columnTemplates[0]) + parseInt(columnTemplates[1]) + parseInt(columnTemplates[2]);
                    this.allowDocking('left');
                }

                if (this.resetState())
                   this.normalise();

                optionsSection.setVisibility(value);
                this.onTransitioning();

                optionsSection.addEventListener('transitionend', async () => {
                    await this.checkDockConditions(false);
                    if (value === false) {
                        this.suspendDocking('left');
                        this._resultsWidth = null;
                    }
                    this.optionsChanging = null;
                    if (this.resetState())
                       this.normalise(true);

                    if (value === false) {
                        this._applyShare();
                        this._saveWidths();
                    }

                    resolve();
                }, { once:true });
            });
        });
    }

    _applyColumnTemplates(columnTemplates, normalise: boolean, clean?) {
        if (normalise)
            this._normaliseWidths(columnTemplates, clean);

        if (this.getSection(0).adjustable) {
            if ((this._allowDocking.left === false && this._allowDocking.both === false) && ! this._allResults)
                columnTemplates[0] = `minmax(200px, ${columnTemplates[0]} )`;
            else
                columnTemplates[0] = `minmax(auto, ${columnTemplates[0]} )`;
        }

        if (this.getSection(-1).adjustable) {
            if ((this._allowDocking.right === false && this._allowDocking.both === false) && ! this._allData)
                columnTemplates[columnTemplates.length - 1] = `minmax(200px, ${columnTemplates[columnTemplates.length - 1]} )`;
            else
                columnTemplates[columnTemplates.length - 1] = `minmax(auto, ${columnTemplates[columnTemplates.length - 1]} )`;
        }

        this.style.gridTemplateColumns = columnTemplates.join(' ');
    }

    normalise(clean?) {
        let columnTemplates = getComputedStyle(this).gridTemplateColumns.split(' ');
        this._applyColumnTemplates(columnTemplates, true, clean);
    }

    getLayoutKey(el: HTMLElement) {
        const style = getComputedStyle(el);
        const gridTemplate = style.gridTemplateColumns;

        // outerHeight(true) includes margin, so we calculate that manually
        const height = el.offsetHeight;
        const marginTop = parseFloat(style.marginTop) || 0;
        const marginBottom = parseFloat(style.marginBottom) || 0;
        const outerHeight = height + marginTop + marginBottom;

        return gridTemplate + ' ' + outerHeight;
    }

    onTransitioning(layoutKey?: string) {
        let event = new CustomEvent('form-changed');
        this.dispatchEvent(event);
        if (layoutKey || ! this.transitionCheckActive) {
            this.transitionCheckActive = true;
            if ( ! layoutKey)
                layoutKey = this.getLayoutKey(this);

            setTimeout(() => {
                let nextLayoutKey = this.getLayoutKey(this);
                if (layoutKey !== nextLayoutKey)
                    this.onTransitioning(nextLayoutKey);
                else {
                    this.transitionCheckActive = false;
                }
            }, 50);
        }
    }

    applyToSections(action: (SplitPanelSection) => (boolean | void)) {
        let section = this.firstSection;
        while (section !== null)
        {
            if (action(section) === false)
                return;

            section = section.getNext('right');
        }
    }

    render() {
        this.applyToSections((currentSection: SplitPanelSection) => {

            let splitter = currentSection.getSplitter();
            if (splitter !== null) {
                currentSection.before(splitter);

                let data = { left: currentSection.getNext("left"), right: currentSection, self: this};

                // the pointer currently dragging this splitter (null when not dragging)
                let dragPointerId: number = null;

                const endResize = async (event: PointerEvent) => {
                    if (dragPointerId === null || event.pointerId !== dragPointerId)
                        return;

                    dragPointerId = null;

                    if (splitter.hasPointerCapture(event.pointerId))
                        splitter.releasePointerCapture(event.pointerId);

                    this._saveWidths();
                    this._saveShare();

                    this._resizing = false;
                    this.suspendDocking('both');

                    await this.checkDockConditions(true);

                    this.normalise();
                };

                splitter.addEventListener("pointerdown", (event: PointerEvent) => {
                    if (event.button !== 0 || this._resizing)
                        return;

                    splitter.setPointerCapture(event.pointerId);
                    dragPointerId = event.pointerId;

                    this._resizing = true;
                    this._startPosX = event.pageX;
                    this._startPosY = event.pageY;

                    this._allResults = false;
                    this._allData = false;

                    this.allowDocking('both');
                });

                // lostpointercapture catches cases where pointerup never reaches
                // the splitter (i.e. a context menu or focus change mid-drag)
                ['pointerup', 'pointercancel', 'lostpointercapture'].forEach(eventName => {
                    splitter.addEventListener(eventName, endResize);
                });

                splitter.addEventListener("pointermove", async (event: PointerEvent) => {
                    if (dragPointerId === null || event.pointerId !== dragPointerId)
                        return;

                    // the button was released without us receiving a pointerup
                    if ((event.buttons & 1) === 0) {
                        await endResize(event);
                        return;
                    }

                    this._resultsWidth = null;

                    let xpos = event.pageX;
                    let ypos = event.pageY;

                    let diffX = xpos - this._startPosX;
                    let diffY = ypos - this._startPosY;

                    this._startPosX = xpos;
                    this._startPosY = ypos;

                    await this.modifyLayout(data, diffX);

                    this._splittersMoved = true;
                });
            }
        });

        // the share to begin with is that of the first layout
        const observer = new ResizeObserver(() => {
            if (this._resultsShare === null && ! this._optionsVisible)
                this._saveShare();
            if (this._resultsShare !== null)
                observer.disconnect();
        });
        observer.observe(this.getSection(0));
        observer.observe(this.getSection(-1));
    }

    allowDocking(type: ('left' | 'right' | 'both')) {
        let changed = this._allowDocking[type] === false;
        this._allowDocking[type] = true;
        if (changed)
            this.normalise();
    }

    suspendDocking(type: ('left' | 'right' | 'both'), silent?: boolean) {
        if (this._allowDocking[type] === false)
            return;

        this._allowDocking[type] = false;
        if ( ! silent)
            this.normalise();
    }

    _saveWidths() {
        if (! this._allData && ! this._allResults) {
            let columnTemplates = getComputedStyle(this).gridTemplateColumns.split(' ');
            this.applyToSections((currentSection) => {
                currentSection.lastWidth = parseInt(columnTemplates[currentSection.listIndex * 2]);
                if (currentSection.listIndex * 2 === columnTemplates.length - 1)
                    currentSection.lastWidth -= 2;
            });

            if (this._resultsWidth) {
                let newOtherWidth = parseInt(columnTemplates[0]) + parseInt(columnTemplates[1]) + parseInt(columnTemplates[2]);
                this._resultsWidth = `${ parseInt(columnTemplates[columnTemplates.length - 1]) + (newOtherWidth  - this._otherWidth) }px`;
                this._dataWidth = newOtherWidth;
            }
        }
    }

    _normaliseWidths(columnTemplates, clean) {

        if (this._resultsWidth)
            columnTemplates[columnTemplates.length - 1] = this._resultsWidth;

        let total = 0;
        let widthValues = [];
        let i = 0;
        this.applyToSections((currentSection) => {
            if (currentSection.adjustable) {
                if (currentSection.fixed === false) {
                    widthValues[i] = parseInt(columnTemplates[i*2]);
                    total += widthValues[i];
                }
                else
                    widthValues[i] = columnTemplates[i*2];
            }
            else
                widthValues[i] = null;
            i += 1;
        });

        for (let i = 0; i < widthValues.length; i++) {
            if (widthValues[i] !== null) {
                if (clean && ((i === 0 && this._allResults) || (i === widthValues.length - 1 && this._allData)))
                        columnTemplates[i*2] = '0fr';
                else if (typeof widthValues[i] === 'string')
                    columnTemplates[i*2] = widthValues[i];
                else {
                    if (total === 0)
                        columnTemplates[i*2] = '10fr';
                    else
                        columnTemplates[i*2] = (widthValues[i] * 10) / total + 'fr';
                }
            }
            else
                columnTemplates[i*2] = 'min-content';

            if (i != 0)
                columnTemplates[i*2 - 1] = 'min-content';
        }
    }

    resetState() {

        if (this._sectionsList.length !== 3)
            return false;

        let dataPanel = this.getSection(0);
        let resultsPanel = this.getSection(-1);

        if (this.mode === 'data' || (this.mode === 'mixed' && this.optionsChanging)) {
            resultsPanel.fixed = true;
            dataPanel.fixed = false;
        }
        else {
            resultsPanel.fixed = false;
            dataPanel.fixed = true;
        }

        resultsPanel.adjustable = true;
        dataPanel.adjustable = true;

        return true;
    }

    setMode(mode, silent?: boolean) {

        if (this._initialWidthsSaved === false)
            this._saveWidths();

        this._transition = this._transition.then(() => {
            return new Promise(async (resolve) => {
                let changed = mode != this.mode;
                let prevMode = this.mode;
                this.mode = mode;

                if (mode !== 'mixed' || (changed && ! this._resizing)) {  //this condition is here because low down mixed mode doesn't always get run
                    this.allowDocking('left');
                    this.allowDocking('right');
                }

                this._resultsWidth = null;

                let transitionTime = 300;
                let transitionDelay = 20;

                let columnTemplates = getComputedStyle(this).gridTemplateColumns.split(' ');
                if (mode === 'results') {

                    let section = this.getSection(-1);
                    section.style.width = '';
                    section.style.opacity = '';

                    // Set layout grid state ///
                    this.getSection(-1).fixed = false;
                    this.getSection(0).adjustable = false;

                    let $dataPanel = this.getSection(0);
                    $dataPanel.style.width = columnTemplates[0];

                    this._applyColumnTemplates(columnTemplates, true);
                    ///////////////////

                    this._allResults = true;
                    this._allData = false;

                    setTimeout(() => {
                        $dataPanel.style.width = '0px';
                        setTimeout(() => {  //Normalises the columnTemplate after transition
                            this.onTransitioning();  // this is here so that the resize event happens after transition to make it less jittery
                            if (this.resetState())
                               this.normalise(true);
                            $dataPanel.style.width = '';
                            resolve();
                        }, transitionTime);
                    }, transitionDelay);
                }
                else if (mode === 'data') {

                    let section = this.getSection(0);
                    section.style.width = '';
                    section.style.opacity = '';

                    // Set layout grid state ///
                    this.getSection(-1).adjustable = false;
                    this.getSection(-1).fixed = false;
                    this.getSection(0).fixed = false;

                    let $resultsPanel = this.getSection(-1);
                    $resultsPanel.style.width = columnTemplates[columnTemplates.length - 1];

                    this._applyColumnTemplates(columnTemplates, true);
                    //////////////////

                    this._allResults = false;
                    this._allData = true;

                    setTimeout(() => {
                        $resultsPanel.style.width = '0px';
                        setTimeout(() => {  //Normalises the columnTemplate after transition
                            this.onTransitioning();
                            if (this.resetState())
                               this.normalise(true);
                            $resultsPanel.style.width = '';
                            resolve();
                        }, transitionTime);
                    }, transitionDelay);
                }
                else {
                    this._allResults = false;
                    this._allData = false;

                    if (changed && ! this._resizing) {
                        const widths = this._shareOut();
                        if (widths !== null) {
                            this.getSection(0).lastWidth = widths.data;
                            this.getSection(-1).lastWidth = widths.results;
                        }
                        if (prevMode === 'results') {
                            let section = this.getSection(0);
                            section.style.width = '';
                            section.style.opacity = '';

                            // Set layout grid state ///
                            this.getSection(-1).adjustable = false;
                            this.getSection(-1).fixed = false;
                            this.getSection(0).fixed = false;

                            let $resultsPanel = this.getSection(-1);
                            $resultsPanel.style.width = `${columnTemplates[columnTemplates.length - 1]}px`;

                            this._applyColumnTemplates(columnTemplates, true);
                            //////////////////

                            setTimeout(() => {
                                let width = this.getSection(-1).lastWidth;
                                $resultsPanel.style.width = `${width}px`;
                                setTimeout(() => {  //Normalises the columnTemplate after transition
                                    this.onTransitioning();
                                    this.refreshDockState(true);
                                    if (this.resetState())
                                       this.normalise(true);
                                    $resultsPanel.style.width = '';
                                    this._applyShare();
                                    resolve();
                                }, transitionTime);
                            }, transitionDelay);
                        }
                        else if (prevMode === 'data') {
                            let section = this.getSection(-1);
                            section.style.width = '';
                            section.style.opacity = '';

                            // Set layout grid state ///
                            this.getSection(0).adjustable = false;
                            section.fixed = false;

                            let $dataPanel = this.getSection(0);
                            $dataPanel.style.width = columnTemplates[0];

                            this._applyColumnTemplates(columnTemplates, true);
                            //////////////////

                            setTimeout(() => {
                                let width = this.getSection(0).lastWidth;
                                $dataPanel.style.width = `${width}px`;
                                setTimeout(() => {  //Normalises the columnTemplate after transition
                                    this.onTransitioning();
                                    this.refreshDockState(true);
                                    if (this.resetState())
                                       this.normalise(true);
                                    $dataPanel.style.width = '';
                                    this._applyShare();
                                    resolve();
                                }, transitionTime);
                            }, transitionDelay);
                        }
                    }
                    else
                        resolve();
                }

                if (! silent && changed) {
                    let event = new CustomEvent('mode-changed');
                    this.dispatchEvent(event);
                }
            });
        });
    }

    refreshDockState(silent?: boolean) {
        if (this.mode === 'mixed') {
            this.suspendDocking('right', silent);
            if (this._optionsVisible)
                this.allowDocking('left');
            else
                this.suspendDocking('left', silent);
        }
        else {
            this.allowDocking('left');
            this.allowDocking('right');
        }
        this.checkDockConditions(false);
    }

    async modifyLayout(data: { left: SplitPanelSection, right: SplitPanelSection }, diffX) {
        if (diffX === 0)
            return;

        let leftSection = data.left;
        while (leftSection && leftSection.adjustable === false)
            leftSection = leftSection.getNext('left');
        if ( ! leftSection || leftSection.adjustable === false)
            return;

        let rightSection = data.right;
        while (rightSection && rightSection.adjustable === false)
            rightSection = rightSection.getNext('right');
        if ( ! rightSection || rightSection.adjustable === false)
            return;

        let changed = false;
        let columnTemplates = getComputedStyle(this).gridTemplateColumns.split(' ');
        let shrinkingSection = diffX < 0 ? leftSection : rightSection;
        let growingSection = diffX > 0 ? leftSection : rightSection;
        const dir = window.getComputedStyle(this).direction;
        if (dir === 'rtl') {
            const temp = shrinkingSection;
            shrinkingSection = growingSection;
            growingSection = temp;
        }

        let shrinkingIndex = parseInt(getComputedStyle(shrinkingSection).gridColumnStart) - 1;
        let currentWidth = parseInt(columnTemplates[shrinkingIndex]);
        let shrunkWidth = currentWidth - Math.abs(diffX);

        let minWidth = shrinkingSection.getMinWidth();
        if (shrunkWidth < minWidth) {
            shrunkWidth = minWidth;
            diffX = minWidth - currentWidth; //how much we actually moved;
        }
        else if (shrunkWidth < 0) {
            shrunkWidth = 0;
            diffX = -currentWidth; //how much we actually moved;
        }

        if (shrinkingSection.width != shrunkWidth) {
            columnTemplates[shrinkingIndex] = `${ shrunkWidth }px`;
            shrinkingSection.width = shrunkWidth;
            changed = true;
        }

        let growingIndex = parseInt(getComputedStyle(growingSection).gridColumnStart) - 1;
        let grownWidth = parseInt(columnTemplates[growingIndex]) + Math.abs(diffX);
        if (growingSection.width != grownWidth) {
            columnTemplates[growingIndex] = `${ grownWidth }px`;
            growingSection.width = grownWidth;
            changed = true;
        }

        rightSection.style.width = '';
        leftSection.style.width = '';

        if (changed) {
            this.onTransitioning();
            this._applyColumnTemplates(columnTemplates, true);
            await this.checkDockConditions(false);
        }
    }

    async checkDockConditions(updateMode) {
        return new Promise<void>((resolve) => {
            setTimeout( async() => {
                this.widths = [];
                let i = 0;
                let wideCount = 0;
                let widths = getComputedStyle(this).gridTemplateColumns.split(' ');
                for (let j = 0; j < widths.length; j = j+2) {
                    this.widths[i] = parseInt(widths[j]);
                    if (this.widths[i] > 40)
                        wideCount += 1;

                    i += 1;
                }

                this._allResults = this.widths[0] <= 40 && (wideCount <= 1 || this._allResults);
                this._allData = this.widths[this.widths.length-1] <= 40 && wideCount <= 1;

                this._updateOpacity();

                if (updateMode) {
                    if (this._allResults)
                        await this.setMode('results');
                    else if (this._allData)
                        await this.setMode('data');
                    else
                        await this.setMode('mixed');
                }

                resolve();
            }, 0);
        });
    }
}

customElements.define('jmv-splitpanel', SplitPanel);
