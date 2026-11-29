'use strict';
import { htmlTrusted }  from './htmlelementcreator';
import upwrLogo from '../assets/upwr-logotyp-pl-poziomy.png';
import { APP_NAME, JUPWR_VERSION } from './jupwr';

class jamoviIcon {
    el: HTMLElement;

    constructor(version: string) {
        this.el = htmlTrusted(`<div class="icon-info-box">
            <div class="icon-version">
                <img class="icon-logo" src="${upwrLogo}" alt="UPWr">
                <div class="version-text">${APP_NAME} ${JUPWR_VERSION} <span class="version-jamovi">(jamovi <span id="version"></span>)</span></div>
            </div>
        </div>`);
        this.el.querySelector('#version').textContent = this.cleanVersion(version);
    }

    cleanVersion(version: string): string {
        var i = -1;
        let n = 3;

        while (n-- && i++ < version.length) {
            i = version.indexOf('.', i);
            if (i < 0) break;
        }

        if (i !== -1)
            return version.substring(0, i);

        return version;
    }
}

export default jamoviIcon;
