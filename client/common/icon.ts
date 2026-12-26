'use strict';
import { htmlTrusted }  from './htmlelementcreator';
import upwrLogo from '../assets/upwr-logotyp-pl-poziomy.png';
import { APP_VERSION_TEXT } from './jupwr';

class jamoviIcon {
    el: HTMLElement;

    constructor() {
        this.el = htmlTrusted(`<div class="icon-info-box">
            <div class="icon-version">
                <img class="icon-logo" src="${upwrLogo}" alt="UPWr">
                <div class="version-text">${APP_VERSION_TEXT}</div>
            </div>
        </div>`);
    }
}

export default jamoviIcon;
