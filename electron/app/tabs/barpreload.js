'use strict';

const { contextBridge, ipcRenderer } = require('electron');

contextBridge.exposeInMainWorld('tabBar', {
    send: (command, id) => ipcRenderer.send('tab-bar', { command, id }),
    onRender: (callback) => ipcRenderer.on('tab-bar-render', (event, state) => callback(state)),
    onUnavailable: (callback) => ipcRenderer.on('tab-bar-unavailable', () => callback()),
});
