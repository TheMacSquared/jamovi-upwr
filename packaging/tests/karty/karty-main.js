'use strict';

// Entry point of the test build (przygotuj.sh): the real main.js of LOS-stat,
// with its own user data directory. LOS_KARTY_WYNIKI turns the automatic test
// on; without it the application is used by hand.

const { app } = require('electron');
const { join } = require('path');

const setPath = app.setPath;
app.setPath = (name, value) =>
    setPath.call(app, name, name === 'userData' ? join(process.env.LOS_KARTY_DOM, 'electron') : value);

// main.js hands HOME on to the server on macOS: settings, recent files and
// recovery. It can't go to env.conf, where the server reads it as JAMOVI_HOME
if (process.platform === 'darwin')
    process.env.HOME = process.env.LOS_KARTY_DOM;

if (process.env.LOS_KARTY_WYNIKI)
    require('./karty-test.js');
require('./main.js');
