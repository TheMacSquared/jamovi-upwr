'use strict';

// Entry point of the test build (przygotuj.sh): the real main.js of LOS-stat,
// with its own user data directory. LOS_KARTY_WYNIKI turns the automatic test
// on; without it the application is used by hand.

const { app } = require('electron');
const { join } = require('path');

const setPath = app.setPath;
app.setPath = (name, value) =>
    setPath.call(app, name, name === 'userData' ? join(process.env.LOS_KARTY_DOM, 'electron') : value);

if (process.env.LOS_KARTY_WYNIKI)
    require('./karty-test.js');
require('./main.js');
