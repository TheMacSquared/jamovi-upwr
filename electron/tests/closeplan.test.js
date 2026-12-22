'use strict';

const test = require('node:test');
const assert = require('node:assert/strict');
const { ClosePlan } = require('../app/tabs/closeplan');

// documents: { id: { state, answer, save } }; save is what a save does
function setup(documents, scope = { type: 'window', id: 1 }) {
    const log = [];
    const docs = {
        prepare: async (id) => log.push(`prepare ${ id }`),
        freeze: async (id) => log.push(`freeze ${ id }`),
        release: (id) => log.push(`release ${ id }`),
        show: (id) => log.push(`show ${ id }`),
        unavailable: (id) => log.push(`unavailable ${ id }`),
        state: async (id) => documents[id].state,
        ask: (id, { count }) => {
            log.push(`ask ${ id } of ${ count }`);
            const { answer } = documents[id];
            return typeof answer === 'function' ? answer() : Promise.resolve(answer);
        },
        save: async (id) => {
            log.push(`save ${ id }`);
            const { save } = documents[id];
            if (save)
                return save();
            documents[id].state = 'clean';
            return true;
        },
        confirmDead: async (id) => {
            log.push(`dead ${ id }`);
            return documents[id].answer === 'close';
        },
    };
    const ids = Object.keys(documents).map(Number);
    return { plan: new ClosePlan(scope, ids, docs), log, documents };
}

const has = (log, text) => log.some((entry) => entry.startsWith(text));

test('unchanged documents close without a question', async () => {
    const { plan, log } = setup({ 1: { state: 'clean' }, 2: { state: 'clean' } });
    assert.equal(await plan.run(), true);
    assert.equal(has(log, 'ask'), false);
    assert.equal(has(log, 'release'), false);
});

test('discard, then cancel, keeps and releases both documents', async () => {
    const { plan, log } = setup({
        1: { state: 'dirty', answer: 'discard' },
        2: { state: 'dirty', answer: 'cancel' },
    });
    assert.equal(await plan.run(), false);
    assert.ok(log.includes('ask 1 of 2') && log.includes('ask 2 of 1'));
    assert.ok(log.includes('release 1') && log.includes('release 2'));
    assert.equal(has(log, 'save'), false);
});

test('discard applies to one document only', async () => {
    const { plan, log } = setup({
        1: { state: 'dirty', answer: 'discard' },
        2: { state: 'dirty', answer: 'discard' },
    });
    assert.equal(await plan.run(), true);
    assert.ok(log.includes('ask 2 of 1'));
});

test('save asks about the next document, save all doesn\'t', async () => {
    const one = setup({ 1: { state: 'dirty', answer: 'save' }, 2: { state: 'dirty', answer: 'save' } });
    assert.equal(await one.plan.run(), true);
    assert.ok(one.log.includes('ask 2 of 1'));

    const all = setup({ 1: { state: 'dirty', answer: 'all' }, 2: { state: 'dirty' } });
    assert.equal(await all.plan.run(), true);
    assert.deepEqual(all.log.filter((x) => /^(ask|save)/.test(x)), [ 'ask 1 of 2', 'save 1', 'save 2' ]);
});

test('save all with the second save given up keeps both documents', async () => {
    const { plan, log, documents } = setup({
        1: { state: 'dirty', answer: 'all' },
        2: { state: 'dirty', save: () => false },
    });
    assert.equal(await plan.run(), false);
    assert.equal(documents[1].state, 'clean');  // the first one is saved
    assert.ok(log.includes('release 1') && log.includes('release 2'));
});

test('a save the document doesn\'t confirm isn\'t a save', async () => {
    const { plan } = setup({ 1: { state: 'dirty', answer: 'save', save: () => true } });
    assert.equal(await plan.run(), false);
});

test('a failing save doesn\'t close', async () => {
    const { plan, log } = setup({
        1: { state: 'dirty', answer: 'save', save: () => { throw new Error('disk full'); } },
    });
    const original = console.log;
    console.log = () => {};
    try {
        assert.equal(await plan.run(), false);
    }
    finally {
        console.log = original;
    }
    assert.ok(log.includes('release 1'));
});

test('a document edited while another is asked about is asked about too', async () => {
    const { plan, log, documents } = setup({
        1: { state: 'dirty', answer: () => { documents[2].state = 'dirty'; return Promise.resolve('discard'); } },
        2: { state: 'clean', answer: 'cancel' },
    });
    assert.equal(await plan.run(), false);
    assert.ok(log.includes('ask 2 of 1'));
});

test('an unknown state keeps the document and says so', async () => {
    const { plan, log } = setup({ 1: { state: 'editing' } });
    assert.equal(await plan.run(), false);
    assert.ok(log.includes('unavailable 1'));
});

test('a dead document closes only when confirmed', async () => {
    assert.equal(await setup({ 1: { state: 'dead', answer: 'close' } }).plan.run(), true);
    assert.equal(await setup({ 1: { state: 'dead' } }).plan.run(), false);
});

test('cancelling ends the plan even if a question is never answered', async () => {
    const { plan, log } = setup({ 1: { state: 'dirty', answer: () => new Promise(() => {}) } });
    const result = plan.run();
    setTimeout(() => plan.cancel(), 10);
    assert.equal(await result, false);
    assert.ok(log.includes('release 1'));
});
