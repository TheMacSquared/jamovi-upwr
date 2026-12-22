'use strict';

// Decides whether a set of documents may be closed. Nothing is closed here:
// run() resolves true once every document is saved, unchanged or discarded,
// and the caller then closes them all at once. Any cancellation, failed save
// or unconfirmed save resolves false and leaves every document as it was,
// including those the user had already chosen to discard. Files that were
// saved on the way stay on the disk.
//
// `docs` is the platform side (see manager.js):
//   prepare(id)   finish a pending cell edit, stop further input
//   state(id)     'clean' | 'dirty' | 'dead' (crashed, hung) | anything else
//   show(id)      bring the document to the front
//   ask(id, { count, scope })  'save' | 'all' | 'discard' | 'cancel'
//   save(id)      true only when the save has been confirmed
//   freeze(id)    stop further input again after a decision
//   confirmDead(id)  true to close a document that doesn't respond
//   unavailable(id)  tell the user the state can't be determined
//   release(id)   undo prepare/freeze and take down an open question

const CANCELLED = Symbol('cancelled');

class ClosePlan {

    constructor(scope, targets, docs) {
        this.scope = scope;
        this.targets = targets;
        this.docs = docs;
        this.cancelled = false;
        this._cancellation = new Promise((resolve) => this._cancel = resolve);
    }

    // e.g. a document was opened in the meantime
    cancel() {
        this.cancelled = true;
        this._cancel(CANCELLED);
    }

    async run() {
        let approved = false;
        try {
            approved = await this._decide();
        }
        catch (e) {
            if (e !== CANCELLED)
                console.log(e);
        }
        if ( ! approved || this.cancelled) {
            approved = false;
            for (const id of this.targets)
                this.docs.release(id);
        }
        return approved;
    }

    // a cancelled plan stops at once, even if a question is never answered
    async _step(promise) {
        const result = await Promise.race([ promise, this._cancellation ]);
        if (this.cancelled)
            throw CANCELLED;
        return result;
    }

    async _decide() {
        const { docs, scope, targets } = this;
        const discarded = new Set();
        let saveAll = false;

        await this._step(Promise.all(targets.map((id) => docs.prepare(id))));

        while (true) {

            // every document is read again after each decision, including those
            // that were unchanged to begin with
            const dirty = [];
            for (const id of targets) {
                if (discarded.has(id))
                    continue;
                const state = await this._step(docs.state(id));
                if (state === 'dirty') {
                    dirty.push(id);
                }
                else if (state === 'dead') {
                    docs.show(id);
                    if ( ! await this._step(docs.confirmDead(id)))
                        return false;
                    discarded.add(id);
                }
                else if (state !== 'clean') {
                    docs.show(id);
                    docs.unavailable(id);
                    return false;
                }
            }

            if (dirty.length === 0)
                return true;

            const id = dirty[0];
            docs.show(id);

            const choice = saveAll
                ? 'all'
                : await this._step(docs.ask(id, { count: dirty.length, scope: scope.type }));

            if (choice === 'discard') {
                discarded.add(id);
            }
            else if (choice === 'save' || choice === 'all') {
                if ( ! await this._step(docs.save(id)))
                    return false;
                if (await this._step(docs.state(id)) !== 'clean')
                    return false;
                saveAll = choice === 'all';
            }
            else {
                return false;
            }

            await this._step(docs.freeze(id));
        }
    }
}

module.exports = { ClosePlan };
