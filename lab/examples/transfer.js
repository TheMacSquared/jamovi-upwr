async (value, step, tag) => {
    try {
        const table = document.querySelector('#spreadsheet');
        const model = table.model;
        const id = model.get('instanceId');
        const cell = { left: 0, right: 0, top: 0, bottom: 0 };
        const read = async () => Number((await model.requestCells(cell)).data[0].values[0][0].value);
        const write = x => model.changeCells(String(x), null, cell, []);
        if (!step) {
            if (!id || model.get('edited') || model.get('rowCount')) throw Error('expected blank');
            await write(value - 1);
            await write(value);
            window.labState = { table, model, id, socket: labSockets.at(-1), count: labSockets.length,
                position: model.get('changesPosition'), edited: model.get('edited') };
        }
        const s = window.labState;
        if (s.table !== table || model !== s.model || id !== s.id) throw Error('document changed');
        if (s.socket.readyState !== 1 || labSockets.length !== s.count) throw Error('socket changed');
        if (s.position !== model.get('changesPosition') || s.edited !== model.get('edited')) throw Error('history changed');
        if (await read() !== value) throw Error('cell changed');
        if (step === 40) {
            await model.undo();
            if (await read() !== value - 1) throw Error('undo');
            await model.redo();
            if (await read() !== value) throw Error('redo');
        }
        document.title = tag + ' OK';
    } catch (e) {
        document.title = tag + ' ' + String(e);
    }
}
