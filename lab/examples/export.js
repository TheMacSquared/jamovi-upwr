addEventListener('DOMContentLoaded', async () => {
    if (window !== top) return;
    const sleep = ms => new Promise(r => setTimeout(r, ms));
    try {
        let bs;
        while (!(bs = document.querySelector('#backstage')?.model)?.instance.dataSetModel().get('instanceId'))
            await sleep(200);
        await sleep(2000);
        if (!sessionStorage.labExport) {
            sessionStorage.labExport = 1;
            document.title = 'STEP open';
            await bs.requestOpen({ path: '__SOURCE__' });  // navigates
            return;
        }
        await sleep(8000);
        document.title = 'STEP export';
        await bs.instance.save({ path: '__TARGET__', export: true, overwrite: true });
        document.title = 'TEST OK';
    } catch (error) {
        document.title = 'TEST ' + (error?.cause || error);
    }
});
