"""Run with the LOS-stat runtime Python, after staging shared sources."""
import asyncio
import io
import os
from pathlib import Path
import sys
import unittest
from unittest.mock import patch
from types import SimpleNamespace
from zipfile import ZipFile

lab = Path(__file__).resolve().parent
if sys.platform == 'darwin':
    runtime = Path('/Applications/LOS-stat.app/Contents')
    payload = runtime / 'Resources/jamovi'
else:
    runtime = lab / 'runtime'
    payload = runtime / 'Resources'
    os.environ['PATH'] = str(runtime / 'bin') + os.pathsep + os.environ['PATH']
os.environ['JAMOVI_HOME'] = str(runtime)
shared = lab / 'shared/server'
sys.path[:0] = [str(shared), str(payload / 'server')]
import jamovi.server.server
from jamovi.server import enginemanager as pool, jamovi_pb2
from jamovi.server.compute import functions
from jamovi.server.pool import Pool
from jamovi.server.instance import latexify
from jamovi import core


class SharedTests(unittest.TestCase):
    def test_module_paths(self):
        for module in (pool, functions, sys.modules[latexify.__module__]):
            self.assertTrue(Path(module.__file__).resolve().is_relative_to(shared))
        for module in (core, jamovi_pb2):
            self.assertTrue(Path(module.__file__).resolve().is_relative_to(payload.resolve()))

    def test_formulas(self):
        values = [1., 2., 3., 4.]
        self.assertEqual(functions.Q1(values), 1.75)
        self.assertEqual(functions.Q3(values), 3.25)
        self.assertEqual(functions.RANK([4., 1., 1., 2.]), [4., 1.5, 1.5, 3.])
        self.assertTrue(0.6 < functions.VBOXCOXLAMBDA(values) < 0.8)

    def test_latex_text_image(self):
        async def export():
            out = io.BytesIO()
            content = r'\includegraphics[width=1\linewidth]{${data:image/png;base64,AAAA}}'
            async for _ in latexify(content + '[--BIBTEX_FROM_HERE--]', out, None):
                pass
            return out
        with ZipFile(asyncio.run(export())) as bundle:
            self.assertEqual(bundle.read('image_1.png'), bytes(3))
            self.assertIn(b'{image_1.png}', bundle.read('article.tex'))


class Worker:
    def __init__(self):
        self.events = []
        self.stopping = asyncio.Event()
        self.release = asyncio.Event()

    async def stop(self):
        self.events.append("stop")
        self.stopping.set()
        await self.release.wait()
        self.events.append("stopped")

    async def start(self):
        self.events.append("start")

    async def run(self, request, stream):
        self.events.append("run")
        stream.set_result(True)


class IdleTests(unittest.IsolatedAsyncioTestCase):
    async def test_reservation_during_cleanup(self):
        manager = pool.EngineManager.__new__(pool.EngineManager)
        manager._lifecycle = asyncio.Lock()
        manager._ready = asyncio.Event()
        manager._ready.set()
        manager._stopping = False
        manager._retiring = {}
        manager._deferred = set()
        manager._engines = [Worker() for _ in range(4)]
        worker = manager._engines[1]
        manager._last_use = [0, 0, 0, 99]
        loop = asyncio.get_running_loop()
        def request(n):
            return SimpleNamespace(instanceId="test", analysisId=n), loop.create_future()

        manager._requests = [None, None, request(2), None]
        with patch.object(pool, "monotonic", return_value=100), \
                patch.object(pool, "req_str", return_value="test"), \
                patch.object(pool, "sleep", lambda _: asyncio.sleep(0)):
            task = asyncio.create_task(manager._trim_idle())
            try:
                await asyncio.wait_for(worker.stopping.wait(), 2)
                manager._requests[0] = request(0)
                job = request(1)
                run = asyncio.create_task(manager._run_analysis(job))
                await asyncio.sleep(0)
                self.assertEqual(worker.events, ["stop"])
                worker.release.set()
                await asyncio.wait_for(run, 2)
                self.assertTrue(job[1].result())
                self.assertEqual(worker.events, ["stop", "stopped", "start", "run"])
                self.assertNotIn(1, manager._deferred)
                self.assertEqual(manager._last_use[1], 100)
                for i in [0, 2, 3]:
                    self.assertFalse(manager._engines[i].events)
            finally:
                task.cancel()
                await asyncio.gather(task, return_exceptions=True)

    async def test_engines_on_demand(self):
        workers = []
        finish = asyncio.Event()

        class Busy(Worker):
            def __init__(self, **_):
                super().__init__()
                self.release.set()
                workers.append(self)

            async def run(self, request, stream):
                self.events.append("run")
                await finish.wait()
                stream.set_result(True)

        with patch.object(pool, "Engine", Busy), \
                patch.object(pool, "req_str", return_value="test"), \
                patch("jamovi.server.pool.req_str", return_value="test"):
            queue = Pool(4)
            manager = pool.EngineManager("", queue, {})
            await manager.start()
            try:
                self.assertEqual([w.events for w in workers], [["start"], [], [], []])
                jobs = [queue.add(SimpleNamespace(instanceId="test", analysisId=0))]
                await asyncio.sleep(0.05)
                # One analysis at a time needs only the first engine.
                self.assertEqual([w.events for w in workers], [["start", "run"], [], [], []])
                jobs += [queue.add(SimpleNamespace(instanceId="test", analysisId=n))
                         for n in range(1, 4)]
                await asyncio.sleep(0.05)
                self.assertEqual([w.events for w in workers], [["start", "run"]] * 4)
                finish.set()
                self.assertEqual(await asyncio.wait_for(asyncio.gather(*jobs), 2), [True] * 4)
            finally:
                finish.set()
                await manager.stop()


if __name__ == "__main__":
    unittest.main()

