"""LOS-stat: a document saved while an analysis is running.

The file then has results of earlier data, or empty tables. It must not present
them as finished: the analysis runs again when the document is opened.
"""

import pytest

from jamovi.server import jamovi_pb2 as jcoms
from jamovi.server.analyses import Analyses
from jamovi.server.analyses import Analysis
from jamovi.server.options import Options

Status = Analysis.Status


@pytest.fixture
def construct(monkeypatch):
    """analyses without the modules; 'code' stands for arbitrary code"""
    original = Analyses._construct

    def _construct(self, id, name, ns, options_pb=None, enabled=None):
        if name == 'empty':
            return original(self, id, name, ns, options_pb, enabled)
        if enabled is None:
            enabled = name != 'code'
        return Analysis(self._project, id, name, ns, Options.create({}), self, enabled)

    monkeypatch.setattr(Analyses, '_construct', _construct)


def results(analysis):
    pb = jcoms.AnalysisResponse()
    pb.analysisId = analysis.id
    pb.name = analysis.name
    pb.ns = analysis.ns
    pb.status = Status.COMPLETE.value
    pb.results.status = Status.COMPLETE.value
    pb.results.group.elements.add().preformatted = 'mean 19.4'
    return pb


async def reopen(session, tmp_path, name, prepare):
    session._scheduler._closed = True  # no engine: nothing gets to run
    instance = await session.create()
    await instance.open('')
    analysis = instance.analyses.create(2, name, 'jmv')
    analysis.set_results(results(analysis))
    prepare(analysis)
    target = str(tmp_path / 'document.omv')
    await instance.save({'path': target, 'overwrite': True})

    opened = await session.create()
    requested = []
    opened.analyses.add_options_changed_listener(lambda a: requested.append(a.name))
    await opened.open(target)
    assert not opened.project.is_edited
    return opened.analyses.get(2), requested


def changed(analysis):
    analysis.notify_changes(['A'])


def inited(analysis):
    analysis.notify_changes(['A'])
    analysis.set_results(results(analysis), status=Status.INITED)


def partly_run(analysis):
    analysis.set_results(results(analysis), False)


@pytest.mark.asyncio
@pytest.mark.parametrize('prepare', [changed, inited, partly_run])
async def test_unfinished_analysis_runs_again_on_open(session, construct, tmp_path, prepare):
    analysis, requested = await reopen(session, tmp_path, 'descriptives', prepare)
    assert analysis.status is Status.NONE
    assert not analysis.complete
    assert requested == ['descriptives']


@pytest.mark.asyncio
@pytest.mark.parametrize('prepare', [lambda a: None, lambda a: a.set_error('no data')])
async def test_finished_analysis_does_not_run_on_open(session, construct, tmp_path, prepare):
    analysis, requested = await reopen(session, tmp_path, 'descriptives', prepare)
    assert analysis.status is Status.COMPLETE
    assert requested == []


@pytest.mark.asyncio
async def test_arbitrary_code_never_runs_on_open(session, construct, tmp_path):
    analysis, requested = await reopen(session, tmp_path, 'code', changed)
    assert not analysis.enabled
    assert requested == []
