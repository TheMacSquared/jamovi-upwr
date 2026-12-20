"""Tests for the Instance / Project / DataSetController wiring.

These drive an Instance the way the client does: open a file, send DataSetRR
requests, save, and read the result back.
"""

from os import path
import struct

import pytest

from jamovi.server import jamovi_pb2 as jcoms
from jamovi.server.instance import Instance
from jamovi.server.session import Session
from jamovi.server.i18n import _


class FakeComs:
    """Records what the instance sends, in place of a websocket."""

    def __init__(self):
        self.sent = [ ]
        self.errors = [ ]

    def send(self, message=None, instance_id=None, response_to=None,
             complete=True, progress=(0, 0), status=None):
        self.sent.append(message)

    def send_error(self, message=None, cause=None, instance_id=None, response_to=None):
        self.errors.append((message, cause))

    def add_close_listener(self, listener):
        pass

    def remove_close_listener(self, listener):
        pass


async def _open(instance: Instance, file_path: str = '', **kwargs):
    stream = instance.open(file_path, **kwargs)
    async for _ in stream:
        pass
    return await stream


async def _save(instance: Instance, file_path: str):
    stream = instance.save({ 'path': file_path, 'overwrite': True })
    async for _ in stream:
        pass
    return await stream


@pytest.fixture
def coms() -> FakeComs:
    return FakeComs()


@pytest.mark.asyncio
async def test_open_blank(instance: Instance):
    """opening '' produces an untitled project with one blank data set"""
    await _open(instance)

    project = instance.project
    assert project.has_datasets
    assert project.title == _('Untitled')
    assert project.is_blank
    assert not project.is_edited

    dataset = project.get_dataset()
    assert dataset.id == 1
    assert dataset.column_count == 3
    assert dataset.row_count == 0
    assert [ c.name for c in dataset ][:3] == [ 'A', 'B', 'C' ]

    # the results header annotation is created on open
    assert project.analyses.count() == 1
    assert project.analyses.has_header_annotation()


@pytest.mark.asyncio
async def test_dataset_set_and_info(instance: Instance, coms: FakeComs):
    """a DataSetRR SET goes through the controller, and is reflected in InfoResponse"""
    await _open(instance)
    instance.set_coms(coms)

    request = jcoms.DataSetRR()
    request.op = jcoms.GetSet.Value('SET')
    request.incData = True
    block = request.data.add()
    block.rowStart = 0
    block.columnStart = 0
    block.rowCount = 2
    block.columnCount = 1
    block.values.add().i = 7
    block.values.add().i = 9

    await instance.on_request(request)

    assert coms.errors == [ ]
    response = coms.sent[-1]
    assert isinstance(response, jcoms.DataSetRR)
    assert response.changesPosition == 1

    dataset = instance.project.get_dataset()
    assert dataset.row_count == 2
    assert dataset[0][0] == 7
    assert dataset[0][1] == 9
    assert instance.project.is_edited

    await instance.on_request(jcoms.InfoRequest())
    info = coms.sent[-1]
    assert isinstance(info, jcoms.InfoResponse)
    assert info.hasDataSet
    assert info.title == _('Untitled')
    assert info.edited
    assert info.changesPosition == 1
    assert info.schema.rowCount == 2
    assert info.schema.columnCount == 3
    assert len(info.schema.columns) == dataset.total_column_count
    assert len(info.analyses) == 1

    # undo goes back through the same controller
    undo = jcoms.DataSetRR()
    undo.op = jcoms.GetSet.Value('UNDO')
    await instance.on_request(undo)
    assert coms.errors == [ ]
    assert coms.sent[-1].changesPosition == 0
    assert dataset.row_count == 0


@pytest.mark.asyncio
async def test_save_and_reopen_omv(instance: Instance, coms: FakeComs, temp_dir: str, session: Session):
    """a project survives a round trip through an .omv"""
    await _open(instance)
    instance.set_coms(coms)

    request = jcoms.DataSetRR()
    request.op = jcoms.GetSet.Value('SET')
    request.incData = True
    block = request.data.add()
    block.rowStart = 0
    block.columnStart = 1
    block.rowCount = 3
    block.columnCount = 1
    for value in ('x', 'y', 'x'):
        block.values.add().s = value
    await instance.on_request(request)
    assert coms.errors == [ ]

    omv_path = path.join(temp_dir, 'round-trip.omv')
    result = await _save(instance, omv_path)
    assert result['title'] == 'round-trip'
    assert instance.project.title == 'round-trip'
    assert instance.project.path == omv_path
    assert instance.project.save_format == 'jamovi'
    assert not instance.project.is_edited

    reopened = await session.create()
    await _open(reopened, omv_path)
    project = reopened.project
    assert project.title == 'round-trip'
    assert project.path == omv_path
    assert not project.is_blank

    dataset = project.get_dataset()
    assert dataset.column_count == 3
    assert dataset.row_count == 3
    assert [ dataset[1][i] for i in range(3) ] == [ 'x', 'y', 'x' ]
    assert project.analyses.has_header_annotation()

    reopened.close()


@pytest.mark.asyncio
async def test_open_failure_leaves_no_dataset(instance: Instance, temp_dir: str):
    """a failed open removes the data set it was reading into"""
    with pytest.raises(FileNotFoundError):
        await _open(instance, path.join(temp_dir, 'does-not-exist.csv'))
    assert not instance.project.has_datasets



@pytest.mark.asyncio
async def test_move_analysis_round_trip(instance, session, coms, temp_dir):
    """The order is persisted by the project, including trailing annotations."""
    await _open(instance)
    instance.set_coms(coms)
    analyses = instance.project.analyses
    for i, name in [(2, 'first'), (4, 'second'), (6, 'third')]:
        pb = jcoms.AnalysisResponse(analysisId=i, name=name, ns='example', title=name)
        pb.results.group.SetInParent()
        pb.results.title = name
        analysis = analyses.create_from_serial(pb.SerializeToString())
        annotation = analyses.create_annotation(analyses.count())
        analysis.add_dependent(annotation)
        annotation.results.title = 'note-' + name
    original = list(analyses)
    request = jcoms.AnalysisRequest(perform=jcoms.AnalysisRequest.MOVE, analysisId=6, index=1)
    await instance.on_request(request)
    assert not coms.errors
    expected = original[:1] + original[5:] + original[1:5]
    assert list(analyses) == expected
    assert list(coms.sent[-1].analysisOrder) == [a.id for a in expected]
    assert [a.results.index for a in analyses] == list(range(1, 8))
    assert instance.project.is_edited
    for bad_id, position in [(1, 2), (999, 2), (2, 0), (2, 4)]:
        request.analysisId, request.index = bad_id, position
        await instance.on_request(request)
    assert len(coms.errors) == 4
    assert list(analyses) == expected
    target = path.join(temp_dir, 'moved.omv')
    await _save(instance, target)
    reopened = await session.create()
    try:
        await _open(reopened, target)
        saved = list(reopened.project.analyses)
        assert [a.id for a in saved] == [a.id for a in expected]
        for i in (1, 3, 5):
            assert saved[i+1].depends_on == saved[i].id
            assert saved[i+1].results.title == 'note-' + saved[i].name
        reopened.project.analyses.move(6, 3)
        assert [a.id for a in saved] != [a.id for a in original]
        assert [a.id for a in reopened.project.analyses] == [a.id for a in original]
    finally:
        reopened.close()
