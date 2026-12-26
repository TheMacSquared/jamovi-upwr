"""jUPWR: names in the rules of a transformed variable (tasks 24 and 27)"""

import json
from zipfile import ZipFile

import pytest

from jamovi.server import jamovi_pb2 as jcoms
from jamovi.server.compute.parser import Parser
from jamovi.server.dataset import ColumnType, DataType, MeasureType
from jamovi.tests.test_jupwr_fixes import FakeComs, _open, _save


@pytest.mark.parametrize('formula, old, new, expected', [
    ('IF(wiek > 5, "a", "b")', 'wiek', 'age', 'IF(age > 5, "a", "b")'),
    ('IF(wiek > 5, "wiek", \'wiek\')', 'wiek', 'age', 'IF(age > 5, "wiek", \'wiek\')'),
    ('IF(wiek > 5, wiek2, wiek)', 'wiek', 'wiek w latach', 'IF(`wiek w latach` > 5, wiek2, `wiek w latach`)'),
    ('IF(`moja zm` == 1, 1, 2)', 'moja zm', 'zm', 'IF(zm == 1, 1, 2)'),
    ('IF(`O\'Brien` == a, "a", a)', 'a', 'b', 'IF(`O\'Brien` == b, "a", b)'),
    ('IF(IF > 5, 1, 2)', 'IF', 'x', 'IF(x > 5, 1, 2)'),        # the function stays
    ('IF(x > 5, 1, 2)', 'x', 'or', 'IF(`or` > 5, 1, 2)'),
    ('IF(x > 5 or y, 1, 2)', 'or', 'z', 'IF(x > 5 or y, 1, 2)'),
    ('== source, $source', 'source', 'x', '== x, $source'),
    ('IF(x > 5, 1, NA)', 'x', 'NA', 'IF(x > 5, 1, NA)'),       # cannot be referred to
    ('IF(x > 5, 1, 2)', 'x', 'a`b', 'IF(x > 5, 1, 2)'),
])
def test_rename_column_in_formula(formula, old, new, expected):
    assert Parser.rename_column(formula, old, new) == expected


@pytest.mark.parametrize('formula, expected', [
    ('IF( a  ==\n1,  "M  K", `x  y`)', 'IF( a == 1, "M  K", `x  y`)'),
    ('`O\'Brien`  ==  `D\'Arcy`', '`O\'Brien` == `D\'Arcy`'),
    ('"a\nb"', '"a b"'),
])
def test_whitespace_in_names_and_text_is_kept(formula, expected):
    assert Parser.collapse_whitespace(formula) == expected


@pytest.mark.parametrize('name', [ 'or', 'and', 'not', '2024', 'a "b"' ])
def test_name_in_backticks_is_always_a_column(name):
    assert Parser.parse('`' + name + '` > 1').left.id == name


def test_unrelated_loop_of_sources(dataset_model):
    m = dataset_model
    a, b, c = (m.append_column(name) for name in 'abc')
    a.parent_id, b.parent_id, c.parent_id = b.id, a.id, a.id
    assert m.has_circular_parenthood(a)
    assert not m.has_circular_parenthood(c)


class Document:
    """a data set of whole numbers, edited the way the client does it"""

    def __init__(self, instance):
        self.instance = instance
        self.coms = FakeComs()

    async def open(self):
        await _open(self.instance)
        self.instance.set_coms(self.coms)
        self.data = self.instance.project.get_dataset()
        request = jcoms.DataSetRR(op=jcoms.GetSet.Value('SET'), incData=True)
        block = request.data.add(rowStart=0, columnStart=0, rowCount=3, columnCount=2)
        for value in (1, 2, 3, 30, 20, 10):
            block.values.add().i = value
        await self.send(request)
        await self.modify('A', name='wiek')
        return self

    async def send(self, request):
        await self.instance.on_request(request)
        assert self.coms.errors == [ ]
        return self.coms.sent[-1]

    async def modify(self, column_name, **values):
        column = self.data[column_name]
        request = jcoms.DataSetRR(op=jcoms.GetSet.Value('SET'), incSchema=True)
        request.schema.filtersVisible = True
        pb = request.schema.columns.add(
            id=column.id, index=column.index, name=column.name,
            action=jcoms.DataSetSchema.ColumnSchema.Action.Value('MODIFY'),
            columnType=column.column_type.value, dataType=column.data_type.value,
            measureType=column.measure_type.value, autoMeasure=column.auto_measure,
            active=True, trimLevels=True, width=100,
            transform=column.transform, parentId=column.parent_id)
        for key, value in values.items():
            setattr(pb, key, value)
        return await self.send(request)

    async def insert_recoded(self):
        request = jcoms.DataSetRR(op=jcoms.GetSet.Value('SET'), incSchema=True)
        request.schema.filtersVisible = True
        request.schema.columns.add(
            index=2, action=jcoms.DataSetSchema.ColumnSchema.Action.Value('INSERT'),
            columnType=ColumnType.RECODED.value, dataType=DataType.INTEGER.value,
            measureType=MeasureType.NOMINAL.value, active=True, trimLevels=True)
        await self.send(request)
        return self.data[2]

    async def transform(self, formula, name='T'):
        request = jcoms.DataSetRR(op=jcoms.GetSet.Value('SET'), incSchema=True)
        request.schema.filtersVisible = True
        pb = request.schema.transforms.add(
            name=name, action=jcoms.DataSetSchema.TransformSchema.Action.Value('CREATE'),
            measureType=MeasureType.NOMINAL.value)
        pb.formula.extend(formula)
        await self.send(request)
        return self.data.transforms[-1]

    async def with_rules(self):
        """as the client does it: the source first, then the rules"""
        column = await self.insert_recoded()
        await self.modify(column.name, parentId=self.data['wiek'].id)
        transform = await self.transform([ 'IF(wiek >= 2, "wiek", "inny")' ], column.name)
        await self.modify(column.name, transform=transform.id)
        return column


def values(column):
    return [ column[i] for i in range(3) ]


@pytest.mark.asyncio
async def test_rules_do_not_rename_their_column(instance):
    doc = await Document(instance).open()
    column = await doc.with_rules()
    assert column.name == 'T1'
    assert values(column) == [ 'inny', 'wiek', 'wiek' ]


@pytest.mark.asyncio
async def test_upstream_transform_still_names_its_column(instance):
    doc = await Document(instance).open()
    column = await doc.insert_recoded()
    transform = await doc.transform([ '>= 2', '1', '0' ], 'dorosły')
    await doc.modify(column.name, parentId=doc.data['wiek'].id, transform=transform.id)
    assert column.name == 'wiek - dorosły'
    await doc.modify('wiek', name='age')
    assert column.name == 'age - dorosły'


@pytest.mark.asyncio
async def test_rules_follow_a_renamed_column(instance):
    doc = await Document(instance).open()
    column = await doc.with_rules()
    before = values(column)

    response = await doc.modify('wiek', name='wiek w latach')
    transform = doc.data.transforms[0]
    assert transform.formula == [ 'IF(`wiek w latach` >= 2, "wiek", "inny")' ]
    assert not transform.in_error and column.formula_message == ''
    assert values(column) == before
    # the client is told about both
    assert [ list(t.formula) for t in response.schema.transforms ] == [ transform.formula ]
    assert column.id in [ c.id for c in response.schema.columns ]

    # and still depend on it
    request = jcoms.DataSetRR(op=jcoms.GetSet.Value('SET'), incData=True)
    block = request.data.add(rowStart=0, columnStart=0, rowCount=1, columnCount=1)
    block.values.add().i = 9
    await doc.send(request)
    assert values(column) == [ 'wiek', 'wiek', 'wiek' ]


@pytest.mark.asyncio
async def test_undo_of_a_rename_restores_the_rules(instance):
    doc = await Document(instance).open()
    column = await doc.with_rules()
    await doc.modify('wiek', name='age')
    assert doc.data.transforms[0].formula == [ 'IF(age >= 2, "wiek", "inny")' ]
    await doc.send(jcoms.DataSetRR(op=jcoms.GetSet.Value('UNDO')))
    assert doc.data[0].name == 'wiek'
    assert doc.data.transforms[0].formula == [ 'IF(wiek >= 2, "wiek", "inny")' ]
    assert column.formula_message == ''


@pytest.mark.asyncio
async def test_rules_of_a_deleted_column_are_not_saved(instance, session, tmp_path):
    doc = await Document(instance).open()
    column = await doc.with_rules()
    kept = await doc.transform([ '>= 2', '1', '0' ], 'zapasowe')   # from the old editor

    request = jcoms.DataSetRR(op=jcoms.GetSet.Value('SET'), incSchema=True)
    request.schema.filtersVisible = True
    request.schema.columns.add(
        id=column.id, index=column.index,
        action=jcoms.DataSetSchema.ColumnSchema.Action.Value('REMOVE'))
    await doc.send(request)

    def saved(path):
        with ZipFile(path) as archive:
            fields = json.loads(archive.read('metadata.json'))['dataSet']
        return [ t['name'] for t in fields['transforms'] ]

    await _save(instance, str(tmp_path / 'deleted.omv'))
    assert saved(tmp_path / 'deleted.omv') == [ kept.name ]

    # undo still finds the rules
    await doc.send(jcoms.DataSetRR(op=jcoms.GetSet.Value('UNDO')))
    assert values(doc.data['T1']) == [ 'inny', 'wiek', 'wiek' ]
    await _save(instance, str(tmp_path / 'restored.omv'))
    assert saved(tmp_path / 'restored.omv') == [ 'T1', kept.name ]
