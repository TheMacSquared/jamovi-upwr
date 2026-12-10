"""jUPWR: a labelled category passed through IF, RECODE or HLOOKUP keeps its
label (task 22). The codes in the cells and the data type stay as they were;
only the levels change."""

import logging

from jamovi.server.datasetmodel import DataSetModel
from jamovi.server.dataset import ColumnType, DataType, MeasureType


MISSING = -2147483648


def _data(m):
    # plec: K = 1, M = 2 (as from SPSS); kolor: the same codes, other labels;
    # ocena: ordinal; x: decimal
    m._log = logging.getLogger('test_jupwr_if_labels')
    x = m.append_column('x')
    x.change(data_type=DataType.DECIMAL, measure_type=MeasureType.CONTINUOUS)
    plec = m.append_column('plec')
    plec.change(data_type=DataType.INTEGER, measure_type=MeasureType.NOMINAL)
    plec.append_level(1, 'K', '1')
    plec.append_level(2, 'M', '2')
    kolor = m.append_column('kolor')
    kolor.change(data_type=DataType.INTEGER, measure_type=MeasureType.NOMINAL)
    kolor.append_level(1, 'czerwony', '1')
    kolor.append_level(2, 'zielony', '2')
    ocena = m.append_column('ocena')
    ocena.change(data_type=DataType.INTEGER, measure_type=MeasureType.ORDINAL)
    for code, label in [ (1, 'słabo'), (2, 'średnio'), (3, 'dobrze') ]:
        ocena.append_level(code, label, str(code))
    rows = [ (2.0, 2, 1, 3), (8.0, 1, 2, 1), (9.0, 2, 2, 2), (5.0, MISSING, 1, 3) ]
    m.set_row_count(len(rows))
    for i, (xv, pv, kv, ov) in enumerate(rows):
        x.set_value(i, xv)
        plec.set_value(i, pv)
        kolor.set_value(i, kv)
        ocena.set_value(i, ov)


def _computed(m, formula):
    column = m.append_column('f')
    column.column_type = ColumnType.COMPUTED
    column.formula = formula
    column.parse_formula()
    m._recalc_all()
    assert column.formula_message == ''
    return column


def _levels(column):
    return [ (level[0], level[1]) for level in column.levels ]


def _cells(column):
    return [ column[i] for i in range(column.row_count) ]


def test_if_with_a_whole_number_keeps_the_labels(dataset_model: DataSetModel):
    # the case from the audit of 2026-10-14
    m = dataset_model
    _data(m)
    f = _computed(m, 'IF(x > 3, plec, 9)')
    assert f.data_type is DataType.INTEGER
    assert _cells(f) == [ 9, 1, 2, MISSING ]
    assert _levels(f) == [ (1, 'K'), (2, 'M'), (9, '9') ]


def test_a_number_is_the_code_of_the_category(dataset_model: DataSetModel):
    # as in 'plec == 1': 1 is K
    m = dataset_model
    _data(m)
    f = _computed(m, 'IF(x > 3, plec, 1)')
    assert _cells(f) == [ 1, 1, 2, MISSING ]
    assert _levels(f) == [ (1, 'K'), (2, 'M') ]


def test_the_same_column_in_both_branches(dataset_model: DataSetModel):
    m = dataset_model
    _data(m)
    f = _computed(m, 'IF(x > 3, plec, plec)')
    assert _levels(f) == [ (1, 'K'), (2, 'M') ]


def test_codes_labelled_differently_keep_the_code(dataset_model: DataSetModel):
    # 1 is K in plec and czerwony in kolor: no label would be right
    m = dataset_model
    _data(m)
    f = _computed(m, 'IF(x > 3, plec, kolor)')
    assert _cells(f) == [ 1, 1, 2, MISSING ]
    assert _levels(f) == [ (1, '1'), (2, '2') ]


def test_ordinal_categories_keep_labels_and_order(dataset_model: DataSetModel):
    m = dataset_model
    _data(m)
    f = _computed(m, 'IF(x > 3, ocena, 0)')
    assert f.measure_type is MeasureType.ORDINAL
    assert _cells(f) == [ 0, 1, 2, 3 ]
    assert _levels(f) == [ (0, '0'), (1, 'słabo'), (2, 'średnio'), (3, 'dobrze') ]


def test_nested_if_and_recode_and_hlookup(dataset_model: DataSetModel):
    m = dataset_model
    _data(m)
    f = _computed(m, 'IF(x > 8.5, 0, IF(x > 3, plec, 9))')
    assert _levels(f) == [ (0, '0'), (1, 'K'), (9, '9') ]
    m2 = dataset_model
    g = m2.append_column('g')
    g.column_type = ColumnType.COMPUTED
    g.formula = 'RECODE(plec, plec == 2, 5, plec)'
    g.parse_formula()
    h = m2.append_column('h')
    h.column_type = ColumnType.COMPUTED
    h.formula = 'HLOOKUP(1, plec, 5)'
    h.parse_formula()
    m2._recalc_all()
    assert _levels(g) == [ (1, 'K'), (5, '5') ]
    assert _levels(h) == [ (1, 'K'), (2, 'M') ]


def test_text_result_unchanged(dataset_model: DataSetModel):
    m = dataset_model
    _data(m)
    f = _computed(m, 'IF(x > 3, plec, "brak")')
    assert f.data_type is DataType.TEXT
    assert _cells(f) == [ 'brak', 'K', 'M', '' ]


def test_without_labels_nothing_changes(dataset_model: DataSetModel):
    m = dataset_model
    _data(m)
    f = _computed(m, 'IF(x > 3, 2, 1)')
    assert _cells(f) == [ 1, 2, 2, 2 ]
    assert [ level[1] for level in f.levels ] == [ '1', '2' ]


def test_labels_follow_an_edit(dataset_model: DataSetModel):
    # a cell edit, recalculated the way the controller does
    m = dataset_model
    _data(m)
    f = _computed(m, 'IF(x > 3, plec, 9)')
    m['x'].set_value(0, 4.0)
    f.set_needs_recalc()
    f.recalc()
    assert _cells(f) == [ 2, 1, 2, MISSING ]
    assert _levels(f) == [ (1, 'K'), (2, 'M') ]
