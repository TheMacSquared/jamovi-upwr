"""jUPWR: regression snapshot of computed variables (task 22)

Every formula below is computed on the same small data set and its data type,
measure type, cells, levels and error message are compared with a snapshot
taken BEFORE the change to the type/level inference of IF (task 22). A
difference anywhere means a formula changed behaviour; the only changes
intended are listed in CHANGED (and checked one by one in
test_jupwr_if_labels.py).

To rewrite the snapshot (only on purpose, e.g. after a deliberate change):
    JUPWR_WRITE_SNAPSHOT=1 python3 -m pytest .../test_jupwr_formula_regression.py
"""

import json
import logging
import math
import os

import pytest

from jamovi.server.datasetmodel import DataSetModel
from jamovi.server.dataset import ColumnType, DataType, MeasureType


SNAPSHOT = os.path.join(os.path.dirname(__file__), 'data', 'jupwr_formula_snapshot.json')

MISSING_INT = -2147483648

# x: decimal; n: whole numbers, continuous; u: nominal codes without labels;
# b, c: nominal codes WITH labels (the same codes, different labels);
# o: ordinal codes with labels; g: text
ROWS = 8
X = [ 1.5, 7.0, float('nan'), 3.0, 12.0, -2.0, 7.0, 0.0 ]
N = [ 1, 2, 3, MISSING_INT, 5, 6, 2, 0 ]
U = [ 1, 2, 2, 1, MISSING_INT, 3, 1, 2 ]
B = [ 1, 2, 2, 1, MISSING_INT, 1, 2, 1 ]
C = [ 2, 2, 1, 1, 1, MISSING_INT, 2, 1 ]
O = [ 1, 3, 2, 2, 1, 3, MISSING_INT, 1 ]
G = [ 'A', 'B', 'A', '', 'C', 'B', 'A', 'C' ]

FORMULAS = [
    # arithmetic and plain columns
    'x', 'n', 'u', 'b', 'o', 'g',
    'x + 1', 'n * 2', 'n / 2', 'x ** 2', '-x', 'n + x', 'b + 1', 'o * 10',
    'ABS(x)', 'ROUND(x)', 'SQRT(ABS(x))', 'LN(x)', 'EXP(n)', 'INT(x)',
    # text
    'g + "x"', 'TEXT(n)', 'VALUE("12")', 'SPLIT("a-b-c", "-", 2)',
    'CONTAINS("A", g)', 'TEXT(b)',
    # comparisons and logic
    'x > 3', 'n == 2', 'g == "A"', 'b == 1', 'b == "kot"', 'o > 1',
    'x > 3 and n < 5', 'NOT(x > 3)', 'x > 3 or g == "C"',
    # IF -- numbers, texts, columns
    'IF(x > 3, 1, 2)', 'IF(x > 3, 1.5, 2)', 'IF(x > 3, "duże", "małe")',
    'IF(x > 3, 1, "małe")', 'IF(x > 3, x, 0)', 'IF(x > 3, n, 0)',
    'IF(x > 3, u, 9)', 'IF(x > 3, g, "inne")', 'IF(x > 3, n)', 'IF(x)',
    'IF(x > 3, LN(x), 0)', 'IF(x > 3, IF(x > 10, 3, 2), 1)',
    # IF with a labelled category (the case task 22 changes)
    'IF(x > 3, b, 7)', 'IF(x > 3, b, 1)', 'IF(x > 3, b, b)',
    'IF(x > 3, b, c)', 'IF(x > 3, o, 9)', 'IF(x > 3, b, "inny")',
    'IF(x > 3, b, 2.5)', 'IF(x > 3, b, u)', 'IF(x > 3, b, -1)',
    'IF(g == "A", b, 7)', 'IF(x > 3, n, 7)', 'IF(x > 3, b, 7) == 1',
    'IF(x > 10, "duże", IF(x > 3, b, 7))', 'IF(x > 10, 0, IF(x > 3, b, 7))',
    'IFMISS(x, b, 7)', 'IFMISS(b, 0, b)',
    'HLOOKUP(2, b, c)', 'HLOOKUP(1, b, 5)', 'HLOOKUP(1, n, 5)',
    'RECODE(x, x > 3, b, 7)', 'RECODE(b, b == 1, 9, b)', 'RECODE(x, x > 3, "a", "b")',
    'RECODE(n, n > 2, 1, 0)',
    # rules written by the rules builder
    '_RULES_NOM(IF(x > 3, b, 7))', '_RULES_ORD(IF(x < 2, 1, IF(x < 8, 2, 3)))',
    '_RULES_NOM(IF(x > 3, "duże", "małe"))', '_RULES_CONT(IF(x > 3, x, 0))',
    '_RULES(IF(x > 3, b, "inny"))', '_RULES_NOM(IF(x > 3, b, 1))',
    # recodes of transforms
    '_RECODE_NOM(x, x > 3, "duże", "małe")', '_RECODE_ORD(x, x > 3, 2, 1)',
    '_RECODE_CONT(n, n > 2, 1, 0)', '_RECODE_NOM(b, b == 1, 5, b)',
    # column functions
    'Z(x)', 'VMEAN(x)', 'VSUM(n)', 'VN(x)', 'RANK(x)', 'VMED(x, group_by=b)',
    'MEAN(x, n)', 'SUM(x, n)', 'MAX(x, n)', 'MIN(x, n)',
    'ROW()', 'OFFSET(x, 1)', 'MATCH(g, "A", "B")', 'FILTER(x, x > 0)' ,
    'NOTE(1, "x")', 'UNIQUE(g)', 'VROWS(x)',
    # errors
    'nieistnieje + 1', 'IF(x > 3', 'BRAK(x)',
]

# formulas whose result task 22 changes on purpose (checked in
# test_jupwr_if_labels.py); everything else must stay as in the snapshot
CHANGED = {
    'IF(x > 3, b, 7)',
    'IF(x > 3, b, 1)',
    'IF(x > 3, b, b)',
    'IF(x > 3, b, c)',                       # only the order of the levels
    'IF(x > 3, o, 9)',
    'IF(x > 3, b, -1)',
    'IF(g == "A", b, 7)',
    'IF(x > 10, "duże", IF(x > 3, b, 7))',   # only the order of the levels
    'IF(x > 10, 0, IF(x > 3, b, 7))',
    'HLOOKUP(2, b, c)',                      # only the order of the levels
    'HLOOKUP(1, b, 5)',
    'RECODE(b, b == 1, 9, b)',
    '_RECODE_NOM(b, b == 1, 5, b)',
}


def _plain(value):
    if isinstance(value, float):
        if math.isnan(value):
            return 'NaN'
        return round(value, 9)
    return value


def _base_columns(m):
    m._log = logging.getLogger('test_jupwr_formula_regression')

    def column(name, data_type, measure_type, values, levels=()):
        col = m.append_column(name)
        col.change(data_type=data_type, measure_type=measure_type)
        for code, label in levels:
            col.append_level(code, label, str(code))
        return col, values

    m_cols = [
        column('x', DataType.DECIMAL, MeasureType.CONTINUOUS, X),
        column('n', DataType.INTEGER, MeasureType.CONTINUOUS, N),
        column('u', DataType.INTEGER, MeasureType.NOMINAL, U),
        column('b', DataType.INTEGER, MeasureType.NOMINAL, B,
               [ (1, 'kot'), (2, 'pies') ]),
        column('c', DataType.INTEGER, MeasureType.NOMINAL, C,
               [ (1, 'czerwony'), (2, 'zielony') ]),
        column('o', DataType.INTEGER, MeasureType.ORDINAL, O,
               [ (1, 'nisko'), (2, 'średnio'), (3, 'wysoko') ]),
        column('g', DataType.TEXT, MeasureType.NOMINAL, G),
    ]
    m.set_row_count(ROWS)
    for col, values in m_cols:
        for i, v in enumerate(values):
            col.set_value(i, v)


def _describe(col):
    return {
        'data_type': col.data_type.name,
        'measure_type': col.measure_type.name,
        # whether the formula is in error (the text depends on the language)
        'message': col.formula_message != '',
        'cells': [ _plain(col[i]) for i in range(ROWS) ],
        'levels': [ [ _plain(level[0]), level[1] ] for level in col.levels ],
    }


def compute_all(dataset_model: DataSetModel):
    m = dataset_model
    _base_columns(m)
    computed = [ ]
    for i, formula in enumerate(FORMULAS):
        col = m.append_column('f{}'.format(i))
        col.column_type = ColumnType.COMPUTED
        col.formula = formula
        col.parse_formula()
        computed.append((formula, col))
    m._recalc_all()
    return { formula: _describe(col) for formula, col in computed }


def test_formulas_match_the_snapshot(dataset_model: DataSetModel):
    results = compute_all(dataset_model)

    if os.environ.get('JUPWR_WRITE_SNAPSHOT') == '1':
        with open(SNAPSHOT, 'w', encoding='utf-8') as f:
            json.dump(results, f, ensure_ascii=False, indent=1, sort_keys=True)
        pytest.skip('snapshot written')

    with open(SNAPSHOT, encoding='utf-8') as f:
        snapshot = json.load(f)

    assert set(snapshot) == set(FORMULAS)
    different = [ formula for formula in FORMULAS
                  if formula not in CHANGED and results[formula] != snapshot[formula] ]
    assert different == [ ], '\n'.join(
        '{}:\n  was {}\n  now {}'.format(f, snapshot[f], results[f]) for f in different)
    # and CHANGED holds only formulas that did change
    assert [ f for f in sorted(CHANGED) if results[f] == snapshot[f] ] == [ ]


def test_changed_formulas_keep_their_cells_and_types(dataset_model: DataSetModel):
    # task 22 only gives the categories their labels back: the codes in the
    # cells, the data type and the measure type stay as they were
    results = compute_all(dataset_model)
    with open(SNAPSHOT, encoding='utf-8') as f:
        snapshot = json.load(f)
    for formula in sorted(CHANGED):
        now, was = results[formula], snapshot[formula]
        for key in ('data_type', 'measure_type', 'cells', 'message'):
            assert now[key] == was[key], (formula, key, was[key], now[key])
        if now['data_type'] == 'TEXT':
            # the same levels, perhaps in another order
            assert sorted(level[1] for level in now['levels']) == sorted(level[1] for level in was['levels']), formula
        else:
            # the same codes, now ascending
            assert [ level[0] for level in now['levels'] ] == sorted(level[0] for level in was['levels']), formula
