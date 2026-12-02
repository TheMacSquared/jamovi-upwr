"""jUPWR: help pages shipped by installed modules (task 34)."""

import json
import os
from types import SimpleNamespace

import pytest
from aiohttp.test_utils import make_mocked_request

from jamovi.server.server import _Handlers, module_help_picture_path, read_module_help


def make_module(root, name='jRISK'):
    module_path = root / name
    help_dir = module_path / 'R' / name / 'pomoc'
    (help_dir / 'obrazy').mkdir(parents=True)
    (help_dir / '_sekcja.md').write_text('# jRISK — Ryzyko\n', encoding='utf-8')
    (help_dir / '01-przeglad.md').write_text('# Przegląd\n\nZdarzenia.', encoding='utf-8')
    (help_dir / 'notatki.txt').write_text('not a page', encoding='utf-8')
    (help_dir / '.ukryty.md').write_text('# hidden', encoding='utf-8')
    (help_dir / 'obrazy' / 'drzewo.svg').write_text('<svg/>', encoding='utf-8')
    (help_dir / 'obrazy' / 'opis.txt').write_text('text', encoding='utf-8')
    (module_path / 'secret.png').write_bytes(b'png')
    return module_path, help_dir


class FakeModules:
    def __init__(self, modules):
        self._modules = modules

    def get(self, name):
        return SimpleNamespace(path=str(self._modules[name]))


def make_handlers(modules):
    handlers = _Handlers.__new__(_Handlers)
    handlers._session = SimpleNamespace(modules=FakeModules(modules))
    return handlers


def test_reads_only_markdown_pages(tmp_path):
    _, help_dir = make_module(tmp_path)
    assert read_module_help(str(help_dir)) == {
        '01-przeglad.md': '# Przegląd\n\nZdarzenia.',
        '_sekcja.md': '# jRISK — Ryzyko\n',
    }


def test_module_without_help_gives_nothing(tmp_path):
    assert read_module_help(str(tmp_path / 'missing')) == {}


def test_pictures_stay_inside_obrazy(tmp_path):
    _, help_dir = make_module(tmp_path)
    assert module_help_picture_path(str(help_dir), 'drzewo.svg') == os.path.realpath(help_dir / 'obrazy' / 'drzewo.svg')
    assert module_help_picture_path(str(help_dir), 'opis.txt') is None
    assert module_help_picture_path(str(help_dir), 'brak.png') is None
    assert module_help_picture_path(str(help_dir), '../../../../secret.png') is None
    assert module_help_picture_path(str(help_dir), '..') is None


@pytest.mark.asyncio
async def test_help_route(tmp_path):
    module_path, _ = make_module(tmp_path)
    plain = tmp_path / 'plain'
    plain.mkdir()
    handlers = make_handlers({ 'jRISK': module_path, 'plain': plain })

    response = await handlers.module_help(make_mocked_request('GET', '/modules/jRISK/help',
        match_info={ 'module_name': 'jRISK' }))
    assert response.status == 200
    assert response.content_type == 'application/json'
    assert sorted(json.loads(response.text)) == [ '01-przeglad.md', '_sekcja.md' ]

    response = await handlers.module_help(make_mocked_request('GET', '/modules/plain/help',
        match_info={ 'module_name': 'plain' }))
    assert response.status == 200
    assert json.loads(response.text) == {}

    response = await handlers.module_help(make_mocked_request('GET', '/modules/nope/help',
        match_info={ 'module_name': 'nope' }))
    assert response.status == 404


@pytest.mark.asyncio
async def test_picture_route(tmp_path):
    module_path, _ = make_module(tmp_path)
    handlers = make_handlers({ 'jRISK': module_path })

    response = await handlers.module_help_picture(make_mocked_request('GET', '/modules/jRISK/help/obrazy/drzewo.svg',
        match_info={ 'module_name': 'jRISK', 'filename': 'drzewo.svg' }))
    assert response.status == 200
    assert response.content_type == 'image/svg+xml'
    assert response.body == b'<svg/>'

    for filename in [ 'opis.txt', '..', 'brak.png' ]:
        response = await handlers.module_help_picture(make_mocked_request('GET', '/x',
            match_info={ 'module_name': 'jRISK', 'filename': filename }))
        assert response.status == 404, filename
