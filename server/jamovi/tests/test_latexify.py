"""tests for the LaTeX bundle export"""

import asyncio
import base64

from io import BytesIO
from zipfile import ZipFile

from jamovi.server.utils.latexify import latexify

PNG = b'\x89PNG\r\n\x1a\n first'
JPG = b'\xff\xd8\xff second'


def data_url(data, type):
    return f'data:image/{type};base64,{base64.b64encode(data).decode("ascii")}'


def bundle(content, tmp_path):
    figure = tmp_path / 'figure.pdf'
    figure.write_bytes(b'%PDF figure')
    addresses = []

    async def resolve_image(address):
        addresses.append(address)
        return str(figure)

    async def run():
        out = BytesIO()
        async for _ in latexify(content + '[--BIBTEX_FROM_HERE--]\n@misc{x}', out, resolve_image):
            pass
        return out

    with ZipFile(asyncio.run(run())) as z:
        return {name: z.read(name) for name in z.namelist()}, addresses


def test_text_images_become_files_alongside_the_figures(tmp_path):
    png, jpg = data_url(PNG, 'png'), data_url(JPG, 'jpeg')
    files, addresses = bundle(
        # two images in the one line, as well as an analysis' figure
        f'a \\includegraphics[width=0.5\\linewidth]{{${{{png}}}}} b \\includegraphics[width=1\\linewidth]{{${{{jpg}}}}}\n'
        '\\includegraphics[width=\\columnwidth]{${address:2/plot}}\n', tmp_path)
    assert files['image_1.png'] == PNG
    assert files['image_2.jpg'] == JPG
    assert files['figure_1.pdf'] == b'%PDF figure'
    assert addresses == ['2/plot']
    assert files['article.tex'].decode('utf-8') == (
        'a \\includegraphics[width=0.5\\linewidth]{image_1.png} b \\includegraphics[width=1\\linewidth]{image_2.jpg}\n'
        '\\includegraphics[width=\\columnwidth]{figure_1.pdf}')


def test_a_document_without_images_is_unchanged(tmp_path):
    files, addresses = bundle('text ${x}$ data:image/png', tmp_path)
    assert sorted(files) == ['article.bib', 'article.tex']
    assert files['article.tex'] == b'text ${x}$ data:image/png'
    assert addresses == []
