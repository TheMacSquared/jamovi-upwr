
import base64
import os.path
import re
import logging
from zipfile import ZipFile, ZipInfo
from io import TextIOWrapper
from time import localtime
from urllib.parse import unquote

log = logging.getLogger(__name__)

# LOS-stat: an image from the text of the results. unlike a figure, which is
# given by its address, it comes with the content itself (cf. the client's
# formatio/latexify.ts)
TEXT_IMAGE_REGEX = re.compile(r'\$\{data:image/(png|jpeg);base64,([A-Za-z0-9+/=]+)\}')

def write_text_images(content, z):
    n = 0

    def write_image(match):
        nonlocal n
        try:
            data = base64.b64decode(match.group(2), validate=True)
        except ValueError as e:
            log.exception(e)
            return 'example-image'  # a placeholder which comes with LaTeX (mwe)
        n += 1
        name = f'image_{n}.{"jpg" if match.group(1) == "jpeg" else "png"}'
        z.writestr(ZipInfo(name, localtime()[0:6]), data)
        return name

    return TEXT_IMAGE_REGEX.sub(write_image, content)

async def latexify(content_refs, out, resolve_image):

    now = localtime()[0:6]

    [content, refs] = map(str.strip, content_refs.split('[--BIBTEX_FROM_HERE--]'))

    with ZipFile(out, 'w') as z:
        content = write_text_images(content, z)

        # replace image placeholders and write images
        i_lst = re.findall(r'\\includegraphics\[.*\]{\${.*}}', content)
        for i, i_org in enumerate(i_lst):
            try:
                yield ((i + 1) / (len(i_lst) + 1))  # progress
                i_adr = re.findall(r'\\includegraphics\[.*\]{\${address:(.*)}}', i_org)[0]
                i_tmp = await resolve_image(unquote(i_adr).replace(r'\"', '"'))
                _, ext = os.path.splitext(i_tmp)
                i_fn = f'figure_{i + 1}{ext}'
                z.write(i_tmp, i_fn)
                i_rpl = i_org.replace('${address:' + i_adr + '}', i_fn)
            except Exception as e:
                log.exception(e)
                i_rpl = ('% the figure file could not be exported, the LaTeX command below including that figure was therefore commented out\n'
                    + '%' + i_org)
            content = content.replace(i_org, i_rpl)

        with z.open(ZipInfo('article.tex', now), 'w') as f:
            with TextIOWrapper(f, encoding='utf-8') as ft:
                ft.write(content)

        if len(refs) > 0:
            with z.open(ZipInfo('article.bib', now), 'w') as f:
                with TextIOWrapper(f, encoding='utf-8') as ft:
                    ft.write(refs)
