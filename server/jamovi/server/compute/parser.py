
import ast
import base64
import re
from ..i18n import _


class _Name(str):
    """jUPWR: a chunk written in backticks, always the name of a column"""


class Parser:

    # jUPWR: a name in backticks, or text in quotes (read literally up to the
    # closing quote); whichever opens first counts, so an apostrophe inside
    # backticks does not start a text
    QUOTED = re.compile(r'`[^`]*`|"[^"]*"|\'[^\']*\'')

    _NAMES = re.compile(QUOTED.pattern + r'|[^\s~!@#$%^&*()+=\-\[\]{};,<>?/\\"\'`]+')
    _WHITESPACE = re.compile(QUOTED.pattern + r'|\s+')
    _PLAIN_NAME = re.compile(r'[A-Za-z_][A-Za-z0-9_.]*')
    _RESERVED = ('and', 'or', 'not', 'NA')

    _SPECIAL_CHARS = ' ~!@#$%^&*()+=-[]{};,<>?/\\'

    @staticmethod
    def collapse_whitespace(formula):
        # jUPWR: runs of spaces, except in names and in text, where they are
        # part of what is being referred to ("M  K" matched nothing before)
        def collapse(match):
            chunk = match.group(0)
            if chunk[0] == '`':
                return chunk
            elif chunk[0] in '"\'':
                return re.sub(r'[\r\n]+', ' ', chunk)
            return ' '
        return Parser._WHITESPACE.sub(collapse, formula)

    @staticmethod
    def rename_column(formula, old_name, new_name):
        # jUPWR: the formula with references to a column renamed. A name the
        # formula could not refer to afterwards leaves it as it was.
        if new_name == 'NA' or '`' in new_name:
            return formula

        if Parser._PLAIN_NAME.fullmatch(new_name) and new_name not in Parser._RESERVED:
            replacement = new_name
        else:
            replacement = '`' + new_name + '`'

        def rename(match):
            chunk = match.group(0)
            if chunk[0] == '`':
                name = chunk[1:-1]
            elif chunk[0] in '"\'' or chunk in Parser._RESERVED:
                return chunk
            elif formula[:match.start()].endswith('$'):  # $source
                return chunk
            elif formula[match.end():].lstrip().startswith('('):  # a function
                return chunk
            else:
                name = chunk
            return replacement if name == old_name else chunk

        return Parser._NAMES.sub(rename, formula)

    @staticmethod
    def parse(str):

        escaped = Parser.escape(str.strip())  # escape column names
        tree = ast.parse(escaped)

        if len(tree.body) == 0:
            return None

        if isinstance(tree.body[0], ast.Assign):
            raise TypeError(_("Formula is mis-specified (If you're wanting to test equality, use two equals signs '==')"))

        tree = tree.body[0].value

        for node in ast.walk(tree):
            if isinstance(node, ast.Name):
                node.id = Parser.unescape_chunk(node.id)
            elif isinstance(node, ast.keyword):
                node.arg = Parser.unescape_chunk(node.arg)

        return tree

    @staticmethod
    def escape_chunk(chunk):
        if len(chunk) == 0:
            return chunk
        elif isinstance(chunk, _Name):
            # jUPWR: so that a column can be called "or", or "2024"
            return Parser._encode_name(chunk)
        elif chunk == '^':
            return '**'
        elif chunk == 'and':
            return 'and'
        elif chunk == 'or':
            return 'or'
        elif chunk == 'not':
            return 'not'
        elif len(chunk) == 1 and chunk in Parser._SPECIAL_CHARS:
            return chunk
        elif chunk.startswith('"') and chunk.endswith('"'):
            return chunk
        elif re.match(r'^[0-9]*\.?[0-9]+$', chunk):
            return chunk
        else:
            return Parser._encode_name(chunk)

    @staticmethod
    def _encode_name(name):
        return '_' + base64.b16encode(name.encode('utf-8')).decode('utf-8')

    @staticmethod
    def unescape_chunk(chunk):
        if not chunk.startswith('_'):
            raise ValueError()
        chunk = chunk[1:]
        return base64.b16decode(chunk.encode('utf-8')).decode('utf-8')

    @staticmethod
    def escape(str):

        # encodes column names into base16

        s = 0
        e = 0
        n = len(str)
        q = ''

        chunks = list()

        while True:

            while s < n:
                sc = str[s]
                if sc in '"\'`':
                    q = sc
                    break
                if sc not in Parser._SPECIAL_CHARS:
                    break
                else:
                    chunks.append(sc)
                    s += 1

            e = s + 1

            while e < n:
                ec = str[e]
                if ec == q:
                    if q == '`':
                        term = _Name(''.join(str[s + 1:e]))
                    else:
                        # jUPWR: the text between the quotes is taken
                        # literally; a backslash was read as a Python escape
                        # ("a\b") and a double quote inside single quotes
                        # ('say "hi"') ended the string early
                        content = ''.join(str[s + 1:e])
                        content = content.replace('\\', '\\\\').replace('"', '\\"')
                        term = '"' + content + '"'
                    chunks.append(term)
                    q = ''
                    break
                elif q == '' and ec in Parser._SPECIAL_CHARS:
                    term = ''.join(str[s:e])
                    chunks.append(term)
                    chunks.append(ec)
                    break
                else:
                    e += 1
            else:
                term = ''.join(str[s:e])
                chunks.append(term)

            if e >= n:
                break

            s = e + 1

        i = 0
        while i < len(chunks) - 1:
            # $source is special, so here we put $ + source back together
            chunk = chunks[i]
            if chunk == '$' and chunks[i + 1] == 'source':
                chunks[i] = '$source'
                chunks.pop(i + 1)
            else:
                i += 1

        chunks = map(Parser.escape_chunk, chunks)

        return ''.join(chunks)
