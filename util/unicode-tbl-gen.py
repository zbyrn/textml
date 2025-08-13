#!/usr/bin/env python3
"""
Update the Unicode tables for wcwidth.
"""

import datetime
import functools
import http.client
import itertools
import logging
import os
import re
import string
import sys
import unicodedata
import urllib.parse
from pathlib import Path
from dataclasses import field, fields, dataclass
from typing import Iterable, Iterator, IO, Self

PATH_UP = \
    os.path.relpath(os.path.join(os.path.dirname(__file__), os.path.pardir))
PATH_DATA = os.path.join(PATH_UP, "data")
PATH_TESTS = os.path.join(PATH_UP, "tests")
PATH_SRC = os.path.join(PATH_UP, "src", "unicode")
THIS_FILE = (
    'textual/' +
    Path(__file__).resolve().relative_to(Path(PATH_UP).resolve()).as_posix()
)

TIMEOUT = 10 # seconds
FETCH_BLOCKSIZE = 4096 # bytes at a time

URL_DERIVED_AGE     = 'https://www.unicode.org/Public/UCD/latest/ucd/DerivedAge.txt'
URL_EASTASIAN_WIDTH = 'https://www.unicode.org/Public/{version}/ucd/EastAsianWidth.txt'
URL_DERIVED_CATEGORY = 'https://www.unicode.org/Public/{version}/ucd/extracted/DerivedGeneralCategory.txt'
URL_GRAPHEME_BREAK = 'https://www.unicode.org/Public/{version}/ucd/auxiliary/GraphemeBreakProperty.txt'
URL_EMOJI_CATEGORY = 'https://unicode.org/Public/{version}/ucd/emoji/emoji-variation-sequences.txt'
URL_EMOJI_ZWJ      = 'https://unicode.org/Public/emoji/{version}/emoji-zwj-sequences.txt'
URL_DERIVED_CORE   = 'https://www.unicode.org/Public/{version}/ucd/DerivedCoreProperties.txt'
URL_EMOJI_DATA     = 'https://www.unicode.org/Public/{version}/ucd/emoji/emoji-data.txt'
URL_EMOJI_SEQUENCE = 'https://www.unicode.org/Public/{version}/ucd/emoji/emoji-variation-sequences.txt'

LOGGER = logging.getLogger(os.path.basename(__file__))
def info(msg, *arg, **kwargs):
    LOGGER.info(msg, *arg, **kwargs)

def warn(msg, *arg, **kwargs):
    LOGGER.info(msg, *arg, **kwargs)

def error(msg, *arg, **kwargs):
    LOGGER.error(msg, *arg, **kwargs)

def debug(msg, *arg, **kwargs):
    LOGGER.debug(msg, *arg, **kwargs)

def critical(msg, *arg, **kwargs):
    LOGGER.critical(msg, *arg, **kwargs)

@dataclass(order=True, frozen=True)
class UnicodeVersion:
    major: int
    minor: int
    micro: int | None

    @classmethod
    def parse(cls, version: str):
        ints = list(map(int, version.split(".")[:3]))
        return cls(major=ints[0], minor=ints[1],
                   micro=ints[2] if len(ints) > 2 else None)

    def __str__(self):
        if self.micro is not None:
            micro = f'.{self.micro}'
        else:
            micro = ''
        return f'{self.major}.{self.minor}{micro}'

    def mltuple(self):
        micro = self.micro or 0
        return f'({self.major}, {self.minor}, {self.micro})'

@dataclass(frozen=True)
class UnicodeTableEntry:
    code_range: tuple[int, int] | None # closed inverval
    name_range: tuple[str, str] | None
    properties: tuple[str, ...]
    comment: str

    def iscomment(self) -> bool:
        return self.code_range is None

    def matches_width(self, width: int) -> bool:
        if self.code_range is None:
            return False
        elif self.properties[0] == 'Sk':
            # Modifier_Symbol
            if 'EMOJI MODIFIER' in self.comment:
                # Technically, these codepoints are fullwidth when used without
                # emoji, but they modify the preceding emoji when it exists.
                # Count them as 0 and hope for the best
                return width == 0
            elif 'FULLWIDTH' in self.comment:
                # There are codepoints in 'Sk' that are fullwidth‽
                return width == 2
            else:
                return width == 1

        # Me: Enclosing Mark
        # Mn: Nonspacing Mark
        # Cf: Format
        # Zl: Line Separator
        # Zp: Paragraph Separator
        if self.properties[0] in ('Me', 'Mn', 'Mc', 'Cf', 'Zl', 'Zp'):
            return width == 0

        # F: Fullwidth
        # W: Wide
        if self.properties[0] in ('W', 'F'):
            return width == 2
        return width == 1

    # @classmethod
    # def filter_by_width(iter: Iterator[Self], width: int) -> set[int]:
    #     """ Return the set of code points that match the width in the table """
    #     return {
    #         rng for entry in iter
    #             if entry.matches_width(width) and entry.code_range is not None
    #             for rng in list(range(entry.code_range[0], entry.code_range[1] + 1))
    #     }

    def __lt__(self, other) -> bool:
        assert self.code_range is not None and other.code_range is not None
        assert self.code_range[0] <= self.code_range[1]
        assert other.code_range[0] <= other.code_range[1]

        return self.code_range[1] < other.code_range[0]


@dataclass(frozen=True)
class MLTableEntry:
    code_range: tuple[int, int]
    name_range: tuple[str, str]
    property: str

    def __str__(self):
        start, end = self.code_range
        hex_start, hex_end = f"0wx{start:05x}", f"0wx{end:05x}"
        ucs_start, ucs_end = chr(start), chr(end)
        name_start, name_end = self.name_range
        if start != end:
            desc = f'{name_start}..{name_end}'
        else:
            desc = f'{name_start}'

        property = self.property.replace('_', '') # No underscore in ML types
        return f"({hex_start}, {hex_end}, {property}) (* {desc} *)"

    @classmethod
    def from_unicode(cls, entry: UnicodeTableEntry) -> Self:
        assert entry.code_range is not None
        assert entry.name_range is not None
        code_range = entry.code_range
        name_range = entry.name_range
        property   = ''.join(prop.strip() for prop in entry.properties)

        return cls(code_range, name_range, property)

    def __lt__(self, other) -> bool:
        assert self.code_range[0] <= self.code_range[1]
        assert other.code_range[0] <= other.code_range[1]

        return self.code_range[1] < other.code_range[0]

    @classmethod
    def verify(cls, entries: Iterable[Self]):
        for e1, e2 in itertools.pairwise(entries):
            assert e1 < e2, f"{e1} {e2}"

    @classmethod
    def fuse(cls, entries: list[Self]) -> list[Self]:
        def upd(curr, new_end, new_name):
            code_range = (curr.code_range[0], new_end)
            name_range = (curr.name_range[0], new_name)
            return cls(code_range, name_range, curr.property)

        if len(entries) == 0:
            return []
        fused = []
        curr = entries[0]
        for next in entries[1:]:
            if next.property == curr.property and \
                next.code_range[0] == curr.code_range[1] + 1:
                curr = upd(curr, next.code_range[1], next.name_range[1])
            else:
                fused.append(curr)
                curr = next
        fused.append(curr)
        return fused

@dataclass
class MLTable:
    name: str
    unicode_sources: list[str]
    comments: str
    entries: list[MLTableEntry]

    def emit(self, f: IO):
        fprint = functools.partial(print, file=f)
        fprint(f'  (* {self.comments} *)')
        fprint(f'  val {self.name} = #[')
        for i, entry in enumerate(self.entries):
            if i == 0:
                comma = ' '
            else:
                comma = ','

            fprint(f'    {comma} {entry}')
        fprint(f'  ]')

def utcnow() -> str:
    return datetime.datetime.now(datetime.UTC).strftime("%Y-%m-%d %H:%M:%S UTC")

def bisearch(ucs, table):
    min = 0
    max = len(table) - 1

    if ucs < table[0][0] or ucs > table[max][1]:
        return False

    while max >= min:
        mid = (min + max) // 2
        if ucs > table[mid][1]:
            min = mid + 1
        elif ucs < table[mid][0]:
            max = mid - 1
        else:
            return True

    return False

def in_datapath(path):
    return os.path.join(PATH_DATA, path)

def in_srcpath(path):
    return os.path.join(PATH_SRC, path)

def in_testpath(path):
    return os.path.join(PATH_TESTS, path)

def fetchurl(url: str, fname: str):
    parse = urllib.parse.urlparse(url)
    if parse.scheme == 'http':
        connection = http.client.HTTPConnection(parse.netloc, timeout=TIMEOUT)
    elif parse.scheme == 'https':
        connection = http.client.HTTPSConnection(parse.netloc, timeout=TIMEOUT)
    else:
        error(f"Unsupported scheme {parse.scheme}")

    path = parse.path or '/'
    if parse.query:
        path += '?' + parse.query

    connection.request('GET', path)
    resp = connection.getresponse()

    if resp.status != 200:
        error(f'Request to {parse.netloc} {path} failed: '
            + f'{resp.status} {resp.reason}')
        raise Exception(f'{resp.status} {resp.reason}')

    with open(fname, 'wb') as f:
        while chunk := resp.read(FETCH_BLOCKSIZE):
            f.write(chunk)

def fetch_versions() -> list[UnicodeVersion]:
    info("fetching up-to-date unicode versions")
    versions = []
    filepath = in_datapath('DerivedAge.txt')
    fetchurl(URL_DERIVED_AGE, filepath)
    pattern = re.compile(r'#.*assigned in Unicode ([0-9.]+)')

    with open(filepath, encoding='utf-8') as f:
        for line in f:
            if match := re.match(pattern, line):
                version_str = match.group(1)
                versions.append(UnicodeVersion.parse(version_str))

    versions.sort()
    debug(f'available versions: {versions}')
    return versions

COMMENT_RE = re.compile(r'^(\S+)(?:\s+(\[\d+\]))?(?:\s+(\(.*\)))?\s+(.*)$')
def parse_comment(s) -> str | None:
    """ parse the strings that look like the following
        Lo   [6] SOYOMBO SIGN JIHVAMULIYA..SOYOMBO CLUSTER-INITIAL LETTER SA
    """

    if m := COMMENT_RE.match(s):
        groups = m.groups()
        return groups[-1]
    else:
        return None

def parse_unicode_table(file: Iterable[str]) -> Iterator[UnicodeTableEntry]:
    """ See: https://www.unicode.org/reports/tr44/#Format_Conventions
        This function is used to parse both EastAsianWidth.txt and
        GraphemeBreakProperty.txt.
    """
    for line in file:
        data, _, comment = line.partition('#')
        code_points, *properties = [field.strip() for field in data.split(';')]

        if not code_points:
            yield UnicodeTableEntry(None, None, tuple(properties), comment)
            continue

        names = parse_comment(comment.strip())
        if '..' in code_points:
            start, end = code_points.split('..')
            if names:
                name_start, name_end = names.split('..')
            else:
                name_start, name_end = ("(nil)", "(nil)")
        else:
            start = end = code_points
            if names:
                name_start = name_end = names
            else:
                name_start = name_end = "(nil)"

        code_range = (int(start, base=16), int(end, base=16))
        name_range = (name_start, name_end)
        yield UnicodeTableEntry(code_range, name_range, tuple(properties), comment)

def grapheme_cluster(version: str) -> MLTable:
    date = None
    ml_entries: list[MLTableEntry] = []

    url = URL_GRAPHEME_BREAK.format(version=version)
    filepath = in_datapath('GraphemeBreakProperty.txt')
    fetchurl(url, filepath)
    with open(filepath, encoding='utf-8') as f:
        for entry in parse_unicode_table(f):
            if entry.iscomment():
                if "Date" in entry.comment and date is None:
                    date = entry.comment.strip()
                    debug(f"Date assigned {date}")
                continue
            debug(f"Adding {entry}")
            ml_entries.append(MLTableEntry.from_unicode(entry))

    # There are two more files I need to retrieve :(
    url = URL_EMOJI_DATA.format(version=version)
    filepath = in_datapath('emoji-data.txt')
    fetchurl(url, filepath)
    with open(filepath, encoding='utf-8') as f:
        for entry in parse_unicode_table(f):
            if entry.iscomment():
                continue
            if entry.properties[0] == 'Extended_Pictographic':
                debug(f"Adding {entry}")
                ml_entries.append(MLTableEntry.from_unicode(entry))

    ml_entries.sort()
    MLTableEntry.verify(ml_entries)
    ml_entries = MLTableEntry.fuse(ml_entries)
    MLTableEntry.verify(ml_entries)

    comment = f"{url} (Unicode version: {version}, {date})"
    sources = ['GraphemeBreakProperty.txt', 'emoji-data.txt']

    return MLTable("graphemeTbl", sources, comment, ml_entries)

def indic_conjunct_break(version: str) -> MLTable:
    date = None
    ml_entries: list[MLTableEntry] = []

    url = URL_DERIVED_CORE.format(version=version)
    filepath = in_datapath('DerviedCodeProperties.txt')
    fetchurl(url, filepath)
    with open(filepath, encoding='utf-8') as f:
        for entry in parse_unicode_table(f):
            debug(f"Reading {entry}")
            if entry.iscomment():
                if "Date" in entry.comment and date is None:
                    date = entry.comment.strip()
                    debug(f"Date assigned {date}")
                continue
            if entry.properties[0] == 'InCB' and \
                entry.properties[1] in ['Linker', 'Consonant', 'Extend']:
                ml_entries.append(MLTableEntry.from_unicode(entry))

    ml_entries.sort()
    MLTableEntry.verify(ml_entries)
    ml_entries = MLTableEntry.fuse(ml_entries)
    MLTableEntry.verify(ml_entries)

    comment = f"{url} (Unicode version: {version}, {date})"
    sources = ['DerviedCodeProperties.txt']

    return MLTable("indicTbl", sources, comment, ml_entries)

def east_asian_width(version: str) -> MLTable:
    date = None
    ml_entries: list[MLTableEntry] = []

    url = URL_EASTASIAN_WIDTH.format(version=version)
    filepath = in_datapath('EastAsianWidth.txt')
    fetchurl(url, filepath)
    with open(filepath, encoding='utf-8') as f:
        for entry in parse_unicode_table(f):
            debug(f"Reading {entry}")
            if entry.iscomment():
                if date is None and "Date" in entry.comment:
                    date = entry.comment.strip()
                    debug(f"Date assigned {date}")
                continue
            debug(f"Adding {entry}")
            ml_entries.append(MLTableEntry.from_unicode(entry))

    ml_entries.sort()
    MLTableEntry.verify(ml_entries)
    ml_entries = MLTableEntry.fuse(ml_entries)
    MLTableEntry.verify(ml_entries)

    comment = f"{url} (Unicode version: {version}, {date})"
    sources = ["EastAsianWidth.txt"]

    return MLTable("eastAsianWidthTbl", sources, comment, ml_entries)

def emoji_variation_sequences(version: str) -> MLTable:
    date = None
    ml_entries: list[MLTableEntry] = []

    url = URL_EMOJI_SEQUENCE.format(version=version)
    filepath = in_datapath('emoji-variation-sequences.txt')
    fetchurl(url, filepath)
    with open(filepath, encoding='utf-8') as f:
        # do some custom parsing for this
        # Format:
        # 0023 FE0E  ; text style;  # (1.1) NUMBER SIGN
        seen = set() # there are duplicate codepoints
        for line in f:
            data, _, comment = line.partition('#')
            if not data.strip():
                if "Date" in comment and date is None:
                    date = comment.strip()
                    debug(f"Date assigned {date}")
                continue

            code_points, _, _ = data.partition(';')
            emoji, _ = code_points.split()
            emoji = int(emoji, base=16)
            name  = "".join(c for c in comment.strip() if c.isalpha() or
                            c.isspace())

            if emoji not in seen:
                debug(f"Adding {emoji} {name}")
                seen.add(emoji)
                ml_entries.append(MLTableEntry(
                    code_range=(emoji, emoji),
                    name_range=(name, name),
                    property="true"
                ))

    ml_entries.sort()
    MLTableEntry.verify(ml_entries)
    ml_entries = MLTableEntry.fuse(ml_entries)
    MLTableEntry.verify(ml_entries)

    comment = f"{url} (Unicode version: {version}, {date})"
    sources = ["emoji-variation-sequences.txt"]

    return MLTable("emojiTextPresentationTbl", sources, comment, ml_entries)


def emit_source(f: IO, version: UnicodeVersion, tables: list[MLTable]):
    sources = itertools.chain.from_iterable(tbl.unicode_sources for tbl in tables)

    fprint = functools.partial(print, file=f)
    fprint(f"(* unicode-data.sig")
    fprint(f" * This file is generated by {THIS_FILE} at {utcnow()}.")
    fprint(f" * DO NOT EDIT THIS FILE DIRECTLY.")
    fprint(f" * Unicode Version: {version}")
    fprint(f" *")
    fprint(f" * The Unicode Data Files used to generate this file are:")
    for src in sources:
        fprint(f" *   {src}")
    fprint(f" * Unicode and the Unicode Logo are registered trademarks of Unicode, Inc. in the U.S. and other countries.")
    fprint(f" * For terms of use and license, see https://www.unicode.org/terms_of_use.html")
    fprint(f" *)")
    fprint()
    fprint(f"structure UnicodeData :> UNICODE_DATA = struct")
    fprint(r"""
  datatype grapheme
    = CR | LF | Control | Extend | ZWJ | RegionalIndicator | Prepend
    | SpacingMark | ExtendedPictographic | L | V | T | LV | LVT | Other""")
    fprint()
    fprint(r"  datatype indic = InCBExtend | InCBConsonant | InCBLinker | InCBOther")
    fprint()
    fprint(r"  datatype width = A | F | H | N | Na | W")
    fprint()
    fprint(r"  type wchar = UTF8.wchar")
    fprint()
    for tbl in tables:
        tbl.emit(f)
        fprint()
    fprint(f"  val unicodeVersion = {version.mltuple()}")
    fprint(
r"""
  fun bisearch (wc: wchar, table: (wchar * wchar * 'a) vector, default: 'a) : 'a =
    let fun go (min, max) =
          if max >= min then
            let val mid = (min + max) div 2
                val (first, last, data) = Vector.sub (table, mid)
            in  if wc > last then
                  go (mid + 1, max)
                else if wc < first then
                  go (min, mid - 1)
                else
                  data
            end
          else
            default
        val max = Vector.length table - 1
    in  if wc < #1 (Vector.sub (table, 0))
           orelse wc > #2 (Vector.sub (table, max)) then
          default
        else
          go (0, max)
    end

  fun grapheme (wc: wchar) : grapheme =
    bisearch (wc, graphemeTbl, Other)

  fun indic (wc: wchar) : indic =
    bisearch (wc, indicTbl, InCBOther)

  fun eastAsianWidth (wc: wchar) : width =
    bisearch (wc, eastAsianWidthTbl, N)

  fun textStyleEmoji (wc: wchar) : bool =
    bisearch (wc, emojiTextPresentationTbl, false)
""")
    fprint(f"end")


# def parse_vs16_table(file: Iterable[str]) -> Iterator[UnicodeTableEntry]:
#     """ emoji-variation-sequences.txt

#         Example line:
#             0023 FE0E  ; text style;  # (1.1) NUMBER SIGN
#     """
#     VS16_CP = 'FE0F'
#     for line in file:
#         data, _, comment = line.partition('#')
#         code_points, *properties = [field.strip() for field in data.split(';')]

#         if not code_points:
#             if 'Date' in comment:
#                 yield UnicodeTableEntry(None, tuple(properties), comment)
#             continue
#         code1, code2, *tl = code_points.split()
#         assert len(tl) == 0, "more than one variation code"
#         if code2 == VS16_CP:
#             code = int(code1, base=16)
#             yield UnicodeTableEntry((code, code), tuple(properties), comment)

# def parse_category(fname: str, width: int) -> Table:
#     debug(f'parsing {fname}, width={width}')

#     with open(fname, encoding='utf-8') as f:


def main():
    logging.basicConfig(stream=sys.stdout, level=logging.DEBUG)

    versions = fetch_versions()
    version = versions[-1]
    info(f'the newest unicode version is {version}')

    grapheme_tbl = grapheme_cluster(version)
    indic_tbl = indic_conjunct_break(version)
    width_tbl = east_asian_width(version)
    emoji_tbl = emoji_variation_sequences(version)

    with open(in_srcpath("unicode-data.sml"), "w", encoding='utf-8') as f:
        emit_source(f, version, [grapheme_tbl, indic_tbl, width_tbl, emoji_tbl])
        info(f'File emitted to {in_srcpath("unicode-data.sml")}')

if __name__ == '__main__':
    main()

