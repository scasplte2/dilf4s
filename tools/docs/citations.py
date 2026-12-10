#!/usr/bin/env python3
"""Line citations in the repository's tracked Markdown: check them, and carry them through a diff.

A citation is a code span holding a path and lines, `path:N`, `path:N-M` or `path:N-M, K`. A bare `:N` continues the
path last cited in its scope: a table cell, or a prose paragraph or list item. Paths may use `parity.md`'s shorthand:
`rs/` is `lang/rust/`, `ts/` is `lang/ts/packages/`, and `[lang/scala/]<module>/m/` or `/t/` is the module's
`src/main/scala/xyz/kd5ujc/<module>/` or `src/test/...`. Otherwise a path is taken from the repository root, then
from the citing document's directory and each directory above it, and a bare file name is the one tracked file of
that name. A citation of code outside the repository is listed in EXTERNAL, exactly, and is never resolved.

  check          every cited file exists, every cited line is in it, and each cited span starts on code: not on a
                 blank line, a comment, an attribute or a line of punctuation alone.
  follow <base>  carries each citation through the diff from <base> to the working tree. One on a line the diff did
                 not touch, only moved, or changed only in other citations' numbers, is carried through its file's
                 diff: a cited line that only moved is reported as shifted, and --fix rewrites its number. A cited
                 line the diff deleted or replaced, one it rewrote with the lines around it, and a file it deleted or
                 moved, are errors for a person to resolve; a cited line it edited in place, one line for one, is a
                 warning to confirm. A citation on a line the diff edited otherwise is carried only when one base
                 citation there means the same, and is then reported, never rewritten. Every citation the diff wrote
                 is checked as `check` checks it, and editing a citation's numbers confirms it. The base is the commit
                 the change is merged onto: `git merge-base HEAD origin/<target>`.

usage: citations.py check | citations.py follow <base> [--fix] | citations.py --selftest
"""
import difflib
import enum
import os
import re
import subprocess
import sys
from dataclasses import dataclass
from typing import ClassVar


# ---------------------------------------------------------------------------------------------------------------------
# Failures of the tool itself

class ToolFailure(Exception):
    pass


@dataclass(frozen=True)
class GitFailed(ToolFailure):
    command: tuple
    status: int
    stderr: bytes


@dataclass(frozen=True)
class UnknownRevision(ToolFailure):
    revision: str
    cause: GitFailed


@dataclass(frozen=True)
class UnexpectedStatus(ToolFailure):
    """A `git diff --name-status` letter this tool has no rule for."""
    letter: str
    path: str


@dataclass(frozen=True)
class NonUtf8Path(ToolFailure):
    """A path git lists that is not UTF-8, which no citation can name."""
    raw: bytes
    cause: UnicodeDecodeError


@dataclass(frozen=True)
class NonUtf8Document(ToolFailure):
    path: str
    cause: UnicodeDecodeError


@dataclass(frozen=True)
class Usage(ToolFailure):
    args: tuple


def git(root, *args, ok=(0,)):
    command = ('git', '-C', root) + args
    run = subprocess.run(command, capture_output=True)
    if run.returncode not in ok:
        raise GitFailed(command, run.returncode, run.stderr)
    return run.stdout


def paths_of(raw):
    """NUL-separated paths from git, each UTF-8."""
    paths = []
    for p in raw.split(b'\0'):
        if p:
            try:
                paths.append(p.decode('utf-8'))
            except UnicodeDecodeError as cause:
                raise NonUtf8Path(p, cause) from cause
    return paths


# ---------------------------------------------------------------------------------------------------------------------
# Parsing

@dataclass(frozen=True)
class Span:
    first: int
    last: int

    def render(self):
        return str(self.first) if self.first == self.last else f'{self.first}-{self.last}'


def render_spans(spans):
    return ', '.join(s.render() for s in spans)


@dataclass(frozen=True)
class Citation:
    doc: str
    line: int          # 1-based line of the document
    start: int         # the token's columns inside its backticks: line[start:end] is its text
    end: int
    path: object       # the path as written, or None for a bare continuation
    inherited: object  # for a bare continuation, the path in force in its scope (None if there is none)
    spans: tuple

    @property
    def text(self):
        return f'{self.path or ""}:{render_spans(self.spans)}'

    @property
    def effective(self):
        return self.path if self.path is not None else self.inherited

    @property
    def key(self):
        """What the citation means as written: its path in force and its lines."""
        return self.effective, self.spans

    def where(self):
        return f'{self.doc}:{self.line}: `{self.text}`'


@dataclass(frozen=True)
class External:
    """A citation of code outside the repository: the document citing it, its path as written, and its lines."""
    doc: str
    path: str
    spans: tuple

    @property
    def text(self):
        return f'{self.path}:{render_spans(self.spans)}'


# Each is cited exactly once.
EXTERNAL = (
    External('lang/rust/zk/README.md', 'edwards.rs', (Span(252, 352),)),
    External('lang/rust/zk/README.md', 'edwards.rs', (Span(247, 248),)),
    External('lang/rust/zk/README.md', 'ecdsa/projective.rs', (Span(137, 169),)),
    External('lang/rust/zk/README.md', 'recovery.rs', (Span(320, 320),)),
    External('lang/rust/zk/README.md', 'recovery.rs', (Span(322, 331),)),
    External('lang/rust/zk/README.md', 'arith.rs', (Span(202, 220),)),
    External('lang/rust/zk/README.md', 'fp2.rs', (Span(238, 251), Span(703, 703))),
    External('lang/rust/zk/README.md', 'state.rs', (Span(51, 61),)),
)
assert len(set(EXTERNAL)) == len(EXTERNAL), 'an EXTERNAL entry is listed twice'
EXTERNAL_BY_KEY = {(e.doc, e.path, e.spans): e for e in EXTERNAL}

PREFIXES = (('rs/', 'lang/rust/'), ('ts/', 'lang/ts/packages/'))
SCALA = re.compile(r'(?:lang/scala/)?([a-z][a-z0-9-]*)/([mt])/(.+)')
SCALA_ROOTS = {'m': 'main', 't': 'test'}

SPANS = r'\d+(?:-\d+)?(?:, \d+(?:-\d+)?)*'
TOKEN = re.compile(r'`(?:([A-Za-z0-9_./-]*[A-Za-z0-9_-]\.[A-Za-z][A-Za-z0-9]*)|)(:(' + SPANS + r'))`')
FENCE = re.compile(r' {0,3}(`{3,}|~{3,})')
CLOSING_FENCE = re.compile(r' {0,3}(`{3,}|~{3,})[ \t]*')
INDENTED = re.compile(r'(?: {4}|\t)')
LIST_ITEM = re.compile(r'\s*(?:[-*+]|\d+[.)])(?:\s|$)')
HEADING = re.compile(r' {0,3}#{1,6}(?:[ \t]|$)')
CELL_BAR = re.compile(r'(?<!\\)\|')
HUNK = re.compile(rb'^@@ -(\d+)(?:,(\d+))? \+(\d+)(?:,(\d+))? @@', re.M)


def spans_of(text):
    spans = []
    for part in text.split(', '):
        first, _, last = part.partition('-')
        spans.append(Span(int(first), int(last or first)))
    return tuple(spans)


class Block(enum.Enum):
    """What the parser is inside."""
    TEXT = enum.auto()
    FENCED = enum.auto()     # a ``` or ~~~ fence, closed by a fence of its character at least as long
    INDENTED = enum.auto()   # an indented code block: four spaces in, after a blank line, outside a list


def parse(doc, text):
    """Every citation in a document, in order, with the path a bare `:N` continues."""
    citations = []
    block, fence = Block.TEXT, None
    after_blank, in_list = True, False
    scope = None  # the path in force in the current prose block
    for number, raw in enumerate(text.split('\n'), 1):
        line = raw[:-1] if raw.endswith('\r') else raw
        if block == Block.FENCED:
            closing = CLOSING_FENCE.fullmatch(line)
            if closing and closing.group(1)[0] == fence[0] and len(closing.group(1)) >= len(fence):
                block, after_blank = Block.TEXT, True
            continue
        blank = not line.strip()
        if block == Block.INDENTED:
            if blank or INDENTED.match(line):
                continue
            block = Block.TEXT
        opening = FENCE.match(line)
        if opening:
            block, fence, scope = Block.FENCED, opening.group(1), None
            continue
        if blank:
            scope, after_blank = None, True
            continue
        if after_blank and not in_list and INDENTED.match(line):
            block, scope = Block.INDENTED, None
            continue
        paragraph_start, after_blank = after_blank, False
        if HEADING.match(line):
            scope, in_list = None, False
            continue
        if LIST_ITEM.match(line):
            scope, in_list = None, True
        elif paragraph_start and not line[:1].isspace():
            in_list = False
        if line.lstrip().startswith('|'):
            scope = None
            cells, offset = [], 0
            for bar in CELL_BAR.finditer(line):
                cells.append((offset, bar.start()))
                offset = bar.end()
            cells.append((offset, len(line)))
            for begin, end in cells:
                cell_path = None
                for m in TOKEN.finditer(line, begin, end):
                    cell_path = add(citations, doc, number, m, cell_path)
            continue
        for m in TOKEN.finditer(line):
            scope = add(citations, doc, number, m, scope)
    return citations


def add(citations, doc, number, m, in_force):
    path = m.group(1)
    citations.append(Citation(doc, number, m.start() + 1, m.end() - 1, path, None if path else in_force,
                              spans_of(m.group(3))))
    return path or in_force


# ---------------------------------------------------------------------------------------------------------------------
# Trees: the files of a revision, or of the working tree

class Tree:
    def __init__(self, files):
        self.files = frozenset(files)
        self.by_name = {}
        for f in self.files:
            self.by_name.setdefault(f.rsplit('/', 1)[-1], []).append(f)
        self.kinds = {}

    def read(self, path):
        raw = self.bytes(path)
        try:
            return raw.decode('utf-8')
        except UnicodeDecodeError as cause:
            raise NonUtf8Document(path, cause) from cause

    def lines(self, path):
        """A file's lines, decoded for reading only, without their line endings."""
        data = self.bytes(path)
        lines = data.split(b'\n')
        if data.endswith(b'\n') or not data:
            lines.pop()
        return [line.rstrip(b'\r').decode('utf-8', 'replace') for line in lines]

    def line_count(self, path):
        return len(self.line_kinds(path))

    def line_kinds(self, path):
        if path not in self.kinds:
            self.kinds[path] = line_kinds(path, self.lines(path))
        return self.kinds[path]


class WorkTree(Tree):
    def __init__(self, root):
        listed = paths_of(git(root, 'ls-files', '-z', '--cached', '--others', '--exclude-standard'))
        super().__init__(p for p in listed if os.path.isfile(os.path.join(root, p)))
        self.root = root

    def bytes(self, path):
        with open(os.path.join(self.root, path), 'rb') as f:
            return f.read()


class RevTree(Tree):
    def __init__(self, root, revision):
        super().__init__(paths_of(git(root, 'ls-tree', '-r', '-z', '--name-only', revision)))
        self.root = root
        self.revision = revision

    def bytes(self, path):
        return git(self.root, 'show', f'{self.revision}:{path}')


# ---------------------------------------------------------------------------------------------------------------------
# What a cited line is

class LineKind(enum.Enum):
    CODE = enum.auto()
    BLANK = enum.auto()
    COMMENT = enum.auto()
    ATTRIBUTE = enum.auto()     # `#[...]`, `@Annotation`, a decorator
    PUNCTUATION = enum.auto()   # no letter or digit: a brace, a bracket, `)`, `});`


class Syntax(enum.Enum):
    """The comment syntax of a cited file, by its extension."""
    SLASHES = enum.auto()   # `//` and `/* */`
    HASH = enum.auto()      # `#`
    SEMICOLON = enum.auto()  # `;` (CDDL)
    DASHES = enum.auto()    # `--` and `/- -/` (Lean)
    MARKDOWN = enum.auto()  # `<!-- -->`
    NONE = enum.auto()


SYNTAX = {
    **{e: Syntax.SLASHES for e in ('.scala', '.sbt', '.java', '.rs', '.ts', '.js', '.mjs', '.cjs', '.go', '.kt',
                                   '.c', '.h', '.cpp', '.proto')},
    **{e: Syntax.HASH for e in ('.py', '.pyi', '.toml', '.yaml', '.yml', '.sh', '.cfg', '.ini')},
    '.cddl': Syntax.SEMICOLON, '.lean': Syntax.DASHES, '.md': Syntax.MARKDOWN,
}
BLOCK_COMMENTS = {Syntax.SLASHES: ('/*', '*/'), Syntax.DASHES: ('/-', '-/'), Syntax.MARKDOWN: ('<!--', '-->')}
LINE_COMMENTS = {Syntax.SLASHES: '//', Syntax.HASH: '#', Syntax.SEMICOLON: ';', Syntax.DASHES: '--'}
ANNOTATION_LINE = re.compile(r'@[A-Za-z_][\w.]*(?:\(.*\))?')


def line_kinds(path, lines):
    """Each line's kind, block comments read from the top of the file."""
    syntax = SYNTAX.get(os.path.splitext(path)[1], Syntax.NONE)
    opening, closing = BLOCK_COMMENTS.get(syntax, (None, None))
    comment = LINE_COMMENTS.get(syntax)
    kinds, in_block = [], False
    for line in lines:
        s = line.strip()
        if in_block:
            kinds.append(LineKind.COMMENT)
            in_block = closing not in s
        elif not s:
            kinds.append(LineKind.BLANK)
        elif comment is not None and s.startswith(comment):
            kinds.append(LineKind.COMMENT)
        elif opening is not None and s.startswith(opening):
            kinds.append(LineKind.COMMENT)
            in_block = closing not in s[len(opening):]
        elif syntax == Syntax.MARKDOWN:
            kinds.append(LineKind.CODE)
        elif path.endswith('.rs') and s.startswith(('#[', '#![')):
            kinds.append(LineKind.ATTRIBUTE)
        elif ANNOTATION_LINE.fullmatch(s):
            kinds.append(LineKind.ATTRIBUTE)
        elif not any(ch.isalnum() for ch in s):
            kinds.append(LineKind.PUNCTUATION)
        else:
            kinds.append(LineKind.CODE)
    return kinds


# ---------------------------------------------------------------------------------------------------------------------
# Resolution

class Rule(enum.Enum):
    """How a cited path was found."""
    SHORTHAND = enum.auto()   # rs/, ts/ or a Scala module's m/ or t/
    ROOT = enum.auto()        # from the repository root
    ANCESTOR = enum.auto()    # from the citing document's directory or one above it
    FILE_NAME = enum.auto()   # the one tracked file of that name


class Unresolved(enum.Enum):
    NO_PATH = enum.auto()     # a bare `:N` with no path in force
    MISSING = enum.auto()     # no rule finds the file
    AMBIGUOUS = enum.auto()   # a bare file name that several tracked files have


@dataclass(frozen=True)
class Resolved:
    path: str
    rule: Rule


@dataclass(frozen=True)
class NotResolved:
    reason: Unresolved
    candidates: tuple  # for AMBIGUOUS, the tracked files of that name


def expand(raw):
    for short, full in PREFIXES:
        if raw.startswith(short):
            return full + raw[len(short):]
    m = SCALA.fullmatch(raw)
    if m:
        module, root, rest = m.groups()
        return f'lang/scala/{module}/src/{SCALA_ROOTS[root]}/scala/xyz/kd5ujc/{module}/{rest}'
    return None


def resolve(tree, doc, raw):
    if raw is None:
        return NotResolved(Unresolved.NO_PATH, ())
    expanded = expand(raw)
    if expanded is not None and expanded in tree.files:
        return Resolved(expanded, Rule.SHORTHAND)
    if raw in tree.files:
        return Resolved(raw, Rule.ROOT)
    directory = os.path.dirname(doc)
    while directory:
        candidate = os.path.normpath(os.path.join(directory, raw))
        if candidate in tree.files:
            return Resolved(candidate, Rule.ANCESTOR)
        directory = os.path.dirname(directory)
    if '/' not in raw:
        named = sorted(tree.by_name.get(raw, ()))
        if len(named) == 1:
            return Resolved(named[0], Rule.FILE_NAME)
        if named:
            return NotResolved(Unresolved.AMBIGUOUS, tuple(named))
    return NotResolved(Unresolved.MISSING, ())


def external(citation):
    """The EXTERNAL entry a citation is, if it is one."""
    return EXTERNAL_BY_KEY.get((citation.doc, citation.effective, citation.spans))


# ---------------------------------------------------------------------------------------------------------------------
# check

class Check(enum.Enum):
    IN_RANGE = enum.auto()
    EXTERNAL = enum.auto()
    ORPHAN = enum.auto()             # a bare `:N` with no path before it in its scope
    MISSING_FILE = enum.auto()
    AMBIGUOUS_NAME = enum.auto()
    REVERSED_SPAN = enum.auto()      # N-M with M < N
    PAST_END = enum.auto()           # a line 0 or past the file's last line
    NOT_CODE = enum.auto()           # a span starts on a blank line, a comment, an attribute or punctuation alone
    REPEATED_EXTERNAL = enum.auto()  # an EXTERNAL entry cited a second time
    UNUSED_EXTERNAL = enum.auto()    # an EXTERNAL entry no document cites


CHECK_FAILS = {
    Check.IN_RANGE: False, Check.EXTERNAL: False, Check.ORPHAN: True, Check.MISSING_FILE: True,
    Check.AMBIGUOUS_NAME: True, Check.REVERSED_SPAN: True, Check.PAST_END: True, Check.NOT_CODE: True,
    Check.REPEATED_EXTERNAL: True, Check.UNUSED_EXTERNAL: True,
}
assert set(CHECK_FAILS) == set(Check)


@dataclass(frozen=True)
class InRange:
    outcome: ClassVar[Check] = Check.IN_RANGE
    citation: Citation
    path: str


@dataclass(frozen=True)
class OutsideRepository:
    outcome: ClassVar[Check] = Check.EXTERNAL
    citation: Citation
    entry: External


@dataclass(frozen=True)
class Orphan:
    outcome: ClassVar[Check] = Check.ORPHAN
    citation: Citation


@dataclass(frozen=True)
class MissingFile:
    outcome: ClassVar[Check] = Check.MISSING_FILE
    citation: Citation


@dataclass(frozen=True)
class AmbiguousName:
    outcome: ClassVar[Check] = Check.AMBIGUOUS_NAME
    citation: Citation
    candidates: tuple


@dataclass(frozen=True)
class ReversedSpan:
    outcome: ClassVar[Check] = Check.REVERSED_SPAN
    citation: Citation
    path: str
    span: Span


@dataclass(frozen=True)
class PastEnd:
    outcome: ClassVar[Check] = Check.PAST_END
    citation: Citation
    path: str
    line_count: int


@dataclass(frozen=True)
class NotCode:
    outcome: ClassVar[Check] = Check.NOT_CODE
    citation: Citation
    path: str
    line: int
    kind: LineKind


@dataclass(frozen=True)
class RepeatedExternal:
    outcome: ClassVar[Check] = Check.REPEATED_EXTERNAL
    citation: Citation
    first: Citation   # the entry's first citation


@dataclass(frozen=True)
class UnusedExternal:
    outcome: ClassVar[Check] = Check.UNUSED_EXTERNAL
    entry: External


def check_citation(tree, citation):
    entry = external(citation)
    if entry is not None:
        return OutsideRepository(citation, entry)
    found = resolve(tree, citation.doc, citation.effective)
    if isinstance(found, NotResolved):
        return {Unresolved.NO_PATH: lambda: Orphan(citation), Unresolved.MISSING: lambda: MissingFile(citation),
                Unresolved.AMBIGUOUS: lambda: AmbiguousName(citation, found.candidates)}[found.reason]()
    for s in citation.spans:
        if s.last < s.first:
            return ReversedSpan(citation, found.path, s)
    kinds = tree.line_kinds(found.path)
    if any(s.first < 1 or s.last > len(kinds) for s in citation.spans):
        return PastEnd(citation, found.path, len(kinds))
    for s in citation.spans:
        if kinds[s.first - 1] != LineKind.CODE:
            return NotCode(citation, found.path, s.first, kinds[s.first - 1])
    return InRange(citation, found.path)


def documents(tree):
    return sorted(p for p in tree.files if p.endswith('.md'))


def check(tree):
    results, first = [], {}
    for doc in documents(tree):
        for c in parse(doc, tree.read(doc)):
            r = check_citation(tree, c)
            if r.outcome == Check.EXTERNAL:
                if r.entry in first:
                    r = RepeatedExternal(c, first[r.entry])
                else:
                    first[r.entry] = c
            results.append(r)
    results.extend(UnusedExternal(e) for e in EXTERNAL if e not in first)
    return results


LINE_KIND_NAMES = {LineKind.BLANK: 'a blank line', LineKind.COMMENT: 'a comment', LineKind.ATTRIBUTE: 'an attribute',
                   LineKind.PUNCTUATION: 'punctuation alone', LineKind.CODE: 'code'}
assert set(LINE_KIND_NAMES) == set(LineKind)


def render_check(r):
    rendered = {
        Check.IN_RANGE: lambda: f'{r.citation.where()}: {r.path}',
        Check.EXTERNAL: lambda: f'{r.citation.where()}: outside the repository',
        Check.ORPHAN: lambda: f'{r.citation.where()}: no path before it in its table cell or paragraph',
        Check.MISSING_FILE: lambda: f'{r.citation.where()}: no such file',
        Check.AMBIGUOUS_NAME: lambda: f'{r.citation.where()}: several files have that name: {", ".join(r.candidates)}',
        Check.REVERSED_SPAN: lambda: f'{r.citation.where()}: {r.span.render()} ends before it starts',
        Check.PAST_END: lambda: f'{r.citation.where()}: {r.path} has {r.line_count} lines',
        Check.NOT_CODE: lambda: f'{r.citation.where()}: {r.path}:{r.line} is {LINE_KIND_NAMES[r.kind]}',
        Check.REPEATED_EXTERNAL: lambda: f'{r.citation.where()}: EXTERNAL lists it once, and it is cited at '
                                         f'{r.first.doc}:{r.first.line}',
        Check.UNUSED_EXTERNAL: lambda: f'{r.entry.doc}: EXTERNAL lists `{r.entry.text}`, which it does not cite',
    }
    assert set(rendered) == set(Check)
    return rendered[r.outcome]()


# ---------------------------------------------------------------------------------------------------------------------
# follow

@dataclass(frozen=True)
class Hunk:
    old_start: int
    old_count: int
    new_start: int
    new_count: int
    old_lines: tuple
    new_lines: tuple


def hunks_of(diff):
    """A `git diff -U0` of one file as its hunks, with their removed and added lines."""
    out = []
    marks = list(HUNK.finditer(diff))
    for i, m in enumerate(marks):
        body = diff[m.end():marks[i + 1].start() if i + 1 < len(marks) else len(diff)].split(b'\n')[1:]
        old = tuple(b[1:] for b in body if b.startswith(b'-'))
        new = tuple(b[1:] for b in body if b.startswith(b'+'))
        a, b, c, d = m.groups()
        out.append(Hunk(int(a), 1 if b is None else int(b), int(c), 1 if d is None else int(d), old, new))
    return out


class Move(enum.Enum):
    """Where a span went in its file's diff."""
    KEPT = enum.auto()
    SHIFTED = enum.auto()
    MODIFIED = enum.auto()   # a cited line edited, or the span rewritten: placed only for a line edited one for one
    DELETED = enum.auto()    # a cited line removed, or replaced by a line unlike it


MOVE_ORDER = (Move.KEPT, Move.SHIFTED, Move.MODIFIED, Move.DELETED)
assert set(MOVE_ORDER) == set(Move)

# A cited line rewritten one line for one is the same line edited when difflib's ratio of the two is at least this;
# below it, the line was replaced.
SIMILAR = 0.5


def substantive(line):
    return any(ch.isalnum() for ch in line.decode('utf-8', 'replace'))


def similar(old, new):
    return difflib.SequenceMatcher(None, old.decode('utf-8', 'replace'), new.decode('utf-8', 'replace'),
                                   autojunk=False).ratio() >= SIMILAR


def carry(hunks, span):
    """
    A span's place after the diff: (Move, the new span or None). Lines that only moved are KEPT or SHIFTED, and so
    is a cited line its hunk removed and wrote again, unchanged, once. A cited line rewritten one line for one into a
    line like it is MODIFIED, where the lines before it put it; one removed, or rewritten into a line unlike it, is
    DELETED. Any other rewrite of a cited line, or a line added inside the span, is MODIFIED with no place.
    """
    delta = 0
    touching = []
    for h in hunks:
        if h.old_count == 0:          # lines added after old line old_start
            if h.old_start < span.first:
                delta += h.new_count
            elif h.old_start < span.last:
                touching.append(h)
            continue
        old_last = h.old_start + h.old_count - 1
        if old_last < span.first:
            delta += h.new_count - h.old_count
        elif h.old_start <= span.last:
            touching.append(h)
    if not touching:
        moved = Span(span.first + delta, span.last + delta)
        return (Move.KEPT if delta == 0 else Move.SHIFTED), moved
    if any(h.old_count and not h.new_count for h in touching):
        return Move.DELETED, None
    if span.first == span.last:
        h = touching[0]
        cited = h.old_lines[span.first - h.old_start]
        if substantive(cited) and h.old_lines.count(cited) == 1 and h.new_lines.count(cited) == 1:
            moved = h.new_start + h.new_lines.index(cited)
            return (Move.KEPT if moved == span.first else Move.SHIFTED), Span(moved, moved)
    if all(h.old_count == h.new_count == 1 for h in touching):
        if all(similar(h.old_lines[0], h.new_lines[0]) for h in touching):
            return Move.MODIFIED, Span(span.first + delta, span.last + delta)
        return Move.DELETED, None
    return Move.MODIFIED, None


class Follow(enum.Enum):
    EDITED = enum.auto()               # the diff wrote this citation: checked as written
    EXTERNAL = enum.auto()
    ORPHAN = enum.auto()               # a bare `:N` with no path in force: nothing to follow
    UNRESOLVED_AT_BASE = enum.auto()   # it named no file at the base: check reports it if it still names none
    UNCHANGED = enum.auto()            # its file, or its lines, did not move
    SHIFTED = enum.auto()              # its lines moved, unchanged: --fix rewrites the numbers
    MODIFIED = enum.auto()             # a cited line edited in place: confirm it (edit it if it needs a new number)
    MOVED_AND_MODIFIED = enum.auto()   # a cited line changed and its span moved or was rewritten: place it by hand
    DELETED = enum.auto()              # a cited line is gone
    FILE_DELETED = enum.auto()
    FILE_MOVED = enum.auto()           # the diff moved its file, and its path no longer names the new one


class Severity(enum.Enum):
    SILENT = enum.auto()
    WARNING = enum.auto()   # reported; the run passes
    ERROR = enum.auto()     # reported; the run fails


FOLLOW_SEVERITY = {
    Follow.EDITED: Severity.SILENT, Follow.EXTERNAL: Severity.SILENT, Follow.ORPHAN: Severity.ERROR,
    Follow.UNRESOLVED_AT_BASE: Severity.SILENT, Follow.UNCHANGED: Severity.SILENT, Follow.SHIFTED: Severity.ERROR,
    Follow.MODIFIED: Severity.WARNING, Follow.MOVED_AND_MODIFIED: Severity.ERROR, Follow.DELETED: Severity.ERROR,
    Follow.FILE_DELETED: Severity.ERROR, Follow.FILE_MOVED: Severity.ERROR,
}
assert set(FOLLOW_SEVERITY) == set(Follow)


class Pairing(enum.Enum):
    """How a citation now was matched with one at the base."""
    UNTOUCHED = enum.auto()     # on a line the diff did not touch
    SAME_LINE = enum.auto()     # on a line the diff moved, or changed only in its citations' numbers
    EDITED_LINE = enum.auto()   # on a line the diff edited: the one base citation there that means the same


class Placement(enum.Enum):
    """Whether a person can be told where a cited span is now."""
    PLACED = enum.auto()     # every span has a place after the diff
    UNPLACED = enum.auto()   # a span was rewritten: a person places it


class Status(enum.Enum):
    """A `git diff --name-status` letter, for the letters this tool expects."""
    MODIFIED = 'M'
    TYPE_CHANGED = 'T'
    DELETED = 'D'
    RENAMED = 'R'
    ADDED = 'A'


@dataclass(frozen=True)
class Change:
    status: Status
    new_path: str


@dataclass(frozen=True)
class Followed:
    citation: Citation                  # as written now
    outcome: Follow
    pairing: object = None              # a Pairing, for a citation carried from the base
    base: object = None                 # the citation it was at the base
    path: object = None                 # its file at the base
    spans: tuple = ()                   # the carried spans: where they are, or were where they have no place
    placement: Placement = Placement.PLACED
    fixed: bool = False
    moved_to: object = None             # FILE_MOVED: the file's new path
    checked: object = None              # EDITED and EDITED_LINE: the check of the citation as written


def severity(r):
    if r.checked is not None and CHECK_FAILS[r.checked.outcome]:
        return Severity.ERROR
    s = FOLLOW_SEVERITY[r.outcome]
    if r.pairing == Pairing.EDITED_LINE and s == Severity.ERROR:
        return Severity.WARNING
    return s


def name_status(raw):
    """`git diff --name-status -z` output: each changed path at the base, with how it changed."""
    parts = paths_of(raw)
    changes, i = {}, 0
    while i < len(parts):
        letter = parts[i][0]
        try:
            status = Status(letter)
        except ValueError:
            raise UnexpectedStatus(parts[i], parts[i + 1]) from None
        if status == Status.RENAMED:
            changes[parts[i + 1]] = Change(status, parts[i + 2])
            i += 3
        else:
            changes[parts[i + 1]] = Change(status, parts[i + 1])
            i += 2
    return changes


def changes_since(root, base):
    return name_status(git(root, 'diff', '--name-status', '-z', '-M', '--no-ext-diff', base))


def file_hunks(root, base, old, new):
    return hunks_of(git(root, 'diff', '-U0', '-M', '--no-color', '--no-ext-diff', base, '--', old, new))


def old_line_of(hunks, line):
    """The base line of a line no hunk touched."""
    delta = 0
    for h in hunks:
        if (h.new_start + h.new_count - 1 if h.new_count else h.new_start) >= line:
            break
        delta += h.new_count - h.old_count
    return line - delta


def unnumbered(line):
    """A document line with its citations' numbers taken out."""
    return TOKEN.sub(lambda m: f'`{m.group(1) or ""}:#`', line.decode('utf-8', 'replace').rstrip('\r'))


def same_lines(doc_hunks):
    """
    Each line the diff wrote that is a line it removed, moved or with only its citations' numbers changed, each of the
    two the only line of the diff that reads so: new line -> old line.
    """
    removed, added = {}, {}
    for h in doc_hunks:
        for k, text in enumerate(h.old_lines):
            removed.setdefault(unnumbered(text), []).append(h.old_start + k)
        for k, text in enumerate(h.new_lines):
            added.setdefault(unnumbered(text), []).append(h.new_start + k)
    return {news[0]: removed[text][0] for text, news in added.items()
            if len(news) == 1 and len(removed.get(text, ())) == 1}


def pair(base_citations, now_citations, doc_hunks):
    """Each citation now that the diff carried from the base: citation -> (Pairing, the base citation)."""
    base_by_line, now_by_line = {}, {}
    for c in base_citations:
        if c.effective is not None:
            base_by_line.setdefault(c.line, []).append(c)
    for c in now_citations:
        if c.effective is not None:
            now_by_line.setdefault(c.line, []).append(c)
    touched_new, touched_old = set(), set()
    for h in doc_hunks:
        touched_new.update(range(h.new_start, h.new_start + h.new_count))
        touched_old.update(range(h.old_start, h.old_start + h.old_count))
    pairs, renumbered = {}, set()

    def zipped(old, new, pairing):
        for a, b in zip(base_by_line.get(old, []), now_by_line.get(new, [])):
            if a.key == b.key:
                pairs[b] = (pairing, a)
            else:
                renumbered.update((id(a), id(b)))

    # lines the diff did not touch, and lines it moved or renumbered: the same citations, in the same order, unless a
    # path they continue changed. A citation whose numbers the diff changed is the diff's.
    for line in now_by_line:
        if line not in touched_new:
            zipped(old_line_of(doc_hunks, line), line, Pairing.UNTOUCHED)
    for new, old in same_lines(doc_hunks).items():
        zipped(old, new, Pairing.SAME_LINE)
    # lines it edited: a citation is the base's only when it and one base citation alone, of those left, mean the same
    taken = {id(a) for _, a in pairs.values()} | renumbered
    pool, fresh = {}, {}
    for line in touched_old:
        for a in base_by_line.get(line, []):
            if id(a) not in taken:
                pool.setdefault(a.key, []).append(a)
    for line in touched_new:
        for b in now_by_line.get(line, []):
            if b not in pairs and id(b) not in renumbered:
                fresh.setdefault(b.key, []).append(b)
    for key, now in fresh.items():
        if len(now) == 1 and len(pool.get(key, ())) == 1:
            pairs[now[0]] = (Pairing.EDITED_LINE, pool[key][0])
    return pairs


def follow(root, base, fix=False):
    try:
        git(root, 'rev-parse', '--verify', '--quiet', f'{base}^{{commit}}')
    except GitFailed as failure:
        raise UnknownRevision(base, failure) from failure
    now_tree, base_tree = WorkTree(root), RevTree(root, base)
    changes = changes_since(root, base)
    renamed_to = {c.new_path: old for old, c in changes.items() if c.status == Status.RENAMED}
    hunks = {}
    results = []
    for doc in documents(now_tree):
        text = now_tree.read(doc)
        now = parse(doc, text)
        if not now:
            continue
        base_doc = renamed_to.get(doc, doc)
        added = base_doc in changes and changes[base_doc].status == Status.ADDED
        if base_doc in base_tree.files and not added:
            was = parse(base_doc, base_tree.read(base_doc))
            pairs = pair(was, now, file_hunks(root, base, base_doc, doc) if base_doc in changes else [])
        else:
            pairs = {}
        doc_results = []
        for c in now:
            if c.effective is None:
                doc_results.append(Followed(c, Follow.ORPHAN))
            elif c in pairs:
                pairing, a = pairs[c]
                doc_results.append(follow_one(root, base, base_tree, now_tree, changes, hunks, c, a, pairing))
            else:
                doc_results.append(Followed(c, Follow.EDITED, checked=check_citation(now_tree, c)))
        if fix:
            doc_results = rewrite(root, doc, text, doc_results)
        results.extend(doc_results)
    return results


def follow_one(root, base, base_tree, now_tree, changes, hunks, citation, was, pairing):
    checked = check_citation(now_tree, citation) if pairing == Pairing.EDITED_LINE else None
    if external(citation) is not None:
        return Followed(citation, Follow.EXTERNAL, pairing, was, checked=checked)
    at_base = resolve(base_tree, was.doc, was.effective)
    if isinstance(at_base, NotResolved):
        return Followed(citation, Follow.UNRESOLVED_AT_BASE, pairing, was, checked=checked)
    path = at_base.path
    change = changes.get(path)
    if change is None:
        return Followed(citation, Follow.UNCHANGED, pairing, was, path, checked=checked)
    if change.status == Status.DELETED:
        return Followed(citation, Follow.FILE_DELETED, pairing, was, path, checked=checked)
    now = resolve(now_tree, citation.doc, citation.effective)
    if isinstance(now, NotResolved) or now.path != change.new_path:
        return Followed(citation, Follow.FILE_MOVED, pairing, was, path, moved_to=change.new_path, checked=checked)
    if path not in hunks:
        hunks[path] = file_hunks(root, base, path, change.new_path)
    moves = [carry(hunks[path], s) for s in was.spans]
    worst = max((m for m, _ in moves), key=MOVE_ORDER.index)
    in_place = all(new == old for (_, new), old in zip(moves, was.spans))
    outcome = {Move.KEPT: Follow.UNCHANGED, Move.SHIFTED: Follow.SHIFTED,
               Move.MODIFIED: Follow.MODIFIED if in_place else Follow.MOVED_AND_MODIFIED,
               Move.DELETED: Follow.DELETED}[worst]
    carried = tuple(new if new is not None else old for (_, new), old in zip(moves, was.spans))
    placement = Placement.PLACED if all(new is not None for _, new in moves) else Placement.UNPLACED
    return Followed(citation, outcome, pairing, was, path, carried, placement, checked=checked)


FIXABLE = (Pairing.UNTOUCHED, Pairing.SAME_LINE)


def rewrite(root, doc, text, results):
    """Rewrites the numbers of every SHIFTED citation on a line the diff did not edit, keeping the line endings."""
    lines = text.split('\n')
    fixed = []
    for r in sorted(results, key=lambda r: (r.citation.line, -r.citation.start)):
        if r.outcome != Follow.SHIFTED or r.pairing not in FIXABLE:
            fixed.append(r)
            continue
        c = r.citation
        line = lines[c.line - 1]
        lines[c.line - 1] = line[:c.start] + f'{c.path or ""}:{render_spans(r.spans)}' + line[c.end:]
        fixed.append(Followed(c, r.outcome, r.pairing, r.base, r.path, r.spans, r.placement, True))
    if any(r.fixed for r in fixed):
        with open(os.path.join(root, doc), 'w', encoding='utf-8', newline='') as f:
            f.write('\n'.join(lines))
    fixed.sort(key=lambda r: (r.citation.line, r.citation.start))
    return fixed


def render_follow(r):
    if r.checked is not None and CHECK_FAILS[r.checked.outcome]:
        return render_check(r.checked)
    c = r.citation
    spans = render_spans(r.spans)
    rendered = {
        Follow.EDITED: lambda: f'{c.where()}: edited',
        Follow.EXTERNAL: lambda: f'{c.where()}: outside the repository',
        Follow.ORPHAN: lambda: f'{c.where()}: no path before it in its table cell or paragraph',
        Follow.UNRESOLVED_AT_BASE: lambda: f'{c.where()}: named no file at the base',
        Follow.UNCHANGED: lambda: f'{c.where()}: unchanged',
        Follow.SHIFTED: lambda: f'{c.where()}: {r.path} moved it to {spans}' + (' (fixed)' if r.fixed else ''),
        Follow.MODIFIED: lambda: f'{c.where()}: {r.path} changed a cited line; confirm it',
        Follow.MOVED_AND_MODIFIED: lambda: {
            Placement.PLACED: lambda: f'{c.where()}: {r.path} moved it to {spans} and changed a cited line; '
                                      'confirm it there',
            Placement.UNPLACED: lambda: f'{c.where()}: {r.path} changed a cited line and moved or rewrote the lines '
                                        'around it; place it by hand',
        }[r.placement](),
        Follow.DELETED: lambda: f'{c.where()}: {r.path} deleted or replaced a cited line',
        Follow.FILE_DELETED: lambda: f'{c.where()}: {r.path} was deleted',
        Follow.FILE_MOVED: lambda: f'{c.where()}: {r.path} moved to {r.moved_to}',
    }
    assert set(rendered) == set(Follow)
    text = rendered[r.outcome]()
    if r.pairing == Pairing.EDITED_LINE and FOLLOW_SEVERITY[r.outcome] != Severity.SILENT:
        text += ' (on a line this diff edited: not rewritten)'
    return text


# ---------------------------------------------------------------------------------------------------------------------
# Entry

def repository_root(cwd):
    return git(cwd, 'rev-parse', '--show-toplevel').decode().strip()


def run_check(root):
    results = check(WorkTree(root))
    failures = [r for r in results if CHECK_FAILS[r.outcome]]
    for r in failures:
        print(render_check(r))
    cited = [r for r in results if r.outcome != Check.UNUSED_EXTERNAL]
    external_count = sum(r.outcome == Check.EXTERNAL for r in results)
    print(f'{len(cited)} citations in {len({r.citation.doc for r in cited})} documents, {external_count} outside the '
          f'repository, {len(failures)} failing')
    return 1 if failures else 0


WORKFLOW_COMMAND = {Severity.WARNING: 'warning', Severity.ERROR: 'error'}


def follow_report(results, base, in_actions):
    """The lines a follow run prints, and whether it fails."""
    lines = [render_follow(r) for r in results if r.fixed]
    failing = [r for r in results if severity(r) == Severity.ERROR and not r.fixed]
    reported = failing + [r for r in results if severity(r) == Severity.WARNING]
    for r in reported:
        word = WORKFLOW_COMMAND[severity(r)]
        prefix = f'::{word} file={r.citation.doc},line={r.citation.line}::' if in_actions else f'{word}: '
        lines.append(prefix + render_follow(r))
    tally = {}
    for r in results:
        tally[r.outcome] = tally.get(r.outcome, 0) + 1
    lines.append(', '.join(f'{tally[o]} {o.name.lower().replace("_", " ")}' for o in Follow if o in tally)
                 or 'no citations')
    if any(r.outcome == Follow.SHIFTED and r.pairing in FIXABLE for r in failing):
        lines.append(f'shifted citations are rewritten by: tools/docs/citations.py follow {base} --fix')
    return lines, bool(failing)


def run_follow(root, base, fix):
    lines, failed = follow_report(follow(root, base, fix), base, os.environ.get('GITHUB_ACTIONS') == 'true')
    print('\n'.join(lines))
    return 1 if failed else 0


def main(args, cwd='.'):
    if args == ['check']:
        return run_check(repository_root(cwd))
    if len(args) in (2, 3) and args[0] == 'follow' and args[2:] in ([], ['--fix']):
        return run_follow(repository_root(cwd), args[1], args[2:] == ['--fix'])
    raise Usage(tuple(args))


# ---------------------------------------------------------------------------------------------------------------------
# selftest

def carry_property(seed, scripts):
    """
    Random edit scripts over a file of distinct lines, each cited line carried through git's diff of them. A line
    that survived unchanged is KEPT or SHIFTED to exactly where it is; an edited one is never silent, is a warning only
    where it is still in place, and is placed only where it is; a removed or replaced one is an error with no place.
    """
    import random
    import tempfile
    rng = random.Random(seed)
    words = ['alpha', 'bravo', 'charlie', 'delta', 'echo', 'foxtrot', 'golf', 'hotel', 'india', 'juliet', 'kilo',
             'lima', 'mike', 'november', 'oscar', 'papa', 'quebec', 'romeo', 'sierra', 'tango']
    tally = {}
    with tempfile.TemporaryDirectory() as d:
        for script in range(scripts):
            size = 30
            lines = [(i, False, f'value_{i} = combine({rng.choice(words)}, {rng.choice(words)});')
                     for i in range(1, size + 1)]
            original = {i: text for i, _, text in lines}
            fresh = iter(range(size + 1, 10 ** 6))

            def unrelated():
                return ''.join(rng.choice('qwxzjkvbpy') for _ in range(rng.randint(12, 30)))

            for _ in range(rng.randint(1, 6)):
                op, at = rng.choice(('insert', 'delete', 'edit', 'replace')), rng.randrange(len(lines) or 1)
                if op == 'insert' or not lines:
                    lines.insert(at, (next(fresh), False, unrelated()))
                elif op == 'delete':
                    del lines[at]
                elif op == 'edit':
                    i, _, text = lines[at]
                    head, _, _ = text.rpartition(', ')
                    lines[at] = (i, True, f'{head}, {rng.choice([w for w in words if w not in text])}_{i});')
                else:
                    lines[at] = (next(fresh), False, unrelated())
            with open(os.path.join(d, 'a'), 'w') as f:
                f.write(''.join(original[i] + '\n' for i in range(1, size + 1)))
            with open(os.path.join(d, 'b'), 'w') as f:
                f.write(''.join(text + '\n' for _, _, text in lines))
            hunks = hunks_of(git(d, 'diff', '--no-index', '-U0', '--no-color', 'a', 'b', ok=(0, 1)))
            where = {i: (p, edited) for p, (i, edited, _) in enumerate(lines, 1)}
            for i in range(1, size + 1):
                move, span = carry(hunks, Span(i, i))
                case = (script, i, move, span, where.get(i))
                if i not in where:
                    truth = 'removed'
                    assert move in (Move.DELETED, Move.MODIFIED) and span is None, case
                else:
                    p, edited = where[i]
                    if not edited:
                        truth = 'kept' if p == i else 'moved'
                        assert (move, span) == (Move.KEPT if p == i else Move.SHIFTED, Span(p, p)), case
                    else:
                        truth = 'edited in place' if p == i else 'edited and moved'
                        assert move in (Move.MODIFIED, Move.DELETED), case
                        assert span is None or span == Span(p, p), case
                tally[(truth, move, span is not None)] = tally.get((truth, move, span is not None), 0) + 1
    return tally


def selftest():
    import contextlib
    import io
    import tempfile
    # parsing: cells, prose continuations, list items, fences, indented code, headings, shorthand and ranges
    text = '\n'.join([
        '| row | `rs/a/src/x.rs:3`, `:5` | `:7` | `ts/b/src/y.ts:2-4` and `:9` |',
        'Prose `lang/scala/core/m/Z.scala:1` and',
        'on the next line `:2`.',
        '- item `:4`',
        '```',
        '`rs/a/src/x.rs:99`',
        '```',
        '`fp2.rs:238-251, 703` `I[0:32] < n` `xyz.kd5ujc:dilf4s-java:0.1.0` `127.0.0.1:80` `a\\|b.rs:1`',
        '````md',
        '```',
        '`rs/a/src/in-four.rs:1`',
        '````',
        '',
        '    `rs/a/src/indented.rs:1`',
        '',
        'A paragraph `rs/a/src/p.rs:1` that wraps onto a line beginning',
        '#123, which is no heading: `:2`.',
        '- a list',
        '',
        '    `rs/a/src/list.rs:1`, inside the item',
    ])
    got = [(c.line, c.text, c.inherited) for c in parse('d.md', text)]
    assert got == [(1, 'rs/a/src/x.rs:3', None), (1, ':5', 'rs/a/src/x.rs'), (1, ':7', None),
                   (1, 'ts/b/src/y.ts:2-4', None), (1, ':9', 'ts/b/src/y.ts'),
                   (2, 'lang/scala/core/m/Z.scala:1', None), (3, ':2', 'lang/scala/core/m/Z.scala'), (4, ':4', None),
                   (8, 'fp2.rs:238-251, 703', None), (16, 'rs/a/src/p.rs:1', None), (17, ':2', 'rs/a/src/p.rs'),
                   (20, 'rs/a/src/list.rs:1', None)], got
    assert parse('d.md', text)[8].spans == (Span(238, 251), Span(703, 703))
    assert [(c.start, c.end) for c in parse('d.md', 'x `a.rs:12` `:3`')] == [(3, 10), (13, 15)]
    assert [c.text for c in parse('d.md', '# `a.rs:1`\n## h `:2`\n`b.rs:3`\r\n`:4`\r\n')] == ['b.rs:3', ':4']
    assert expand('rs/core/src/cbor.rs') == 'lang/rust/core/src/cbor.rs'
    assert expand('ts/core/src/bytes.ts') == 'lang/ts/packages/core/src/bytes.ts'
    assert expand('crypto/m/keys/Bip39.scala') == 'lang/scala/crypto/src/main/scala/xyz/kd5ujc/crypto/keys/Bip39.scala'
    assert expand('lang/scala/jlvm/t/A.scala') == 'lang/scala/jlvm/src/test/scala/xyz/kd5ujc/jlvm/A.scala'
    assert expand('lang/go/core/codec.go') is None

    # what a cited line is
    K = LineKind
    assert line_kinds('a.rs', ['/// doc', '#[test]', 'fn f() {', '    /* a', '       b */', '}', '', '#![allow(x)]',
                               '    *x = 1;', '//! inner']) == [
        K.COMMENT, K.ATTRIBUTE, K.CODE, K.COMMENT, K.COMMENT, K.PUNCTUATION, K.BLANK, K.ATTRIBUTE, K.CODE, K.COMMENT]
    assert line_kinds('A.scala', ['/**', ' * doc', ' */', '@tailrec', '@deprecated("x", "1")', 'def f = 1',
                                  '@main def run() = ()', '  )']) == [
        K.COMMENT, K.COMMENT, K.COMMENT, K.ATTRIBUTE, K.ATTRIBUTE, K.CODE, K.CODE, K.PUNCTUATION]
    assert line_kinds('a.py', ['# c', '@pytest.mark.parametrize("x", [1])', 'def f():', ']']) == [
        K.COMMENT, K.ATTRIBUTE, K.CODE, K.PUNCTUATION]
    assert line_kinds('a.cddl', ['; c', 'x = uint']) == [K.COMMENT, K.CODE]
    assert line_kinds('a.md', ['# Heading', '', '<!-- c -->', '| --- |', 'text']) == [
        K.CODE, K.BLANK, K.COMMENT, K.CODE, K.CODE]
    assert line_kinds('a.json', ['{', '"a": 1', '}']) == [K.PUNCTUATION, K.CODE, K.PUNCTUATION]
    assert line_kinds('a.go', ['// c', 'func f() {', '}']) == [K.COMMENT, K.CODE, K.PUNCTUATION]

    # hunks and carrying
    diff = (b'@@ -2,0 +3,2 @@\n+n1\n+n2\n@@ -5 +7 @@\n-old\n+new\n@@ -8,2 +9,0 @@\n-d1\n-d2\n'
            b'@@ -12 +12,2 @@\n-fn a()\n+x\n+fn a()\n')
    hs = hunks_of(diff)
    assert hs[0] == Hunk(2, 0, 3, 2, (), (b'n1', b'n2')), hs
    assert [(h.old_start, h.old_count, h.new_start, h.new_count) for h in hs] == [(2, 0, 3, 2), (5, 1, 7, 1),
                                                                                  (8, 2, 9, 0), (12, 1, 12, 2)]
    cases = [(Span(1, 1), (Move.KEPT, Span(1, 1))), (Span(2, 2), (Move.KEPT, Span(2, 2))),
             (Span(3, 3), (Move.SHIFTED, Span(5, 5))), (Span(5, 5), (Move.DELETED, None)),
             (Span(6, 6), (Move.SHIFTED, Span(8, 8))), (Span(8, 8), (Move.DELETED, None)),
             (Span(10, 11), (Move.KEPT, Span(10, 11))), (Span(12, 12), (Move.SHIFTED, Span(13, 13))),
             (Span(2, 3), (Move.MODIFIED, None)), (Span(3, 4), (Move.SHIFTED, Span(5, 6))),
             (Span(13, 13), (Move.SHIFTED, Span(14, 14))), (Span(4, 5), (Move.DELETED, None)),
             (Span(5, 8), (Move.DELETED, None)), (Span(11, 12), (Move.MODIFIED, None))]
    for span, expected in cases:
        assert carry(hs, span) == expected, (span, carry(hs, span), expected)
    # one line for one: edited in place, edited where the lines before it moved it, or replaced
    assert carry(hunks_of(b'@@ -4 +4 @@\n-let a = 1;\n+let a = 2;\n'), Span(4, 4)) == (Move.MODIFIED, Span(4, 4))
    assert carry(hunks_of(b'@@ -1,0 +1 @@\n+top\n@@ -4 +5 @@\n-let a = 1;\n+let a = 2;\n'), Span(4, 4)) == (
        Move.MODIFIED, Span(5, 5))
    assert carry(hunks_of(b'@@ -4 +4 @@\n-let a = 1;\n+zzqx\n'), Span(4, 4)) == (Move.DELETED, None)
    assert carry(hunks_of(b'@@ -4 +4 @@\n-let a = 1;\n+let a = 2;\n'), Span(3, 5)) == (Move.MODIFIED, Span(3, 5))
    # several lines for as many: never placed, never in place, wherever the cited line went
    rewrite5 = hunks_of(b'@@ -10,5 +10,5 @@\n-a1\n-a2\n-fn cited(x)\n-a4\n-a5\n'
                        b'+b1\n+b2\n+b3\n+fn cited(y)\n+b5\n')
    assert carry(rewrite5, Span(12, 12)) == (Move.MODIFIED, None), carry(rewrite5, Span(12, 12))
    same5 = hunks_of(b'@@ -10,5 +10,5 @@\n-a1\n-a2\n-fn cited(x)\n-a4\n-a5\n+b1\n+b2\n+b3\n+fn cited(x)\n+b5\n')
    assert carry(same5, Span(12, 12)) == (Move.SHIFTED, Span(13, 13))
    assert carry(same5, Span(11, 12)) == (Move.MODIFIED, None)
    tally = carry_property(seed=266, scripts=150)
    assert sum(tally.values()) == 150 * 30, tally
    for truth in ('kept', 'moved', 'removed', 'edited in place', 'edited and moved'):
        assert any(t == truth for t, _, _ in tally), (truth, tally)

    with tempfile.TemporaryDirectory() as root:
        def write(path, content, newline=None):
            os.makedirs(os.path.dirname(os.path.join(root, path)) or root, exist_ok=True)
            with open(os.path.join(root, path), 'w', encoding='utf-8', newline=newline) as f:
                f.write(content)

        def commit(message):
            git(root, 'add', '-A')
            git(root, '-c', 'user.name=t', '-c', 'user.email=t@t', 'commit', '-q', '-m', message)

        def quietly(f, *args, **kwargs):
            out = io.StringIO()
            with contextlib.redirect_stdout(out):
                return f(*args, **kwargs), out.getvalue()

        git(root, 'init', '-q', '-b', 'main')
        numbered = ''.join(f'line {i}\n' for i in range(1, 21))
        write('lang/rust/core/src/a.rs', numbered)
        write('lang/rust/core/src/gone.rs', ''.join(f'gone {i}\n' for i in range(1, 21)))
        write('lang/rust/core/src/old.rs', numbered)
        write('lang/rust/core/src/kept.rs', ''.join(f'kept {i}\n' for i in range(1, 21)))
        write('lang/scala/core/src/main/scala/xyz/kd5ujc/core/B.scala', numbered)
        write('lang/java/src/C.java', numbered)
        write('lang/go/core/d.go', numbered)
        write('lang/rust/zk/README.md', 'See `core/src/a.rs:3` and `edwards.rs:252-352`.\n')
        write('docs/p.md', '\n'.join([
            '| row | `rs/core/src/a.rs:5`, `:6` | `lang/scala/core/m/B.scala:7` | `C.java:2` |',
            '| two | `rs/core/src/a.rs:10` | `rs/core/src/gone.rs:3` | `rs/core/src/old.rs:4` |',
            'Prose `rs/core/src/a.rs:12-14` and',
            'then `:18`, edited `rs/core/src/a.rs:19`.',
            '| three | `lang/go/core/d.go:4` | `rs/core/src/a.rs:1, 3` | `kept.rs:2` |',
            '| four | `rs/core/src/later.rs:2` |',
            '| five | `:3` |',
            '| six | `rs/core/src/a.rs:16` |',
            '',
        ]))
        write('docs/crlf.md', 'Windows `rs/core/src/a.rs:8` and `:9`.\r\nNext `rs/core/src/a.rs:1`.\r\n')
        write('docs/renamed.md', 'Renamed `rs/core/src/a.rs:11`.\n')
        commit('base')
        base = git(root, 'rev-parse', 'HEAD').decode().strip()
        tree = WorkTree(root)
        checked = [(r.outcome, getattr(r, 'citation', None) and r.citation.text) for r in check(tree)]
        assert checked == [
            (Check.IN_RANGE, 'rs/core/src/a.rs:8'), (Check.IN_RANGE, ':9'), (Check.IN_RANGE, 'rs/core/src/a.rs:1'),
            (Check.IN_RANGE, 'rs/core/src/a.rs:5'), (Check.IN_RANGE, ':6'),
            (Check.IN_RANGE, 'lang/scala/core/m/B.scala:7'),
            (Check.IN_RANGE, 'C.java:2'), (Check.IN_RANGE, 'rs/core/src/a.rs:10'),
            (Check.IN_RANGE, 'rs/core/src/gone.rs:3'), (Check.IN_RANGE, 'rs/core/src/old.rs:4'),
            (Check.IN_RANGE, 'rs/core/src/a.rs:12-14'), (Check.IN_RANGE, ':18'),
            (Check.IN_RANGE, 'rs/core/src/a.rs:19'), (Check.IN_RANGE, 'lang/go/core/d.go:4'),
            (Check.IN_RANGE, 'rs/core/src/a.rs:1, 3'), (Check.IN_RANGE, 'kept.rs:2'),
            (Check.MISSING_FILE, 'rs/core/src/later.rs:2'), (Check.ORPHAN, ':3'),
            (Check.IN_RANGE, 'rs/core/src/a.rs:16'), (Check.IN_RANGE, 'rs/core/src/a.rs:11'),
            (Check.IN_RANGE, 'core/src/a.rs:3'), (Check.EXTERNAL, 'edwards.rs:252-352'),
        ] + [(Check.UNUSED_EXTERNAL, None)] * (len(EXTERNAL) - 1), checked
        assert [r.entry for r in check(tree) if r.outcome == Check.UNUSED_EXTERNAL] == list(EXTERNAL[1:])
        assert [r.path for r in check(tree) if r.outcome == Check.IN_RANGE][:3] == ['lang/rust/core/src/a.rs'] * 3

        def one(t, cited, doc='docs/p.md'):
            return check_citation(t, parse(doc, cited)[0])

        assert one(tree, '`rs/core/src/a.rs:21`') == PastEnd(parse('docs/p.md', '`rs/core/src/a.rs:21`')[0],
                                                             'lang/rust/core/src/a.rs', 20)
        assert one(tree, '`rs/core/src/a.rs:0`').outcome == Check.PAST_END
        assert one(tree, '`rs/core/src/a.rs:20`').outcome == Check.IN_RANGE
        assert one(tree, '`rs/core/src/a.rs:4-3`').span == Span(4, 3)
        assert one(tree, '`rs/core/src/nope.rs:1`').outcome == Check.MISSING_FILE
        assert one(tree, '| `:1` |').outcome == Check.ORPHAN
        write('lang/rust/core/src/notes.rs', '/// doc\n#[test]\nfn f() {\n}\n\n')
        write('lang/other/C.java', numbered)
        t2 = WorkTree(root)
        assert [(r.outcome, r.line, r.kind) for r in (one(t2, f'`rs/core/src/notes.rs:{n}`') for n in (1, 2, 4))] == [
            (Check.NOT_CODE, 1, K.COMMENT), (Check.NOT_CODE, 2, K.ATTRIBUTE), (Check.NOT_CODE, 4, K.PUNCTUATION)]
        assert one(t2, '`rs/core/src/notes.rs:3-4`').outcome == Check.IN_RANGE
        two_spans = parse('docs/p.md', '`rs/core/src/notes.rs:3, 5`')[0]
        assert one(t2, '`rs/core/src/notes.rs:3, 5`') == NotCode(two_spans, 'lang/rust/core/src/notes.rs', 5, K.BLANK)
        assert one(t2, '`C.java:1`') == AmbiguousName(parse('docs/p.md', '`C.java:1`')[0],
                                                      ('lang/java/src/C.java', 'lang/other/C.java'))
        os.remove(os.path.join(root, 'lang/other/C.java'))
        os.remove(os.path.join(root, 'lang/rust/core/src/notes.rs'))
        # an EXTERNAL entry cited twice
        write('lang/rust/zk/README.md', 'See `core/src/a.rs:3` and `edwards.rs:252-352`, `edwards.rs:252-352`.\n')
        repeated = [r for r in check(WorkTree(root)) if r.outcome == Check.REPEATED_EXTERNAL]
        assert [(r.citation.start, r.first.start) for r in repeated] == [(49, 27)], repeated
        write('lang/rust/zk/README.md', 'See `core/src/a.rs:3` and `edwards.rs:252-352`.\n')
        assert quietly(run_check, root)[0] == 1
        assert quietly(main, ['check'], cwd=root)[0] == 1

        # the diff: two lines added at the top of a.rs, line 6 edited, line 10 deleted, a line added inside 12-14;
        # gone.rs deleted, old.rs renamed, kept.rs moved whole to another directory, B.scala untouched, C.java's
        # line 2 moved by its own hunk, d.go's line 4 edited in place, later.rs added; renamed.md renamed, added.md
        # added; p.md's line 4 edited, and its row six deleted and written again citing a.rs:16, meaning the new 16
        a = numbered.split('\n')
        a = ['new 1', 'new 2'] + a[:5] + ['line 6 changed'] + a[6:9] + a[10:12] + ['inside'] + a[12:]
        write('lang/rust/core/src/a.rs', '\n'.join(a))
        os.remove(os.path.join(root, 'lang/rust/core/src/gone.rs'))
        os.rename(os.path.join(root, 'lang/rust/core/src/old.rs'), os.path.join(root, 'lang/rust/core/src/new.rs'))
        os.makedirs(os.path.join(root, 'lang/rust/other/src'))
        os.rename(os.path.join(root, 'lang/rust/core/src/kept.rs'), os.path.join(root, 'lang/rust/other/src/kept.rs'))
        write('lang/java/src/C.java', 'top\n' + numbered)
        write('lang/go/core/d.go', numbered.replace('line 4\n', 'line 4 changed\n'))
        write('lang/rust/core/src/later.rs', ''.join(f'later {i}\n' for i in range(1, 21)))
        os.rename(os.path.join(root, 'docs/renamed.md'), os.path.join(root, 'docs/moved.md'))
        write('docs/added.md', 'New `rs/core/src/a.rs:3` and `rs/core/src/nope.rs:1`.\n')
        write('docs/p.md', '\n'.join([
            '| row | `rs/core/src/a.rs:5`, `:6` | `lang/scala/core/m/B.scala:7` | `C.java:2` |',
            '| two | `rs/core/src/a.rs:10` | `rs/core/src/gone.rs:3` | `rs/core/src/old.rs:4` |',
            'Prose `rs/core/src/a.rs:12-14` and',
            'then `:18`, edited `rs/core/src/a.rs:20`.',
            '| three | `lang/go/core/d.go:4` | `rs/core/src/a.rs:1, 3` | `kept.rs:2` |',
            '| four | `rs/core/src/later.rs:2` |',
            '| five | `:3` |',
            '| new six | `rs/core/src/a.rs:16` |',
            '',
        ]))
        commit('head')
        assert changes_since(root, base)['lang/rust/core/src/kept.rs'] == Change(
            Status.RENAMED, 'lang/rust/other/src/kept.rs')
        got = [(r.citation.doc, r.citation.text, r.outcome, r.pairing, r.spans) for r in follow(root, base)]
        U, M, E = Pairing.UNTOUCHED, Pairing.SAME_LINE, Pairing.EDITED_LINE
        assert got == [
            ('docs/added.md', 'rs/core/src/a.rs:3', Follow.EDITED, None, ()),
            ('docs/added.md', 'rs/core/src/nope.rs:1', Follow.EDITED, None, ()),
            ('docs/crlf.md', 'rs/core/src/a.rs:8', Follow.SHIFTED, U, (Span(10, 10),)),
            ('docs/crlf.md', ':9', Follow.SHIFTED, U, (Span(11, 11),)),
            ('docs/crlf.md', 'rs/core/src/a.rs:1', Follow.SHIFTED, U, (Span(3, 3),)),
            ('docs/moved.md', 'rs/core/src/a.rs:11', Follow.SHIFTED, U, (Span(12, 12),)),
            ('docs/p.md', 'rs/core/src/a.rs:5', Follow.SHIFTED, U, (Span(7, 7),)),
            ('docs/p.md', ':6', Follow.MOVED_AND_MODIFIED, U, (Span(8, 8),)),
            ('docs/p.md', 'lang/scala/core/m/B.scala:7', Follow.UNCHANGED, U, ()),
            ('docs/p.md', 'C.java:2', Follow.SHIFTED, U, (Span(3, 3),)),
            ('docs/p.md', 'rs/core/src/a.rs:10', Follow.DELETED, U, (Span(10, 10),)),
            ('docs/p.md', 'rs/core/src/gone.rs:3', Follow.FILE_DELETED, U, ()),
            ('docs/p.md', 'rs/core/src/old.rs:4', Follow.FILE_MOVED, U, ()),
            ('docs/p.md', 'rs/core/src/a.rs:12-14', Follow.MOVED_AND_MODIFIED, U, (Span(12, 14),)),
            ('docs/p.md', ':18', Follow.SHIFTED, M, (Span(20, 20),)),
            ('docs/p.md', 'rs/core/src/a.rs:20', Follow.EDITED, None, ()),
            ('docs/p.md', 'lang/go/core/d.go:4', Follow.MODIFIED, U, (Span(4, 4),)),
            ('docs/p.md', 'rs/core/src/a.rs:1, 3', Follow.SHIFTED, U, (Span(3, 3), Span(5, 5))),
            ('docs/p.md', 'kept.rs:2', Follow.UNCHANGED, U, (Span(2, 2),)),
            ('docs/p.md', 'rs/core/src/later.rs:2', Follow.UNRESOLVED_AT_BASE, U, ()),
            ('docs/p.md', ':3', Follow.ORPHAN, None, ()),
            ('docs/p.md', 'rs/core/src/a.rs:16', Follow.SHIFTED, E, (Span(18, 18),)),
            ('lang/rust/zk/README.md', 'core/src/a.rs:3', Follow.SHIFTED, U, (Span(5, 5),)),
            ('lang/rust/zk/README.md', 'edwards.rs:252-352', Follow.EXTERNAL, U, ()),
        ], got
        lines, failed = follow_report(follow(root, base), base, in_actions=False)
        assert failed and lines == [
            'error: docs/added.md:1: `rs/core/src/nope.rs:1`: no such file',
            'error: docs/crlf.md:1: `rs/core/src/a.rs:8`: lang/rust/core/src/a.rs moved it to 10',
            'error: docs/crlf.md:1: `:9`: lang/rust/core/src/a.rs moved it to 11',
            'error: docs/crlf.md:2: `rs/core/src/a.rs:1`: lang/rust/core/src/a.rs moved it to 3',
            'error: docs/moved.md:1: `rs/core/src/a.rs:11`: lang/rust/core/src/a.rs moved it to 12',
            'error: docs/p.md:1: `rs/core/src/a.rs:5`: lang/rust/core/src/a.rs moved it to 7',
            'error: docs/p.md:1: `:6`: lang/rust/core/src/a.rs moved it to 8 and changed a cited line; '
            'confirm it there',
            'error: docs/p.md:1: `C.java:2`: lang/java/src/C.java moved it to 3',
            'error: docs/p.md:2: `rs/core/src/a.rs:10`: lang/rust/core/src/a.rs deleted or replaced a cited line',
            'error: docs/p.md:2: `rs/core/src/gone.rs:3`: lang/rust/core/src/gone.rs was deleted',
            'error: docs/p.md:2: `rs/core/src/old.rs:4`: lang/rust/core/src/old.rs moved to lang/rust/core/src/new.rs',
            'error: docs/p.md:3: `rs/core/src/a.rs:12-14`: lang/rust/core/src/a.rs changed a cited line and moved or '
            'rewrote the lines around it; place it by hand',
            'error: docs/p.md:4: `:18`: lang/rust/core/src/a.rs moved it to 20',
            'error: docs/p.md:5: `rs/core/src/a.rs:1, 3`: lang/rust/core/src/a.rs moved it to 3, 5',
            'error: docs/p.md:7: `:3`: no path before it in its table cell or paragraph',
            'error: lang/rust/zk/README.md:1: `core/src/a.rs:3`: lang/rust/core/src/a.rs moved it to 5',
            'warning: docs/p.md:5: `lang/go/core/d.go:4`: lang/go/core/d.go changed a cited line; confirm it',
            'warning: docs/p.md:8: `rs/core/src/a.rs:16`: lang/rust/core/src/a.rs moved it to 18 (on a line this '
            'diff edited: not rewritten)',
            '3 edited, 1 external, 1 orphan, 1 unresolved at base, 2 unchanged, 10 shifted, 1 modified, '
            '2 moved and modified, 1 deleted, 1 file deleted, 1 file moved',
            f'shifted citations are rewritten by: tools/docs/citations.py follow {base} --fix',
        ], lines
        lines, _ = follow_report(follow(root, base), base, in_actions=True)
        assert lines[1] == ('::error file=docs/crlf.md,line=1::docs/crlf.md:1: `rs/core/src/a.rs:8`: '
                            'lang/rust/core/src/a.rs moved it to 10'), lines[1]
        assert quietly(main, ['follow', base], cwd=root)[0] == 1
        fixed = follow(root, base, fix=True)
        assert [r.citation.text for r in fixed if r.fixed] == [
            'rs/core/src/a.rs:8', ':9', 'rs/core/src/a.rs:1', 'rs/core/src/a.rs:11', 'rs/core/src/a.rs:5', 'C.java:2',
            ':18', 'rs/core/src/a.rs:1, 3', 'core/src/a.rs:3'], fixed
        assert WorkTree(root).bytes('docs/crlf.md') == (
            b'Windows `rs/core/src/a.rs:10` and `:11`.\r\nNext `rs/core/src/a.rs:3`.\r\n')
        assert WorkTree(root).read('docs/p.md') == '\n'.join([
            '| row | `rs/core/src/a.rs:7`, `:6` | `lang/scala/core/m/B.scala:7` | `C.java:3` |',
            '| two | `rs/core/src/a.rs:10` | `rs/core/src/gone.rs:3` | `rs/core/src/old.rs:4` |',
            'Prose `rs/core/src/a.rs:12-14` and',
            'then `:20`, edited `rs/core/src/a.rs:20`.',
            '| three | `lang/go/core/d.go:4` | `rs/core/src/a.rs:3, 5` | `kept.rs:2` |',
            '| four | `rs/core/src/later.rs:2` |',
            '| five | `:3` |',
            '| new six | `rs/core/src/a.rs:16` |',
            '',
        ])
        assert WorkTree(root).read('lang/rust/zk/README.md') == 'See `core/src/a.rs:5` and `edwards.rs:252-352`.\n'
        # once fixed, the rewritten citations are edits: a second run reports only what needs a person
        again = [(r.citation.text, r.outcome, severity(r)) for r in follow(root, base)
                 if severity(r) != Severity.SILENT]
        assert again == [('rs/core/src/nope.rs:1', Follow.EDITED, Severity.ERROR),
                         (':6', Follow.MOVED_AND_MODIFIED, Severity.ERROR),
                         ('rs/core/src/a.rs:10', Follow.DELETED, Severity.ERROR),
                         ('rs/core/src/gone.rs:3', Follow.FILE_DELETED, Severity.ERROR),
                         ('rs/core/src/old.rs:4', Follow.FILE_MOVED, Severity.ERROR),
                         ('rs/core/src/a.rs:12-14', Follow.MOVED_AND_MODIFIED, Severity.ERROR),
                         ('lang/go/core/d.go:4', Follow.MODIFIED, Severity.WARNING),
                         (':3', Follow.ORPHAN, Severity.ERROR),
                         ('rs/core/src/a.rs:16', Follow.SHIFTED, Severity.WARNING)], again
        # a row moved whole elsewhere in the document is carried and fixed; one edited while it moved is reported
        write('docs/p.md', '\n'.join([
            '# Moved', '',
            '| two | `rs/core/src/a.rs:10` | `rs/core/src/gone.rs:3` | `rs/core/src/old.rs:4` |', '',
            '| row | `rs/core/src/a.rs:5`, `:6` | `lang/scala/core/m/B.scala:7` | `C.java:2` |',
            '| three, edited | `lang/go/core/d.go:4` | `rs/core/src/a.rs:1, 3` | `kept.rs:2` |', '']))
        got = [(r.citation.text, r.outcome, r.pairing) for r in follow(root, base) if r.citation.doc == 'docs/p.md']
        assert got == [('rs/core/src/a.rs:10', Follow.DELETED, U), ('rs/core/src/gone.rs:3', Follow.FILE_DELETED, U),
                       ('rs/core/src/old.rs:4', Follow.FILE_MOVED, U), ('rs/core/src/a.rs:5', Follow.SHIFTED, M),
                       (':6', Follow.MOVED_AND_MODIFIED, M), ('lang/scala/core/m/B.scala:7', Follow.UNCHANGED, M),
                       ('C.java:2', Follow.SHIFTED, M), ('lang/go/core/d.go:4', Follow.MODIFIED, E),
                       ('rs/core/src/a.rs:1, 3', Follow.SHIFTED, E), ('kept.rs:2', Follow.UNCHANGED, E)], got
        # two base citations that mean the same, on lines the diff edited: neither is paired
        write('docs/p.md', '\n'.join(['| a | `C.java:5` |', '| b | `C.java:5` |', '']))
        commit('twice')
        write('lang/java/src/C.java', 'one\ntwo\n' + 'top\n' + numbered)
        write('docs/p.md', '\n'.join(['| a, edited | `C.java:5` |', '| b, edited | `C.java:5` |', '']))
        got = [(r.citation.text, r.outcome, r.pairing) for r in follow(root, 'HEAD') if r.citation.doc == 'docs/p.md']
        assert got == [('C.java:5', Follow.EDITED, None), ('C.java:5', Follow.EDITED, None)], got
        try:
            follow(root, 'no-such-revision')
        except UnknownRevision as failure:
            assert failure.revision == 'no-such-revision' and failure.cause.status == 1, failure
        else:
            raise AssertionError('expected an unknown revision')
        try:
            name_status(b'M\0a.rs\0U\0b.rs\0')
        except UnexpectedStatus as failure:
            assert (failure.letter, failure.path) == ('U', 'b.rs'), failure
        else:
            raise AssertionError('expected an unexpected status')
        assert name_status(b'R100\0a.rs\0b.rs\0A\0c.rs\0') == {'a.rs': Change(Status.RENAMED, 'b.rs'),
                                                              'c.rs': Change(Status.ADDED, 'c.rs')}
        try:
            paths_of(b'ok.rs\0bad-\xff.rs\0')
        except NonUtf8Path as failure:
            assert failure.raw == b'bad-\xff.rs' and isinstance(failure.cause, UnicodeDecodeError), failure
        else:
            raise AssertionError('expected a non-UTF-8 path')
        try:
            main(['nope'], cwd=root)
        except Usage as failure:
            assert failure.args == ('nope',), failure
        else:
            raise AssertionError('expected a usage refusal')
        # the script's exit codes: 0 clean, 1 failing, refusal and usage
        git(root, 'checkout', '-q', '--', '.')
        git(root, 'clean', '-qfd')
        for doc in ('docs/added.md', 'docs/crlf.md', 'docs/moved.md'):
            os.remove(os.path.join(root, doc))
        write('docs/p.md', '| ok | `C.java:3` |\n')
        write('lang/rust/zk/README.md', ''.join(f'`{e.text}`\n' for e in EXTERNAL))
        commit('clean')

        def script(*args):
            run = subprocess.run([sys.executable, os.path.abspath(__file__), *args], cwd=root, capture_output=True,
                                 text=True)
            return run.returncode, run.stdout, run.stderr

        assert script('check')[:2] == (0, '9 citations in 2 documents, 8 outside the repository, 0 failing\n'), \
            script('check')
        assert script('follow', 'HEAD')[0] == 0
        write('docs/p.md', '| broken | `C.java:99` |\n')
        assert script('check')[0] == 1
        assert script('follow', 'no-such-revision')[0] == 1 and 'refused: UnknownRevision' in script(
            'follow', 'no-such-revision')[2]
        assert script('nope')[0] == 1 and script('nope')[2].startswith('citations.py check')
    print('selftest ok')


if __name__ == '__main__':
    if sys.argv[1:] == ['--selftest']:
        selftest()
        sys.exit()
    try:
        sys.exit(main(sys.argv[1:]))
    except Usage:
        sys.exit(__doc__.rsplit('usage: ', 1)[1].strip())
    except ToolFailure as failure:
        sys.exit(f'refused: {failure!r}')
