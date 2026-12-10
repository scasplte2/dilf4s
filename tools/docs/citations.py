#!/usr/bin/env python3
"""Line citations in the repository's tracked Markdown: check them, and carry them through a diff.

A citation is a code span holding a path and lines, `path:N`, `path:N-M` or `path:N-M, K`. A bare `:N` continues the
path last cited in its scope: a table cell, or a prose paragraph or list item. Paths may use `parity.md`'s shorthand:
`rs/` is `lang/rust/`, `ts/` is `lang/ts/packages/`, and `[lang/scala/]<module>/m/` or `/t/` is the module's
`src/main/scala/xyz/kd5ujc/<module>/` or `src/test/...`. Otherwise a path is taken from the repository root, then
from the citing document's directory and each directory above it, and a bare file name is the one tracked file of
that name. A citation of code outside the repository is listed in EXTERNAL, exactly, and is never resolved.

  check            every cited file exists, every cited line is in it, and each cited span starts on code: not on a
                   blank line, a comment, an attribute or a line of punctuation alone.
  follow <base>    carries each citation through the diff from <base>, the commit the change merges onto
                   (`git merge-base HEAD origin/<target>`), to the working tree. One on a line the diff did not touch,
                   only moved, or changed only in other citations' numbers, is carried through its file's diff: a
                   cited line that only moved is reported as shifted, and --fix rewrites its number. A cited line the
                   diff deleted or replaced, one it rewrote with the lines around it, a range whose ends moved while
                   lines inside it changed, and a file it deleted or moved, are errors for a person to resolve; a
                   cited line edited in place, one line for one, and a range changed inside with its ends in place,
                   are warnings. A citation on a line the diff edited is carried when one base citation there alone
                   means the same, and is never rewritten: on a line like the one it was (difflib's ratio at least
                   0.5, citations aside) its errors stand; on a new line, unlike it, they are warnings. Every
                   citation is checked as `check` checks it, and editing a citation's numbers confirms it.
                   --merged: the diff is what a merge brought in, so its commits' confirmations are other changes'
                   (below): they apply where they hold and are not judged.
  pushed <before>  a push to a branch, followed --merged from <before>, the commit it replaced, and from each parent
                   of a merge commit; from the commit's parent when the push created the branch or the remote no
                   longer has <before>. A remote that does not answer fails the run.

A citation that is still right where follow reports an error is confirmed by a line in a commit message of the change,
naming the document, the citation as written and the file and lines it resolves to now. follow prints the line:

    Citation-Confirmed: docs/guides/porting.md `rs/core/src/cbor.rs:41` lang/rust/core/src/cbor.rs:41

follow reads the messages of the commits from <base> to HEAD, so a confirmation lasts only as long as its change, and
a squash merge, whose message holds the messages it squashed, keeps it. Each must confirm a citation the run reports
and is otherwise an error, as is a line that names no claim; `Citation-Withdrawn:` with the same claim takes one back,
as history is never rewritten.

A known limit of line diffs: git pairs lines by their text. A cited line that is not unique in its hunk (a lone `}`,
a repeated `return out;`) is carried only when the diff leaves it untouched, and the diff may leave an identical line
untouched in its place; and a short line edited a little may read as replaced, or a different short line as an edit of
it. Re-point such a citation, or confirm it.

usage: citations.py check | citations.py follow <base> [--merged] [--fix] | citations.py pushed <before> |
       citations.py --selftest
"""
import contextlib
import dataclasses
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
# Diffs

# Every diff is git's Myers diff with its indent heuristic, renames found at 50% with no limit, no context fused into a
# hunk, no external or text-converting driver and no line-ending conversion, whatever the user's or CI's configuration
# says: the outcomes, and the selftest's tallies, depend on it.
DIFF = ('-c', 'core.autocrlf=false', '-c', 'diff.renames=true', '-c', 'diff.noprefix=false',
        '-c', 'diff.mnemonicPrefix=false', 'diff', '--diff-algorithm=myers', '--indent-heuristic', '-M50%', '-l0',
        '--inter-hunk-context=0', '--no-ext-diff', '--no-textconv', '--no-color', '--no-relative')


def diff(root, *args, ok=(0,)):
    return git(root, *DIFF, *args, ok=ok)


@dataclass(frozen=True)
class Hunk:
    old_start: int
    old_count: int
    new_start: int
    new_count: int
    old_lines: tuple
    new_lines: tuple


def hunks_of(raw):
    """A `git diff -U0` of one file as its hunks, with their removed and added lines."""
    out = []
    marks = list(HUNK.finditer(raw))
    for i, m in enumerate(marks):
        body = raw[m.end():marks[i + 1].start() if i + 1 < len(marks) else len(raw)].split(b'\n')[1:]
        old = tuple(b[1:] for b in body if b.startswith(b'-'))
        new = tuple(b[1:] for b in body if b.startswith(b'+'))
        a, b, c, d = m.groups()
        out.append(Hunk(int(a), 1 if b is None else int(b), int(c), 1 if d is None else int(d), old, new))
    return out


class Move(enum.Enum):
    """Where a span went in its file's diff."""
    KEPT = enum.auto()
    SHIFTED = enum.auto()
    INTERIOR = enum.auto()   # a range whose first and last lines are there unchanged, with lines inside it changed
    MODIFIED = enum.auto()   # a cited line edited, or the span rewritten: placed only for a line edited one for one
    DELETED = enum.auto()    # a cited line removed, or replaced by a line unlike it


MOVE_ORDER = (Move.KEPT, Move.SHIFTED, Move.INTERIOR, Move.MODIFIED, Move.DELETED)
assert set(MOVE_ORDER) == set(Move)

# A line rewritten into another is the same line edited when difflib's ratio of the two is at least this; below it,
# the line was replaced.
SIMILAR = 0.5


def ratio(old, new):
    return difflib.SequenceMatcher(None, old, new, autojunk=False).ratio()


def similar(old, new):
    return ratio(old.decode('utf-8', 'replace'), new.decode('utf-8', 'replace')) >= SIMILAR


def substantive(line):
    return any(ch.isalnum() for ch in line.decode('utf-8', 'replace'))


def touching(hunks, span):
    """How many lines the hunks before a span add, net, and the hunks that remove a line of it or add one inside it."""
    delta, touched = 0, []
    for h in hunks:
        if h.old_count == 0:          # lines added after old line old_start
            if h.old_start < span.first:
                delta += h.new_count
            elif h.old_start < span.last:
                touched.append(h)
            continue
        if h.old_start + h.old_count - 1 < span.first:
            delta += h.new_count - h.old_count
        elif h.old_start <= span.last:
            touched.append(h)
    return delta, touched


def unchanged_at(hunks, line):
    """Where a line is after the diff if it is there unchanged: untouched, or written again, once, by its hunk."""
    delta, touched = touching(hunks, Span(line, line))
    if not touched:
        return line + delta
    h = touched[0]
    cited = h.old_lines[line - h.old_start]
    if substantive(cited) and h.old_lines.count(cited) == 1 and h.new_lines.count(cited) == 1:
        return h.new_start + h.new_lines.index(cited)
    return None


def carry(hunks, span):
    """
    A span's place after the diff: (Move, the new span or None). Lines that only moved are KEPT or SHIFTED, and so
    is a cited line its hunk removed and wrote again, unchanged, once. A range whose first and last lines are there
    unchanged, with lines inside it removed, added or edited, is INTERIOR, from one to the other. A cited line
    rewritten one line for one into a line like it is MODIFIED, where the lines before it put it; one removed, or
    rewritten into a line unlike it, is DELETED. Any other rewrite of a cited line is MODIFIED with no place.
    """
    delta, touched = touching(hunks, span)
    if not touched:
        return (Move.KEPT if delta == 0 else Move.SHIFTED), Span(span.first + delta, span.last + delta)
    first, last = unchanged_at(hunks, span.first), unchanged_at(hunks, span.last)
    if span.first == span.last and first is not None:
        return (Move.KEPT if first == span.first else Move.SHIFTED), Span(first, first)
    if span.first < span.last and first is not None and last is not None and first < last:
        return Move.INTERIOR, Span(first, last)
    if any(h.old_count and not h.new_count for h in touched):
        return Move.DELETED, None
    if all(h.old_count == h.new_count == 1 for h in touched):
        if all(similar(h.old_lines[0], h.new_lines[0]) for h in touched):
            return Move.MODIFIED, Span(span.first + delta, span.last + delta)
        return Move.DELETED, None
    return Move.MODIFIED, None


# ---------------------------------------------------------------------------------------------------------------------
# follow

class Follow(enum.Enum):
    EDITED = enum.auto()                     # the diff wrote this citation: checked as written
    EXTERNAL = enum.auto()
    ORPHAN = enum.auto()                     # a bare `:N` with no path in force: nothing to follow
    UNRESOLVED_AT_BASE = enum.auto()         # it named no file at the base: checked as written
    UNCHANGED = enum.auto()                  # its file, or its lines, did not move
    SHIFTED = enum.auto()                    # its lines moved, unchanged: --fix rewrites the numbers
    INSIDE_CHANGED = enum.auto()             # a range's ends in place, lines inside it changed: confirm it
    MOVED_AND_INSIDE_CHANGED = enum.auto()   # a range's ends moved, lines inside it changed: re-point it there
    MODIFIED = enum.auto()                   # a cited line edited in place: confirm it
    MOVED_AND_MODIFIED = enum.auto()         # a cited line changed and its span moved or was rewritten
    DELETED = enum.auto()                    # a cited line is gone
    FILE_DELETED = enum.auto()
    FILE_MOVED = enum.auto()                 # the diff moved its file, and its path no longer names the new one
    CONFIRMED = enum.auto()                  # reported otherwise, and confirmed by a commit trailer


class Severity(enum.Enum):
    SILENT = enum.auto()
    WARNING = enum.auto()   # reported; the run passes
    ERROR = enum.auto()     # reported; the run fails


FOLLOW_SEVERITY = {
    Follow.EDITED: Severity.SILENT, Follow.EXTERNAL: Severity.SILENT, Follow.ORPHAN: Severity.ERROR,
    Follow.UNRESOLVED_AT_BASE: Severity.SILENT, Follow.UNCHANGED: Severity.SILENT, Follow.SHIFTED: Severity.ERROR,
    Follow.INSIDE_CHANGED: Severity.WARNING, Follow.MOVED_AND_INSIDE_CHANGED: Severity.ERROR,
    Follow.MODIFIED: Severity.WARNING, Follow.MOVED_AND_MODIFIED: Severity.ERROR, Follow.DELETED: Severity.ERROR,
    Follow.FILE_DELETED: Severity.ERROR, Follow.FILE_MOVED: Severity.ERROR, Follow.CONFIRMED: Severity.SILENT,
}
assert set(FOLLOW_SEVERITY) == set(Follow)


class Pairing(enum.Enum):
    """How a citation now was matched with one at the base."""
    UNTOUCHED = enum.auto()   # on a line the diff did not touch
    SAME_LINE = enum.auto()   # on a line the diff moved, or changed only in its citations' numbers
    REWORDED = enum.auto()    # on a line the diff edited into one like it, the one base citation there meaning the same
    REPLACED = enum.auto()    # on a line unlike the one the diff replaced (a new row), likewise paired


FIXABLE = (Pairing.UNTOUCHED, Pairing.SAME_LINE)


class Scope(enum.Enum):
    """Whose changes a follow run's commits are, and so whose its confirmations are."""
    OWN = enum.auto()      # the change's own: each confirmation must confirm a citation the run reports
    MERGED = enum.auto()   # what a merge brought in: confirmations apply where they hold, and are not judged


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
class Carried:
    """The base citation a citation now was carried from, and how the two were paired."""
    base: Citation
    pairing: Pairing


class Placement(enum.Enum):
    PLACED = enum.auto()     # every span has a place after the diff
    UNPLACED = enum.auto()   # a span was rewritten: a person places it


@dataclass(frozen=True)
class Placed:
    kind: ClassVar[Placement] = Placement.PLACED
    spans: tuple


@dataclass(frozen=True)
class Unplaced:
    kind: ClassVar[Placement] = Placement.UNPLACED


# One type per outcome. Every result holds the citation as written now and its check; one carried from the base also
# holds that citation and how it was paired, and one whose file was followed holds the file at the base.

@dataclass(frozen=True)
class EditedCitation:
    outcome: ClassVar[Follow] = Follow.EDITED
    citation: Citation
    checked: object


@dataclass(frozen=True)
class OrphanCitation:
    outcome: ClassVar[Follow] = Follow.ORPHAN
    citation: Citation
    checked: object


@dataclass(frozen=True)
class FromBase:
    citation: Citation
    checked: object
    carried: Carried


@dataclass(frozen=True)
class ExternalCitation(FromBase):
    outcome: ClassVar[Follow] = Follow.EXTERNAL


@dataclass(frozen=True)
class UnresolvedAtBase(FromBase):
    outcome: ClassVar[Follow] = Follow.UNRESOLVED_AT_BASE


@dataclass(frozen=True)
class InFile(FromBase):
    path: str   # the cited file at the base


@dataclass(frozen=True)
class Unchanged(InFile):
    outcome: ClassVar[Follow] = Follow.UNCHANGED


@dataclass(frozen=True)
class Shifted(InFile):
    outcome: ClassVar[Follow] = Follow.SHIFTED
    spans: tuple
    fixed: bool = False


@dataclass(frozen=True)
class InsideChanged(InFile):
    outcome: ClassVar[Follow] = Follow.INSIDE_CHANGED


@dataclass(frozen=True)
class MovedAndInsideChanged(InFile):
    outcome: ClassVar[Follow] = Follow.MOVED_AND_INSIDE_CHANGED
    spans: tuple


@dataclass(frozen=True)
class Modified(InFile):
    outcome: ClassVar[Follow] = Follow.MODIFIED


@dataclass(frozen=True)
class MovedAndModified(InFile):
    outcome: ClassVar[Follow] = Follow.MOVED_AND_MODIFIED
    placement: object   # Placed or Unplaced


@dataclass(frozen=True)
class Deleted(InFile):
    outcome: ClassVar[Follow] = Follow.DELETED


@dataclass(frozen=True)
class FileDeleted(InFile):
    outcome: ClassVar[Follow] = Follow.FILE_DELETED


@dataclass(frozen=True)
class FileMoved(InFile):
    outcome: ClassVar[Follow] = Follow.FILE_MOVED
    moved_to: str


@dataclass(frozen=True)
class Confirmed:
    outcome: ClassVar[Follow] = Follow.CONFIRMED
    confirmed: FromBase   # the result a trailer confirmed
    claim: object         # the Claim
    commits: tuple        # the commits whose trailers confirm it

    @property
    def citation(self):
        return self.confirmed.citation

    @property
    def checked(self):
        return self.confirmed.checked


def outcome_severity(r):
    """A result's severity from what the diff did: an error on a new row, unlike the line it replaced, is a warning."""
    s = FOLLOW_SEVERITY[r.outcome]
    if s == Severity.ERROR and isinstance(r, FromBase) and r.carried.pairing == Pairing.REPLACED:
        return Severity.WARNING
    return s


def severity(r):
    return Severity.ERROR if CHECK_FAILS[r.checked.outcome] else outcome_severity(r)


def is_fixed(r):
    return isinstance(r, Shifted) and r.fixed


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
    return name_status(diff(root, '--name-status', '-z', base))


def file_hunks(root, base, old, new):
    return hunks_of(diff(root, '-U0', base, '--', old, new))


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


def rewording(base_line, now_line):
    """A document line the diff edited, beside the base line it is paired with, its citations aside."""
    a, b = (TOKEN.sub('', line.rstrip('\r')) for line in (base_line, now_line))
    return Pairing.REWORDED if ratio(a, b) >= SIMILAR else Pairing.REPLACED


def pair(base_citations, now_citations, doc_hunks, base_lines, now_lines):
    """Each citation now that the diff carried from the base: citation -> Carried."""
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
                pairs[b] = Carried(a, pairing)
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
    taken = {id(c.base) for c in pairs.values()} | renumbered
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
            a, b = pool[key][0], now[0]
            pairs[b] = Carried(a, rewording(base_lines[a.line - 1], now_lines[b.line - 1]))
    return pairs


# ---------------------------------------------------------------------------------------------------------------------
# Confirmations: commit trailers

class Assertion(enum.Enum):
    CONFIRMED = 'Citation-Confirmed'
    WITHDRAWN = 'Citation-Withdrawn'


TRAILER_LINE = re.compile(r'(' + '|'.join(a.value for a in Assertion) + r'):(.*)')
CLAIM = re.compile(r'(\S+) `([^`]+)` (\S+):(' + SPANS + r')')


@dataclass(frozen=True)
class Claim:
    """That a citation is still right: its document, its text as written, and the file and lines it resolves to now."""
    doc: str
    text: str
    path: str
    spans: tuple

    def render(self):
        return f'{self.doc} `{self.text}` {self.path}:{render_spans(self.spans)}'


@dataclass(frozen=True)
class Trailer:
    commit: str
    assertion: Assertion
    claim: Claim


class Verdict(enum.Enum):
    USED = enum.auto()
    UNUSED = enum.auto()           # it names no citation the run reports
    MISMATCHED = enum.auto()       # its citation is reported, and resolves to another file or other lines
    OVER_WITHDRAWN = enum.auto()   # withdrawn more often than confirmed
    MALFORMED = enum.auto()        # a line with a trailer's key that names no claim


VERDICT_FAILS = {Verdict.USED: False, Verdict.UNUSED: True, Verdict.MISMATCHED: True, Verdict.OVER_WITHDRAWN: True,
                 Verdict.MALFORMED: True}
assert set(VERDICT_FAILS) == set(Verdict)


@dataclass(frozen=True)
class UsedClaim:
    verdict: ClassVar[Verdict] = Verdict.USED
    claim: Claim
    commits: tuple
    citations: tuple


@dataclass(frozen=True)
class UnusedClaim:
    verdict: ClassVar[Verdict] = Verdict.UNUSED
    claim: Claim
    commits: tuple


@dataclass(frozen=True)
class MismatchedClaim:
    verdict: ClassVar[Verdict] = Verdict.MISMATCHED
    claim: Claim
    commits: tuple
    found: tuple   # each reported citation with the claim's document and text: (Citation, its check now)


@dataclass(frozen=True)
class OverWithdrawn:
    verdict: ClassVar[Verdict] = Verdict.OVER_WITHDRAWN
    claim: Claim
    commits: tuple


@dataclass(frozen=True)
class MalformedTrailer:
    verdict: ClassVar[Verdict] = Verdict.MALFORMED
    commit: str
    line: str


def trailers_of(commit, message):
    """
    The confirmations in a commit message: lines starting with a trailer's key, anywhere in it, as a squash merge
    keeps the messages it squashed, unindented, inside its body. An indented line is prose.
    """
    out = []
    for line in message.split('\n'):
        m = TRAILER_LINE.fullmatch(line.rstrip())
        if m is None:
            continue
        claim = CLAIM.fullmatch(m.group(2).strip())
        if claim is None or not TOKEN.fullmatch(f'`{claim.group(2)}`'):
            out.append(MalformedTrailer(commit, line.rstrip()))
            continue
        doc, text, path, spans = claim.groups()
        out.append(Trailer(commit, Assertion(m.group(1)), Claim(doc, text, path, spans_of(spans))))
    return out


def trailers(root, base):
    """The confirmations of the commits from base to HEAD."""
    raw = git(root, 'log', '--no-show-signature', '-z', '--format=%H%n%B', f'{base}..HEAD')
    out = []
    for record in raw.split(b'\0'):
        if record.strip():
            commit, _, message = record.decode('utf-8', 'replace').partition('\n')
            out.extend(trailers_of(commit, message))
    return out


def claim_of(r):
    """The claim that would confirm a result: one carried from the base, reported, and resolving to code in range."""
    if not isinstance(r, FromBase) or severity(r) == Severity.SILENT or r.checked.outcome != Check.IN_RANGE:
        return None
    return Claim(r.citation.doc, r.citation.text, r.checked.path, r.citation.spans)


def confirm(results, found):
    """The results with each confirmed one confirmed, and each claim's verdict."""
    net, commits, verdicts = {}, {}, []
    for t in found:
        if isinstance(t, MalformedTrailer):
            verdicts.append(t)
            continue
        net[t.claim] = net.get(t.claim, 0) + (1 if t.assertion == Assertion.CONFIRMED else -1)
        commits.setdefault(t.claim, []).append(t.commit)
    out, used = [], {}
    for r in results:
        claim = claim_of(r)
        if claim is not None and net.get(claim, 0) > 0:
            out.append(Confirmed(r, claim, tuple(commits[claim])))
            used.setdefault(claim, []).append(r.citation)
        else:
            out.append(r)
    for claim, n in net.items():
        by = tuple(commits[claim])
        if n < 0:
            verdicts.append(OverWithdrawn(claim, by))
        elif n == 0:
            continue
        elif claim in used:
            verdicts.append(UsedClaim(claim, by, tuple(used[claim])))
        else:
            reported = [(r.citation, r.checked) for r in results if claim_of(r) is not None
                        and (r.citation.doc, r.citation.text) == (claim.doc, claim.text)]
            verdicts.append(MismatchedClaim(claim, by, tuple(reported)) if reported else UnusedClaim(claim, by))
    return out, verdicts


@dataclass(frozen=True)
class FollowRun:
    scope: Scope
    results: tuple
    verdicts: tuple


def follow(root, base, fix=False, scope=Scope.OWN):
    try:
        git(root, 'rev-parse', '--verify', '--quiet', f'{base}^{{commit}}')
    except GitFailed as failure:
        raise UnknownRevision(base, failure) from failure
    now_tree, base_tree = WorkTree(root), RevTree(root, base)
    changes = changes_since(root, base)
    renamed_to = {c.new_path: old for old, c in changes.items() if c.status == Status.RENAMED}
    hunks = {}
    by_doc = []
    for doc in documents(now_tree):
        text = now_tree.read(doc)
        now = parse(doc, text)
        if not now:
            continue
        base_doc = renamed_to.get(doc, doc)
        added = base_doc in changes and changes[base_doc].status == Status.ADDED
        if base_doc in base_tree.files and not added:
            base_text = base_tree.read(base_doc)
            doc_hunks = file_hunks(root, base, base_doc, doc) if base_doc in changes else []
            pairs = pair(parse(base_doc, base_text), now, doc_hunks, base_text.split('\n'), text.split('\n'))
        else:
            pairs = {}
        doc_results = []
        for c in now:
            checked = check_citation(now_tree, c)
            if c.effective is None:
                doc_results.append(OrphanCitation(c, checked))
            elif c in pairs:
                doc_results.append(follow_one(root, base, base_tree, now_tree, changes, hunks, c, checked, pairs[c]))
            else:
                doc_results.append(EditedCitation(c, checked))
        by_doc.append((doc, text, doc_results))
    confirmed, verdicts = confirm([r for _, _, rs in by_doc for r in rs], trailers(root, base))
    results, k = [], 0
    for doc, text, doc_results in by_doc:
        mine = confirmed[k:k + len(doc_results)]
        k += len(doc_results)
        results.extend(rewrite(root, doc, text, mine) if fix else mine)
    return FollowRun(scope, tuple(results), tuple(verdicts))


def follow_one(root, base, base_tree, now_tree, changes, hunks, citation, checked, carried):
    if external(citation) is not None:
        return ExternalCitation(citation, checked, carried)
    at_base = resolve(base_tree, carried.base.doc, carried.base.effective)
    if isinstance(at_base, NotResolved):
        return UnresolvedAtBase(citation, checked, carried)
    path = at_base.path
    change = changes.get(path)
    if change is None:
        return Unchanged(citation, checked, carried, path)
    if change.status == Status.DELETED:
        return FileDeleted(citation, checked, carried, path)
    now = resolve(now_tree, citation.doc, citation.effective)
    if isinstance(now, NotResolved) or now.path != change.new_path:
        return FileMoved(citation, checked, carried, path, change.new_path)
    if path not in hunks:
        hunks[path] = file_hunks(root, base, path, change.new_path)
    moves = [carry(hunks[path], s) for s in carried.base.spans]
    worst = max((m for m, _ in moves), key=MOVE_ORDER.index)
    spans = tuple(new for _, new in moves)
    in_place = spans == carried.base.spans
    return {
        Move.KEPT: lambda: Unchanged(citation, checked, carried, path),
        Move.SHIFTED: lambda: Shifted(citation, checked, carried, path, spans),
        Move.INTERIOR: lambda: (InsideChanged(citation, checked, carried, path) if in_place
                                else MovedAndInsideChanged(citation, checked, carried, path, spans)),
        Move.MODIFIED: lambda: (Modified(citation, checked, carried, path) if in_place else MovedAndModified(
            citation, checked, carried, path, Placed(spans) if None not in spans else Unplaced())),
        Move.DELETED: lambda: Deleted(citation, checked, carried, path),
    }[worst]()


def rewrite(root, doc, text, results):
    """Rewrites the numbers of every SHIFTED citation on a line the diff did not edit, keeping the line endings."""
    lines = text.split('\n')
    fixed = []
    for r in sorted(results, key=lambda r: (r.citation.line, -r.citation.start)):
        if not (isinstance(r, Shifted) and r.carried.pairing in FIXABLE):
            fixed.append(r)
            continue
        c = r.citation
        line = lines[c.line - 1]
        lines[c.line - 1] = line[:c.start] + f'{c.path or ""}:{render_spans(r.spans)}' + line[c.end:]
        fixed.append(dataclasses.replace(r, fixed=True))
    if any(is_fixed(r) for r in fixed):
        with open(os.path.join(root, doc), 'w', encoding='utf-8', newline='') as f:
            f.write('\n'.join(lines))
    fixed.sort(key=lambda r: (r.citation.line, r.citation.start))
    return fixed


EDITED_LINE_NOTE = {Pairing.REWORDED: ' (on a line this diff reworded, so not rewritten: edit it)',
                    Pairing.REPLACED: ' (on a new line, unlike the one this diff replaced: not rewritten)'}


def describe(r):
    """What happened to a citation."""
    c = r.citation
    rendered = {
        Follow.EDITED: lambda: f'{c.where()}: edited',
        Follow.EXTERNAL: lambda: f'{c.where()}: outside the repository',
        Follow.ORPHAN: lambda: f'{c.where()}: no path before it in its table cell or paragraph',
        Follow.UNRESOLVED_AT_BASE: lambda: f'{c.where()}: named no file at the base',
        Follow.UNCHANGED: lambda: f'{c.where()}: unchanged',
        Follow.SHIFTED: lambda: f'{c.where()}: {r.path} moved it to {render_spans(r.spans)}' + (
            ' (fixed)' if r.fixed else ''),
        Follow.INSIDE_CHANGED: lambda: f'{c.where()}: {r.path} changed lines inside the cited range',
        Follow.MOVED_AND_INSIDE_CHANGED: lambda: f'{c.where()}: {r.path} moved it to {render_spans(r.spans)} and '
                                                 'changed lines inside it',
        Follow.MODIFIED: lambda: f'{c.where()}: {r.path} changed a cited line',
        Follow.MOVED_AND_MODIFIED: lambda: {
            Placement.PLACED: lambda: f'{c.where()}: {r.path} moved it to {render_spans(r.placement.spans)} and '
                                      'changed a cited line',
            Placement.UNPLACED: lambda: f'{c.where()}: {r.path} changed a cited line and moved or rewrote the lines '
                                        'around it',
        }[r.placement.kind](),
        Follow.DELETED: lambda: f'{c.where()}: {r.path} deleted or replaced a cited line',
        Follow.FILE_DELETED: lambda: f'{c.where()}: {r.path} was deleted',
        Follow.FILE_MOVED: lambda: f'{c.where()}: {r.path} moved to {r.moved_to}',
        Follow.CONFIRMED: lambda: f'{describe(r.confirmed)} (confirmed in {", ".join(x[:8] for x in r.commits)})',
    }
    assert set(rendered) == set(Follow)
    return rendered[r.outcome]()


ADVICE = {
    Follow.EDITED: lambda r: '', Follow.EXTERNAL: lambda r: '', Follow.ORPHAN: lambda r: '',
    Follow.UNRESOLVED_AT_BASE: lambda r: '', Follow.UNCHANGED: lambda r: '', Follow.SHIFTED: lambda r: '',
    Follow.INSIDE_CHANGED: lambda r: '; check that it still holds',
    Follow.MOVED_AND_INSIDE_CHANGED: lambda r: '; re-point it there',
    Follow.MODIFIED: lambda r: '; check that it still holds',
    Follow.MOVED_AND_MODIFIED: lambda r: {Placement.PLACED: '; re-point it there',
                                          Placement.UNPLACED: '; re-point it by hand'}[r.placement.kind],
    Follow.DELETED: lambda r: '; re-point it', Follow.FILE_DELETED: lambda r: '', Follow.FILE_MOVED: lambda r: '',
    Follow.CONFIRMED: lambda r: '',
}
assert set(ADVICE) == set(Follow)


def render_follow(r):
    """What happened to a citation, what to do, and for an error a trailer can confirm, the trailer that does."""
    if CHECK_FAILS[r.checked.outcome] and outcome_severity(r) != Severity.ERROR:
        return render_check(r.checked)
    text = describe(r) + ADVICE[r.outcome](r)
    if isinstance(r, FromBase) and r.carried.pairing in EDITED_LINE_NOTE and outcome_severity(r) != Severity.SILENT:
        text += EDITED_LINE_NOTE[r.carried.pairing]
    claim = claim_of(r)
    if claim is not None and severity(r) == Severity.ERROR and not (
            isinstance(r, Shifted) and r.carried.pairing in FIXABLE):
        text += f'; if it is still right, add the commit trailer {Assertion.CONFIRMED.value}: {claim.render()}'
    return text


def render_verdict(v):
    def who():
        return ', '.join(x[:8] for x in v.commits)

    rendered = {
        Verdict.USED: lambda: f'{who()}: confirms {len(v.citations)} citation(s): {v.claim.render()}',
        Verdict.UNUSED: lambda: f'{who()}: {Assertion.CONFIRMED.value}: {v.claim.render()} names no citation this '
                                f'change asks to confirm; take it back with {Assertion.WITHDRAWN.value}: and the same '
                                'claim',
        Verdict.MISMATCHED: lambda: f'{who()}: {Assertion.CONFIRMED.value}: {v.claim.render()} does not name what '
                                    f'`{v.claim.text}` resolves to: ' + ', '.join(
                                        f'{c.doc}:{c.line} is {checked.path}:{render_spans(c.spans)}'
                                        for c, checked in v.found),
        Verdict.OVER_WITHDRAWN: lambda: f'{who()}: {v.claim.render()} is withdrawn more often than confirmed',
        Verdict.MALFORMED: lambda: f'{v.commit[:8]}: not a claim: {v.line} (expected: '
                                   f'{Assertion.CONFIRMED.value}: <document> `<citation>` <path>:<lines>)',
    }
    assert set(rendered) == set(Verdict)
    return rendered[v.verdict]()


# ---------------------------------------------------------------------------------------------------------------------
# pushed: a push to a branch

class Before(enum.Enum):
    """The commit a push replaced, as this clone finds it."""
    NONE = enum.auto()            # the push created the branch
    PRESENT = enum.auto()         # in this clone
    FETCHED = enum.auto()         # fetched from the remote by its id
    NOT_ON_REMOTE = enum.auto()   # the remote answers, and does not have it: a forced push replaced it


@dataclass(frozen=True)
class RemoteUnreachable(ToolFailure):
    """The commit before a push is not here, and the remote did not answer: a network or authentication failure."""
    revision: str
    fetch: GitFailed
    listing: GitFailed


@dataclass(frozen=True)
class PushPlan:
    before: Before
    bases: tuple   # the commits to follow from, as full ids


ZERO = re.compile(r'0{40}|0{64}')


def commit_of(root, revision):
    """A revision's full commit id, or None if this clone has no such commit."""
    return git(root, 'rev-parse', '--verify', '--quiet', f'{revision}^{{commit}}', ok=(0, 1)).decode().strip() or None


def fetch_before(root, before):
    """Fetches the commit before a push, trying again once the remote has answered; whether the remote has it."""
    try:
        git(root, 'fetch', '--no-tags', '--quiet', 'origin', before)
        return Before.FETCHED
    except GitFailed as fetch:
        try:
            git(root, 'ls-remote', '--quiet', 'origin', 'HEAD')
        except GitFailed as listing:
            raise RemoteUnreachable(before, fetch, listing) from listing
    try:
        git(root, 'fetch', '--no-tags', '--quiet', 'origin', before)
        return Before.FETCHED
    except GitFailed:
        return Before.NOT_ON_REMOTE


def push_plan(root, before):
    """
    What to follow a push from: the commit it replaced, and each parent of a merge commit; the commit's own parent
    when the push created the branch or the remote no longer has the commit it replaced.
    """
    if ZERO.fullmatch(before):
        state, found = Before.NONE, None
    else:
        found = commit_of(root, before)
        state = Before.PRESENT if found else fetch_before(root, before)
        found = found or (commit_of(root, before) if state == Before.FETCHED else None)
    parents = tuple(git(root, 'rev-parse', 'HEAD^@').decode().split())
    bases = [found] if found else []
    if len(parents) > 1:
        bases += [p for p in parents if p not in bases]
    elif not bases:
        bases += parents
    return PushPlan(state, tuple(bases))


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


class Report(enum.Enum):
    ERROR = enum.auto()
    WARNING = enum.auto()
    CONFIRMED = enum.auto()


REPORT_PREFIX = {Report.ERROR: ('error', 'error: '), Report.WARNING: ('warning', 'warning: '),
                 Report.CONFIRMED: ('notice', 'confirmed: ')}
assert set(REPORT_PREFIX) == set(Report)


def report_line(kind, doc, line, text, in_actions):
    command, plain = REPORT_PREFIX[kind]
    if not in_actions:
        return plain + text
    where = ','.join(([f'file={doc}'] if doc else []) + ([f'line={line}'] if line else []))
    return f'::{command} {where}::{text}' if where else f'::{command}::{text}'


VERDICT_DOC = {Verdict.USED: lambda v: v.claim.doc, Verdict.UNUSED: lambda v: v.claim.doc,
               Verdict.MISMATCHED: lambda v: v.claim.doc, Verdict.OVER_WITHDRAWN: lambda v: v.claim.doc,
               Verdict.MALFORMED: lambda v: None}
assert set(VERDICT_DOC) == set(Verdict)


def follow_report(run, base, in_actions):
    """The lines a follow run prints, and whether it fails."""
    results = run.results
    lines = [render_follow(r) for r in results if is_fixed(r)]
    failing = [r for r in results if severity(r) == Severity.ERROR and not is_fixed(r)]
    claims = [v for v in run.verdicts if VERDICT_FAILS[v.verdict]] if run.scope == Scope.OWN else []
    for r in failing:
        lines.append(report_line(Report.ERROR, r.citation.doc, r.citation.line, render_follow(r), in_actions))
    for v in claims:
        lines.append(report_line(Report.ERROR, VERDICT_DOC[v.verdict](v), None, render_verdict(v), in_actions))
    for r in results:
        if severity(r) == Severity.WARNING:
            lines.append(report_line(Report.WARNING, r.citation.doc, r.citation.line, render_follow(r), in_actions))
    for r in results:
        if r.outcome == Follow.CONFIRMED:
            lines.append(report_line(Report.CONFIRMED, r.citation.doc, r.citation.line, render_follow(r), in_actions))
    tally = {}
    for r in results:
        tally[r.outcome] = tally.get(r.outcome, 0) + 1
    lines.append(', '.join(f'{tally[o]} {o.name.lower().replace("_", " ")}' for o in Follow if o in tally)
                 or 'no citations')
    if any(isinstance(r, Shifted) and r.carried.pairing in FIXABLE for r in failing):
        lines.append(f'shifted citations are rewritten by: tools/docs/citations.py follow {base} --fix')
    return lines, bool(failing or claims)


def in_actions():
    return os.environ.get('GITHUB_ACTIONS') == 'true'


def run_follow(root, base, fix, scope):
    lines, failed = follow_report(follow(root, base, fix, scope), base, in_actions())
    print('\n'.join(lines))
    return 1 if failed else 0


BEFORE_NOTE = {
    Before.NONE: 'the push created the branch',
    Before.PRESENT: 'the commit before the push is here',
    Before.FETCHED: 'the commit before the push was fetched',
    Before.NOT_ON_REMOTE: 'the commit before the push is not on the remote: a forced push replaced it',
}
assert set(BEFORE_NOTE) == set(Before)


def run_pushed(root, before):
    plan = push_plan(root, before)
    print(f'note: {BEFORE_NOTE[plan.before]}')
    failed = False
    for base in plan.bases:
        print(f'follow {base} --merged')
        lines, failing = follow_report(follow(root, base, scope=Scope.MERGED), base, in_actions())
        print('\n'.join(lines))
        failed = failed or failing
    if not plan.bases:
        print('nothing to follow: the commit has no parent')
    return 1 if failed else 0


FOLLOW_FLAGS = {'--fix', '--merged'}


def main(args, cwd='.'):
    if args == ['check']:
        return run_check(repository_root(cwd))
    if len(args) >= 2 and args[0] == 'follow' and set(args[2:]) <= FOLLOW_FLAGS and len(set(args[2:])) == len(args[2:]):
        return run_follow(repository_root(cwd), args[1], '--fix' in args[2:],
                          Scope.MERGED if '--merged' in args[2:] else Scope.OWN)
    if len(args) == 2 and args[0] == 'pushed':
        return run_pushed(repository_root(cwd), args[1])
    raise Usage(tuple(args))


# ---------------------------------------------------------------------------------------------------------------------
# selftest

# Configuration a contributor or a runner might have, every key of which would change a diff this tool reads, or its
# rendering, were the tool not to pin it. The selftest runs under it.
HOSTILE_GIT_CONFIG = (
    ('diff.algorithm', 'histogram'), ('diff.indentHeuristic', 'false'), ('diff.interHunkContext', '9'),
    ('diff.context', '7'), ('diff.renames', 'copies'), ('diff.noprefix', 'true'), ('diff.mnemonicPrefix', 'true'),
    ('diff.relative', 'true'), ('diff.external', 'false'), ('color.ui', 'always'), ('color.diff', 'always'),
)


class LineTruth(enum.Enum):
    """What an edit script did to a line of the property test's file."""
    KEPT = enum.auto()
    MOVED = enum.auto()               # unchanged, at another line
    EDITED_IN_PLACE = enum.auto()     # rewritten into a line like it (ratio at least SIMILAR), at its line
    EDITED_AND_MOVED = enum.auto()
    REPLACED_IN_PLACE = enum.auto()   # rewritten into a line unlike it, at its line
    REPLACED_AND_MOVED = enum.auto()
    REMOVED = enum.auto()


class RangeTruth(enum.Enum):
    """What an edit script did to a range of the property test's file."""
    KEPT = enum.auto()
    MOVED = enum.auto()
    INSIDE_CHANGED = enum.auto()   # both ends there unchanged, lines inside it changed
    END_CHANGED = enum.auto()      # an end rewritten
    END_REMOVED = enum.auto()


def carry_property(seed, scripts):
    """
    Random edit scripts over a file of distinct lines, each line, and five ranges, carried through git's diff of them
    and held to the truth. A line that survived unchanged is KEPT or SHIFTED to exactly where it is. A line rewritten is
    never silent and is placed only where it is; where the diff rewrote it alone, one line for one, it is MODIFIED there
    when like the line it was, DELETED when unlike it. A removed line has no place. A range whose ends survived
    unchanged is carried to them exactly, as INTERIOR when anything between them changed; one whose end did not has no
    place, or the exact one. Rewrites cross SIMILAR both ways: a line edited at its end, a line of other letters, and a
    line with letters replaced until its ratio to the original is just above or just below it.
    """
    import random
    import tempfile
    rng = random.Random(seed)
    words = ['alpha', 'bravo', 'charlie', 'delta', 'echo', 'foxtrot', 'golf', 'hotel', 'india', 'juliet', 'kilo',
             'lima', 'mike', 'november', 'oscar', 'papa', 'quebec', 'romeo', 'sierra', 'tango']
    tally = {}

    def unrelated():
        return ''.join(rng.choice('qwxzjkvbpy') for _ in range(rng.randint(12, 30)))

    def nudged(text, low, high):
        while True:
            chars = list(text)
            for at in rng.sample(range(len(text)), rng.randint(len(text) // 3, 2 * len(text) // 3)):
                chars[at] = rng.choice('QWXZJKVBPY')
            out = ''.join(chars)
            if low <= ratio(text, out) < high:
                return out

    def count(key):
        tally[key] = tally.get(key, 0) + 1

    with tempfile.TemporaryDirectory() as d:
        for script in range(scripts):
            size = 30
            original = {i: f'value_{i} = combine({rng.choice(words)}, {rng.choice(words)});'
                        for i in range(1, size + 1)}
            lines = [(i, original[i]) for i in range(1, size + 1)]
            fresh = iter(range(size + 1, 10 ** 6))
            for _ in range(rng.randint(1, 6)):
                op, at = rng.choice(('insert', 'delete', 'edit', 'replace', 'above', 'below')), rng.randrange(
                    len(lines) or 1)
                if op == 'insert' or not lines:
                    lines.insert(at, (next(fresh), unrelated()))
                elif op == 'delete':
                    del lines[at]
                elif op == 'edit':
                    i, text = lines[at]
                    head, _, _ = text.rpartition(', ')
                    lines[at] = (i, f'{head}, {rng.choice([w for w in words if w not in text])}_{i});')
                elif op == 'replace' or lines[at][0] > size:
                    lines[at] = (lines[at][0], unrelated())
                else:
                    i = lines[at][0]
                    lines[at] = (i, nudged(original[i], *((SIMILAR, SIMILAR + 0.1) if op == 'above'
                                                          else (SIMILAR - 0.1, SIMILAR))))
            with open(os.path.join(d, 'a'), 'w') as f:
                f.write(''.join(original[i] + '\n' for i in range(1, size + 1)))
            with open(os.path.join(d, 'b'), 'w') as f:
                f.write(''.join(text + '\n' for _, text in lines))
            hunks = hunks_of(diff(d, '--no-index', '-U0', 'a', 'b', ok=(0, 1)))
            where = {i: (p, text) for p, (i, text) in enumerate(lines, 1) if i <= size}

            def state(i):
                if i not in where:
                    return LineTruth.REMOVED
                p, text = where[i]
                if text == original[i]:
                    return LineTruth.KEPT if p == i else LineTruth.MOVED
                if ratio(original[i], text) >= SIMILAR:
                    return LineTruth.EDITED_IN_PLACE if p == i else LineTruth.EDITED_AND_MOVED
                return LineTruth.REPLACED_IN_PLACE if p == i else LineTruth.REPLACED_AND_MOVED

            for i in range(1, size + 1):
                move, span = carry(hunks, Span(i, i))
                truth = state(i)
                case = (script, i, truth, move, span, where.get(i), hunks)
                _, touched = touching(hunks, Span(i, i))
                alone = len(touched) == 1 and touched[0].old_count == touched[0].new_count == 1
                if truth == LineTruth.REMOVED:
                    assert move in (Move.DELETED, Move.MODIFIED) and span is None, case
                elif truth in (LineTruth.KEPT, LineTruth.MOVED):
                    p = where[i][0]
                    assert (move, span) == (Move.KEPT if p == i else Move.SHIFTED, Span(p, p)), case
                elif truth in (LineTruth.EDITED_IN_PLACE, LineTruth.EDITED_AND_MOVED):
                    p = where[i][0]
                    assert move == Move.MODIFIED and span in (None, Span(p, p)), case
                    assert not alone or span == Span(p, p), case
                else:
                    assert move in (Move.DELETED, Move.MODIFIED) and span is None, case
                    assert not alone or move == Move.DELETED, case
                near = (i in where and where[i][1] != original[i]
                        and abs(ratio(original[i], where[i][1]) - SIMILAR) < 0.1)
                count((truth, move, span is not None, near))
            for _ in range(5):
                first, last = sorted(rng.sample(range(1, size + 1), 2))
                move, span = carry(hunks, Span(first, last))
                ends = (state(first), state(last))
                case = (script, first, last, ends, move, span, hunks)
                if all(e in (LineTruth.KEPT, LineTruth.MOVED) for e in ends):
                    p, q = where[first][0], where[last][0]
                    inside = all(state(i) in (LineTruth.KEPT, LineTruth.MOVED) for i in range(first, last + 1))
                    if inside and q - p == last - first:
                        truth = RangeTruth.KEPT if p == first else RangeTruth.MOVED
                        assert (move, span) == (Move.KEPT if p == first else Move.SHIFTED, Span(p, q)), case
                    else:
                        truth = RangeTruth.INSIDE_CHANGED
                        assert (move, span) == (Move.INTERIOR, Span(p, q)), case
                elif LineTruth.REMOVED in ends:
                    truth = RangeTruth.END_REMOVED
                    assert move in (Move.DELETED, Move.MODIFIED) and span is None, case
                else:
                    truth = RangeTruth.END_CHANGED
                    assert move in (Move.DELETED, Move.MODIFIED), case
                    assert span in (None, Span(where[first][0], where[last][0])), case
                count((truth, move, span is not None, False))
    return tally


# The property test's outcomes for seed 266, 150 scripts, under the pinned diff: exact, so a change to carry, to the
# diff it reads or to the model shows here. (truth, move, placed, a rewrite within 0.1 of SIMILAR) -> count.
CARRY_TALLY = {
    (LineTruth.KEPT, Move.KEPT, True, False): 2662,
    (LineTruth.MOVED, Move.SHIFTED, True, False): 1433,
    (LineTruth.EDITED_IN_PLACE, Move.MODIFIED, False, False): 11,
    (LineTruth.EDITED_IN_PLACE, Move.MODIFIED, False, True): 17,
    (LineTruth.EDITED_IN_PLACE, Move.MODIFIED, True, False): 44,
    (LineTruth.EDITED_IN_PLACE, Move.MODIFIED, True, True): 39,
    (LineTruth.EDITED_AND_MOVED, Move.MODIFIED, False, False): 12,
    (LineTruth.EDITED_AND_MOVED, Move.MODIFIED, False, True): 5,
    (LineTruth.EDITED_AND_MOVED, Move.MODIFIED, True, False): 22,
    (LineTruth.EDITED_AND_MOVED, Move.MODIFIED, True, True): 27,
    (LineTruth.REPLACED_IN_PLACE, Move.MODIFIED, False, False): 8,
    (LineTruth.REPLACED_IN_PLACE, Move.MODIFIED, False, True): 13,
    (LineTruth.REPLACED_IN_PLACE, Move.DELETED, False, False): 39,
    (LineTruth.REPLACED_IN_PLACE, Move.DELETED, False, True): 29,
    (LineTruth.REPLACED_AND_MOVED, Move.MODIFIED, False, False): 11,
    (LineTruth.REPLACED_AND_MOVED, Move.MODIFIED, False, True): 7,
    (LineTruth.REPLACED_AND_MOVED, Move.DELETED, False, False): 17,
    (LineTruth.REPLACED_AND_MOVED, Move.DELETED, False, True): 11,
    (LineTruth.REMOVED, Move.MODIFIED, False, False): 21,
    (LineTruth.REMOVED, Move.DELETED, False, False): 72,
    (RangeTruth.KEPT, Move.KEPT, True, False): 197,
    (RangeTruth.MOVED, Move.SHIFTED, True, False): 85,
    (RangeTruth.INSIDE_CHANGED, Move.INTERIOR, True, False): 341,
    (RangeTruth.END_CHANGED, Move.MODIFIED, False, False): 39,
    (RangeTruth.END_CHANGED, Move.MODIFIED, True, False): 27,
    (RangeTruth.END_CHANGED, Move.DELETED, False, False): 30,
    (RangeTruth.END_REMOVED, Move.MODIFIED, False, False): 8,
    (RangeTruth.END_REMOVED, Move.DELETED, False, False): 23,
}


@contextlib.contextmanager
def git_config(pairs):
    """Git configuration for every git this process runs, as GIT_CONFIG_COUNT gives it, restored after."""
    saved = {k: os.environ.get(k) for k in ['GIT_CONFIG_COUNT'] + [f'GIT_CONFIG_{w}_{n}' for n in range(len(pairs))
                                                                   for w in ('KEY', 'VALUE')]}
    os.environ['GIT_CONFIG_COUNT'] = str(len(pairs))
    for n, (key, value) in enumerate(pairs):
        os.environ[f'GIT_CONFIG_KEY_{n}'], os.environ[f'GIT_CONFIG_VALUE_{n}'] = key, value
    try:
        yield
    finally:
        for k, v in saved.items():
            if v is None:
                os.environ.pop(k, None)
            else:
                os.environ[k] = v


def outside_actions():
    """This process's environment without GitHub Actions' marker, so the script prints as it does outside a run."""
    return {k: v for k, v in os.environ.items() if k != 'GITHUB_ACTIONS'}


def moved_spans(r):
    """Where a result places its citation, for the selftest: the spans of a shift or a placed move, else ()."""
    if isinstance(r, (Shifted, MovedAndInsideChanged)):
        return r.spans
    if isinstance(r, MovedAndModified) and isinstance(r.placement, Placed):
        return r.placement.spans
    return ()


def pairing_of(r):
    if isinstance(r, Confirmed):
        return r.confirmed.carried.pairing
    return r.carried.pairing if isinstance(r, FromBase) else None


def selftest():
    with git_config(HOSTILE_GIT_CONFIG):
        selftest_parsing()
        selftest_carry()
        selftest_repository()
        selftest_pushed()
    print('selftest ok')


def selftest_parsing():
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

    # trailers, anywhere in a message
    message = '\n'.join(['Subject', '', 'Body.', 'Citation-Confirmed: docs/p.md `:6` lang/rust/core/src/a.rs:6',
                         'Citation-Withdrawn: docs/p.md `rs/core/src/a.rs:1, 3` lang/rust/core/src/a.rs:1, 3\r',
                         '- a bullet whose wrapped line starts with the key is prose:',
                         '  Citation-Confirmed: <document> `<citation>` <path>:<lines>',
                         'Citation-Confirmed: docs/p.md a.rs:6', 'Citation-Confirmed: docs/p.md `a.rs` a.rs:6'])
    assert trailers_of('c0ffee', message) == [
        Trailer('c0ffee', Assertion.CONFIRMED, Claim('docs/p.md', ':6', 'lang/rust/core/src/a.rs', (Span(6, 6),))),
        Trailer('c0ffee', Assertion.WITHDRAWN, Claim('docs/p.md', 'rs/core/src/a.rs:1, 3', 'lang/rust/core/src/a.rs',
                                                     (Span(1, 1), Span(3, 3)))),
        MalformedTrailer('c0ffee', 'Citation-Confirmed: docs/p.md a.rs:6'),
        MalformedTrailer('c0ffee', 'Citation-Confirmed: docs/p.md `a.rs` a.rs:6')]


def selftest_carry():
    diff_text = (b'@@ -2,0 +3,2 @@\n+n1\n+n2\n@@ -5 +7 @@\n-old\n+new\n@@ -8,2 +9,0 @@\n-d1\n-d2\n'
                 b'@@ -12 +12,2 @@\n-fn a()\n+x\n+fn a()\n')
    hs = hunks_of(diff_text)
    assert hs[0] == Hunk(2, 0, 3, 2, (), (b'n1', b'n2')), hs
    assert [(h.old_start, h.old_count, h.new_start, h.new_count) for h in hs] == [(2, 0, 3, 2), (5, 1, 7, 1),
                                                                                  (8, 2, 9, 0), (12, 1, 12, 2)]
    cases = [(Span(1, 1), (Move.KEPT, Span(1, 1))), (Span(2, 2), (Move.KEPT, Span(2, 2))),
             (Span(3, 3), (Move.SHIFTED, Span(5, 5))), (Span(5, 5), (Move.DELETED, None)),
             (Span(6, 6), (Move.SHIFTED, Span(8, 8))), (Span(8, 8), (Move.DELETED, None)),
             (Span(10, 11), (Move.KEPT, Span(10, 11))), (Span(12, 12), (Move.SHIFTED, Span(13, 13))),
             (Span(2, 3), (Move.INTERIOR, Span(2, 5))), (Span(3, 4), (Move.SHIFTED, Span(5, 6))),
             (Span(13, 13), (Move.SHIFTED, Span(14, 14))), (Span(4, 5), (Move.DELETED, None)),
             (Span(5, 8), (Move.DELETED, None)), (Span(11, 12), (Move.INTERIOR, Span(11, 13)))]
    for span, expected in cases:
        assert carry(hs, span) == expected, (span, carry(hs, span), expected)
    # one line for one: edited in place, edited where the lines before it moved it, or replaced
    assert carry(hunks_of(b'@@ -4 +4 @@\n-let a = 1;\n+let a = 2;\n'), Span(4, 4)) == (Move.MODIFIED, Span(4, 4))
    assert carry(hunks_of(b'@@ -1,0 +1 @@\n+top\n@@ -4 +5 @@\n-let a = 1;\n+let a = 2;\n'), Span(4, 4)) == (
        Move.MODIFIED, Span(5, 5))
    assert carry(hunks_of(b'@@ -4 +4 @@\n-let a = 1;\n+zzqx\n'), Span(4, 4)) == (Move.DELETED, None)
    # a range with a line inside it replaced, removed or added: its ends carry it, moved or not
    assert carry(hunks_of(b'@@ -10 +10 @@\n-let a = 1;\n+zzqx\n'), Span(5, 15)) == (Move.INTERIOR, Span(5, 15))
    assert carry(hunks_of(b'@@ -1,0 +1 @@\n+top\n@@ -10 +11 @@\n-let a = 1;\n+zzqx\n'), Span(5, 15)) == (
        Move.INTERIOR, Span(6, 16))
    assert carry(hunks_of(b'@@ -10 +9,0 @@\n-let a = 1;\n@@ -12,0 +12 @@\n+b\n'), Span(5, 15)) == (
        Move.INTERIOR, Span(5, 15))
    assert carry(hunks_of(b'@@ -4 +4 @@\n-let a = 1;\n+let a = 2;\n'), Span(3, 5)) == (Move.INTERIOR, Span(3, 5))
    # a range whose end is edited, or replaced
    assert carry(hunks_of(b'@@ -5 +5 @@\n-let a = 1;\n+let a = 2;\n'), Span(5, 15)) == (Move.MODIFIED, Span(5, 15))
    assert carry(hunks_of(b'@@ -15 +15 @@\n-let a = 1;\n+zzqx\n'), Span(5, 15)) == (Move.DELETED, None)
    # several lines for as many: never placed, never in place, wherever the cited line went
    rewrite5 = hunks_of(b'@@ -10,5 +10,5 @@\n-a1\n-a2\n-fn cited(x)\n-a4\n-a5\n'
                        b'+b1\n+b2\n+b3\n+fn cited(y)\n+b5\n')
    assert carry(rewrite5, Span(12, 12)) == (Move.MODIFIED, None), carry(rewrite5, Span(12, 12))
    same5 = hunks_of(b'@@ -10,5 +10,5 @@\n-a1\n-a2\n-fn cited(x)\n-a4\n-a5\n+b1\n+b2\n+b3\n+fn cited(x)\n+b5\n')
    assert carry(same5, Span(12, 12)) == (Move.SHIFTED, Span(13, 13))
    assert carry(same5, Span(11, 12)) == (Move.MODIFIED, None)
    # the boundary: a line at exactly SIMILAR to the one it replaced is edited; one just under it, replaced
    assert ratio('abcd', 'abxy') == SIMILAR and ratio('abcde', 'abxyz') < SIMILAR
    assert carry(hunks_of(b'@@ -3 +3 @@\n-abcd\n+abxy\n'), Span(3, 3)) == (Move.MODIFIED, Span(3, 3))
    assert carry(hunks_of(b'@@ -3 +3 @@\n-abcde\n+abxyz\n'), Span(3, 3)) == (Move.DELETED, None)
    tally = carry_property(seed=266, scripts=150)
    assert sum(tally.values()) == 150 * (30 + 5), tally
    assert tally == CARRY_TALLY, sorted(tally.items(), key=str)


def selftest_repository():
    import io
    import tempfile
    with tempfile.TemporaryDirectory() as root:
        def write(path, content, newline=None):
            os.makedirs(os.path.dirname(os.path.join(root, path)) or root, exist_ok=True)
            with open(os.path.join(root, path), 'w', encoding='utf-8', newline=newline) as f:
                f.write(content)

        def commit(message, *paragraphs, allow_empty=False):
            git(root, 'add', '-A')
            git(root, '-c', 'user.name=t', '-c', 'user.email=t@t', 'commit', '-q', *(['--allow-empty'] if allow_empty
                                                                                     else []),
                '-m', message, *[a for p in paragraphs for a in ('-m', p)])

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
            '| seven | the verifier | `rs/core/src/a.rs:17` |',
            '| eight | `lang/go/core/d.go:2-6` |',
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
            (Check.IN_RANGE, 'rs/core/src/a.rs:16'), (Check.IN_RANGE, 'rs/core/src/a.rs:17'),
            (Check.IN_RANGE, 'lang/go/core/d.go:2-6'), (Check.IN_RANGE, 'rs/core/src/a.rs:11'),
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
        K = LineKind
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
        # added; p.md's line 4 renumbered, row six replaced by a new row citing a.rs:16, meaning the new 16, and row
        # seven reworded with its stale a.rs:17 left as it was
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
        head_p = [
            '| row | `rs/core/src/a.rs:5`, `:6` | `lang/scala/core/m/B.scala:7` | `C.java:2` |',
            '| two | `rs/core/src/a.rs:10` | `rs/core/src/gone.rs:3` | `rs/core/src/old.rs:4` |',
            'Prose `rs/core/src/a.rs:12-14` and',
            'then `:18`, edited `rs/core/src/a.rs:20`.',
            '| three | `lang/go/core/d.go:4` | `rs/core/src/a.rs:1, 3` | `kept.rs:2` |',
            '| four | `rs/core/src/later.rs:2` |',
            '| five | `:3` |',
            '| Added by this change, about something else | `rs/core/src/a.rs:16` |',
            '| seven | the verifier, now bounded | `rs/core/src/a.rs:17` |',
            '| eight | `lang/go/core/d.go:2-6` |',
            '',
        ]
        write('docs/p.md', '\n'.join(head_p))
        commit('head')
        assert changes_since(root, base)['lang/rust/core/src/kept.rs'] == Change(
            Status.RENAMED, 'lang/rust/other/src/kept.rs')
        run = follow(root, base)
        got = [(r.citation.doc, r.citation.text, r.outcome, pairing_of(r), moved_spans(r)) for r in run.results]
        U, S, W, X = Pairing.UNTOUCHED, Pairing.SAME_LINE, Pairing.REWORDED, Pairing.REPLACED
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
            ('docs/p.md', 'rs/core/src/a.rs:10', Follow.DELETED, U, ()),
            ('docs/p.md', 'rs/core/src/gone.rs:3', Follow.FILE_DELETED, U, ()),
            ('docs/p.md', 'rs/core/src/old.rs:4', Follow.FILE_MOVED, U, ()),
            ('docs/p.md', 'rs/core/src/a.rs:12-14', Follow.MOVED_AND_INSIDE_CHANGED, U, (Span(13, 16),)),
            ('docs/p.md', ':18', Follow.SHIFTED, S, (Span(20, 20),)),
            ('docs/p.md', 'rs/core/src/a.rs:20', Follow.EDITED, None, ()),
            ('docs/p.md', 'lang/go/core/d.go:4', Follow.MODIFIED, U, ()),
            ('docs/p.md', 'rs/core/src/a.rs:1, 3', Follow.SHIFTED, U, (Span(3, 3), Span(5, 5))),
            ('docs/p.md', 'kept.rs:2', Follow.UNCHANGED, U, ()),
            ('docs/p.md', 'rs/core/src/later.rs:2', Follow.UNRESOLVED_AT_BASE, U, ()),
            ('docs/p.md', ':3', Follow.ORPHAN, None, ()),
            ('docs/p.md', 'rs/core/src/a.rs:16', Follow.SHIFTED, X, (Span(18, 18),)),
            ('docs/p.md', 'rs/core/src/a.rs:17', Follow.SHIFTED, W, (Span(19, 19),)),
            ('docs/p.md', 'lang/go/core/d.go:2-6', Follow.INSIDE_CHANGED, U, ()),
            ('lang/rust/zk/README.md', 'core/src/a.rs:3', Follow.SHIFTED, U, (Span(5, 5),)),
            ('lang/rust/zk/README.md', 'edwards.rs:252-352', Follow.EXTERNAL, U, ()),
        ], got
        assert run.verdicts == ()
        confirm_6 = 'Citation-Confirmed: docs/p.md `:6` lang/rust/core/src/a.rs:6'
        confirm_10 = 'Citation-Confirmed: docs/p.md `rs/core/src/a.rs:10` lang/rust/core/src/a.rs:10'
        confirm_12 = 'Citation-Confirmed: docs/p.md `rs/core/src/a.rs:12-14` lang/rust/core/src/a.rs:12-14'
        confirm_17 = 'Citation-Confirmed: docs/p.md `rs/core/src/a.rs:17` lang/rust/core/src/a.rs:17'
        lines, failed = follow_report(run, base, in_actions=False)
        assert failed and lines == [
            'error: docs/added.md:1: `rs/core/src/nope.rs:1`: no such file',
            'error: docs/crlf.md:1: `rs/core/src/a.rs:8`: lang/rust/core/src/a.rs moved it to 10',
            'error: docs/crlf.md:1: `:9`: lang/rust/core/src/a.rs moved it to 11',
            'error: docs/crlf.md:2: `rs/core/src/a.rs:1`: lang/rust/core/src/a.rs moved it to 3',
            'error: docs/moved.md:1: `rs/core/src/a.rs:11`: lang/rust/core/src/a.rs moved it to 12',
            'error: docs/p.md:1: `rs/core/src/a.rs:5`: lang/rust/core/src/a.rs moved it to 7',
            'error: docs/p.md:1: `:6`: lang/rust/core/src/a.rs moved it to 8 and changed a cited line; re-point it '
            f'there; if it is still right, add the commit trailer {confirm_6}',
            'error: docs/p.md:1: `C.java:2`: lang/java/src/C.java moved it to 3',
            'error: docs/p.md:2: `rs/core/src/a.rs:10`: lang/rust/core/src/a.rs deleted or replaced a cited line; '
            f're-point it; if it is still right, add the commit trailer {confirm_10}',
            'error: docs/p.md:2: `rs/core/src/gone.rs:3`: lang/rust/core/src/gone.rs was deleted',
            'error: docs/p.md:2: `rs/core/src/old.rs:4`: lang/rust/core/src/old.rs moved to lang/rust/core/src/new.rs',
            'error: docs/p.md:3: `rs/core/src/a.rs:12-14`: lang/rust/core/src/a.rs moved it to 13-16 and changed lines '
            f'inside it; re-point it there; if it is still right, add the commit trailer {confirm_12}',
            'error: docs/p.md:4: `:18`: lang/rust/core/src/a.rs moved it to 20',
            'error: docs/p.md:5: `rs/core/src/a.rs:1, 3`: lang/rust/core/src/a.rs moved it to 3, 5',
            'error: docs/p.md:7: `:3`: no path before it in its table cell or paragraph',
            'error: docs/p.md:9: `rs/core/src/a.rs:17`: lang/rust/core/src/a.rs moved it to 19 (on a line this diff '
            f'reworded, so not rewritten: edit it); if it is still right, add the commit trailer {confirm_17}',
            'error: lang/rust/zk/README.md:1: `core/src/a.rs:3`: lang/rust/core/src/a.rs moved it to 5',
            'warning: docs/p.md:5: `lang/go/core/d.go:4`: lang/go/core/d.go changed a cited line; check that it still '
            'holds',
            'warning: docs/p.md:8: `rs/core/src/a.rs:16`: lang/rust/core/src/a.rs moved it to 18 (on a new line, '
            'unlike the one this diff replaced: not rewritten)',
            'warning: docs/p.md:10: `lang/go/core/d.go:2-6`: lang/go/core/d.go changed lines inside the cited range; '
            'check that it still holds',
            '3 edited, 1 external, 1 orphan, 1 unresolved at base, 2 unchanged, 11 shifted, 1 inside changed, '
            '1 moved and inside changed, 1 modified, 1 moved and modified, 1 deleted, 1 file deleted, 1 file moved',
            f'shifted citations are rewritten by: tools/docs/citations.py follow {base} --fix',
        ], lines
        lines, _ = follow_report(follow(root, base), base, in_actions=True)
        assert lines[1] == ('::error file=docs/crlf.md,line=1::docs/crlf.md:1: `rs/core/src/a.rs:8`: '
                            'lang/rust/core/src/a.rs moved it to 10'), lines[1]
        assert quietly(main, ['follow', base], cwd=root)[0] == 1

        # confirmations: two used, one naming other lines, one naming a citation that needs none, one malformed, one
        # withdrawn more often than confirmed, and one confirmed and withdrawn
        commit('confirm', '\n'.join([
            confirm_10, confirm_6,
            'Citation-Confirmed: docs/p.md `rs/core/src/a.rs:12-14` lang/rust/core/src/a.rs:12-15',
            'Citation-Confirmed: docs/p.md `lang/scala/core/m/B.scala:7` '
            'lang/scala/core/src/main/scala/xyz/kd5ujc/core/B.scala:7',
            'Citation-Confirmed: docs/p.md `C.java:9`',
            'Citation-Withdrawn: docs/p.md `C.java:2` lang/java/src/C.java:2',
            confirm_17, confirm_17.replace('Confirmed', 'Withdrawn'),
        ]), allow_empty=True)
        sha = git(root, 'rev-parse', 'HEAD').decode().strip()
        run = follow(root, base)
        confirmed = [(r.citation.text, r.confirmed.outcome, r.commits) for r in run.results
                     if r.outcome == Follow.CONFIRMED]
        assert confirmed == [(':6', Follow.MOVED_AND_MODIFIED, (sha,)), ('rs/core/src/a.rs:10', Follow.DELETED, (sha,))]
        p6, p10 = (next(r.citation for r in run.results if r.citation.doc == 'docs/p.md' and r.citation.text == t)
                   for t in (':6', 'rs/core/src/a.rs:10'))
        p12 = next(r for r in run.results if r.citation.text == 'rs/core/src/a.rs:12-14')
        claim = Claim
        a_rs = 'lang/rust/core/src/a.rs'
        assert run.verdicts == (
            MalformedTrailer(sha, 'Citation-Confirmed: docs/p.md `C.java:9`'),
            UsedClaim(claim('docs/p.md', 'rs/core/src/a.rs:10', a_rs, (Span(10, 10),)), (sha,), (p10,)),
            UsedClaim(claim('docs/p.md', ':6', a_rs, (Span(6, 6),)), (sha,), (p6,)),
            MismatchedClaim(claim('docs/p.md', 'rs/core/src/a.rs:12-14', a_rs, (Span(12, 15),)), (sha,),
                            ((p12.citation, p12.checked),)),
            UnusedClaim(claim('docs/p.md', 'lang/scala/core/m/B.scala:7',
                              'lang/scala/core/src/main/scala/xyz/kd5ujc/core/B.scala', (Span(7, 7),)), (sha,)),
            OverWithdrawn(claim('docs/p.md', 'C.java:2', 'lang/java/src/C.java', (Span(2, 2),)), (sha,)),
        ), run.verdicts
        lines, failed = follow_report(run, base, in_actions=False)
        s = sha[:8]
        assert failed and [ln for ln in lines if s in ln] == [
            f'error: {s}: not a claim: Citation-Confirmed: docs/p.md `C.java:9` (expected: Citation-Confirmed: '
            '<document> `<citation>` <path>:<lines>)',
            f'error: {s}: Citation-Confirmed: docs/p.md `rs/core/src/a.rs:12-14` lang/rust/core/src/a.rs:12-15 does '
            'not name what `rs/core/src/a.rs:12-14` resolves to: docs/p.md:3 is lang/rust/core/src/a.rs:12-14',
            f'error: {s}: Citation-Confirmed: docs/p.md `lang/scala/core/m/B.scala:7` '
            'lang/scala/core/src/main/scala/xyz/kd5ujc/core/B.scala:7 names no citation this change asks to confirm; '
            'take it back with Citation-Withdrawn: and the same claim',
            f'error: {s}: docs/p.md `C.java:2` lang/java/src/C.java:2 is withdrawn more often than confirmed',
            'confirmed: docs/p.md:1: `:6`: lang/rust/core/src/a.rs moved it to 8 and changed a cited line '
            f'(confirmed in {s})',
            'confirmed: docs/p.md:2: `rs/core/src/a.rs:10`: lang/rust/core/src/a.rs deleted or replaced a cited line '
            f'(confirmed in {s})',
        ], lines
        assert lines[-2].startswith('3 edited, ') and ', 2 confirmed' in lines[-2], lines[-2]
        # a run over what a merge brought in applies the confirmations, and does not judge them
        merged = follow(root, base, scope=Scope.MERGED)
        assert merged.results == run.results and merged.verdicts == run.verdicts
        lines, _ = follow_report(merged, base, in_actions=False)
        assert not [ln for ln in lines if ln.startswith(f'error: {s}')], lines
        assert quietly(main, ['follow', base, '--merged'], cwd=root)[0] == 1
        git(root, 'reset', '-q', '--soft', 'HEAD~1')

        fixed = follow(root, base, fix=True)
        assert [r.citation.text for r in fixed.results if is_fixed(r)] == [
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
        ] + head_p[5:])
        assert WorkTree(root).read('lang/rust/zk/README.md') == 'See `core/src/a.rs:5` and `edwards.rs:252-352`.\n'
        # once fixed, the rewritten citations are edits: a second run reports only what needs a person
        again = [(r.citation.text, r.outcome, severity(r)) for r in follow(root, base).results
                 if severity(r) != Severity.SILENT]
        assert again == [('rs/core/src/nope.rs:1', Follow.EDITED, Severity.ERROR),
                         (':6', Follow.MOVED_AND_MODIFIED, Severity.ERROR),
                         ('rs/core/src/a.rs:10', Follow.DELETED, Severity.ERROR),
                         ('rs/core/src/gone.rs:3', Follow.FILE_DELETED, Severity.ERROR),
                         ('rs/core/src/old.rs:4', Follow.FILE_MOVED, Severity.ERROR),
                         ('rs/core/src/a.rs:12-14', Follow.MOVED_AND_INSIDE_CHANGED, Severity.ERROR),
                         ('lang/go/core/d.go:4', Follow.MODIFIED, Severity.WARNING),
                         (':3', Follow.ORPHAN, Severity.ERROR),
                         ('rs/core/src/a.rs:16', Follow.SHIFTED, Severity.WARNING),
                         ('rs/core/src/a.rs:17', Follow.SHIFTED, Severity.ERROR),
                         ('lang/go/core/d.go:2-6', Follow.INSIDE_CHANGED, Severity.WARNING)], again
        # a row moved whole elsewhere in the document is carried and fixed; one edited while it moved is reported
        write('docs/p.md', '\n'.join([
            '# Moved', '',
            '| two | `rs/core/src/a.rs:10` | `rs/core/src/gone.rs:3` | `rs/core/src/old.rs:4` |', '',
            '| row | `rs/core/src/a.rs:5`, `:6` | `lang/scala/core/m/B.scala:7` | `C.java:2` |',
            '| three, edited | `lang/go/core/d.go:4` | `rs/core/src/a.rs:1, 3` | `kept.rs:2` |', '']))
        got = [(r.citation.text, r.outcome, pairing_of(r)) for r in follow(root, base).results
               if r.citation.doc == 'docs/p.md']
        assert got == [('rs/core/src/a.rs:10', Follow.DELETED, U), ('rs/core/src/gone.rs:3', Follow.FILE_DELETED, U),
                       ('rs/core/src/old.rs:4', Follow.FILE_MOVED, U), ('rs/core/src/a.rs:5', Follow.SHIFTED, S),
                       (':6', Follow.MOVED_AND_MODIFIED, S), ('lang/scala/core/m/B.scala:7', Follow.UNCHANGED, S),
                       ('C.java:2', Follow.SHIFTED, S), ('lang/go/core/d.go:4', Follow.MODIFIED, W),
                       ('rs/core/src/a.rs:1, 3', Follow.SHIFTED, W), ('kept.rs:2', Follow.UNCHANGED, W)], got
        # two base citations that mean the same, on lines the diff edited: neither is paired
        write('docs/p.md', '\n'.join(['| a | `C.java:5` |', '| b | `C.java:5` |', '']))
        commit('twice')
        write('lang/java/src/C.java', 'one\ntwo\n' + 'top\n' + numbered)
        write('docs/p.md', '\n'.join(['| a, edited | `C.java:5` |', '| b, edited | `C.java:5` |', '']))
        got = [(r.citation.text, r.outcome, pairing_of(r)) for r in follow(root, 'HEAD').results
               if r.citation.doc == 'docs/p.md']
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
        for args in (['nope'], ['follow', 'HEAD', '--fix', '--fix'], ['follow', 'HEAD', '--other'], ['pushed']):
            try:
                main(args, cwd=root)
            except Usage as failure:
                assert failure.args == tuple(args), failure
            else:
                raise AssertionError(('expected a usage refusal', args))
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
                                 text=True, env=outside_actions())
            return run.returncode, run.stdout, run.stderr

        assert script('check')[:2] == (0, '9 citations in 2 documents, 8 outside the repository, 0 failing\n'), \
            script('check')
        assert script('follow', 'HEAD')[0] == 0
        assert script('follow', 'HEAD', '--merged', '--fix')[0] == 0
        write('docs/p.md', '| broken | `C.java:99` |\n')
        assert script('check')[0] == 1
        assert script('follow', 'no-such-revision')[0] == 1 and 'refused: UnknownRevision' in script(
            'follow', 'no-such-revision')[2]
        assert script('nope')[0] == 1 and script('nope')[2].startswith('citations.py check')


def selftest_pushed():
    import tempfile
    with tempfile.TemporaryDirectory() as d:
        origin, work, other = (os.path.join(d, n) for n in ('origin.git', 'work', 'other'))
        git(d, 'init', '-q', '--bare', '-b', 'main', origin)
        git(d, 'clone', '-q', origin, work)
        git(d, 'clone', '-q', origin, other)

        def commit(root, message, *parents_from):
            with open(os.path.join(root, 'f.md'), 'a') as f:
                f.write(f'{message}\n')
            git(root, 'add', '-A')
            git(root, '-c', 'user.name=t', '-c', 'user.email=t@t', 'commit', '-q', '-m', message)
            return git(root, 'rev-parse', 'HEAD').decode().strip()

        zero = '0' * 40
        root_commit = commit(work, 'one')
        assert push_plan(work, zero) == PushPlan(Before.NONE, ())
        two = commit(work, 'two')
        assert push_plan(work, zero) == PushPlan(Before.NONE, (root_commit,))
        assert push_plan(work, root_commit) == PushPlan(Before.PRESENT, (root_commit,))
        git(work, 'checkout', '-q', '-b', 'side', root_commit)
        side = commit(work, 'side')
        git(work, 'checkout', '-q', 'main')
        git(work, '-c', 'user.name=t', '-c', 'user.email=t@t', 'merge', '-q', '--no-ff', '-X', 'theirs', '-m', 'merge',
            'side')
        assert push_plan(work, two) == PushPlan(Before.PRESENT, (two, side))
        git(work, 'push', '-q', 'origin', 'main', 'side')
        # a commit only the remote has is fetched; one it does not have is reported, and the merge's parents followed
        git(other, 'pull', '-q', 'origin', 'main')
        git(other, 'checkout', '-q', '-b', 'elsewhere')
        elsewhere = commit(other, 'elsewhere')
        git(other, 'push', '-q', 'origin', 'elsewhere')
        assert commit_of(work, elsewhere) is None
        assert push_plan(work, elsewhere) == PushPlan(Before.FETCHED, (elsewhere, two, side))
        assert push_plan(work, '1' * 40) == PushPlan(Before.NOT_ON_REMOTE, (two, side))
        # a remote that does not answer fails the run
        git(work, 'remote', 'set-url', 'origin', os.path.join(d, 'missing.git'))
        try:
            push_plan(work, '2' * 40)
        except RemoteUnreachable as failure:
            assert failure.revision == '2' * 40 and failure.fetch.status != 0 and failure.listing.status != 0, failure
        else:
            raise AssertionError('expected an unreachable remote')
        out = subprocess.run([sys.executable, os.path.abspath(__file__), 'pushed', two], cwd=work, capture_output=True,
                             text=True, env=outside_actions())
        assert out.returncode == 0 and out.stdout.split('\n')[0] == 'note: the commit before the push is here', out
        assert [ln for ln in out.stdout.split('\n') if ln.startswith('follow ')] == [
            f'follow {two} --merged', f'follow {side} --merged'], out.stdout
        out = subprocess.run([sys.executable, os.path.abspath(__file__), 'pushed', '3' * 40], cwd=work,
                             capture_output=True, text=True, env=outside_actions())
        assert out.returncode == 1 and 'refused: RemoteUnreachable' in out.stderr, out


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
