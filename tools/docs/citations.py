#!/usr/bin/env python3
"""Line citations in the repository's tracked Markdown: check them, and carry them through a diff.

A citation is a code span holding a path and lines, `path:N`, `path:N-M` or `path:N-M, K`. A bare `:N` continues the
path last cited in its scope: a table cell, or a prose paragraph or list item. Paths may use `parity.md`'s shorthand:
`rs/` is `lang/rust/`, `ts/` is `lang/ts/packages/`, and `[lang/scala/]<module>/m/` or `/t/` is the module's
`src/main/scala/xyz/kd5ujc/<module>/` or `src/test/...`. Otherwise a path is taken from the repository root, then
from the citing document's directory and each directory above it, and a bare file name is the one tracked file of
that name. A citation of code outside the repository is listed in EXTERNAL, exactly, and is never resolved.

  check          every cited file exists, and every cited line is in it.
  follow <base>  every citation the diff from <base> to the working tree did not edit, into a file that diff changed,
                 is carried through that file's diff. A cited line that only moved is reported as shifted, and
                 --fix rewrites its number. A cited line the diff deleted, or a file it deleted or moved, is an error
                 for a person to resolve, as is a cited line it changed where the lines around it moved; a cited line
                 it changed in place is a warning to confirm. Editing a citation's text confirms it, so the next run
                 no longer reports it.

usage: citations.py check | citations.py follow <base> [--fix] | citations.py --selftest
"""
import enum
import os
import re
import subprocess
import sys
from dataclasses import dataclass, field

# Citations of code that is not in this repository: (document, the citation's text), each exactly once.
EXTERNAL = frozenset({
    ('lang/rust/zk/README.md', 'edwards.rs:252-352'),
    ('lang/rust/zk/README.md', 'edwards.rs:247-248'),
    ('lang/rust/zk/README.md', 'ecdsa/projective.rs:137-169'),
    ('lang/rust/zk/README.md', 'recovery.rs:320'),
    ('lang/rust/zk/README.md', 'recovery.rs:322-331'),
    ('lang/rust/zk/README.md', 'arith.rs:202-220'),
    ('lang/rust/zk/README.md', 'fp2.rs:238-251, 703'),
    ('lang/rust/zk/README.md', 'state.rs:51-61'),
})

PREFIXES = (('rs/', 'lang/rust/'), ('ts/', 'lang/ts/packages/'))
SCALA = re.compile(r'(?:lang/scala/)?([a-z][a-z0-9-]*)/([mt])/(.+)')
SCALA_ROOTS = {'m': 'main', 't': 'test'}

SPANS = r'\d+(?:-\d+)?(?:, \d+(?:-\d+)?)*'
TOKEN = re.compile(r'`(?:([A-Za-z0-9_./-]*[A-Za-z0-9_-]\.[A-Za-z][A-Za-z0-9]*)|)(:(' + SPANS + r'))`')
FENCE = re.compile(r'\s*(```|~~~)')
LIST_ITEM = re.compile(r'\s*(?:[-*+]|\d+[.)])\s')
HEADING = re.compile(r'\s*#')
CELL_BAR = re.compile(r'(?<!\\)\|')
HUNK = re.compile(rb'^@@ -(\d+)(?:,(\d+))? \+(\d+)(?:,(\d+))? @@', re.M)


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


class Usage(ToolFailure):
    pass


def git(root, *args, ok=(0,)):
    command = ('git', '-C', root) + args
    run = subprocess.run(command, capture_output=True)
    if run.returncode not in ok:
        raise GitFailed(command, run.returncode, run.stderr)
    return run.stdout


# ---------------------------------------------------------------------------------------------------------------------
# Parsing

@dataclass(frozen=True)
class Span:
    first: int
    last: int

    def render(self):
        return str(self.first) if self.first == self.last else f'{self.first}-{self.last}'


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
        return f'{self.path or ""}:{", ".join(s.render() for s in self.spans)}'

    @property
    def effective(self):
        return self.path if self.path is not None else self.inherited

    @property
    def key(self):
        """What the citation means as written: its path in force and its lines."""
        return self.effective, self.spans

    def where(self):
        return f'{self.doc}:{self.line}: `{self.text}`'


def spans_of(text):
    spans = []
    for part in text.split(', '):
        first, _, last = part.partition('-')
        spans.append(Span(int(first), int(last or first)))
    return tuple(spans)


def parse(doc, text):
    """Every citation in a document, in order, with the path a bare `:N` continues."""
    citations = []
    in_fence = False
    scope = None  # the path in force in the current prose block
    for number, line in enumerate(text.split('\n'), 1):
        if FENCE.match(line):
            in_fence = not in_fence
            scope = None
            continue
        if in_fence or not line.strip() or HEADING.match(line):
            scope = None
            continue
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
        if LIST_ITEM.match(line):
            scope = None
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


class WorkTree(Tree):
    def __init__(self, root):
        listed = git(root, 'ls-files', '-z', '--cached', '--others', '--exclude-standard')
        super().__init__(p for p in listed.decode().split('\0') if p and os.path.isfile(os.path.join(root, p)))
        self.root = root
        self.counts = {}

    def read(self, path):
        with open(os.path.join(self.root, path), encoding='utf-8') as f:
            return f.read()

    def line_count(self, path):
        if path not in self.counts:
            with open(os.path.join(self.root, path), 'rb') as f:
                data = f.read()
            self.counts[path] = data.count(b'\n') + (0 if data.endswith(b'\n') or not data else 1)
        return self.counts[path]


class RevTree(Tree):
    def __init__(self, root, revision):
        super().__init__(p for p in git(root, 'ls-tree', '-r', '-z', '--name-only', revision).decode().split('\0') if p)
        self.root = root
        self.revision = revision

    def read(self, path):
        return git(self.root, 'show', f'{self.revision}:{path}').decode('utf-8')


# ---------------------------------------------------------------------------------------------------------------------
# Resolution

class Rule(enum.Enum):
    """How a cited path was found."""
    SHORTHAND = enum.auto()   # rs/, ts/ or a Scala module's m/ or t/
    ROOT = enum.auto()        # from the repository root
    ANCESTOR = enum.auto()    # from the citing document's directory or one above it
    FILE_NAME = enum.auto()   # the one tracked file of that name


class Unresolved(enum.Enum):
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
    return (citation.doc, citation.text) in EXTERNAL


# ---------------------------------------------------------------------------------------------------------------------
# check

class Check(enum.Enum):
    IN_RANGE = enum.auto()
    EXTERNAL = enum.auto()
    ORPHAN = enum.auto()           # a bare `:N` with no path before it in its scope
    MISSING_FILE = enum.auto()
    AMBIGUOUS_NAME = enum.auto()
    REVERSED_SPAN = enum.auto()    # N-M with M < N
    PAST_END = enum.auto()         # a line 0 or past the file's last line
    UNUSED_EXTERNAL = enum.auto()  # an EXTERNAL entry no document cites (its citation is the entry itself)


CHECK_FAILS = {
    Check.IN_RANGE: False, Check.EXTERNAL: False, Check.ORPHAN: True, Check.MISSING_FILE: True,
    Check.AMBIGUOUS_NAME: True, Check.REVERSED_SPAN: True, Check.PAST_END: True, Check.UNUSED_EXTERNAL: True,
}
assert set(CHECK_FAILS) == set(Check)


@dataclass(frozen=True)
class Checked:
    citation: Citation
    outcome: Check
    path: object = None   # the resolved file, when there is one
    detail: tuple = ()    # PAST_END: (the file's line count,); AMBIGUOUS_NAME: the candidates


def check_citation(tree, citation):
    if citation.effective is None:
        return Checked(citation, Check.ORPHAN)
    if external(citation):
        return Checked(citation, Check.EXTERNAL)
    found = resolve(tree, citation.doc, citation.effective)
    if isinstance(found, NotResolved):
        failure = {Unresolved.MISSING: Check.MISSING_FILE, Unresolved.AMBIGUOUS: Check.AMBIGUOUS_NAME}[found.reason]
        return Checked(citation, failure, None, found.candidates)
    if any(s.last < s.first for s in citation.spans):
        return Checked(citation, Check.REVERSED_SPAN, found.path)
    count = tree.line_count(found.path)
    if any(s.first < 1 or s.last > count for s in citation.spans):
        return Checked(citation, Check.PAST_END, found.path, (count,))
    return Checked(citation, Check.IN_RANGE, found.path)


def documents(tree):
    return sorted(p for p in tree.files if p.endswith('.md'))


def check(tree):
    results = []
    for doc in documents(tree):
        results.extend(check_citation(tree, c) for c in parse(doc, tree.read(doc)))
    cited = {(r.citation.doc, r.citation.text) for r in results if r.outcome == Check.EXTERNAL}
    for doc, text in sorted(EXTERNAL - cited):
        results.append(Checked(Citation(doc, 0, 0, 0, None, None, ()), Check.UNUSED_EXTERNAL, None, (text,)))
    return results


def render_check(r):
    c = r.citation
    rendered = {
        Check.IN_RANGE: lambda: f'{c.where()}: {r.path}',
        Check.EXTERNAL: lambda: f'{c.where()}: outside the repository',
        Check.ORPHAN: lambda: f'{c.where()}: no path before it in its table cell or paragraph',
        Check.MISSING_FILE: lambda: f'{c.where()}: no such file',
        Check.AMBIGUOUS_NAME: lambda: f'{c.where()}: several files have that name: {", ".join(r.detail)}',
        Check.REVERSED_SPAN: lambda: f'{c.where()}: a span ends before it starts',
        Check.PAST_END: lambda: f'{c.where()}: {r.path} has {r.detail[0]} lines',
        Check.UNUSED_EXTERNAL: lambda: f'{c.doc}: EXTERNAL lists `{r.detail[0]}`, which it does not cite',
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
    MODIFIED = enum.auto()   # a cited line changed, or a line was added inside the span
    DELETED = enum.auto()    # every changed cited line was removed with nothing in its place


MOVE_ORDER = (Move.KEPT, Move.SHIFTED, Move.MODIFIED, Move.DELETED)
assert set(MOVE_ORDER) == set(Move)


def substantive(line):
    return any(ch.isalnum() for ch in line.decode('utf-8', 'replace'))


def carry(hunks, span):
    """
    A span's place after the diff: (Move, the new span or None). A MODIFIED span has a place only when every hunk
    touching it rewrote its lines one for one, so the same lines, edited, are where the lines before them put them.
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
        at = [i for i, line in enumerate(h.new_lines) if line == cited]
        if substantive(cited) and len(at) == 1:
            moved = h.new_start + at[0]
            return (Move.KEPT if moved == span.first else Move.SHIFTED), Span(moved, moved)
    one_for_one = all(h.old_count == h.new_count for h in touching)
    return Move.MODIFIED, (Span(span.first + delta, span.last + delta) if one_for_one else None)


class Follow(enum.Enum):
    EDITED = enum.auto()               # the diff wrote this citation: confirmed as written
    EXTERNAL = enum.auto()
    UNRESOLVED_AT_BASE = enum.auto()   # it named no file at the base: check reports it if it still names none
    UNCHANGED = enum.auto()            # its file, or its lines, did not move
    SHIFTED = enum.auto()              # its lines moved, unchanged: --fix rewrites the numbers
    MODIFIED = enum.auto()             # a cited line changed in place: confirm it (edit it if it needs a new number)
    MOVED_AND_MODIFIED = enum.auto()   # a cited line changed and its span moved or changed size: place it by hand
    DELETED = enum.auto()              # a cited line is gone
    FILE_DELETED = enum.auto()
    FILE_MOVED = enum.auto()           # the diff moved its file, and its path no longer names the new one


class Severity(enum.Enum):
    SILENT = enum.auto()
    WARNING = enum.auto()   # reported; the run passes
    ERROR = enum.auto()     # reported; the run fails


FOLLOW_SEVERITY = {
    Follow.EDITED: Severity.SILENT, Follow.EXTERNAL: Severity.SILENT, Follow.UNRESOLVED_AT_BASE: Severity.SILENT,
    Follow.UNCHANGED: Severity.SILENT, Follow.SHIFTED: Severity.ERROR, Follow.MODIFIED: Severity.WARNING,
    Follow.MOVED_AND_MODIFIED: Severity.ERROR,
    Follow.DELETED: Severity.ERROR, Follow.FILE_DELETED: Severity.ERROR, Follow.FILE_MOVED: Severity.ERROR,
}
assert set(FOLLOW_SEVERITY) == set(Follow)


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
    new_path: object


@dataclass(frozen=True)
class Followed:
    citation: Citation            # as written now
    outcome: Follow
    base: object = None           # the citation it was at the base, when the diff did not edit it
    path: object = None           # its file at the base
    spans: tuple = ()             # the carried spans, where its file still has them
    fixed: bool = False
    moved_to: object = None       # FILE_MOVED: the file's new path
    placed: bool = False          # MOVED_AND_MODIFIED: whether every span has a place after the diff (spans)


def changes_since(root, base):
    raw = git(root, 'diff', '--name-status', '-z', '-M', '--no-ext-diff', base).decode().split('\0')
    changes, i = {}, 0
    while i < len(raw) and raw[i]:
        letter = raw[i][0]
        try:
            status = Status(letter)
        except ValueError:
            raise UnexpectedStatus(raw[i], raw[i + 1]) from None
        if status == Status.RENAMED:
            changes[raw[i + 1]] = Change(status, raw[i + 2])
            i += 3
        else:
            changes[raw[i + 1]] = Change(status, raw[i + 1])
            i += 2
    return changes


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


def pair(base_citations, now_citations, doc_hunks):
    """Each citation now, with the one it was at the base if the diff did not edit it."""
    base_by_line, now_by_line = {}, {}
    for c in base_citations:
        base_by_line.setdefault(c.line, []).append(c)
    for c in now_citations:
        now_by_line.setdefault(c.line, []).append(c)
    pairs = {}
    in_hunk_new, in_hunk_old = {}, {}
    for index, h in enumerate(doc_hunks):
        for n in range(h.new_start, h.new_start + h.new_count):
            in_hunk_new[n] = index
        for n in range(h.old_start, h.old_start + h.old_count):
            in_hunk_old[n] = index
    # lines the diff did not touch: the same citations, in the same order, unless a path they continue changed
    for line, now in now_by_line.items():
        if line in in_hunk_new:
            continue
        for a, b in zip(base_by_line.get(old_line_of(doc_hunks, line), []), now):
            if a.key == b.key:
                pairs[b] = a
    # lines the diff touched: match by meaning, within the same hunk first, then anywhere in the diff (a moved row)
    pool = [c for c in base_citations if c.line in in_hunk_old]
    taken = set()
    fresh = [c for c in now_citations if c.line in in_hunk_new]
    for same_hunk in (True, False):
        for b in fresh:
            if b in pairs:
                continue
            for i, a in enumerate(pool):
                if i in taken or a.key != b.key:
                    continue
                if same_hunk and in_hunk_old[a.line] != in_hunk_new[b.line]:
                    continue
                pairs[b] = a
                taken.add(i)
                break
    return pairs


def follow(root, base, fix=False):
    try:
        git(root, 'rev-parse', '--verify', '--quiet', f'{base}^{{commit}}')
    except GitFailed as failure:
        raise UnknownRevision(base, failure) from None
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
        if base_doc not in base_tree.files or added:
            results.extend(Followed(c, Follow.EDITED) for c in now)
            continue
        was = parse(base_doc, base_tree.read(base_doc))
        doc_hunks = file_hunks(root, base, base_doc, doc) if base_doc in changes else []
        pairs = pair(was, now, doc_hunks)
        doc_results = []
        for c in now:
            a = pairs.get(c)
            doc_results.append(Followed(c, Follow.EDITED) if a is None else follow_one(
                root, base, base_tree, now_tree, changes, hunks, c, a))
        if fix:
            doc_results = rewrite(root, doc, text, doc_results)
        results.extend(doc_results)
    return results


def follow_one(root, base, base_tree, now_tree, changes, hunks, citation, was):
    if external(citation):
        return Followed(citation, Follow.EXTERNAL, was)
    at_base = resolve(base_tree, was.doc, was.effective)
    if isinstance(at_base, NotResolved):
        return Followed(citation, Follow.UNRESOLVED_AT_BASE, was)
    path = at_base.path
    change = changes.get(path)
    if change is None:
        return Followed(citation, Follow.UNCHANGED, was, path)
    if change.status == Status.DELETED:
        return Followed(citation, Follow.FILE_DELETED, was, path)
    now = resolve(now_tree, citation.doc, citation.effective)
    if isinstance(now, NotResolved) or now.path != change.new_path:
        return Followed(citation, Follow.FILE_MOVED, was, path, moved_to=change.new_path)
    if path not in hunks:
        hunks[path] = file_hunks(root, base, path, change.new_path)
    moves = [carry(hunks[path], s) for s in was.spans]
    worst = max((m for m, _ in moves), key=MOVE_ORDER.index)
    in_place = all(new == old for (_, new), old in zip(moves, was.spans))
    outcome = {Move.KEPT: Follow.UNCHANGED, Move.SHIFTED: Follow.SHIFTED,
               Move.MODIFIED: Follow.MODIFIED if in_place else Follow.MOVED_AND_MODIFIED,
               Move.DELETED: Follow.DELETED}[worst]
    carried = tuple(new if new is not None else old for (_, new), old in zip(moves, was.spans))
    placed = all(new is not None for _, new in moves)
    return Followed(citation, outcome, was, path, carried, placed=placed)


def rewrite(root, doc, text, results):
    """Rewrites every SHIFTED citation's numbers in place."""
    lines = text.split('\n')
    fixed = []
    for r in sorted(results, key=lambda r: (r.citation.line, -r.citation.start)):
        if r.outcome != Follow.SHIFTED:
            fixed.append(r)
            continue
        c = r.citation
        line = lines[c.line - 1]
        lines[c.line - 1] = (line[:c.start] + f'{c.path or ""}:{", ".join(s.render() for s in r.spans)}'
                             + line[c.end:])
        fixed.append(Followed(c, r.outcome, r.base, r.path, r.spans, True))
    if any(r.fixed for r in fixed):
        with open(os.path.join(root, doc), 'w', encoding='utf-8') as f:
            f.write('\n'.join(lines))
    fixed.sort(key=lambda r: (r.citation.line, r.citation.start))
    return fixed


def render_follow(r):
    c = r.citation
    spans = ', '.join(s.render() for s in r.spans)  # the carried lines, where the outcome has them
    rendered = {
        Follow.EDITED: lambda: f'{c.where()}: edited',
        Follow.EXTERNAL: lambda: f'{c.where()}: outside the repository',
        Follow.UNRESOLVED_AT_BASE: lambda: f'{c.where()}: named no file at the base',
        Follow.UNCHANGED: lambda: f'{c.where()}: unchanged',
        Follow.SHIFTED: lambda: f'{c.where()}: {r.path} moved it to {spans}' + (' (fixed)' if r.fixed else ''),
        Follow.MODIFIED: lambda: f'{c.where()}: {r.path} changed a cited line; confirm it',
        Follow.MOVED_AND_MODIFIED: lambda: (f'{c.where()}: {r.path} moved it to {spans} and changed a cited line; '
                                            'confirm it there' if r.placed else
                                            f'{c.where()}: {r.path} changed a cited line and moved the lines around '
                                            'it; place it by hand'),
        Follow.DELETED: lambda: f'{c.where()}: {r.path} deleted a cited line',
        Follow.FILE_DELETED: lambda: f'{c.where()}: {r.path} was deleted',
        Follow.FILE_MOVED: lambda: f'{c.where()}: {r.path} moved to {r.moved_to}',
    }
    assert set(rendered) == set(Follow)
    return rendered[r.outcome]()


# ---------------------------------------------------------------------------------------------------------------------
# Entry

def repository_root():
    return git('.', 'rev-parse', '--show-toplevel').decode().strip()


def run_check(root):
    results = check(WorkTree(root))
    failures = [r for r in results if CHECK_FAILS[r.outcome]]
    for r in failures:
        print(render_check(r))
    counts = {}
    for r in results:
        counts[r.citation.doc] = counts.get(r.citation.doc, 0) + (r.outcome != Check.UNUSED_EXTERNAL)
    external_count = sum(r.outcome == Check.EXTERNAL for r in results)
    print(f'{sum(counts.values())} citations in {len(counts)} documents, {external_count} outside the repository, '
          f'{len(failures)} failing')
    return 1 if failures else 0


ANNOTATION = {Severity.WARNING: 'warning', Severity.ERROR: 'error'}


def follow_report(results, base, in_actions):
    """The lines a follow run prints, and whether it fails."""
    lines = [render_follow(r) for r in results if r.fixed]
    failing = [r for r in results if FOLLOW_SEVERITY[r.outcome] == Severity.ERROR and not r.fixed]
    reported = failing + [r for r in results if FOLLOW_SEVERITY[r.outcome] == Severity.WARNING]
    for r in reported:
        word = ANNOTATION[FOLLOW_SEVERITY[r.outcome]]
        prefix = f'::{word} file={r.citation.doc},line={r.citation.line}::' if in_actions else f'{word}: '
        lines.append(prefix + render_follow(r))
    tally = {}
    for r in results:
        tally[r.outcome] = tally.get(r.outcome, 0) + 1
    lines.append(', '.join(f'{tally[o]} {o.name.lower().replace("_", " ")}' for o in Follow if o in tally)
                 or 'no citations')
    if any(r.outcome == Follow.SHIFTED for r in failing):
        lines.append(f'shifted citations are rewritten by: tools/docs/citations.py follow {base} --fix')
    return lines, bool(failing)


def run_follow(root, base, fix):
    lines, failed = follow_report(follow(root, base, fix), base, os.environ.get('GITHUB_ACTIONS') == 'true')
    print('\n'.join(lines))
    return 1 if failed else 0


def main(args):
    if args == ['check']:
        return run_check(repository_root())
    if len(args) in (2, 3) and args[0] == 'follow' and args[2:] in ([], ['--fix']):
        return run_follow(repository_root(), args[1], args[2:] == ['--fix'])
    raise Usage(args)


# ---------------------------------------------------------------------------------------------------------------------
# selftest

def selftest():
    import tempfile
    # parsing: cells, prose continuations, list items, fences, shorthand and ranges
    text = '\n'.join([
        '| row | `rs/a/src/x.rs:3`, `:5` | `:7` | `ts/b/src/y.ts:2-4` and `:9` |',
        'Prose `lang/scala/core/m/Z.scala:1` and',
        'on the next line `:2`.',
        '- item `:4`',
        '```',
        '`rs/a/src/x.rs:99`',
        '```',
        '`fp2.rs:238-251, 703` `I[0:32] < n` `xyz.kd5ujc:dilf4s-java:0.1.0` `127.0.0.1:80` `a\\|b.rs:1`',
    ])
    got = [(c.line, c.text, c.inherited) for c in parse('d.md', text)]
    assert got == [(1, 'rs/a/src/x.rs:3', None), (1, ':5', 'rs/a/src/x.rs'), (1, ':7', None),
                   (1, 'ts/b/src/y.ts:2-4', None), (1, ':9', 'ts/b/src/y.ts'),
                   (2, 'lang/scala/core/m/Z.scala:1', None), (3, ':2', 'lang/scala/core/m/Z.scala'), (4, ':4', None),
                   (8, 'fp2.rs:238-251, 703', None)], got
    assert parse('d.md', text)[-1].spans == (Span(238, 251), Span(703, 703))
    assert [(c.start, c.end) for c in parse('d.md', 'x `a.rs:12` `:3`')] == [(3, 10), (13, 15)]
    assert expand('rs/core/src/cbor.rs') == 'lang/rust/core/src/cbor.rs'
    assert expand('ts/core/src/bytes.ts') == 'lang/ts/packages/core/src/bytes.ts'
    assert expand('crypto/m/keys/Bip39.scala') == 'lang/scala/crypto/src/main/scala/xyz/kd5ujc/crypto/keys/Bip39.scala'
    assert expand('lang/scala/jlvm/t/A.scala') == 'lang/scala/jlvm/src/test/scala/xyz/kd5ujc/jlvm/A.scala'
    assert expand('lang/go/core/codec.go') is None

    # hunks and carrying
    diff = b'@@ -2,0 +3,2 @@\n+n1\n+n2\n@@ -5 +7 @@\n-old\n+new\n@@ -8,2 +9,0 @@\n-d1\n-d2\n@@ -12 +12,2 @@\n-fn a()\n+x\n+fn a()\n'
    hs = hunks_of(diff)
    assert hs[0] == Hunk(2, 0, 3, 2, (), (b'n1', b'n2')), hs
    assert [(h.old_start, h.old_count, h.new_start, h.new_count) for h in hs] == [(2, 0, 3, 2), (5, 1, 7, 1),
                                                                                  (8, 2, 9, 0), (12, 1, 12, 2)]
    cases = [(Span(1, 1), (Move.KEPT, Span(1, 1))), (Span(2, 2), (Move.KEPT, Span(2, 2))),
             (Span(3, 3), (Move.SHIFTED, Span(5, 5))), (Span(5, 5), (Move.MODIFIED, Span(7, 7))),
             (Span(6, 6), (Move.SHIFTED, Span(8, 8))), (Span(8, 8), (Move.DELETED, None)),
             (Span(10, 11), (Move.KEPT, Span(10, 11))), (Span(12, 12), (Move.SHIFTED, Span(13, 13))),
             (Span(2, 3), (Move.MODIFIED, None)), (Span(3, 4), (Move.SHIFTED, Span(5, 6))),
             (Span(13, 13), (Move.SHIFTED, Span(14, 14))), (Span(4, 5), (Move.MODIFIED, Span(6, 7))),
             (Span(5, 8), (Move.DELETED, None)), (Span(11, 12), (Move.MODIFIED, None))]
    in_place = hunks_of(b'@@ -4 +4 @@\n-a\n+b\n')
    assert carry(in_place, Span(4, 4)) == (Move.MODIFIED, Span(4, 4)), carry(in_place, Span(4, 4))
    for span, expected in cases:
        assert carry(hs, span) == expected, (span, carry(hs, span), expected)

    with tempfile.TemporaryDirectory() as root:
        def write(path, content):
            os.makedirs(os.path.dirname(os.path.join(root, path)) or root, exist_ok=True)
            with open(os.path.join(root, path), 'w', encoding='utf-8') as f:
                f.write(content)

        def commit(message):
            git(root, 'add', '-A')
            git(root, '-c', 'user.name=t', '-c', 'user.email=t@t', 'commit', '-q', '-m', message)

        git(root, 'init', '-q', '-b', 'main')
        numbered = ''.join(f'line {i}\n' for i in range(1, 21))
        write('lang/rust/core/src/a.rs', numbered)
        write('lang/rust/core/src/gone.rs', ''.join(f'gone {i}\n' for i in range(1, 21)))
        write('lang/rust/core/src/old.rs', numbered)
        write('lang/scala/core/src/main/scala/xyz/kd5ujc/core/B.scala', numbered)
        write('lang/java/src/C.java', numbered)
        write('lang/go/core/d.go', numbered)
        write('lang/rust/zk/README.md', 'See `core/src/a.rs:3` and `edwards.rs:252-352`.\n')
        write('docs/p.md', '\n'.join([
            '| row | `rs/core/src/a.rs:5`, `:6` | `lang/scala/core/m/B.scala:7` | `C.java:2` |',
            '| two | `rs/core/src/a.rs:10` | `rs/core/src/gone.rs:3` | `rs/core/src/old.rs:4` |',
            'Prose `rs/core/src/a.rs:12-14` and',
            'then `:18`, edited `rs/core/src/a.rs:19`.',
            '| three | `lang/go/core/d.go:4` |',
            '',
        ]))
        commit('base')
        base = git(root, 'rev-parse', 'HEAD').decode().strip()
        tree = WorkTree(root)
        checked = [(r.citation.text, r.outcome, r.path) for r in check(tree)]
        assert checked == [
            ('rs/core/src/a.rs:5', Check.IN_RANGE, 'lang/rust/core/src/a.rs'),
            (':6', Check.IN_RANGE, 'lang/rust/core/src/a.rs'),
            ('lang/scala/core/m/B.scala:7', Check.IN_RANGE, 'lang/scala/core/src/main/scala/xyz/kd5ujc/core/B.scala'),
            ('C.java:2', Check.IN_RANGE, 'lang/java/src/C.java'),
            ('rs/core/src/a.rs:10', Check.IN_RANGE, 'lang/rust/core/src/a.rs'),
            ('rs/core/src/gone.rs:3', Check.IN_RANGE, 'lang/rust/core/src/gone.rs'),
            ('rs/core/src/old.rs:4', Check.IN_RANGE, 'lang/rust/core/src/old.rs'),
            ('rs/core/src/a.rs:12-14', Check.IN_RANGE, 'lang/rust/core/src/a.rs'),
            (':18', Check.IN_RANGE, 'lang/rust/core/src/a.rs'),
            ('rs/core/src/a.rs:19', Check.IN_RANGE, 'lang/rust/core/src/a.rs'),
            ('lang/go/core/d.go:4', Check.IN_RANGE, 'lang/go/core/d.go'),
            ('core/src/a.rs:3', Check.IN_RANGE, 'lang/rust/core/src/a.rs'),
            ('edwards.rs:252-352', Check.EXTERNAL, None),
        ] + [(':', Check.UNUSED_EXTERNAL, None)] * (len(EXTERNAL) - 1), checked
        assert [r.detail for r in check(tree) if r.outcome == Check.UNUSED_EXTERNAL] == [
            (t,) for d, t in sorted(EXTERNAL) if t != 'edwards.rs:252-352']
        assert check_citation(tree, parse('docs/p.md', '`rs/core/src/a.rs:21`')[0]).outcome == Check.PAST_END
        assert check_citation(tree, parse('docs/p.md', '`rs/core/src/a.rs:0`')[0]).outcome == Check.PAST_END
        assert check_citation(tree, parse('docs/p.md', '`rs/core/src/a.rs:20`')[0]).outcome == Check.IN_RANGE
        assert check_citation(tree, parse('docs/p.md', '`rs/core/src/a.rs:4-3`')[0]).outcome == Check.REVERSED_SPAN
        assert check_citation(tree, parse('docs/p.md', '`rs/core/src/nope.rs:1`')[0]).outcome == Check.MISSING_FILE
        assert check_citation(tree, parse('docs/p.md', '| `:1` |')[0]).outcome == Check.ORPHAN
        write('lang/other/C.java', numbered)
        ambiguous = check_citation(WorkTree(root), parse('docs/p.md', '`C.java:1`')[0])
        assert (ambiguous.outcome, ambiguous.detail) == (
            Check.AMBIGUOUS_NAME, ('lang/java/src/C.java', 'lang/other/C.java')), ambiguous
        os.remove(os.path.join(root, 'lang/other/C.java'))

        # the diff: two lines added at the top of a.rs, line 6 changed, line 10 deleted, a line added inside 12-14;
        # gone.rs deleted, old.rs renamed, B.scala untouched, C.java's line 2 moved by its own hunk
        a = numbered.split('\n')
        a = ['new 1', 'new 2'] + a[:5] + ['line 6 changed'] + a[6:9] + a[10:12] + ['inside'] + a[12:]
        write('lang/rust/core/src/a.rs', '\n'.join(a))
        os.remove(os.path.join(root, 'lang/rust/core/src/gone.rs'))
        os.rename(os.path.join(root, 'lang/rust/core/src/old.rs'), os.path.join(root, 'lang/rust/core/src/new.rs'))
        write('lang/java/src/C.java', 'top\n' + numbered)
        write('lang/go/core/d.go', numbered.replace('line 4\n', 'line 4 changed\n'))
        write('docs/p.md', '\n'.join([
            '| row | `rs/core/src/a.rs:5`, `:6` | `lang/scala/core/m/B.scala:7` | `C.java:2` |',
            '| two | `rs/core/src/a.rs:10` | `rs/core/src/gone.rs:3` | `rs/core/src/old.rs:4` |',
            'Prose `rs/core/src/a.rs:12-14` and',
            'then `:18`, edited `rs/core/src/a.rs:20`.',
            '| three | `lang/go/core/d.go:4` |',
            '',
        ]))
        commit('head')
        got = [(r.citation.doc, r.citation.text, r.outcome, r.spans) for r in follow(root, base)]
        assert got == [
            ('docs/p.md', 'rs/core/src/a.rs:5', Follow.SHIFTED, (Span(7, 7),)),
            ('docs/p.md', ':6', Follow.MOVED_AND_MODIFIED, (Span(8, 8),)),
            ('docs/p.md', 'lang/scala/core/m/B.scala:7', Follow.UNCHANGED, ()),
            ('docs/p.md', 'C.java:2', Follow.SHIFTED, (Span(3, 3),)),
            ('docs/p.md', 'rs/core/src/a.rs:10', Follow.DELETED, (Span(10, 10),)),
            ('docs/p.md', 'rs/core/src/gone.rs:3', Follow.FILE_DELETED, ()),
            ('docs/p.md', 'rs/core/src/old.rs:4', Follow.FILE_MOVED, ()),
            ('docs/p.md', 'rs/core/src/a.rs:12-14', Follow.MOVED_AND_MODIFIED, (Span(12, 14),)),
            ('docs/p.md', ':18', Follow.SHIFTED, (Span(20, 20),)),
            ('docs/p.md', 'rs/core/src/a.rs:20', Follow.EDITED, ()),
            ('docs/p.md', 'lang/go/core/d.go:4', Follow.MODIFIED, (Span(4, 4),)),
            ('lang/rust/zk/README.md', 'core/src/a.rs:3', Follow.SHIFTED, (Span(5, 5),)),
            ('lang/rust/zk/README.md', 'edwards.rs:252-352', Follow.EXTERNAL, ()),
        ], got
        lines, failed = follow_report(follow(root, base), base, in_actions=False)
        assert failed and lines == [
            'error: docs/p.md:1: `rs/core/src/a.rs:5`: lang/rust/core/src/a.rs moved it to 7',
            'error: docs/p.md:1: `:6`: lang/rust/core/src/a.rs moved it to 8 and changed a cited line; '
            'confirm it there',
            'error: docs/p.md:1: `C.java:2`: lang/java/src/C.java moved it to 3',
            'error: docs/p.md:2: `rs/core/src/a.rs:10`: lang/rust/core/src/a.rs deleted a cited line',
            'error: docs/p.md:2: `rs/core/src/gone.rs:3`: lang/rust/core/src/gone.rs was deleted',
            'error: docs/p.md:2: `rs/core/src/old.rs:4`: lang/rust/core/src/old.rs moved to lang/rust/core/src/new.rs',
            'error: docs/p.md:3: `rs/core/src/a.rs:12-14`: lang/rust/core/src/a.rs changed a cited line and moved the '
            'lines around it; place it by hand',
            'error: docs/p.md:4: `:18`: lang/rust/core/src/a.rs moved it to 20',
            'error: lang/rust/zk/README.md:1: `core/src/a.rs:3`: lang/rust/core/src/a.rs moved it to 5',
            'warning: docs/p.md:5: `lang/go/core/d.go:4`: lang/go/core/d.go changed a cited line; confirm it',
            '1 edited, 1 external, 1 unchanged, 4 shifted, 1 modified, 2 moved and modified, 1 deleted, '
            '1 file deleted, 1 file moved',
            f'shifted citations are rewritten by: tools/docs/citations.py follow {base} --fix',
        ], lines
        lines, _ = follow_report(follow(root, base), base, in_actions=True)
        assert lines[0] == ('::error file=docs/p.md,line=1::docs/p.md:1: `rs/core/src/a.rs:5`: '
                            'lang/rust/core/src/a.rs moved it to 7'), lines[0]
        fixed = follow(root, base, fix=True)
        assert [r.citation.text for r in fixed if r.fixed] == ['rs/core/src/a.rs:5', 'C.java:2', ':18',
                                                               'core/src/a.rs:3'], fixed
        assert WorkTree(root).read('docs/p.md') == '\n'.join([
            '| row | `rs/core/src/a.rs:7`, `:6` | `lang/scala/core/m/B.scala:7` | `C.java:3` |',
            '| two | `rs/core/src/a.rs:10` | `rs/core/src/gone.rs:3` | `rs/core/src/old.rs:4` |',
            'Prose `rs/core/src/a.rs:12-14` and',
            'then `:20`, edited `rs/core/src/a.rs:20`.',
            '| three | `lang/go/core/d.go:4` |',
            '',
        ])
        assert WorkTree(root).read('lang/rust/zk/README.md') == 'See `core/src/a.rs:5` and `edwards.rs:252-352`.\n'
        # once fixed, the rewritten citations are edits: a second run reports only what needs a person
        again = [(r.citation.text, r.outcome) for r in follow(root, base)
                 if FOLLOW_SEVERITY[r.outcome] != Severity.SILENT]
        assert again == [(':6', Follow.MOVED_AND_MODIFIED), ('rs/core/src/a.rs:10', Follow.DELETED),
                         ('rs/core/src/gone.rs:3', Follow.FILE_DELETED), ('rs/core/src/old.rs:4', Follow.FILE_MOVED),
                         ('rs/core/src/a.rs:12-14', Follow.MOVED_AND_MODIFIED),
                         ('lang/go/core/d.go:4', Follow.MODIFIED)], again
        # a row moved elsewhere in the document is not an edit of its citations
        write('docs/p.md', '\n'.join(['# Moved', '', '| two | `rs/core/src/a.rs:10` |', '',
                                      '| row | `rs/core/src/a.rs:5`, `:6` | `lang/scala/core/m/B.scala:7` | `C.java:2` |',
                                      '']))
        got = [(r.citation.text, r.outcome) for r in follow(root, base)]
        assert got == [('rs/core/src/a.rs:10', Follow.DELETED), ('rs/core/src/a.rs:5', Follow.SHIFTED),
                       (':6', Follow.MOVED_AND_MODIFIED), ('lang/scala/core/m/B.scala:7', Follow.UNCHANGED),
                       ('C.java:2', Follow.SHIFTED), ('core/src/a.rs:5', Follow.EDITED),
                       ('edwards.rs:252-352', Follow.EXTERNAL)], got
        try:
            follow(root, 'no-such-revision')
        except UnknownRevision as failure:
            assert failure.revision == 'no-such-revision' and failure.cause.status == 1, failure
        else:
            raise AssertionError('expected an unknown revision')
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
