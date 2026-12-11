#!/usr/bin/env python3
"""Read the sb-cover reports written by tests/coverage.sh (GH #601).

  coverage-report.py summary DIR [--all]
      Per-file table of this checkout's files for each report, DIR
      itself or each one under it: expressions and branches run, worst
      branch coverage first.  Engine files only; --all adds the test
      files.  Use the copy in the checkout the reports measured.

  coverage-report.py changed DIR BASE [--forms]
      On the lines this checkout changed since it left BASE (committed
      or not, test files excluded): the forms no test ran and the
      branches taken one way or none, reading DIR's reports together:
      a form any suite ran counts as run.  --forms widens each change to
      its whole top-level form, for a review of the code around it.  A
      changed file no report holds was never loaded.  Exits 1 when
      something is listed: each line wants a test, or a reason in the
      handoff (CLAUDE.md, "Tests").

      Some "not run" marks are not read, since sb-cover sets them
      whether or not a test used the form (GH #606): in a top-level form
      other than a function definition, any outside the body of a
      closure in it, which ran when its file loaded (load_only,
      body_spans); in a DEFMACRO, any; and in a lambda list, any but on
      a default that calls a function (DEFINITIONS).  A DECLAIM is never
      listed.

The report marks each form with a state; this reads states 2 (not
run), 6 and 9 (a branch taken one way only) and 10 (no branch taken).
An argument of a log4cl call is "not run" whenever the tests' log level
is above the call's: log4cl does not evaluate it.
"""
import html
import os
import re
import subprocess
import sys

SPEC = ['*.lisp', ':!tests/*']


def is_source(rel):
    """True for an engine file, by its path in the checkout."""
    return not rel.startswith('tests' + os.sep)


# This engine's forms that define a function, run only when called.
CALLED_HERE = {'(def-global-prolog-functor', '(def-prolog-compiler-macro',
               '(def-gui-handler'}

# --- The shared part, the same in each repository that has this reader
# (vivace-graph#606).  The part above names SPEC, is_source and
# CALLED_HERE for this one.

BAD = {'2': 'not run', '6': 'one way', '9': 'one way', '10': 'no branch'}
# A top-level form other than a function definition ran when its file
# loaded, but sb-cover marks it whether or not a test used it
# (vivace-graph#606): SBCL loads a simple one without compiling it; a
# DEFCLASS, DEFGENERIC, DEFINE-CONDITION or DEFTYPE reads not run; a
# DEFSTRUCT slot spec can read not run while its initform ran.  So its
# "not run" marks are read only in the body of a closure in it (a LAMBDA,
# a DEFGENERIC's (:METHOD ...), a top-level FLET or LABELS's local
# function: body_spans), real code run later; its branch marks are read.
# One wholly marked not run with no closure is not read (load_only).
# CALLED forms define a function, run only when called: all read.
CALLED = {'(defun', '(defmethod'} | CALLED_HERE
# A DEFMACRO used only in its own file is expanded by a definition made
# while that file compiles, with no marks: none of its "not run" read.
# Definitions whose lambda list's "not run" marks are not read, but for
# a default that calls a function: a binding spec, (KEY :ERROR), and a
# constant default read not run though a call that omits KEY used them
# (cl-llm#102: its OPEN-SCOPE's).  Their bodies are read.
DEFINITIONS = {'(defun', '(defmethod', '(defmacro'}


def checkout_root():
    """The checkout this script is in: the one the reports measured."""
    return os.path.realpath(subprocess.run(
        ['git', 'rev-parse', '--show-toplevel'],
        cwd=os.path.dirname(os.path.abspath(__file__)),
        capture_output=True, text=True, check=True).stdout.strip())


def reports(report_dir):
    """REPORT-DIR if it is a report, else the reports under it."""
    if os.path.isfile(os.path.join(report_dir, 'cover-index.html')):
        return [report_dir]
    return sorted(os.path.join(report_dir, d) for d in os.listdir(report_dir)
                  if os.path.isfile(os.path.join(report_dir, d,
                                                 'cover-index.html')))


def pages(report):
    """{absolute source path: page file} of REPORT."""
    out = {}
    for name in os.listdir(report):
        if not name.endswith('.html') or name == 'cover-index.html':
            continue
        with open(os.path.join(report, name)) as f:
            head = f.read(4096)
        m = re.search(r'<h3>Coverage report: (.*?) <br', head)
        if m:
            out[os.path.realpath(html.unescape(m.group(1)))] = name
    return out


def page_states(page_path):
    """{line number: [(state, text)]} of one report page."""
    lines = {}
    for row in open(page_path).read().split('<nobr>')[1:]:
        num = re.search(r"<div class='line-number'><code>(\d+)</code>", row)
        if num:
            lines[int(num.group(1))] = [
                (st, html.unescape(t))
                for st, t in re.findall(
                    r"<span class='state-(\d+)'>(.*?)</span>", row)]
    return lines


def merge_state(states):
    """One state for a form from each report's: run if any report ran
    it, both ways if the reports took its branch different ways."""
    if any(s not in BAD and s != '0' for s in states):
        return '1'
    if all(s == '0' for s in states):
        return '0'
    if '6' in states and '9' in states:
        return '5'
    for s in ('6', '9', '10'):
        if s in states:
            return s
    return '2'


def merged_states(page_paths):
    """{line: [(state, text)]} of one file over its reports' PAGE-PATHS.
    Merged by column, not by piece: a report that ran a whole line shows
    it as one piece where another shows several (cl-llm#102)."""
    each = [page_states(p) for p in page_paths]
    out = {}
    for n in set().union(*each):
        segments, cuts, text = [], {0}, ''
        for e in each:
            col, line_text = 0, ''
            for st, t in e.get(n, []):
                segments.append((col, col + len(t), st))
                cuts.update((col, col + len(t)))
                col, line_text = col + len(t), line_text + t
            text = max(text, line_text, key=len)
        merged = []
        for a, b in zip(sorted(cuts), sorted(cuts)[1:]):
            states = [st for x, y, st in segments if x <= a and b <= y]
            st = merge_state(states) if states else '0'
            if merged and merged[-1][0] == st:
                merged[-1] = (st, merged[-1][1] + text[a:b])
            else:
                merged.append((st, text[a:b]))
        out[n] = merged
    return out


def pct(a, b):
    return 100.0 * a / b if b else 100.0


def print_table(rows, root, unit):
    """ROWS: (path, UNIT run, UNIT all, branches run, branches all)."""
    rows.sort(key=lambda r: pct(r[3], r[4]))
    print(f"{'file':44s} {unit:>17s} {'branches':>15s}")
    te = ta = tb = tc = 0
    for path, er, ea, br, ba in rows:
        te, ta, tb, tc = te + er, ta + ea, tb + br, tc + ba
        print(f"{os.path.relpath(path, root):44s} "
              f"{er:6d}/{ea:<6d}{pct(er, ea):5.1f}% "
              f"{br:5d}/{ba:<5d}{pct(br, ba):5.1f}%")
    print(f"{'all':44s} {te:6d}/{ta:<6d}{pct(te, ta):5.1f}% "
          f"{tb:5d}/{tc:<5d}{pct(tb, tc):5.1f}%")


def lisp_rows(report, root, include_tests):
    """(path, expressions run, all, branches run, all) of each of this
    checkout's files in one sb-cover REPORT; tests only if asked."""
    index = open(os.path.join(report, 'cover-index.html')).read()
    by_page = {v: k for k, v in pages(report).items()}
    rows = []
    for href, cells in re.findall(
            r"<a href='([^']+)'>[^<]+</a></td>((?:<td>[^<]*</td>){6})",
            index):
        path = by_page.get(href, href)
        if not path.startswith(root + os.sep):
            continue
        if not include_tests and not is_source(os.path.relpath(path, root)):
            continue
        nums = [n.strip() for n in re.findall(r'<td>([^<]*)</td>', cells)]
        rows.append((path, int(nums[0]), int(nums[1]),
                     int(nums[3]), int(nums[4])))
    return rows


def changed_lines(base, spec):
    """{repo-relative file: set of changed line numbers} under SPEC since
    this checkout left BASE: the diff from their merge base to the
    working tree, so commits BASE gained since are not counted."""
    root = checkout_root()
    fork = subprocess.run(['git', 'merge-base', base, 'HEAD'], cwd=root,
                          capture_output=True, text=True,
                          check=True).stdout.strip()
    diff = subprocess.run(['git', 'diff', '-U0', fork, '--'] + spec,
                          cwd=root, capture_output=True, text=True,
                          check=True).stdout
    out, current = {}, None
    for line in diff.split('\n'):
        if line.startswith('+++ '):
            current = None if line.endswith('/dev/null') else line[6:]
        elif line.startswith('@@') and current:
            m = re.search(r'\+(\d+)(?:,(\d+))?', line)
            start, count = int(m.group(1)), int(m.group(2) or 1)
            out.setdefault(current, set()).update(range(start, start + count))
    return out


def parens(text):
    """(line, column, char) of each parenthesis in Lisp TEXT outside a
    string, a |symbol|, a comment and a character (#\\(), in order;
    lines count from 1, columns from 0."""
    line, bol, i, n = 1, 0, 0, len(text)
    while i < n:
        c = text[i]
        if c == '\n':
            line, bol = line + 1, i + 1
        elif c == ';':
            j = text.find('\n', i)
            i = n if j < 0 else j
            continue
        elif c in '"|':
            i += 1
            while i < n and text[i] != c:
                if text[i] == '\\':
                    i += 1
                if i < n and text[i] == '\n':
                    line, bol = line + 1, i + 1
                i += 1
        elif text.startswith('#|', i):
            level, i = 1, i + 2
            while i < n and level:
                if text.startswith('|#', i):
                    level, i = level - 1, i + 2
                elif text.startswith('#|', i):
                    level, i = level + 1, i + 2
                else:
                    if text[i] == '\n':
                        line, bol = line + 1, i + 1
                    i += 1
            continue
        elif text.startswith('#\\', i):
            if text[i + 2:i + 3] == '\n':
                line, bol = line + 1, i + 3
            i += 3
            continue
        elif c in '()':
            yield line, i - bol, c
        i += 1


def form_starts(text):
    """The lines where a top-level form opens: a parenthesis at depth 0
    (parens).  A docstring line may open with a parenthesis in column 0."""
    starts, depth = [], 0
    for line, _, c in parens(text):
        if c == '(':
            if depth == 0:
                starts.append(line)
            depth += 1
        else:
            depth = max(0, depth - 1)
    return starts


def top_level_forms(source_lines, wanted):
    """The (first, last) line ranges of the top-level forms holding any
    line in WANTED (form_starts)."""
    starts = sorted(set(form_starts('\n'.join(source_lines))))
    if not starts or starts[0] != 1:
        starts.insert(0, 1)
    starts.append(len(source_lines) + 1)
    ranges = set()
    for n in wanted:
        for a, b in zip(starts, starts[1:]):
            if a <= n < b:
                ranges.add((a, b - 1))
                break
    return sorted(ranges)


def form_head(source, first):
    words = source[first - 1].split(None, 1)
    return words[0] if words else ''


def lambda_list(source, first, last):
    """For a top-level DEFUN, DEFMETHOD or DEFMACRO on lines FIRST to
    LAST: the (line, column) of the parentheses around its lambda list,
    and the set of (line, column) at which a parameter's default form
    opens a call; else None.  A (SETF NAME) name is the list before it."""
    head = form_head(source, first)
    if head not in DEFINITIONS:
        return None
    text = '\n'.join(source[first - 1:last])
    rest = text[text.index(head) + len(head):].lstrip()
    want = 2 if rest.startswith('(') else 1
    depth = seen = 0
    opened = spec = None
    calls = set()
    for line, col, c in parens(text):
        at = (first + line - 1, col)
        if c == '(':
            depth += 1
            if depth == 2:
                seen += 1
                if seen == want:
                    opened = at
            elif opened and depth == 3:
                spec = at
            elif opened and depth == 4:
                # not the spec's first element, ((:KEY VAR) DEFAULT), nor
                # a quoted list, '(A B); #'(LAMBDA ...) is a call
                line_text = source[at[0] - 1]
                between = line_text[spec[1] + 1:col]
                quoted = (line_text[col - 1:col] == "'"
                          and line_text[col - 2:col - 1] != '#')
                if (spec[0] != at[0] or between.strip()) and not quoted:
                    calls.add(at)
        else:
            if depth == 2 and opened:
                return opened, at, calls
            depth -= 1
    return None


def binding_noise(params, n, col, text):
    """True for a piece of a lambda list (PARAMS, from lambda_list) that
    holds no default call: a binding spec or a constant default, whose
    "not run" sb-cover sets though a call used it (DEFINITIONS)."""
    if not params:
        return False
    opened, closed, calls = params
    if not opened <= (n, col) <= closed:
        return False
    return not any(line == n and col <= c < col + len(text)
                   for line, c in calls)


def body_spans(source, first, last):
    """The ((line, column), (line, column)) of each closure body in the
    top-level form on lines FIRST to LAST, from the end of its lambda
    list to its close: a LAMBDA's, a (:METHOD ...)'s, and a top-level
    FLET or LABELS's local function's."""
    head = form_head(source, first)
    local = head in ('(flet', '(labels')
    text = '\n'.join(source[first - 1:last])
    stack, spans = [], []
    for line, col, c in parens(text):
        at = (first + line - 1, col)
        if c == '(':
            rest = source[at[0] - 1][col + 1:]
            parent = stack[-1] if stack else None
            closure = (re.match(r'lambda(\s|\(|$)', rest) is not None
                       or rest.startswith(':method')
                       or bool(parent and parent['bindings']))
            bindings = bool(local and parent and len(stack) == 1
                            and parent['children'] == 0)
            if parent:
                parent['children'] += 1
            stack.append({'closure': closure, 'bindings': bindings,
                          'children': 0, 'body': None})
        elif stack:
            entry = stack.pop()
            parent = stack[-1] if stack else None
            if (parent and parent['closure'] and parent['body'] is None
                    and parent['children'] == 1):
                parent['body'] = at
            if entry['closure'] and entry['body'] is not None:
                spans.append((entry['body'], at))
    return spans


def pieces(states, n):
    """(state, text, column) of each marked piece of line N."""
    col = 0
    for st, text in states.get(n, []):
        yield st, text, col
        col += len(text)


def load_only(states, first, last, source):
    """True for a top-level form that ran when its file loaded, though
    the report may say not: a DECLAIM, and any form but one of CALLED
    with no closure and no mark of run in it (state 0 is no
    information)."""
    head = form_head(source, first)
    if head == '(declaim':
        return True
    if head in CALLED or body_spans(source, first, last):
        return False
    return all(st in ('0', '2') for n in range(first, last + 1)
               for st, text in states.get(n, []) if text.strip())


def lisp_changed_file(root, rel, wanted, by_report, whole_forms):
    """Print the marks on the changed lines WANTED of REL, reading the
    reports BY-REPORT ([(report, pages)]) together; the count."""
    path = os.path.realpath(os.path.join(root, rel))
    held = [os.path.join(r, p[path]) for r, p in by_report if path in p]
    if not held:
        print(f'{rel}: not in a report (no suite loaded it)')
        return 1
    states = merged_states(held)
    source = open(path).read().split('\n')
    listed = 0
    for first, last in top_level_forms(source, wanted):
        if load_only(states, first, last, source):
            continue
        lines = (range(first, last + 1) if whole_forms
                 else sorted(n for n in wanted if first <= n <= last))
        head = form_head(source, first)
        params = lambda_list(source, first, last)
        bodies = body_spans(source, first, last)

        def noise(n, col, text):
            """A "not run" mark not read (CALLED, DEFINITIONS)."""
            if head == '(defmacro':
                return True
            if head in CALLED or head in DEFINITIONS:
                return binding_noise(params, n, col, text)
            start = (n, col + len(text) - len(text.lstrip()))
            return not any(a < start < b for a, b in bodies)
        marks = [(n, BAD[st], text.strip())
                 for n in lines
                 for st, text, col in pieces(states, n)
                 if st in BAD and text.strip()
                 and not (st == '2' and noise(n, col, text))]
        if marks:
            print(f'{rel}:{first}: {source[first - 1].strip()[:70]}')
            for n, why, text in marks:
                print(f'  {n}: [{why}] {text[:70]}')
            listed += len(marks)
    return listed


# --- The Lisp-only front, the same in each repository that has one.

def summary(report_dir, include_tests):
    root = checkout_root()
    for report in reports(report_dir):
        print(f'== {os.path.basename(os.path.normpath(report))}')
        print_table(lisp_rows(report, root, include_tests), root,
                    'expressions')


def changed(report_dir, base, whole_forms):
    root = checkout_root()
    by_report = [(r, pages(r)) for r in reports(report_dir)]
    files = changed_lines(base, SPEC)
    if not by_report:
        for rel in sorted(files):
            print(f'{rel}: no report under {report_dir}')
        return 1 if files else 0
    listed = sum(lisp_changed_file(root, rel, wanted, by_report, whole_forms)
                 for rel, wanted in sorted(files.items()))
    if not listed:
        print('every changed form ran')
    return 1 if listed else 0


def main(argv):
    if len(argv) >= 2 and argv[0] == 'summary':
        summary(argv[1], '--all' in argv[2:])
        return 0
    if len(argv) in (3, 4) and argv[0] == 'changed':
        return changed(argv[1], argv[2], '--forms' in argv[3:])
    print(__doc__, file=sys.stderr)
    return 2


if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
