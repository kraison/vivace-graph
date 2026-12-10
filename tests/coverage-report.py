#!/usr/bin/env python3
"""Read an sb-cover report written by tests/coverage.sh (GH #601).

  coverage-report.py summary DIR [--all]
      Per-file table of this checkout's files: expressions and branches
      run, worst branch coverage first.  Engine files only; --all adds
      the test files.  Run it from the checkout the report measured.

  coverage-report.py changed DIR BASE [--forms]
      On the lines this checkout changed since it left BASE (committed
      or not, test files excluded): the forms no test ran and the
      branches taken one way or none.  --forms widens each change to
      its whole top-level form, for a review of the code around it.  A
      changed file the report lacks was never loaded by the suite.
      Exits 1 when something is listed: each line wants a test, or a
      reason in the handoff (CLAUDE.md, "Tests").  Declarations
      (DECLAIM) are compile-time and never listed.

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

BAD = {'2': 'not run', '6': 'one way', '9': 'one way', '10': 'no branch'}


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


def checkout_root():
    return os.path.realpath(subprocess.run(
        ['git', 'rev-parse', '--show-toplevel'],
        capture_output=True, text=True, check=True).stdout.strip())


def summary(report, include_tests):
    index = open(os.path.join(report, 'cover-index.html')).read()
    by_page = {v: k for k, v in pages(report).items()}
    root = checkout_root()
    rows = []
    for href, cells in re.findall(
            r"<a href='([^']+)'>[^<]+</a></td>((?:<td>[^<]*</td>){6})", index):
        path = by_page.get(href, href)
        if not path.startswith(root + os.sep):
            continue
        if not include_tests and '/tests/' in path:
            continue
        nums = re.findall(r'<td>([^<]*)</td>', cells)
        expr_run, expr_all, _, br_run, br_all, _ = (n.strip() for n in nums)
        rows.append((path, int(expr_run), int(expr_all),
                     int(br_run), int(br_all)))

    def pct(a, b):
        return 100.0 * a / b if b else 100.0

    rows.sort(key=lambda r: pct(r[3], r[4]))
    print(f"{'file':44s} {'expressions':>17s} {'branches':>15s}")
    te = ta = tb = tc = 0
    for path, er, ea, br, ba in rows:
        te, ta, tb, tc = te + er, ta + ea, tb + br, tc + ba
        print(f"{os.path.relpath(path, root):44s} "
              f"{er:6d}/{ea:<6d}{pct(er, ea):5.1f}% "
              f"{br:5d}/{ba:<5d}{pct(br, ba):5.1f}%")
    print(f"{'all':44s} {te:6d}/{ta:<6d}{pct(te, ta):5.1f}% "
          f"{tb:5d}/{tc:<5d}{pct(tb, tc):5.1f}%")


def changed_lines(base):
    """{repo-relative file: set of changed line numbers} since this
    checkout left BASE: the diff from their merge base to the working
    tree, so commits BASE gained since are not counted."""
    fork = subprocess.run(['git', 'merge-base', base, 'HEAD'],
                          capture_output=True, text=True,
                          check=True).stdout.strip()
    diff = subprocess.run(
        ['git', 'diff', '-U0', fork, '--', '*.lisp', ':!tests/*'],
        capture_output=True, text=True, check=True).stdout
    out, current = {}, None
    for line in diff.split('\n'):
        if line.startswith('+++ '):
            current = None if line.endswith('/dev/null') else line[6:]
        elif line.startswith('@@') and current:
            m = re.search(r'\+(\d+)(?:,(\d+))?', line)
            start, count = int(m.group(1)), int(m.group(2) or 1)
            out.setdefault(current, set()).update(range(start, start + count))
    return out


def top_level_forms(source_lines, wanted):
    """The (first, last) line ranges of the top-level forms holding any
    line in WANTED: a form starts at a line opening in column 0."""
    starts = [i + 1 for i, l in enumerate(source_lines) if l.startswith('(')]
    starts.append(len(source_lines) + 1)
    ranges = set()
    for n in wanted:
        for a, b in zip(starts, starts[1:]):
            if a <= n < b:
                ranges.add((a, b - 1))
                break
    return sorted(ranges)


def page_states(page_path):
    """{line number: [(state, text)]} of one report page."""
    lines = {}
    for row in open(page_path).read().split('<nobr>')[1:]:
        num = re.search(r"<div class='line-number'><code>(\d+)</code>", row)
        if num:
            lines[int(num.group(1))] = [
                (st, html.unescape(t))
                for st, t in re.findall(r"<span class='state-(\d+)'>(.*?)</span>",
                                        row)]
    return lines


def changed(report, base, whole_forms):
    root = checkout_root()
    by_path = pages(report)
    listed = 0
    for rel, wanted in sorted(changed_lines(base).items()):
        path = os.path.realpath(os.path.join(root, rel))
        page = by_path.get(path)
        if page is None:
            print(f'{rel}: not in the report (the suite never loaded it)')
            listed += 1
            continue
        source = open(path).read().split('\n')
        states = page_states(os.path.join(report, page))
        for first, last in top_level_forms(source, wanted):
            if source[first - 1].startswith('(declaim'):
                continue
            lines = (range(first, last + 1) if whole_forms
                     else sorted(n for n in wanted if first <= n <= last))
            marks = [(n, BAD[st], text.strip())
                     for n in lines
                     for st, text in states.get(n, [])
                     if st in BAD and text.strip()]
            title = source[first - 1].strip()[:70]
            if marks:
                print(f'{rel}:{first}: {title}')
                for n, why, text in marks:
                    print(f'  {n}: [{why}] {text[:70]}')
                listed += len(marks)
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
