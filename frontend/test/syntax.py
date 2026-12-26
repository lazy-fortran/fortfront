#!/usr/bin/env python3
"""The parser: trees of expressions, programs with the answer of gfortran, whole folders. syntax.py BUILD CHAIN [FOLDER...]

Every source is read by the parser that F1 built and by the one of gfortran, with the same result.
In a folder every program that gfortran accepts has to be read, except those in unread.txt."""
import os
import subprocess
import sys
import tempfile
from concurrent.futures import ThreadPoolExecutor

HERE = os.path.dirname(os.path.abspath(__file__))
BUILD, CHAIN = (os.path.abspath(path) for path in sys.argv[1:3])
NAME, UNARY, BINARY, PARENTHESES = 3001, 3003, 3004, 3017


def read(source):
    """Tree or message of both parsers: (accepted, text)"""
    results = []
    for command in ([CHAIN + '/starter', BUILD + '/fortran_to_tree'], [BUILD + '/host-fortran_to_tree']):
        run = subprocess.run(command, input=source, capture_output=True, timeout=60)
        message = run.stderr.replace(b'STOP 1\n', b'')
        results.append((run.returncode, run.stdout, message))
    if results[0] != results[1] or results[0][0] not in (0, 1):
        raise SystemExit(f'the two parsers differ or fail: {results[0][2][:200]} {results[1][2][:300]}\n{source[:500]}')
    code, tree, message = results[0]
    return code == 0, (message if code else tree).decode(errors='replace')


def expression(lines, at, depth):
    """The node in a line in the notation of trees.txt, and the line behind it"""
    kind, token = lines[at].split()
    parts = []
    at += 1
    while at < len(lines) and len(lines[at]) - len(lines[at].lstrip()) > depth:
        part, at = expression(lines, at, depth + 1)
        parts.append(part)
    if int(kind) in (UNARY, BINARY):
        return f'({token} {" ".join(parts)})', at
    if int(kind) == PARENTHESES:
        return f'({parts[0]})', at
    return token, at


def test_trees():
    count = 0
    for line in open(HERE + '/trees.txt'):
        if line.startswith('!'):
            continue
        source, expected = (part.strip() for part in line.split(' => '))
        accepted, tree = read(f'{source}\nend\n'.encode())
        lines = tree.splitlines()
        start = next((i for i, text in enumerate(lines) if 'assignment-stmt' in text), None)
        if not accepted or start is None:
            raise SystemExit(f'not read: {source}\n{tree}')
        depth = len(lines[start]) - len(lines[start].lstrip()) + 1
        found = expression(lines, start + 2, depth)[0]
        if found != expected:
            raise SystemExit(f'{source}: {found} instead of {expected}')
        count += 1
    print(count, 'expressions have the right tree')


def gfortran(path, modules, standard):
    run = subprocess.run(['gfortran', '-fsyntax-only', '-w', '-fcoarray=single', '-std=' + standard, '-J', modules,
                          '-I', os.path.dirname(path), path], capture_output=True, timeout=60)
    return b'Error' not in run.stderr


def test_programs():
    counts = {'valid': 0, 'invalid': 0}
    with tempfile.TemporaryDirectory() as work:
        for block in open(HERE + '/programs.txt').read().split('--- ')[1:]:
            title, source = block.split('\n', 1)
            kind = title.split(':')[0]
            path = work + '/program.f90'
            open(path, 'w').write(source)
            if gfortran(path, work, 'gnu') != (kind == 'valid'):
                raise SystemExit(f'gfortran disagrees: {title}')
            accepted, text = read(source.encode())
            if accepted != (kind == 'valid'):
                raise SystemExit(f'{title}: {"read" if accepted else text}')
            counts[kind] += 1
    print(counts['valid'], 'valid programs read,', counts['invalid'], 'invalid ones rejected')


def test_folder(folder):
    known = {line.split()[0] for line in open(HERE + '/unread.txt') if not line.startswith('!')}
    paths = [os.path.join(place, name) for place, _, names in os.walk(folder) for name in names if name.endswith('.f90')]

    def one(path):
        try:
            with tempfile.TemporaryDirectory() as work:
                valid = gfortran(path, work, 'f2023')
        except subprocess.TimeoutExpired:
            valid = False
        return path, valid, read(open(path, 'rb').read())

    with ThreadPoolExecutor(os.cpu_count()) as pool:
        results = list(pool.map(one, paths))
    valid = [result for result in results if result[1]]
    unread = [(path, text) for path, _, (accepted, text) in valid if not accepted]
    rejected = sum(not accepted for _, is_valid, (accepted, _) in results if not is_valid)
    print(f'{folder}: {len(valid) - len(unread)} of {len(valid)} valid programs read, '
          f'{rejected} of {len(results) - len(valid)} others rejected by syntax alone')
    new = [f'{path}: {text.strip()}' for path, text in unread if os.path.basename(path) not in known]
    if new:
        raise SystemExit('\n'.join(new))


test_trees()
test_programs()
for name in sys.argv[3:]:
    test_folder(name)
