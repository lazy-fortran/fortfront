#!/usr/bin/env python3
"""The front end: trees of expressions, programs with the answer of gfortran, whole folders. front_end.py BUILD CHAIN [FOLDER...]

Every source is read by the program that F1 built and by the one of gfortran, with the same result. The front end has to accept its own source.
In a folder every program that gfortran accepts has to be read, except those in unread.txt."""
import glob
import os
import subprocess
import sys
import tempfile
from concurrent.futures import ThreadPoolExecutor

HERE = os.path.dirname(os.path.abspath(__file__))
BUILD, CHAIN = (os.path.abspath(path) for path in sys.argv[1:3])
NAME, UNARY, BINARY, PARENTHESES = 3001, 3003, 3004, 3017


def read(source, program='fortran_to_tree'):
    """Output or message of both builds: (accepted, text)"""
    results = []
    for command in ([CHAIN + '/starter', f'{BUILD}/{program}'], [f'{BUILD}/host-{program}']):
        run = subprocess.run(command, input=source, capture_output=True, timeout=60)
        message = run.stderr.replace(b'STOP 1\n', b'')
        results.append((run.returncode, run.stdout, message))
    if results[0] != results[1] or results[0][0] not in (0, 1):
        raise SystemExit(f'the two programs differ or fail: {results[0][2][:200]} {results[1][2][:300]}\n{source[:500]}')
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


def test_programs(name, program):
    """Blocks behind --- valid: TITLE, --- open: TITLE, --- invalid: TITLE, --- invalid LINE: TITLE or --- broken LINE: TITLE.
    An open program is valid, but uses files that are not there, so that gfortran cannot judge it.
    The mistake of a broken one stands in a comment, which gfortran does not read"""
    counts = {'valid': 0, 'open': 0, 'invalid': 0, 'broken': 0}
    with tempfile.TemporaryDirectory() as work:
        for block in open(f'{HERE}/{name}').read().split('--- ')[1:]:
            title, source = block.split('\n', 1)
            kind, *line = title.split(':')[0].split()
            path = work + '/program.f90'
            open(path, 'w').write(source)
            if kind != 'open' and gfortran(path, work, 'gnu') != (kind != 'invalid'):
                raise SystemExit(f'gfortran disagrees: {title}')
            accepted, text = read(source.encode(), program)
            if accepted != (kind in ('valid', 'open')) or line and not text.startswith(f'line {line[0]}:'):
                raise SystemExit(f'{title}: {"accepted" if accepted else text}')
            counts[kind] += 1
    print(f"{name}: {counts['valid'] + counts['open']} valid programs accepted, {counts['invalid'] + counts['broken']} invalid ones rejected")


def test_languages():
    """Blocks behind --- LANGUAGE...: TITLE. The other languages have to reject the program"""
    languages = '1956 1958 1966 1977 1990 1995 2003 2008 2018 2023 2028 lfortran gnu'.split()
    blocks = open(HERE + '/languages.txt').read().split('--- ')[1:]
    for block in blocks:
        title, source = block.split('\n', 1)
        for language in languages:
            form = ' form(fixed)' if title.startswith('fixed') else ''
            accepted, text = read(f'!$fo language({language}){form}\n{source}'.encode())
            if accepted != (language in title.split(':')[0].split()):
                raise SystemExit(f'{title}: language {language}: {"accepted" if accepted else text}')
    if read(b'!$fo language(1967)\nend\n')[0]:
        raise SystemExit('a language that does not exist was accepted')
    print(len(blocks), 'programs read in', len(languages), 'languages')


def test_places():
    """A line # NUMBER "FILE" says where the next line comes from"""
    source = b'program p\n  implicit none\n# 7 "folder/b.f90"\n  logical :: a\n  real :: b\n# 1 "c.f90" 1\n  a = 1\n  b = 2\nend program p\n'
    accepted, text = read(source, 'check_fortran')
    if not text.startswith('c.f90:1:3: the types do not fit together: a = 1'):
        raise SystemExit(f'place in an included file: {text}')
    accepted, text = read(source.replace(b'a = 1', b'a = .true.').replace(b':: b', b':: b, b'), 'check_fortran')
    if not text.startswith('folder/b.f90:8:14: declared twice'):
        raise SystemExit(f'place in a file: {text}')
    source = b'# 1 "a.f"\n      I = 1 +\n# 5 "a.f"\n     1 2\n      I = J%K\n      END\n'
    accepted, text = read(b'!$fo language(1977)\n' + source, 'check_fortran')
    if not text.startswith('a.f:6:'):
        raise SystemExit(f'place in fixed form: {text}')
    unit = b'# 1 "%s"\nprogram p\n  call help(1)\nend program p\n%ssubroutine help(i)\n  integer, intent(in) :: %s\nend subroutine help\n'
    two = unit % (b'a.f90', b'', b'i') + unit % (b'b.f90', b'', b'i')
    accepted, text = read(two, 'check_fortran')
    if not accepted:
        raise SystemExit(f'two programs with a procedure of the same name: {text}')
    part = b'# 1 "%s"\nsubroutine help(%s)\n  integer, intent(in) :: %s\nend subroutine help\n%ssubroutine use%d()\n  call help(%s)\nend subroutine use%d\n'
    two = part % (b'a.f90', b'i', b'i', b'', 1, b'1', 1) + part % (b'b.f90', b'i, k', b'i, k', b'', 2, b'1, 2', 2)
    accepted, text = read(two, 'check_fortran')
    if not accepted:
        raise SystemExit(f'two files with a procedure of the same name: {text}')
    accepted, text = read(two.replace(b'call help(1, 2)', b'call help(1)'), 'check_fortran')
    if not text.startswith('b.f90:5:12: argument missing'):
        raise SystemExit(f'a call of the other procedure with the same name: {accepted} {text}')
    two = unit % (b'a.f90', b'', b'i') + unit % (b'b.f90', b'', b'i')
    for wrong, start in ((unit % (b'a.f90', b'# 5 "a.f90"\n', b'i') + unit % (b'a.f90', b'', b'i'), 'a.f90:1:1: declared twice'),
                         (two + b'# 1 "c.f90"\nsubroutine s()\n  call help\nend subroutine s\nsubroutine s()\nend subroutine s\n',
                          'c.f90:4:12: declared twice')):
        accepted, text = read(wrong, 'check_fortran')
        if not text.startswith(start):
            raise SystemExit(f'names of a file: {text}')
    print('places in files as expected')


def test_many_names():
    """The table of the symbols grows while each of the names of a function is entered in one of these programs"""
    functions = ''.join(f'  function f{i}(a, b, c, d, e, g, h, o, p, q)\n    f{i} = a\n  end function\n' for i in range(1000))
    for more in range(24):
        names = ''.join(f', w{i}' for i in range(more))
        accepted, text = read(f'module m\n  integer :: w{names}\ncontains\n{functions}end module m\n'.encode(), 'check_fortran')
        if not accepted:
            raise SystemExit(f'1000 functions and {more + 1} variables: {text}')
    print('1000 functions accepted with 1 to 24 variables')


def test_collection():
    """Every program in programs/ is valid Fortran 2023 and has to be accepted with all its names and types"""
    blocks = []
    for path in sorted(glob.glob(HERE + '/programs/*.txt')):
        blocks += [(path, *block.split('\n', 1)) for block in ('\n' + open(path).read()).split('\n--- ')[1:]]
    known = {line.split('!')[0].strip() for line in open(HERE + '/unread.txt')}
    with ThreadPoolExecutor(os.cpu_count()) as pool:
        results = list(pool.map(lambda block: read((block[2] + '\n').encode(), 'check_fortran'), blocks))
    unread = [f'{os.path.basename(path)}: {title}: {text}' for (path, title, _), (accepted, text) in zip(blocks, results)
              if not accepted and title.split(': ')[1] not in known]
    if unread:
        raise SystemExit('\n'.join(unread))
    print(len(blocks), 'programs of the collection accepted')


def test_own_source():
    paths = [path for path in glob.glob(BUILD + '/*.f90') + [CHAIN + '/../../chain/f1.f90'] if os.path.exists(path)]
    for path in paths:
        accepted, text = read(b'!$fo language(2008)\n' + open(path, 'rb').read(), 'check_fortran')
        if not accepted:
            raise SystemExit(f'{path}: {text}')
    print('accepted as Fortran 2008:', *sorted(map(os.path.basename, paths)))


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
test_programs('programs.txt', 'fortran_to_tree')
test_programs('meaning.txt', 'check_fortran')
test_programs('types.txt', 'check_fortran')
test_programs('contracts.txt', 'check_fortran')
test_languages()
test_places()
test_many_names()
test_collection()
test_own_source()
for name in sys.argv[3:]:
    test_folder(name)
