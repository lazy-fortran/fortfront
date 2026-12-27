#!/usr/bin/env python3
"""The interfaces of modules. module_interfaces.py BUILD CHAIN

interfaces.txt has modules with their texts. For the collection gfortran judges: modules are translated from their source and the rest of the program
against the interface alone, then the program has to run as before. An interface is its own interface."""
import os
import re
import subprocess
import sys
import tempfile
from concurrent.futures import ThreadPoolExecutor

HERE = os.path.dirname(os.path.abspath(__file__))
BUILD, CHAIN = (os.path.abspath(path) for path in sys.argv[1:3])
GFORTRAN = ['gfortran', '-w', '-std=gnu', '-ffree-line-length-none', '-fcoarray=single', '-fopenmp']
UNSET = {'reject namelist 01 14'}                    # prints memory that has no value


def run(command, folder=None, text=b''):
    return subprocess.run(command, cwd=folder, input=text, capture_output=True, timeout=60)


def interface(source):
    chain = run([CHAIN + '/starter', BUILD + '/write_module_interfaces'], text=source)
    host = run([BUILD + '/host-write_module_interfaces'], text=source)
    if host.returncode or chain.stdout != host.stdout:
        raise SystemExit(f'the two programs differ or fail: {chain.stderr[:300]} {host.stderr[:300]}\n{source.decode()[:500]}')
    return host.stdout


def test_texts():
    cases = open(HERE + '/interfaces.txt').read().split('\n--- ')[1:]
    for case in cases:
        title, rest = case.split('\n', 1)
        source, expected = rest.split('\n===\n')
        found = interface(source.encode() + b'\n').decode()
        if found.strip() != expected.strip():
            raise SystemExit(f'{title}:\n{found}')
    print(len(cases), 'texts of interfaces are right')


def split(source):
    """The modules, and the rest of a program"""
    modules, others, is_inside = [], [], False
    for line in source.split('\n'):
        text = line.strip().lower()
        if re.match(r'(module\s+(?!(procedure|function|subroutine)\b)\w+$|submodule\s*\()', text):
            is_inside = True
        (modules if is_inside else others).append(line)
        if re.match(r'end\s*(sub)?module|end$', text):
            is_inside = False
    return '\n'.join(modules) + '\n', '\n'.join(others) + '\n'


def test_program(program):
    title, source = program
    modules, others = split(source)
    if not modules.strip():
        return False
    with tempfile.TemporaryDirectory() as work:
        def write(name, text):
            with open(f'{work}/{name}', 'wb') as file:
                file.write(text)

        def compile(*options):
            return run(GFORTRAN + list(options), work)

        write('modules.f90', modules.encode())
        write('others.f90', others.encode())
        os.mkdir(work + '/source')
        os.mkdir(work + '/interface')
        if compile('-c', '-Jsource', 'modules.f90').returncode or compile('-c', '-Isource', 'others.f90', '-o', 'source.o').returncode:
            return False
        text = interface(modules.encode())
        if interface(text) != text:
            raise SystemExit(f'{title}: another interface of the interface\n{text.decode()}')
        write('interface.f90', text)
        for step in (['-fsyntax-only', '-Jinterface', 'interface.f90'], ['-c', '-Iinterface', 'others.f90', '-o', 'interface.o']):
            result = compile(*step)
            if result.returncode:
                raise SystemExit(f'{title}: {result.stderr.decode()[:600]}\n{text.decode()}')
        results = []
        for name in ('source', 'interface'):
            if compile(name + '.o', 'modules.o', '-o', name + '.out').returncode:
                return False
            result = run([f'./{name}.out'], work)
            results.append((result.returncode, result.stdout))
        if results[0] != results[1] and title not in UNSET:
            raise SystemExit(f'{title}: {results}')
    return True


def test_collection():
    programs = []
    for name in sorted(os.listdir(HERE + '/programs')):
        for block in open(f'{HERE}/programs/{name}').read().split('--- program: ')[1:]:
            programs.append(block.split('\n', 1))
    with ThreadPoolExecutor(os.cpu_count()) as pool:
        count = sum(pool.map(test_program, programs))
    if count < 150:
        raise SystemExit(f'only {count} programs with modules')
    print(count, 'programs run the same with the interfaces of their modules')


test_texts()
test_collection()
