import os

import pytest

from kcpp.unicode import to_NFD, to_NFKD


files_dir = os.path.join(os.path.dirname(os.path.realpath(__file__)), 'files')


def read_file(filename):
    with open(os.path.join(files_dir, filename), 'rb') as f:
        return f.read()


def nf_testcases(start=0, end=100_000):
    count = 0
    with open(os.path.join(files_dir, 'NormalizationTest.txt'), 'r', encoding='utf-8') as f:
        for line in f.readlines():
            c = line.find('#')
            if c != -1:
                line = line[:c]
            line = line.strip()
            if line and line[0] != '@':
                if start <= count < end:
                    yield tuple(''.join(chr(int(cp, 16)) for cp in field.split())
                                for field in line.split(';')[:5])
                count += 1


def debug_text(text):
    return [f'{ord(c):04X}' for c in text]


@pytest.mark.parametrize("testcase", list(nf_testcases()))
def test_decompositions(testcase):
    source = testcase[0]
    source, NFC, NFD, NFKC, NFKD = testcase
    result = to_NFD(source)
    assert result == NFD
    result = to_NFKD(source)
    assert result == NFKD
