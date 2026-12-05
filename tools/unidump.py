# Copyright (c) 2025, Neil Booth.
#
# All rights reserved.
#
#
# Usage:
#   PYTHONPATH=src python3 tools/unidump.py ~/UCD-18 name_db > cp_name_db.py
#   PYTHONPATH=src python3 tools/unidump.py ~/UCD-18 char_ranges > char_ranges.py
#   PYTHONPATH=src python3 tools/unidump.py ~/UCD-18 nf_tables > nf_tables.py


import argparse
import logging
import os
import re
import sys

from bisect import bisect_left
from collections import defaultdict
from dataclasses import dataclass
from itertools import takewhile, zip_longest

from kcpp.unicode.name_to_cp import (
    UnicodeCharacterNames, encode_string, FIRST_SPECIAL, LAST_SPECIAL, CHARS,
    CP_BITS, UCN_Range, UCN_Ranges, UCN_RangesKind
)


STANDARD_UCN_RANGES = {
    'Hangul Syllable': ('HANGUL SYLLABLE ', UCN_RangesKind.CP_HANGUL_SYLLABLE),
    'CJK Ideograph': ('CJK UNIFIED IDEOGRAPH-', UCN_RangesKind.CP_04X_SUFFIX),
    'Tangut Ideograph': ('TANGUT IDEOGRAPH-', UCN_RangesKind.CP_04X_SUFFIX),
    'Jurchen Character': ('JURCHEN CHARACTER-', UCN_RangesKind.CP_04X_SUFFIX),
    'Seal Character': ('SMALL SEAL CHARACTER-', UCN_RangesKind.CP_04X_SUFFIX),
}


def chunks(items, size):
    '''Break up items, an iterable, into chunks of length size.'''
    assert size > 0
    for i in range(0, len(items), size):
        yield items[i: i + size]


def is_comment(line):
    line = line.strip()
    return not line or line.startswith('#')


def cps_to_ranges(values):
    values = sorted(values)
    values.append(-1)

    result = []
    cursor = 0
    while True:
        start = values[cursor]
        if start == -1:
            break
        for size in range(1, len(values) - cursor):
            if values[cursor + size] != start + size:
                result.append(UCN_Range(start, start + size - 1, 0))
                cursor += size
                break
    return result


def add_range(cps, r):
    if isinstance(r, int):
        cps.add(r)
    else:
        cps.update(range(r[0], r[1] + 1))


@dataclass
class UnicodeNames:
    # name -> cp
    names: dict
    # prefix -> UCN_Ranges
    ranges: dict
    # alias -> cp
    aliases: dict

    def n_codepoints(self):
        # The number of named codepoints (i.e., excludes control characters)
        return self.n_non_generated() + self.n_generated()

    def n_non_generated(self):
        # The number of named codepoints whose names are not generated
        return len(self.names)

    def n_generated(self):
        # The number of named codepoints whose names are generated algorithmically and not
        # stored directly
        return sum(rs.count() for rs in self.ranges.values())

    def n_aliases(self):
        # The number of aliases
        return len(self.aliases)

    def n_generated_prefixes(self):
        # The number of prefixes giving algorithmic generation of codepoints
        return len(self.ranges)

    def n_strings(self):
        # The number of strings stored in the radix tree
        return self.n_non_generated() + self.n_generated_prefixes() + self.n_aliases()


class UnicodeDirectory:

    def __init__(self, ucd_dir):
        self.ucd_dir = ucd_dir
        self.na_lines = []

    def unicode_version(self):
        # returns e.g. "16.0.0"
        line = self.name_aliases_lines()[0]
        return re.search(r'-(.*).txt', line).groups()[0]

    def pertinent_lines(self, filename):
        return pertinent_lines(os.path.join(self.ucd_dir, filename), True)

    def unicode_data_lines(self):
        range_start = None
        for line in self.pertinent_lines('UnicodeData.txt'):
            name = line[1]
            if name[0] == '<':
                if name.endswith(', First>'):
                    # <CJK Ideograph Extension B, First> -> CJK Ideograph Extension B
                    line[1] = name[1:-8]
                    range_start = line
                    continue
                elif name.endswith(', Last>'):
                    assert range_start[1] == name[1:-7]
                    assert range_start[2:] == line[2:]
                    # Rewrite ranges to a single entry, e.g.:
                    #   Start;<Range Name, First>
                    #   End;<Range Name, Last, First>
                    # becomes a list with first entries [Start, End] and Name
                    line[0] = [range_start[0], line[0]]
                    line[1] = range_start[1]
                    range_start = None
            assert range_start is None
            yield line

    def ucd_categories(self, categories):
        cps = set()
        for line in self.unicode_data_lines():
            if line[2] in categories or line[2][0] in categories:
                add_range(cps, line[0])
        return cps

    def find_decimal_ranges(self, names):
        suffix_regex = re.compile(r"\d+$")

        # prefix -> (suffix, cp) pairs
        candidates = defaultdict(list)

        # Find all candidates
        for name, cp in names.items():
            m = re.search(suffix_regex, name)
            if not m:
                continue
            dec_suffix = m.group()
            prefix = name[:-len(dec_suffix)]
            candidates[prefix].append((dec_suffix, cp))

        # Now retain valid ones:
        # 1) the prefix must not be a character name itself
        # 2) all suffixes must be '03d' or 'd' suffixes
        # 3) require a minimum number of character names using this prefix

        valid = []
        for prefix, pairs in candidates.items():
            # Too few names?
            if len(pairs) < 5:
                continue
            if prefix in names:
                logging.info(f'Rejected candidate decimal prefix {prefix} as it is a '
                             'character name itself')
            elif all(suffix == f'{int(suffix):03d}' for suffix, cp in pairs):
                logging.info(f'Valid 03d prefix {prefix} has {len(pairs):,d} entries')
                valid.append((prefix, UCN_RangesKind.CP_03D_SUFFIX))
            elif all(suffix == f'{int(suffix):02d}' for suffix, cp in pairs):
                logging.info(f'Valid 02d prefix {prefix} has {len(pairs):,d} entries')
                valid.append((prefix, UCN_RangesKind.CP_02D_SUFFIX))
            elif all(suffix == f'{int(suffix):d}' for suffix, cp in pairs):
                logging.info(f'Valid d prefix {prefix} has {len(pairs):,d} entries')
                valid.append((prefix, UCN_RangesKind.CP_D_SUFFIX))
            else:
                logging.info(f'Rejected candidate decimal prefix {prefix} as it has no '
                             'common encoding format')

            #     value = int(suffix)
            #             if (prefix == dec_prefix and value == dec_first_value + dec_count
            #                     and len(suffix) == dec_len):
            #                 dec_count += 1
            #                 dec_names.append(name)
            #             elif not dec_count:
            #                 dec_prefix, dec_count, dec_first_cp, dec_first_value, dec_len = (
            #                     prefix, 1, cp, value, len(suffix),
            #                 )

            # if not dec_found and dec_count:
            #     # Best compression by trial and error
            #     if dec_count >= 7 and dec_len >= 2:
            #             dec_03_prefixes[dec_prefix].extend(
            #                 range(dec_first_cp, dec_first_cp + dec_count))
            #             for name in dec_names:
            #                 del names[name]
            #     dec_names.clear()
            #     dec_count = 0

        return names, {}

        # # Create decimal ranges we discover (hard-coded for now)
        # for prefix, cp_values in dec_prefixes.items():
        #     logging.info(f'Creating a range for discovered dec prefix "{prefix}"')
        #     ranges = cps_to_ranges(cp_values)
        #     ucn_ranges[prefix] = UCN_Ranges(UCN_RangesKind.CP_03D_SUFFIX, ranges)

    def unicode_names(self):
        names = {}
        ucn_ranges = {}

        hex_04_prefixes = defaultdict(list)
        dec_03_prefixes = defaultdict(list)
        range_lines = []
        skip_blocks = ('Surrogate', 'Private Use')

        for line in self.unicode_data_lines():
            name = line[1]
            if name == '<control>':
                continue
            # Line[0] is an integer, or a [first, last] range designation
            cp = line[0]
            if isinstance(cp, int):
                # Separate out the hex04 prefixes immediately
                cp_hex = f'{cp:04X}'
                if name.endswith(cp_hex):
                    hex_04_prefixes[name[:-len(cp_hex)]].append(cp)
                else:
                    names[name] = cp
            elif any(word in name for word in skip_blocks):
                pass
            else:
                # Add this range to its UCN_Ranges object
                range_name = line[1]
                for range_prefix, (name_prefix, range_kind) in STANDARD_UCN_RANGES.items():
                    if range_name.startswith(range_prefix):
                        if name_prefix not in ucn_ranges:
                            ucn_ranges[name_prefix] = UCN_Ranges(range_kind, [])
                        first, last = line[0]
                        ucn_ranges[name_prefix].ranges.append(UCN_Range(first, last, 0))
                        length = last - first + 1
                        logging.info(f'Mapping range "{range_name}" of length {length:,d} '
                                     f'to mame prefix "{name_prefix}"')
                        break
                else:
                    logging.error(f'Error: range "{range_name}" not mapped to a '
                                  'character name prefix')

        # Make a UCN_Ranges object for hex ranges we discover
        for prefix, cp_values in hex_04_prefixes.items():
            logging.info(f'Creating a range for discovered hex prefix "{prefix}"')
            ucn_ranges[prefix] = UCN_Ranges(UCN_RangesKind.CP_04X_SUFFIX,
                                            cps_to_ranges(cp_values))

        # Dicover decimal ranges and create UCN_Ranges objects for them
        names, dec_ranges = self.find_decimal_ranges(names)
        ucn_ranges.update(dec_ranges)

        aliases = self.name_aliases({'control', 'alternate', 'correction'})

        # Sanity check - a UCN_Ranges prefix must not appear in the names as it then
        # cannot be decoded
        assert all(prefix not in names for prefix in ucn_ranges)

        return UnicodeNames(names, ucn_ranges, aliases)

    def name_aliases_lines(self):
        if not self.na_lines:
            with open(os.path.join(self.ucd_dir, 'NameAliases.txt'), 'r') as f:
                self.na_lines = f.readlines()

        return self.na_lines

    def name_aliases(self, kinds):
        '''Read all name aliases of the given kinds (e.g. 'control').

        Returns an alias->codepoint dictionary.'''
        result = {}
        for line in self.name_aliases_lines():
            if not is_comment(line):
                cp, name, kind = line.strip().split(';')
                if kind in kinds:
                    result[name] = int(cp, 16)

        return result

    def east_asian_width_categories(self, categories):
        cps = set()
        for line in self.pertinent_lines('EastAsianWidth.txt'):
            if line[1] in categories:
                add_range(cps, line[0])

        return cps

    def property_cps(self, prop):
        cps = set()
        for line in self.pertinent_lines('DerivedCoreProperties.txt'):
            if len(line) != 2:
                # Don't implement property-value pairs
                continue
            if line[1] == prop:
                add_range(cps, line[0])
        return cps

    #
    # This following description is Markus Kuhn's, taken from
    # https://www.cl.cam.ac.uk/~mgk25/ucs/wcwidth.c:
    #
    # ------
    #
    # [...] define the column width of an ISO 10646 character as follows:
    #
    #    - The null character (U+0000) has a column width of 0.
    #
    #    - Other C0/C1 control characters and DEL will lead to a return
    #      value of -1.
    #
    #    - Non-spacing and enclosing combining characters (general
    #      category code Mn or Me in the Unicode database) have a
    #      column width of 0.
    #
    #    - SOFT HYPHEN (U+00AD) has a column width of 1.
    #
    #    - Other format characters (general category code Cf in the Unicode
    #      database) and ZERO WIDTH SPACE (U+200B) have a column width of 0.
    #
    #    - Hangul Jamo medial vowels and final consonants (U+1160-U+11FF)
    #      have a column width of 0.
    #
    #    - Spacing characters in the East Asian Wide (W) or East Asian
    #      Full-width (F) category as defined in Unicode Technical
    #      Report #11 have a column width of 2.
    #
    #    - All remaining characters (including all printable
    #      ISO 8859-1 and WGL4 characters, Unicode control characters,
    #      etc.) have a column width of 1.
    #
    # ------
    #
    # For our purposes the control characters (except U+0009 CHARACTER TABULATION) are all
    # unprintable so are replaced and never queried; the tab is replaced by a variable
    # number of spaces.  For definiteness these will all be treated as being of length
    # zero.  If for some reason the -1 distinction is needed it is easy to add.
    #
    # I build two character ranges - those will length zero, and those with length 2.
    # What remains has length 1.
    def width_0_cps(self):
        cps = set()
        # Add control characteres
        cps.update(range(0x00, 0x1f + 1))
        cps.update(range(0x7f, 0x9f + 1))
        # Add non-spacing and enclosing combining characters, and other format characters.
        cps.update(self.ucd_categories(('Mn', 'Me', 'Cf')))
        # Add ZERO WIDTH SPACE
        cps.add(0x200B)
        # Add Hangul Jamo medial vowels and final consonants
        cps.update(range(0x1160, 0x11ff + 1))
        # Remove SOFT HYPHEN
        cps.remove(0x00AD)
        return cps

    def width_2_cps(self):
        # Add East Asian Wide and East Asian Full Width
        return self.east_asian_width_categories(('F', 'W'))

    def printable_cps(self):
        return self.ucd_categories(['L', 'M', 'N', 'P', 'S', 'Zs'])

    def composition_exclusion_cps(self):
        cps = set()
        for line in self.pertinent_lines('CompositionExclusions.txt'):
            cps.add(line[0])
        return cps

    def print_decompositions(self, var_name):
        decompositions = []
        for line in self.unicode_data_lines():
            if line[5]:
                parts = line[5].split()
                is_compatibility = parts[0].startswith('<')
                if is_compatibility:
                    parts = parts[1:]
                line = [line[0]] + list(int(cp, 16) for cp in parts)
                line = [f'0x{elt:04x}' for elt in line]
                line.insert(1, str(is_compatibility))
                decompositions.append(line)

        print(f'{var_name} = (')
        for decomp in decompositions:
            print('    (' + ', '.join(part for part in decomp) + '),')
        print(')')

    def print_combining_classes(self, var_name):
        classes = defaultdict(set)
        for line in self.unicode_data_lines():
            if line[3] != '0':
                classes[line[3]].add(line[0])

        for cls, cps in classes.items():
            classes[cls] = cps_to_ranges(cps)

        ranges = sorted((start, end, cls) for cls, ranges in classes.items()
                        for start, end in ranges)

        print('# Character ranges with a non-zero combining class (i.e., non-starters)')
        print(f'{var_name} = (')
        for ranges_chunk in chunks(ranges, 3):
            print('    ' + ', '.join(f'(0x{start:04x}, 0x{end:04x}, {cls})'
                                     for start, end, cls in ranges_chunk) + ',')
        print(')')

    def print_header(self, comment_lines=[]):
        argv = sys.argv.copy()
        argv[1] = '<UCD-dir>'
        print('#')
        print(f'# Automatically generated from Unicode {self.unicode_version()} data files with:')
        print('#\n#    python3', ' '.join(argv))
        print('#\n# Do not edit!')
        if comment_lines:
            print('#')
            for line in comment_lines:
                print(f'# {line}')
        print('#\n\n')

    def cp_range_lines(self, var_name, cps):
        ranges = cps_to_ranges(cps)
        yield f'{var_name}_ranges = ('
        for ranges_chunk in chunks(ranges, 4):
            yield ('    ' + ', '.join(f'(0x{r[0]:04x}, 0x{r[1]:04x})'
                                      for r in ranges_chunk) + ',')
        yield ')'

    def print_ranges(self, var_name, cps, *, new_line=True):
        for line in self.cp_range_lines(var_name, cps):
            print(line)
        if new_line:
            print()

    def print_normalization_form_tables(self):
        self.print_header(['Tables to handle Unicode Normalization Forms'])
        self.print_combining_classes('combining_class_ranges')
        print('\n')
        self.print_decompositions('decompositions')
        print('\n')
        self.print_ranges('composition_exclusion', self.composition_exclusion_cps(),
                          new_line=False)

    def print_all_ranges(self):
        self.print_header()
        for prop in ['XID_Start', 'XID_Continue']:
            self.print_ranges(prop, self.property_cps(prop))
        self.print_ranges('is_printable', self.printable_cps())
        self.print_ranges('width_0', self.width_0_cps())
        self.print_ranges('width_2', self.width_2_cps())

    def print_binary_string(self, comment_lines, var_name, raw):
        self.print_header(comment_lines)
        print(f'{var_name} = (')
        for raw_part in chunks(raw, 20):
            print("  b'" + ''.join(f'\\x{c:02x}' for c in raw_part) + "'")
        print(')')


@dataclass(slots=True)
class Node:
    prefix: str
    cp: int
    children: object


@dataclass(slots=True)
class NodeStats:
    node_count: int
    children_count: int
    empty_count: int
    prefixes: object


def encode_strings(strings):
    orig_strings = strings

    total = sum(len(s) for s in strings)
    logging.info(f'{len(strings):,d} strings of total length {total:,d}')

    # Remove all strings contained in others as they are guaranteed to be found
    strings = set(strings)
    ordered = sorted(strings, key=lambda s: len(s))
    for n, s in enumerate(ordered):
        if any(s in t for t in ordered[n + 1:]):
            strings.remove(s)
    del ordered

    total = sum(len(s) for s in strings)
    logging.info(f'Substrings removed; {len(strings):,d} '
                 f'strings remain of total length {total:,d}')

    def all_prefixes(s):
        return (s[:n] for n in range(1, len(s) + 1))

    def all_suffixes(s):
        return (s[n:] for n in range(1, len(s)))

    # Maintain a dictionary of all string prefixes, mapping the prefix to the strings that
    # begin with it
    prefixes = defaultdict(set)
    for s in strings:
        for p in all_prefixes(s):
            prefixes[p].add(s)
    # Sort so that remove_unuseable_prefixes can quickly get the longest prefix
    prefixes = {prefix: prefixes[prefix]
                for prefix in sorted(prefixes, key=lambda s: len(s), reverse=True)}

    def remove_unuseable_prefixes(strings, prefixes):
        suffixes = defaultdict(set)
        for s in strings:
            for suffix in all_suffixes(s):
                if not s.startswith(suffix):
                    suffixes[suffix].add(s)
        # Remove unuseable prefixes, retaining ordering by length
        for prefix in set(prefixes).difference(suffixes):
            del prefixes[prefix]
        # Return an arbitrary string providing the longest prefix
        for longest in prefixes:
            return list(suffixes[longest])[0], longest
        else:
            return '', ''

    def best_user(users):
        def score(s):
            for cursor in range(1, len(s)):
                prefix = s[cursor:]
                if prefix in prefixes:
                    return len(prefix)
            return 0

        scores = {score(s): s for s in users}
        return scores[max(scores)]

    def remove_string(s):
        strings.remove(s)
        for p in set(all_prefixes(s)).intersection(prefixes):
            prefixes[p].remove(s)
            if not prefixes[p]:
                del prefixes[p]

    # Find longest overlap given prior string
    def chains(strings, prefixes):
        def build_chain(strings, prefixes):
            s, prefix = remove_unuseable_prefixes(strings, prefixes)
            if not prefix:
                return
            # user = best_user(prefixs[prefix])
            # print(f'Beginning a new chain with <{s}> for the benefit of <{user}>')
            chain = s
            cursor = 0
            while True:
                remove_string(s)
                # Increment the cursor until a prefix is found
                for cursor in range(cursor + 1, len(chain)):
                    prefix = chain[cursor:]
                    if prefix in prefixes:
                        s = best_user(prefixes[prefix])
                        chain += s[len(prefix):]
                        break
                else:
                    return chain

        while True:
            chain = build_chain(strings, prefixes)
            if not chain:
                break
            # print(f'built chain of length {len(chain)} bytes')
            yield chain

    result = ''.join(chains(strings, prefixes))
    residual = ''.join(strings)
    result += residual
    logging.debug(f'Adding residual {len(strings):,d} strings of size {len(residual):,d} bytes')

    string_offsets = {string: result.find(string) for string in orig_strings}
    return result, string_offsets


class BitStream:

    def __init__(self):
        self.raw = bytearray()
        self.cursor = 0

    def write(self, value, bit_len):
        raw = self.raw
        assert value.bit_length() <= bit_len
        new_size = (self.cursor + bit_len + 7) // 8
        raw += bytes(new_size - len(raw))
        # Shift value into position
        value <<= (new_size * 8 - self.cursor - bit_len)
        # Convert value to big-endian bytes
        vbytes = value.to_bytes((value.bit_length() + 7) // 8, 'big')
        for pos in range(-1, -len(vbytes) - 1, -1):
            raw[pos] += vbytes[pos]
        self.cursor += bit_len


class RadixTree:

    def __init__(self):
        self.root = Node('', -1, [])

    def add_names(self, names):
        for name, cp in names.items():
            self.add_name(name, cp)

    def add_name(self, name, cp):
        def common_prefix(strings):
            return "".join(c for c, *_ in takewhile(
                lambda chars: len(set(chars)) == 1,
                zip_longest(*strings)))

        # Walk the tree
        node = self.root
        remaining = name
        while True:
            assert remaining
            for child_num, child in enumerate(node.children):
                # Find common prefix
                prefix = common_prefix((remaining, child.prefix))
                if prefix:
                    break
                # Continue and test the next child
            else:
                # No child had a common prefix.  Add a new child node.
                node.children.append(Node(remaining, cp, []))
                return

            # Recurse down the radix tree with the remaining name, if the child's prefix
            # is a full match
            n = len(prefix)
            if prefix == child.prefix:
                if prefix == remaining:
                    if child.cp != -1:
                        raise ValueError(f'{name} already in tree')
                    child.cp = cp
                    return
                # Descend / recurse down the nodes
                remaining = remaining[n:]
                node = child
                continue

            # The common prefix is shorter than the child's prefix.  Create a new node
            # with one or two children, one being the old node child with the common
            # prefix removed.
            child.prefix = child.prefix[n:]
            # One child is the prefix-reduced old node
            replacement_node = Node(prefix, -1, [child])
            # If the text being added is the common prefix, set the new node's value,
            # otherwise add another child
            if remaining == prefix:
                replacement_node.cp = cp
            else:
                replacement_node.children.append(Node(remaining[n:], cp, []))
            node.children[child_num] = replacement_node
            return

    def to_names(self):
        def recurse(names, node, prefix):
            if node.cp != -1:
                names[prefix] = node.cp
                for child in node.children:
                    recurse(names, child, prefix + child.prefix)

        names = {}
        recurse(names, self.root, '')
        return names

    def lookup_node(self, name):
        def recurse(node, suffix):
            if suffix == '':
                print(f'{name} found')
                return node
            print(f'{name} remaining <{suffix}>')
            for n, child in enumerate(node.children, start=1):
                print(f'child {n}/{len(node.children)} has prefix {child.prefix}')
                if suffix.startswith(child.prefix):
                    return recurse(child, suffix[len(child.prefix):])
            print(f'{name} not found')
            return None

        return recurse(self.root, name)

    def unique_strings(self, max_len=27):
        def break_up_long_strings(max_len):
            def recurse(node, max_len):
                if len(node.prefix) > max_len:
                    node.prefix, residual = node.prefix[:max_len], node.prefix[max_len:]
                    new_node = Node(residual, node.cp, node.children)
                    node.cp = -1
                    node.children = [new_node]
                for child in node.children:
                    recurse(child, max_len)

            recurse(self.root, max_len)

        def recurse_stats(stats, node):
            stats.node_count += 1
            stats.children_count += bool(node.children)
            if node.cp == -1:
                stats.empty_count += 1
            stats.prefixes.add(node.prefix)
            for child in node.children:
                recurse_stats(stats, child)

        break_up_long_strings(max_len)
        stats = NodeStats(0, 0, 0, set())
        recurse_stats(stats, self.root)

        logging.debug(f'{stats.node_count:,d} nodes (of which {stats.children_count:,d} '
                      f'have children and {stats.empty_count:,d} have no value)')
        logging.debug(f'{len(stats.prefixes)} prefixes')

        return stats.prefixes

    def encode(self, string_offsets):
        # Node encoding:
        #   2 bits: cp_size
        #   1 bit: is_last_child
        #   6 bits value N:
        #      0-37: the string is the letter CHARS[N]
        #      38-63: the length of the string is N - 36 (2 ... 27)
        #   If not single letter:
        #      16 bits: the offset of the string
        #   If cp_size:
        #      bits_for_cp_size: the value
        #       1 bit: has children
        #   else:
        #      has_children = True
        #   If has children:
        #      21 bits: the bit offset
        def recurse_encode(parent):
            parent.children.sort(key=lambda node: node.cp)
            fc_cursors = [recurse_encode(node) for node in parent.children]

            fc_cursor = stream.cursor
            prior_cp = 0
            for node, node_fc_cursor in zip(parent.children, fc_cursors):
                bit_len = 9
                if len(node.prefix) <= 1:
                    value = CHARS.index(node.prefix[0])
                else:
                    value = 36 + len(node.prefix)
                    assert value < 64
                if node.cp != -1:
                    bits = (node.cp - prior_cp).bit_length()
                    cp_size = bisect_left(CP_BITS, bits)
                    assert 1 <= cp_size <= 3
                    bits = CP_BITS[cp_size]
                    value += (cp_size << 7)
                if node is parent.children[-1]:
                    value += 0x40
                if len(node.prefix) > 1:
                    offset = string_offsets[node.prefix]
                    value = (value << 16) + offset
                    bit_len += 16
                if node.cp != -1:
                    value = (((value << bits) + (node.cp - prior_cp)) << 1) + bool(node.children)
                    bit_len += bits + 1
                    prior_cp = node.cp
                if node.children:
                    value = (value << 21) + node_fc_cursor
                    bit_len += 21

                stream.write(value, bit_len)

            return fc_cursor

        stream = BitStream()
        fc_offset = recurse_encode(self.root)
        # print(f'Encoded trie has size {len(stream.raw):,d} bytes')
        return bytes(stream.raw), fc_offset


def pertinent_lines(filename, is_ucd):
    with open(filename, 'r') as f:
        for line in f.readlines():
            c = line.find('#')
            if c != -1:
                line = line[:c]
            line = line.strip()
            if line:
                parts = [part.strip() for part in line.split(';')]
                if is_ucd:
                    parts[0] = [int(cp, 16) for cp in parts[0].split('..')]
                    if len(parts[0]) == 1:
                        parts[0] = parts[0][0]
                yield parts


def print_name_db(ucd):
    names = ucd.unicode_names()

    # Build a radix tree from the names and aliases
    tree = RadixTree()
    tree.add_names(names.names)
    tree.add_names(names.aliases)

    # Add special prefixes
    assert len(names.ranges) < LAST_SPECIAL - FIRST_SPECIAL + 1
    for encoding, prefix in enumerate(names.ranges, start=FIRST_SPECIAL):
        tree.add_name(prefix, encoding)
        logging.info(f'Special prefix {encoding:X}: {prefix}')

    # Process the tree
    prefixes_long, string_offsets = encode_strings(tree.unique_strings())
    binary_radix_tree, fc_offset = tree.encode(string_offsets)

    # One long string
    packed_prefixes = encode_string(prefixes_long)
    ucn = UnicodeCharacterNames(binary_radix_tree, fc_offset, packed_prefixes,
                                list(names.ranges.values()))

    # Round trip
    raw_db = ucn.to_bytes()
    ucn = UnicodeCharacterNames.from_bytes(raw_db)

    # Run tests
    tests = 0
    fails = 0
    for line in pertinent_lines('src/kcpp/unicode/tests/name_to_cp.txt', False):
        cp_hex, name = line[0].split(':')
        our_cp = ucn.lookup(name)
        try:
            if cp_hex:
                cp = int(cp_hex, 16)
                assert cp == our_cp
            else:
                assert our_cp == -1
        except AssertionError:
            logging.error(f'test {cp_hex}/{name} failed')
            fails += 1
        tests += 1

    if fails:
        exit(1)

    # filename = os.path.join('unicode', f'name_to_cp-{ucd.unicode_version()}.db')
    # with open(filename, 'wb') as f:
    #     f.write(raw_db)
    # print(f'Wrote database to {filename}')

    version = ucd.unicode_version()
    comment_lines = [
        f'The Unicode {version} character names stored as a highly-compressed radix tree and',
        'prefix dictionary.  Lookups are performed rapidly on the compressed binary image.',
        '',
        'Statistics:',
        f'  Number of codepoints: {names.n_codepoints():,d}',
        f'  Number generated algorithmically: {names.n_generated():,d}',
        f'  Number stored with names directly: {names.n_non_generated():,d}',
        f'  Number of range prefixes: {names.n_generated_prefixes():,d}',
        f'  Number of aliases: {names.n_aliases():,d}',
        f'  Number of strings: {names.n_strings():,d}',
        '',
        f'  String dictionary size: {len(packed_prefixes):,d} bytes',
        f'  Radix tree size: {len(binary_radix_tree):,d} bytes',
        f'  Metadata size: {len(raw_db) - len(binary_radix_tree) - len(packed_prefixes):,d} bytes',
        f'  Total binary size: {len(raw_db):,d} bytes',
        '',
        f'  Bytes per codepoint: {len(raw_db) / names.n_codepoints():.4f}',
        f'  Bytes per string {len(raw_db) / names.n_strings():.4f}',
    ]
    ucd.print_binary_string(comment_lines, 'cp_name_db', raw_db)


class ColouredFormatter(logging.Formatter):

    grey = "\x1b[38;20m"
    yellow = "\x1b[33;20m"
    red = "\x1b[31;20m"
    bold_red = "\x1b[31;1m"
    reset = "\x1b[0m"
    format = '%(levelname)s:%(message)s'

    FORMATS = {
        logging.DEBUG: grey + format + reset,
        logging.INFO: grey + format + reset,
        logging.WARNING: yellow + format + reset,
        logging.ERROR: bold_red + format + reset,
        logging.CRITICAL: bold_red + format + reset
    }

    def format(self, record):
        log_fmt = self.FORMATS.get(record.levelno)
        formatter = logging.Formatter(log_fmt)
        return formatter.format(record)


def main():
    logging.basicConfig(level=logging.INFO, formatter=ColouredFormatter())

    parser = argparse.ArgumentParser(
        'unidump',
        description='Unicode datafile processor.  Processes the raw files of the unicode '
        'character database directory passed on the command line.  Output is written to '
        'stdout.'
    )

    parser.add_argument('ucd-dir', help='UCD directory')
    parser.add_argument('command', help='command.  "ranges" outputs character ranges including '
                        'XID_Start, XID_Continue, is_printable, width_0 and width_2.  "name_db" '
                        'ourputs a compressed character name database.',
                        choices=['char_ranges', 'name_db', 'nf_tables'])
    args = vars(parser.parse_args())

    ucd = UnicodeDirectory(args['ucd-dir'])
    command = args['command']
    if command == 'char_ranges':
        ucd.print_all_ranges()
    elif command == 'name_db':
        print_name_db(ucd)
    elif command == 'nf_tables':   # Normalization form tables
        ucd.print_normalization_form_tables()


if __name__ == '__main__':
    main()
