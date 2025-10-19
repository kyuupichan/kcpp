# Copyright (c) 2025, Neil Booth.
#
# All rights reserved.
#
'''Compiler frontend.'''


from kcpp.core import TokenKind, SpecialKind
from kcpp.driver import FrontEndBase


__all__ = ['Compiler']


class Compiler(FrontEndBase):

    help_group_name = 'compiler'

    def __init__(self, pp):
        self.pp = pp
        # Language keywords are stable across TUs per frontend
        self.install_language_keywords(pp.language)

    def install_language_keywords(self, language):
        # The common keywords
        self.install_keywords(common_keywords)

        year = language.year
        if language.is_cxx():
            # The common C++ keywords
            self.install_keywords(cxx_common_keywords)

            # C++03 introduced no new keywords.
            if year >= 2011:
                self.install_keywords(cxx11_keywords)

                # C++14 and C++17 and C++23 introduced no new keywords, but C++20 did.
                if year >= 2020:
                    self.install_keywords(cxx20_keywords)

        if language.is_c():
            # C99, C11 and C23 introduced new keywords.
            if year >= 1999:
                # C23 removed some _X keywords, instead making the lower case version
                # without the leading underscore a keyword.  Pass the language year so
                # they are installed conditionally.
                self.install_keywords(c99_keywords, year)
                if year >= 2011:
                    self.install_keywords(c11_keywords, year)
                    if year >= 2023:
                        self.install_keywords(c23_keywords)

    def install_keywords(self, keywords, year=None):
        '''Keywords is a list of keyword strings to install.   If year is not None then
        it is a list of (keyword, removal_year) pairs.'''
        get_identifier = self.pp.get_identifier
        lookup = TokenKind.__getitem__

        if year is None:
            for keyword in keywords:
                get_identifier(keyword.encode()).set_keyword(lookup('kw_' + keyword))
        else:
            for keyword, removal_year in keywords:
                if year < removal_year:
                    get_identifier(keyword.encode()).set_keyword(lookup('kw_' + keyword))

    def process(self, source, multiple):
        '''Call for each source file to be compiled.

        source - the source file to process multiple - True if there are multiple source
        files.  Subsequent calls each pass an additional source file.
        '''
        super().process(source, multiple)
        parser = Parser(self.pp)
        parser.parse_translation_unit()


class Parser:

    def __init__(self, pp):
        self.pp = pp

    def parse_translation_unit(self):
        pp = self.pp
        write = pp.stdout.write
        write('Reading translation unit tokens...\n')
        get_token = self.get_token
        while True:
            token = get_token()
            if token.kind == TokenKind.EOF:
                break
            spelling = pp.token_spelling(token).decode()
            write(f'{spelling} ({token.kind.name})\n')

        write('Done\n')

    def get_token(self):
        token = self.pp.get_token()
        # Convert pp-tokens to tokens
        if token.kind == TokenKind.IDENTIFIER:
            ident = token.extra
            if ident.special & SpecialKind.KEYWORD:
                token.kind = ident.keyword_kind()
        return token


# Keywords common to all C and C++ dialects
common_keywords = ['auto', 'break', 'case', 'char', 'const', 'continue', 'default',
    'do', 'double', 'else', 'enum', 'extern', 'float', 'for', 'goto', 'if', 'int',
    'long', 'register', 'return', 'short', 'signed', 'sizeof', 'static', 'struct',
    'switch', 'typedef', 'union', 'unsigned', 'void', 'volatile', 'while',
]

# Keywords that are not common but in all C++ dialects
cxx_common_keywords = [
    'asm', 'bool', 'catch', 'class', 'const_cast', 'delete', 'dynamic_cast', 'explicit',
    'export', 'false', 'friend', 'inline', 'mutable', 'namespace', 'new', 'operator',
    'private', 'protected', 'public', 'reinterpret_cast', 'static_cast', 'template',
    'this', 'throw', 'true', 'try', 'typeid', 'typename', 'using', 'virtual', 'wchar_t',
]

# Keywords introduced in C++11
cxx11_keywords = [
    'alignas', 'alignof', 'char16_t', 'char32_t', 'constexpr', 'decltype', 'noexcept',
    'nullptr', 'static_assert', 'thread_local',
]

# Keywords introduced in C++20
cxx20_keywords = [
    'char8_t', 'concept', 'consteval', 'constinit', 'co_await', 'co_return', 'co_yield',
    'requires',
]

# Keywords introduced in C99 and year they were removed
c99_keywords = [
    ('inline', 9999),
    ('restrict', 9999),
    ('_Bool', 2023),
    ('_Complex', 9999),
    ('_Imaginary', 9999),
]

# Keywords introduced in C11 and year they were removed
c11_keywords = [
    ('_Alignas', 2023),
    ('_Alignof', 2023),
    ('_Atomic', 9999),
    ('_Decimal128', 9999),
    ('_Decimal32', 9999),
    ('_Decimal64', 9999),
    ('_Generic', 9999),
    ('_Noreturn', 9999),
    ('_Static_assert', 2023),
    ('_Thread_local', 2023),
]

# Keywords introduced in C23
c23_keywords = [
    'alignas', 'alignof', 'bool', 'constexpr', 'false', 'nullptr', 'true', 'typeof',
    'typeof_unqual', '_BitInt',
]
