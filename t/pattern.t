#!/usr/bin/env perl
use strict;
use warnings;

use Test::More;
use FindBin qw($Bin);
use lib "$Bin/../lua";

use PureLua::Pattern;

# 1. literal substring.
{
    my @r = PureLua::Pattern::find('hello,world', ',');
    is_deeply(\@r, [6, 6], 'literal "," found at its real position');
    my $m = PureLua::Pattern::match('hello,world', ',');
    is($m, ',', 'match() returns the literal match itself');
}

# 2. %d+ digit runs, via gmatch - the exact shape used by the real
# scripts' message-field parsing.
{
    my $it = PureLua::Pattern::gmatch_iterator('a12 b345 c6', '%d+');
    my @all;
    while (defined(my $m = $it->())) { push @all, $m; }
    is_deeply(\@all, [ '12', '345', '6' ], 'gmatch collects every %d+ run');
}

# 3. the real splitStrByChar pattern: '[^' .. sepChar .. ']+', built
# dynamically from a one-character separator.
{
    my $sepChar = ',';
    my $pattern = '[^' . $sepChar . ']+';
    my $it = PureLua::Pattern::gmatch_iterator('aa,bb,cc', $pattern);
    my @parts;
    while (defined(my $m = $it->())) { push @parts, $m; }
    is_deeply(\@parts, [ 'aa', 'bb', 'cc' ], 'negated single-char class splits on the separator');
}

# 4. a-z style range inside a set (cheap, standard character-class
# parsing - not itself seen in the corpus, but free once sets exist).
{
    my @r = PureLua::Pattern::find('123abc456', '[a-z]+');
    is_deeply(\@r, [4, 6], 'a-z range inside a set matches the letter run');
}

# 5. gsub with a literal string replacement and with a function
# replacement (the two kinds the real scripts' gsub call-sites use).
{
    my ($out, $n) = PureLua::Pattern::gsub('a,b,c', ',', ';');
    is($out, 'a;b;c', 'gsub with a literal string replacement');
    is($n, 2, 'gsub reports the substitution count');

    my ($out2, $n2) = PureLua::Pattern::gsub('a1b22c3', '%d+', sub { return '[' . $_[0] . ']'; });
    is($out2, 'a[1]b[22]c[3]', 'gsub with a function replacement');
    is($n2, 3, 'gsub with a function replacement reports the right count');

    my ($out3, undef) = PureLua::Pattern::gsub('abc', '%d+', sub { return undef; });
    is($out3, 'abc', 'a function replacement returning undef keeps the original (no match here, trivially true)');
}

# 6. anchors and the full class set; expected values taken from luajit.
{
    is_deeply([ PureLua::Pattern::find('abc', '^abc') ], [ 1, 3 ], '^ anchors at the start');
    is_deeply([ PureLua::Pattern::find('xabc', '^abc') ], [], '^ does not match later in the string');
    is(scalar PureLua::Pattern::match('hello world', '%a+'), 'hello', '%a+ matches a letter run');
    is(scalar PureLua::Pattern::match('  x', '^%s*$'), undef, '^...$ requires the whole string');
    is(scalar PureLua::Pattern::match('   ', '^%s*$'), '   ', '^%s*$ matches an all-space string');
}

# 7. malformed patterns die with real Lua's error text.
{
    my %cases = (
        '%'    => "malformed pattern (ends with '%')",
        '[a'   => "malformed pattern (missing ']')",
        '(a'   => 'unfinished capture',
        'a)'   => 'invalid pattern capture',
        '%1'   => 'invalid capture index',
        '%b('  => 'unbalanced pattern',
        '%f'   => "missing '[' after '%f' in pattern",
    );
    for my $p (sort keys %cases) {
        eval { PureLua::Pattern::match('ab', $p) };
        is($@, "$cases{$p}\n", "pattern '$p' dies with Lua's message");
    }
}

# 8. issue #6: '?' is a real 0-or-1 quantifier, and init == 0 means
# the start of the string.
{
    is_deeply([ PureLua::Pattern::find('ac', 'ab?c') ], [ 1, 2 ], '? matches zero occurrences');
    is_deeply([ PureLua::Pattern::find('abc', 'ab?c') ], [ 1, 3 ], '? matches one occurrence');
    is_deeply([ PureLua::Pattern::find('ab?c', 'ab?c') ], [], '? is not a literal question mark');
    is_deeply([ PureLua::Pattern::find('abc', 'a', 0) ], [ 1, 1 ], 'init 0 is clamped to the start');
    is_deeply([ PureLua::Pattern::find('abc', '', 10) ], [ 4, 3 ], 'init past the end is clamped to the end');
}

# 9. captures, back-references, %b, %f and the lazy '-' quantifier.
{
    is_deeply([ PureLua::Pattern::match('key = value', '(%w+)%s*=%s*(%w+)') ], [ 'key', 'value' ],
        'match returns every capture');
    is_deeply([ PureLua::Pattern::find('key = value', '(%w+)%s*=%s*(%w+)') ], [ 1, 11, 'key', 'value' ],
        'find returns start, end, then the captures');
    is_deeply([ map { ref $_ ? $$_ : $_ } PureLua::Pattern::match('abc', '()b()') ], [ 2, 3 ],
        'position captures yield 1-based offsets');
    ok(ref((PureLua::Pattern::match('abc', '()b'))[0]), 'a position capture is marked as a number, not a string');
    is(scalar PureLua::Pattern::match('abcabc', '(abc)%1'), 'abc', '%1 back-reference');
    is(scalar PureLua::Pattern::match('<a<b>>c', '%b<>'), '<a<b>>', '%b matches a balanced pair');
    is(scalar PureLua::Pattern::match('THE (quick) fox', '%f[%a]%a+', 5), 'quick', '%f frontier');
    is(scalar PureLua::Pattern::match('<<a>>', '<(.-)>'), '<a', '- is lazy');
    is(scalar PureLua::Pattern::match('<<a>>', '<(.*)>'), '<a>', '* is greedy');
}

# 10. gsub replacement templates.
{
    is_deeply([ PureLua::Pattern::gsub('hello world', '(%w+)', '<%1>') ], [ '<hello> <world>', 2 ], '%1 in a template');
    is_deeply([ PureLua::Pattern::gsub('hello world', '%w+', '%0 %0', 1) ], [ 'hello hello world', 1 ],
        '%0 and a substitution limit');
    is_deeply([ PureLua::Pattern::gsub('abc', '', '-') ], [ '-a-b-c-', 4 ], 'an empty match advances one character');
}

# 11. recursion depth limit matches luajit: 200 nested '?' pass, 201 fail.
{
    my @ok = PureLua::Pattern::find('a' x 199, 'a?' x 199);
    is_deeply(\@ok, [ 1, 199 ], '199 nested optional items still match');
    eval { PureLua::Pattern::find('a' x 200, 'a?' x 200) };
    is($@, "pattern too complex\n", '200 nested optional items exceed the depth limit');
}

# 12. capture limit matches luajit: 32 captures pass, 33 fail.
{
    my @caps = PureLua::Pattern::find('a', '()' x 32);
    is(scalar @caps, 34, '32 captures are allowed');
    eval { PureLua::Pattern::find('a', '()' x 33) };
    is($@, "too many captures\n", '33 captures exceed the limit');
}

done_testing;
