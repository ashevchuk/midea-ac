#!/usr/bin/env perl
use strict;
use warnings;

use Test::More;
use FindBin qw($Bin);
use lib "$Bin/../lua";
use File::Spec;
use File::Temp qw(tempfile);

use PureLua::Parser;
use PureLua::Eval;
use PureLua::Stdlib;

# Differential fuzzing of table layout against luajit: random table
# constructors followed by random stores (nil included) and table.insert
# calls, comparing `#t` after every step and the pairs() order at the
# end. Both follow from LuaJIT's array/hash layout, which PureLua::Table
# reproduces. String keys are left out: LuaJIT places them by a randomly
# seeded hash, so tables holding them have no single reference layout.
# FUZZ_SEED and FUZZ_CASES override the defaults.

my ($luajit) = grep { -x } map { File::Spec->catfile($_, 'luajit') } File::Spec->path;
plan skip_all => 'luajit not installed - cannot cross-check against the real interpreter' unless $luajit;

my $SEED  = $ENV{FUZZ_SEED}  // 20261231;
my $CASES = $ENV{FUZZ_CASES} // 2000;
srand($SEED);

sub pick   { return $_[ int rand @_ ] }
sub chance { return rand() < $_[0] }

my @CONST_VALUES = (1, 7, '"v"', 'true', 'false', 'nil', '-1', '2^3', '1/0', '0/0', '-0', '(5)', 'not nil', 'true and 4', 'nil or 6');
my @RUNTIME_VALUES = ('x', 'y', 'x + 1', '(g(1))', 'g(1)');

sub small_int { return chance(0.8) ? int(rand 20) : pick(-3, -1, 0, 31, 32, 33, 63, 64, 65, 100, 1000, 2^20) }

sub gen_key {
    my $r = rand;
    return small_int()                    if $r < 0.75;
    return pick('1.5', '-0', '0.5', '2^31', '-2^31') if $r < 0.83;
    return pick('true', 'false')          if $r < 0.88;
    return '(x)'                          if $r < 0.94;
    return pick('x + y', '#t + 1', '#t');
}

sub gen_value {
    return pick(@CONST_VALUES) if chance(0.6);
    return pick(@RUNTIME_VALUES);
}

sub gen_constructor {
    my @fields;
    my $n = chance(0.15) ? 0 : 1 + int rand(chance(0.2) ? 40 : 8);
    for (1 .. $n) {
        my $r = rand;
        if ($r < 0.65) {
            push @fields, gen_value();
        }
        else {
            my $k = gen_key();
            $k = small_int() if $k =~ /#t/;
            push @fields, "[$k] = " . gen_value();
        }
    }
    push @fields, pick('g(0)', 'g(1)', 'g(2)', 'g(3)', '...') if chance(0.25);
    return '{' . join(', ', @fields) . '}';
}

sub gen_case {
    my @lines = (
        'local function g(n) if n == 0 then return end if n == 1 then return 7 end if n == 2 then return 7, nil end return 7, nil, 9 end',
        'local x, y = 3, 2', 'local t = ' . gen_constructor(), 'local r = "" .. #t');
    for (1 .. int rand 14) {
        my $r = rand;
        if ($r < 0.7) {
            my $v = chance(0.3) ? 'nil' : gen_value();
            push @lines, 't[' . gen_key() . "] = $v", 'r = r .. "," .. #t';
        }
        elsif ($r < 0.85) {
            push @lines, 'table.insert(t, ' . gen_value() . ')', 'r = r .. "," .. #t';
        }
        else {
            push @lines, 'table.insert(t, ' . pick(1, 2, '#t', '#t + 1') . ', ' . gen_value() . ')', 'r = r .. "," .. #t';
        }
    }
    push @lines, 'r = r .. "|" for k, v in pairs(t) do r = r .. tostring(k) .. "=" .. tostring(v) .. " " end',
        'return r';
    return join "\n", @lines;
}

my @cases = map { gen_case() } 1 .. $CASES;
unshift @cases, "local t = {1,2,3,4,5,6,7,8,9} t[10] = 1 t[12] = 1 return #t";

sub lua_long_string {
    my ($s) = @_;
    my $eq = '=';
    $eq .= '=' while index($s, "]$eq]") >= 0;
    return "[$eq\[$s]$eq]";
}

my $driver = "local cases = {\n" . join(",\n", map { lua_long_string($_) } @cases) . "\n}\n" . <<'LUA';
for i = 1, #cases do
  local f = assert(loadstring(cases[i]))
  local ok, r = pcall(f, 1, nil, 3)
  io.write(ok and ("OK " .. tostring(r)) or "ERR", "\n")
end
LUA

my ($fh, $path) = tempfile(SUFFIX => '.lua', UNLINK => 1);
print {$fh} $driver;
close $fh;
my @expected = split /\n/, qx{'$luajit' '$path' 2>&1};
is($?, 0, 'luajit ran the cases') or BAIL_OUT('luajit failed');
is(scalar @expected, scalar @cases, 'luajit produced one result per case') or BAIL_OUT('incomplete luajit output');
is($expected[0], 'OK 12', 'canary: LuaJIT border for a table with a hole');

my @mismatch;
for my $i (0 .. $#cases) {
    my $eval = PureLua::Eval->new;
    PureLua::Stdlib->install($eval);
    my $ast = PureLua::Parser->parse("return (function(...)\n$cases[$i]\nend)(1, nil, 3)");
    my @r = eval {
        local $SIG{ALRM} = sub { die "timeout\n" };
        alarm 10;
        my @v = $eval->run($ast);
        alarm 0;
        @v;
    };
    alarm 0;
    my $got = $@ eq "timeout\n" ? 'TIMEOUT' : $@ ? 'ERR' : 'OK ' . $eval->_tostring($r[0]);
    push @mismatch, "case $i:\n$cases[$i]\n    luajit: $expected[$i]\n    ours:   $got" if $got ne $expected[$i];
}

is(scalar @mismatch, 0, "all $CASES table-layout cases agree with luajit (seed $SEED)")
    or diag(join "\n", @mismatch[0 .. ($#mismatch < 4 ? $#mismatch : 4)]);

done_testing;
