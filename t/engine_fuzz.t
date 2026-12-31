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

# Differential fuzzing of the whole engine (lexer, parser, evaluator,
# stdlib) against luajit: random expressions and random small programs
# run through both, and every returned value (type, exact number bits,
# string bytes, table contents) and every error/no-error outcome must
# agree. Only constructs and library functions this engine provides are
# generated; anything else is expected to fail loudly, which is a
# separate property. FUZZ_SEED and FUZZ_CASES override the defaults.

my ($luajit) = grep { -x } map { File::Spec->catfile($_, 'luajit') } File::Spec->path;
plan skip_all => 'luajit not installed - cannot cross-check against the real interpreter' unless $luajit;

my $SEED  = $ENV{FUZZ_SEED}  // 20261230;
my $CASES = $ENV{FUZZ_CASES} // 3000;
srand $SEED;

sub pick   { return $_[ int rand @_ ] }
sub chance { return rand() < $_[0] }

# ---- expression generator --------------------------------------------------

my @NUMBER_LITERALS = (
    0 .. 10, 0 .. 3, '0.5', '1.5', '2.25', '1e3', '1E-2', '.5', '5.', '0x10', '0xff', '0XA',
    '3.0', '1e308', '1e309', '9007199254740993', '4294967296', '2147483648', '123456789012',
    '0.1', '0.2', '0.3', '1e-320', '255', '256', '65535',
);
my @STRING_LITERALS = (
    '""', '"abc"', '"10"', '" 10 "', '"0x10"', '"0X1f"', '"1e2"', '"  -3.5 "', '"+5"', '"-0x10"',
    '"inf"', '"nan"', '"0x"', '"1e"', '"."', '"5."', '".5"', '"\t7\n"', '"1 2"', '"- 1"',
    '"\65\066"', '"a\nb"', '"\\\\"', '"\""', "'x'", '"\0z"', '[[raw]]', '[==[a]]b]==]',
    '"ff"', '"zz"', '"Hello, World"', '"%d"', '"%5.2f"', '"%s|%s"', '"%x"', '"%q"', '"%c"',
    '"%g"', '"%e"', '"%o"', '"%i"', '"%u"', '"%X"', '"%-5d|"', '"%+d"', '"%05.1f"', '"%.3s"',
    '"%%"', '"%5s"', '"%#x"',
);
my @NUMERIC_STRINGS = (
    '"10"', '" 10 "', '"0x10"', '"0X1f"', '"1e2"', '"  -3.5 "', '"+5"', '"-0x10"', '"5."', '".5"',
    '"\t7\n"', '"inf"', '"nan"', '"0x1p4"', '"1E-2"', '"007"', '"1e-1048576"', '"0x1e1048576"',
    '"1e1048575"', '"0x.8p1"',
);
my @FORMATS = (
    [ '"%d"', 'n' ], [ '"%5.2f"', 'n' ], [ '"%s|%s"', 'aa' ], [ '"%x"', 'n' ], [ '"%q"', 'a' ],
    [ '"%c"', 'n' ], [ '"%g"', 'n' ], [ '"%e"', 'n' ], [ '"%o"', 'n' ], [ '"%i"', 'n' ],
    [ '"%u"', 'n' ], [ '"%X"', 'n' ], [ '"%-5d|"', 'n' ], [ '"%+d"', 'n' ], [ '"%05.1f"', 'n' ],
    [ '"%.3s"', 'a' ], [ '"%%"', '' ], [ '"%5s"', 'a' ], [ '"%#x"', 'n' ], [ '"%a"', 'n' ],
    [ '"%.0f|%.10g"', 'nn' ], [ '"%#o|%+.3e"', 'nn' ], [ '"%5.1s|%-3c|"', 'an' ], [ '"%G %E"', 'nn' ],
    [ '"%.14g"', 'n' ], [ '"% d"', 'n' ], [ '"%.3x"', 'n' ], [ '"%100d"', 'n' ], [ '"%y"', 'n' ],
    [ '"%d %d"', 'n' ], [ '"%05s|%-05s|"', 'aa' ], [ '"%.0s|%5.1s|%.s"', 'aaa' ], [ '"%q"', 'c' ],
    [ '"%q|%q"', 'cc' ],
);
my @CONTROL_STRINGS = ( '"\1\2\31\127"', '"\r\n\t"', '"9\0019"', '"\0"', '"a\\b\"c"', '"\200\255"' );

sub gen_num_leaf {
    return chance(0.8) ? pick(@NUMBER_LITERALS) : pick(@NUMERIC_STRINGS);
}

sub gen_str_leaf {
    return chance(0.85) ? pick(@STRING_LITERALS) : pick(@NUMERIC_STRINGS);
}

sub gen_small { return pick(-3 .. 5, '1.5', '-0.5', '2^31', '"2"', '3.5', '-2.5') }

sub paren { return chance(0.6) ? "($_[0])" : $_[0] }

# A value of the requested kind ('num', 'str', 'bool', 'scalar' or 'any'); with
# a small probability, deliberately of the wrong kind.
sub gen_expr {
    my ($d, $kind) = @_;
    $kind //= 'any';
    # A table's text holds its address, which no slice of it can be compared on.
    return chance(0.2) ? pick('nil', 'true', 'false') : gen_expr($d, pick(qw(num str bool))) if $kind eq 'scalar';
    $kind = pick(qw(num str bool any)) if chance(0.06);
    $kind = pick(qw(num num str bool)) if $kind eq 'any' && chance(0.85);
    if ($kind eq 'any') {
        return pick('nil', 'true', 'false', '{}', '{1, 2, 3}', '{a = 1}', '{[1] = "x", 2}', '{n = {1}}');
    }
    my $leaf = $d <= 0 || chance(0.3);
    if ($kind eq 'num') {
        return gen_num_leaf() if $leaf;
        my $sub = sub { paren(gen_expr($d - 1, $_[0] // 'num')) };
        my $r = int rand 19;
        return '-' . $sub->()                                              if $r == 0;
        return $sub->() . ' ' . pick(qw(+ - * / % ^)) . ' ' . $sub->()   if $r <= 5;
        return 'tonumber(' . gen_expr($d - 1, pick(qw(num str))) . ')'    if $r == 6;
        return 'tonumber(' . gen_expr($d - 1, pick(qw(num str))) . ', ' . pick(2, 8, 10, 16, 36, '"16"', 1, 37) . ')' if $r == 7;
        return 'math.floor(' . $sub->() . ')'                              if $r == 8;
        return 'math.fmod(' . $sub->() . ', ' . $sub->() . ')'             if $r == 9;
        return '(math.modf(' . $sub->() . '))'                             if $r == 10;
        return 'math.modf(' . $sub->() . ')'                               if $r == 11;
        return 'bit.' . pick(qw(band bor bxor)) . '(' . join(', ', map { $sub->() } 1 .. 1 + int rand 3) . ')' if $r == 12;
        return 'bit.' . pick(qw(bnot)) . '(' . $sub->() . ')'              if $r == 13;
        return 'bit.' . pick(qw(lshift rshift)) . '(' . $sub->() . ', ' . gen_small() . ')' if $r == 14;
        return 'math.ceil(' . $sub->() . ')'                               if $r == 16;
        return 'string.len(' . gen_expr($d - 1, pick(qw(str str num))) . ')' if $r == 17;
        return '#' . pick('{1, 2, nil, 4}', '{1, nil, 3}', '{nil, nil, 3}', '{[1] = 1, [2] = 2, [4] = 4}', '{1, 2, 3, nil}')
            if $r == 18;
        return '#' . paren(gen_expr($d - 1, 'str'));
    }
    if ($kind eq 'str') {
        return gen_str_leaf() if $leaf;
        my $sub = sub { paren(gen_expr($d - 1, $_[0] // 'str')) };
        my $r = int rand 16;
        return $sub->(pick(qw(str num))) . ' .. ' . $sub->(pick(qw(str num))) if $r <= 2;
        return 'tostring(' . gen_expr($d - 1, 'scalar') . ')' if $r == 3;
        return 'string.sub(' . $sub->() . ', ' . gen_small() . (chance(0.6) ? ', ' . gen_small() : '') . ')' if $r == 4;
        return 'string.rep(' . $sub->() . ', ' . gen_small() . (chance(0.3) ? ', ' . gen_str_leaf() : '') . ')' if $r == 5;
        return 'string.reverse(' . $sub->() . ')' if $r == 6;
        if ($r == 7) {
            my ($fmt, $kinds) = @{ pick(@FORMATS) };
            my @args = map {
                  $_ eq 'n' ? gen_expr($d - 1, 'num')
                : $_ eq 'c' ? pick(@CONTROL_STRINGS)
                :             gen_expr($d - 1, 'scalar')
            } split //, $kinds;
            pop @args if @args && chance(0.05);
            return 'string.format(' . join(', ', $fmt, @args) . ')';
        }
        return 'string.char(' . join(', ', map { pick(65, 97, 0, 255, 256, -1, '66.7', '"48"') } 1 .. 1 + int rand 3) . ')' if $r == 8;
        return paren($sub->()) . ':rep(' . gen_small() . ')' if $r == 9;
        return '(string.gsub(' . $sub->() . ', "%d", "#"))' if $r == 10;
        return 'type(' . gen_expr($d - 1, pick(qw(num str bool any))) . ')' if $r == 11;
        return 'string.' . pick('upper', 'lower') . '(' . $sub->(pick(qw(str num))) . ')' if $r == 13;
        if ($r == 14) {
            my @items = map { $sub->(pick(qw(str num num))) } 1 .. 1 + int rand 4;
            my @rest = chance(0.5) ? () : ( gen_str_leaf(), chance(0.5) ? () : ( gen_small(), chance(0.5) ? () : gen_small() ) );
            return 'table.concat({' . join(', ', @items) . '}' . join('', map { ", $_" } @rest) . ')';
        }
        return '(table.remove(' . pick('{1, 2, 3}', '{"a", "b"}', '{}') . (chance(0.5) ? ', ' . gen_small() : '') . ') or "none")'
            if $r == 15;
        return '({' . $sub->() . ', ' . $sub->() . '})[' . pick(1, 2) . ']';
    }
    my $r = int rand 6;
    my $cmp = pick(qw(< <= > >=));
    return paren(gen_expr($d - 1, 'num')) . " $cmp " . paren(gen_expr($d - 1, 'num')) if $r <= 1;
    return paren(gen_expr($d - 1, 'str')) . " $cmp " . paren(gen_expr($d - 1, 'str')) if $r == 2;
    return paren(gen_expr($d - 1)) . ' ' . pick('==', '~=') . ' ' . paren(gen_expr($d - 1)) if $r == 3;
    return 'not ' . paren(gen_expr($d - 1)) if $r == 4;
    return paren(gen_expr($d - 1)) . ' ' . pick('and', 'or') . ' ' . paren(gen_expr($d - 1));
}

# ---- program generator -----------------------------------------------------
#
# Small programs over a fixed set of variables. Loop counters (c1..c3)
# are never assignment targets, so every loop terminates.

my @VARS = qw(a b c t);

sub gen_value_expr {
    my ($d) = @_;
    my $r = rand;
    return pick(@VARS) if $r < 0.3;
    return pick(@VARS) . ' ' . pick(qw(+ - * .. ==)) . ' ' . gen_expr(1) if $r < 0.45;
    return 't[' . pick(1, 2, 3, '"k"', 'a') . ']' if $r < 0.55;
    return 'f(' . gen_expr(1) . ')' if $r < 0.62;
    return 'g(' . pick(@VARS) . ', ' . gen_expr(1) . ')' if $r < 0.68;
    return gen_expr($d);
}

sub gen_stmt {
    my ($d, $counter) = @_;
    my $r = rand;
    my $v = pick(@VARS);
    my $block = sub { join "\n", map { gen_stmt($d - 1, $counter + 1) } 1 .. 1 + int rand 3 };
    if ($d <= 0 || $r < 0.35) {
        return "$v = " . gen_value_expr(1) if chance(0.6);
        return 't[' . pick(1, 2, 3, '"k"', 'a', 'b') . '] = ' . gen_value_expr(1) if chance(0.5);
        return 't[' . pick('0.1 + 0.2', '0.3', '2^53', '2^53 + 1', '1/3', '-0', '0', '1e15 + 0.5', '0/0', '1.0', gen_expr(1, 'num')) . '] = ' . gen_value_expr(1) if chance(0.4);
        return pick(@VARS) . ', ' . pick(@VARS) . ' = ' . gen_value_expr(1) . ', ' . gen_value_expr(1) if chance(0.5);
        return "local $v = " . gen_value_expr(1);
    }
    my $c = 'c' . ($counter < 3 ? $counter + 1 : 3);
    return 'if ' . gen_value_expr(1) . " then\n" . $block->() . "\nelseif " . gen_value_expr(1) . " then\n" . $block->() . "\nelse\n" . $block->() . "\nend"
        if $r < 0.5;
    return "for $c = " . pick(1, 3, '1.5', '"2"', -1) . ', ' . pick(3, 0, '2.5', -3) . (chance(0.4) ? ', ' . pick(1, -1, '0.5', 2) : '') . " do\n" . $block->() . ($counter == 0 && chance(0.2) ? "\nbreak" : '') . "\nend"
        if $r < 0.62;
    return "do local $c = 0\nwhile $c < " . pick(0 .. 3) . " do\n$c = $c + 1\n" . $block->() . "\nend end"
        if $r < 0.7;
    return "do local $c = 0\nrepeat\n$c = $c + 1\n" . $block->() . "\nuntil $c >= " . pick(1 .. 3) . " end"
        if $r < 0.76;
    # pairs() order is unspecified, so the body must not depend on it:
    # float sums do once their terms are large enough to round.
    return "for k, x in pairs(t) do\nif type(x) == 'number' then a = (tonumber(a) or 0) + 1 end\nend"
        if $r < 0.82;
    return "for i, x in ipairs(t) do\na = h(a, x)\nend" if $r < 0.85;
    return "do\n" . $block->() . "\nend" if $r < 0.89;
    return "local fns = {}\nfor $c = 1, 3 do fns[$c] = function() return $c end end\nb = fns[1]() + fns[3]()" if $r < 0.93;
    return "a = h(" . gen_value_expr(1) . ', ' . gen_value_expr(1) . ")";
}

my $PROGRAM_PRELUDE = <<'LUA';
local a, b, c = 1, "x", nil
local t = {1, 2, 3, k = "v"}
local function f(x) return x, 2 end
local function g(x, y) if x == y then return "same" end return y end
local function h(...) local p, q = ... return q end
local function fib(n) if n < 2 then return n end return fib(n - 1) + fib(n - 2) end
LUA

sub gen_program {
    my $body = join "\n", map { gen_stmt(2, 0) } 1 .. 1 + int rand 5;
    return "$PROGRAM_PRELUDE$body\nreturn a, b, c, t, fib(7)";
}

my @cases;
for (1 .. $CASES) {
    if (chance(0.6)) {
        push @cases, 'return ' . join(', ', map { gen_expr(3) } 1 .. 1 + int rand 2);
    }
    else {
        push @cases, gen_program();
    }
}
# Edge cases that random generation reaches too rarely to rely on.
my @DIRECTED = (
    'local t = {} t[0.1 + 0.2] = 1 t[0.3] = 2 t[2^53] = 3 t[2^53 + 2] = 4 t[1/3] = 5 t[1e15 + 0.5] = 6 return t',
    'local t = {} t[-0] = 1 t[0] = 2 t[1.0] = 3 return t, t[-0], t[0/0]',
    'local t = {} t[0/0] = 1 return t',
    'return string.format("%q", "\\1\\0012\\r\\n\\"\\\\\\127\\128"), string.format("%5s|%-5s|%05s", "ab", "cd", "ef")',
    'return tonumber("0x10", 16), tonumber("0X1f", 16), tonumber(" -0x10 ", 16), tonumber("0x", 16), tonumber("0b101", 2), tonumber("z", 36), tonumber("10", 37)',
    'return tonumber("-+10", 10), tonumber("1e1048575"), tonumber("1e1048576"), tonumber("0x1p-1074"), tonumber("0x.8"), tonumber("1\\0")',
    'return (-0) ^ 255, (-0) ^ 2, (-0) ^ -1, 0 * -1, -0 % 5, 5.5 % -2, 1 / 0, -1 / 0, 0 / 0 ~= 0 / 0',
    'return bit.band(2^32 + 5, 3.5), bit.bor(-1), bit.lshift(1, 33), bit.rshift(-1, 28), bit.bnot(1.5)',
    'return string.rep("ab", 3, ","), string.rep("x", 2^31), string.rep("x", -1), ("abc"):rep(2), ("x"):rep(3, "-")',
    'local a, a = 1, 2 return a',
    'return assert(1, 2, 3), (pcall(assert, false)), (pcall(assert, nil, "m")), (pcall(assert))',
    'local r = "" for _, p in pairs({1.5, 2.5, 3.5, 0.5, 2.9, "2.5", 3, -1, 0}) do local t = {10, 20, 30} r = r .. tostring(table.remove(t, p)) .. #t .. tostring(t[1]) .. tostring(t[2]) .. tostring(t[3]) .. " " end return r',
    'local t = {1, 2, 3, 4, 5} local a = table.remove(t, 2) local b = table.remove(t) local c = table.remove(t, 9) return a, b, c, #t, t',
    'local t = {} for i = 1, 9 do t[i] = i end t[5] = nil t[9] = nil return #t, table.concat({1, "a", 2.5}, "-"), pcall(table.concat, {1, {}, 3})',
    'local t = {1, 2, 3, 4, 5, 6, 7, 8, 9} t[10] = 1 t[12] = 1 local n = #t local s = 0 for i, v in ipairs(t) do s = s + i end return n, s',
    'local s = "" for i, v in ipairs({1, 2, nil, 4}) do s = s .. i end return s, math.ceil(-0.5), math.ceil("2.1"), string.len(123), string.upper("aBc\\200")',
);
unshift @cases, @DIRECTED;
# Known-good cases, so a broken pipeline cannot pass as agreement.
unshift @cases, 'return 1 + 2, "a" .. "b", {1, 2}';

# ---- reference results from luajit -----------------------------------------

sub lua_bytes_literal { return '"' . join('', map { sprintf '\\%03d', ord } split //, $_[0]) . '"' }

my @GLOBALS = qw(tonumber tostring type pairs ipairs pcall assert require math os bit string table);
my $globals_lua = join ', ', map { "$_ = $_" } @GLOBALS;

my $LUA_HARNESS = <<"LUA";
local function hex(s) return (s:gsub(".", function(ch) return string.format("%02x", ch:byte()) end)) end
local function num(v)
  if v ~= v then return "nnan" end
  if v == math.huge then return "ninf" end
  if v == -math.huge then return "n-inf" end
  return "n" .. string.format("%.17g", v)
end
local function enc(v, depth)
  local ty = type(v)
  if ty == "string" then
    if v:find("table: ", 1, true) or v:find("function: ", 1, true)
      or v:find(" :elbat", 1, true) or v:find(" :noitcnuf", 1, true) then return "sOBJ" end
    v = v:gsub("builtin#%d+", "0xADDR"):gsub("%d+#nitliub", "RDDAx0")
    v = v:gsub("0x%x%x%x%x%x%x+", "0xADDR"):gsub("%x%x%x%x%x%x+x0", "RDDAx0")
    return "s" .. hex(v)
  elseif ty == "number" then return num(v)
  elseif ty == "boolean" or ty == "nil" then return tostring(v)
  elseif ty == "table" then
    if depth > 2 then return "T" end
    local items = {}
    for k, x in pairs(v) do items[#items + 1] = enc(k, depth + 1) .. "=" .. enc(x, depth + 1) end
    table.sort(items)
    return "{" .. table.concat(items, ",") .. "}"
  end
  return ty
end
local function report(ok, ...)
  if not ok then io.write("ERR\\n") return end
  local out = {}
  for i = 1, select("#", ...) do out[i] = enc((select(i, ...)), 0) end
  io.write("OK ", table.concat(out, " "), "\\n")
end
local function run(src)
  local fn = loadstring(src)
  if not fn then io.write("SYNTAX\\n") return end
  setfenv(fn, { $globals_lua, print = function() end })
  report(pcall(fn))
end
LUA

my ($fh, $lua_file) = tempfile(SUFFIX => '.lua', UNLINK => 1);
binmode $fh;
print {$fh} $LUA_HARNESS, map { 'run(' . lua_bytes_literal($_) . ")\n" } @cases;
close $fh;

my @expected;
{
    local $ENV{LC_ALL} = 'C';
    open my $out, '-|', $luajit, $lua_file or die "cannot run $luajit: $!";
    binmode $out;
    @expected = <$out>;
    close $out;
}
is($?, 0, 'luajit ran the fuzz cases successfully') or BAIL_OUT('luajit failed; no reference results');
chomp @expected;
is(scalar @expected, scalar @cases, 'luajit produced one result per case') or BAIL_OUT('luajit output is incomplete');
my @malformed = grep { !/\A(?:OK |ERR\z|SYNTAX\z)/ } @expected;
is(scalar @malformed, 0, 'every luajit result line is well-formed') or BAIL_OUT("unexpected luajit output: $malformed[0]");
is($expected[0], 'OK n3 s6162 {n1=n1,n2=n2}', 'canary case gives the known luajit result');

# ---- our results -----------------------------------------------------------

sub enc_num {
    my ($v) = @_;
    return 'nnan' if $v != $v;
    return 'ninf' if $v == 9**9**9;
    return 'n-inf' if $v == -9**9**9;
    return 'n' . sprintf('%.17g', $v);
}

sub enc_value {
    my ($eval, $v, $depth) = @_;
    my $ty = $eval->_typename($v);
    if ($ty eq 'string') {
        # Object addresses differ between the two engines by nature.
        return 'sOBJ' if $$v =~ /table: |function: | :elbat| :noitcnuf/;
        (my $s = $$v) =~ s/0x[0-9a-fA-F]{6,}/0xADDR/g;
        $s =~ s/[0-9a-fA-F]{6,}x0/RDDAx0/g;
        return 's' . unpack('H*', $s);
    }
    return enc_num($v) if $ty eq 'number';
    return $eval->_tostring($v) if $ty eq 'boolean' || $ty eq 'nil';
    if ($ty eq 'table') {
        return 'T' if $depth > 2;
        my @items = sort map { enc_value($eval, $_->[0], $depth + 1) . '=' . enc_value($eval, $_->[1], $depth + 1) }
            @{ $v->pairs_list };
        return '{' . join(',', @items) . '}';
    }
    return $ty;
}

sub our_result {
    my ($src) = @_;
    my $ast = eval { PureLua::Parser->parse($src) };
    return 'SYNTAX' unless $ast;
    my $eval = PureLua::Eval->new;
    PureLua::Stdlib->install($eval);
    my @r = eval {
        local $SIG{ALRM} = sub { die "timeout\n" };
        alarm 10;
        my @v = $eval->run($ast);
        alarm 0;
        @v;
    };
    alarm 0;
    return 'ERR' if $@;
    return 'OK ' . join ' ', map { enc_value($eval, $_, 0) } @r;
}

my (@mismatches, %outcomes);
for my $i (0 .. $#cases) {
    my $want = $expected[$i];
    my $got  = do { local $SIG{__WARN__} = sub { }; our_result($cases[$i]) };
    $outcomes{ (split / /, $want)[0] }++;
    push @mismatches, "case $i:\n$cases[$i]\n    luajit: $want\n    ours:   $got" if $got ne $want;
}

cmp_ok($outcomes{OK} // 0, '>', $CASES * 0.3, 'a meaningful share of cases run to completion');
cmp_ok($outcomes{ERR} // 0, '>', 0, 'some cases exercise runtime errors');
is(scalar @mismatches, 0, "all $CASES fuzz cases agree with luajit (seed $SEED)")
    or diag join "\n", @mismatches[ 0 .. ($#mismatches < 14 ? $#mismatches : 14) ];
note join ', ', map { "$_: $outcomes{$_}" } sort keys %outcomes;

done_testing;
