#!/usr/bin/env perl
use strict;
use warnings;

use Test::More;
use FindBin qw($Bin);
use lib "$Bin/../lua";
use File::Spec;
use File::Temp qw(tempfile);

use PureLua::Eval;
use PureLua::Stdlib;
use PureLua::Table;

# Differential fuzzing of string.find/match/gmatch/gsub against luajit:
# random patterns and subjects run through both, every result (values,
# their types, and error messages) must agree. FUZZ_SEED and FUZZ_CASES
# override the deterministic defaults; a failure prints the seed.

my ($luajit) = grep { -x } map { File::Spec->catfile($_, 'luajit') } File::Spec->path;
plan skip_all => 'luajit not installed - cannot cross-check against the real interpreter' unless $luajit;

my $SEED  = $ENV{FUZZ_SEED}  // 20261230;
my $CASES = $ENV{FUZZ_CASES} // 4000;
srand $SEED;

my @SUBJECT_CHARS = (
    'a', 'a', 'a', 'b', 'b', 'c', 'A', 'B', '1', '2', '.', '%', '(', ')', '[', ']',
    '-', '^', '$', '<', '>', 'x', '_', ' ', ' ', "\0", "\n",
);
my @PATTERN_ITEMS = (
    'a', 'a', 'b', 'c', 'A', '1', 'x', '_', '.', '.',
    '%a', '%d', '%s', '%w', '%l', '%u', '%p', '%c', '%x', '%z', '%g', '%A', '%D', '%S', '%W',
    '%%', '%.', '%(', '%]', '%-',
    '[abc]', '[^ab]', '[a-c]', '[%d.]', '[]]', '[^]]', '[a-]', '[%a_]', '[^%s]',
    '(', ')', '(', ')', '()', '%b()', '%b<>', '%f[%w]', '%f[%W]', '%f[%z]', '%1', '%2', '%0',
    '$', '^', ' ', '<', '>',
    '[', '%', '%b', '%f', '%fa', "\0",
);
my @QUANTIFIERS    = qw(* + - ?);
my @TEMPLATE_PARTS = ( 'x', '%0', '%1', '%2', '%%', '%', '%a', '<', '>', '', '-' );

sub pick { return $_[ int rand @_ ] }

sub rand_subject {
    my $len = int rand 13;
    # Occasional arbitrary bytes cover the class boundaries the fixed alphabet misses.
    return join '', map { rand() < 0.15 ? chr(int rand 256) : pick(@SUBJECT_CHARS) } 1 .. $len;
}

sub rand_pattern {
    my $p = rand() < 0.15 ? '^' : '';
    for (1 .. int rand 7) {
        $p .= pick(@PATTERN_ITEMS);
        $p .= pick(@QUANTIFIERS) if rand() < 0.3;
    }
    return $p;
}

sub rand_init {
    my $r = rand;
    return undef if $r < 0.5;
    return pick(2.5, -1.5, 0.5) if $r < 0.55;
    return int(rand 31) - 15;
}

sub rand_template { return join '', map { pick(@TEMPLATE_PARTS) } 1 .. 1 + int rand 3 }

my @cases;
for (1 .. $CASES) {
    my $kind = pick(qw(find find match match gmatch gsub_str gsub_str gsub_fn gsub_tbl));
    my $case = { kind => $kind, s => rand_subject(), p => rand_pattern() };
    if ($kind eq 'find') {
        $case->{init}  = rand_init();
        $case->{plain} = pick(undef, undef, 1, 0);
    }
    elsif ($kind eq 'match') {
        $case->{init} = rand_init();
    }
    elsif ($kind =~ /\Agsub/) {
        $case->{template} = rand_template() if $kind eq 'gsub_str';
        $case->{max_n}    = pick(undef, undef, undef, -1, 0, 1, 2, 1.5);
    }
    push @cases, $case;
}

# Character classes are a finite table: check every byte against every
# class, bare and inside a set, instead of hoping random cases hit the
# boundaries.
for my $byte (0 .. 255) {
    for my $class (map { ($_, uc) } qw(a c d g l p s u w x z)) {
        push @cases, { kind => 'match', s => chr($byte), p => "%$class" },
                     { kind => 'match', s => chr($byte), p => "[%$class]" };
    }
}

# A case known to match, so a broken pipeline cannot pass as agreement.
unshift @cases, { kind => 'match', s => 'key = value', p => '(%w+)%s*=%s*(%w+)', canary => 1 };

sub lua_literal {
    my ($s) = @_;
    return 'nil' unless defined $s;
    return '"' . join('', map { sprintf '\\%03d', ord } split //, $s) . '"';
}

sub lua_number { return defined $_[0] ? $_[0] : 'nil' }

my $LUA_HARNESS = <<'LUA';
local function enc(v)
  local t = type(v)
  if t == "string" then
    return "s" .. (v:gsub(".", function(c) return string.format("%02x", c:byte()) end))
  elseif t == "number" then
    return "n" .. string.format("%.14g", v)
  end
  return tostring(v)
end
local function encall(...)
  local o = {}
  for i = 1, select("#", ...) do o[i] = enc((select(i, ...))) end
  return table.concat(o, ",")
end
local function report(ok, ...)
  if ok then io.write("OK ", encall(...), "\n")
  else io.write("ERR ", tostring((...)), "\n") end
end
local function pack(...) return select("#", ...), { ... } end
local function collect(s, p)
  local it, out = string.gmatch(s, p), {}
  for _ = 1, 64 do
    local n, vals = pack(it())
    if vals[1] == nil then break end
    out[#out + 1] = encall(unpack(vals, 1, n))
  end
  return "[" .. table.concat(out, ";") .. "]"
end
local function repl_fn(...)
  local first = ...
  if first == "a" then return nil end
  if first == "b" then return false end
  if first == "1" then return 7 end
  if first == "c" then return {} end
  local o = {}
  for i = 1, select("#", ...) do o[i] = tostring((select(i, ...))) end
  return table.concat(o, "|")
end
local repl_tbl = { a = "X", b = false, ["1"] = "one", [2] = "two", c = {} }
LUA

my @lua_lines;
for my $c (@cases) {
    my ($s, $p) = (lua_literal($c->{s}), lua_literal($c->{p}));
    my $call;
    if ($c->{kind} eq 'find') {
        my $plain = !defined $c->{plain} ? 'nil' : $c->{plain} ? 'true' : 'false';
        $call = "report(pcall(string.find, $s, $p, " . lua_number($c->{init}) . ", $plain))";
    }
    elsif ($c->{kind} eq 'match') {
        $call = "report(pcall(string.match, $s, $p, " . lua_number($c->{init}) . "))";
    }
    elsif ($c->{kind} eq 'gmatch') {
        $call = "report(pcall(collect, $s, $p))";
    }
    else {
        my $repl = $c->{kind} eq 'gsub_str' ? lua_literal($c->{template})
                 : $c->{kind} eq 'gsub_fn'  ? 'repl_fn'
                 :                            'repl_tbl';
        $call = "report(pcall(string.gsub, $s, $p, $repl, " . lua_number($c->{max_n}) . "))";
    }
    push @lua_lines, $call;
}

my ($fh, $lua_file) = tempfile(SUFFIX => '.lua', UNLINK => 1);
binmode $fh;
print {$fh} $LUA_HARNESS, join("\n", @lua_lines), "\n";
close $fh;

open my $out, '-|', $luajit, $lua_file or die "cannot run $luajit: $!";
binmode $out;
my @expected = <$out>;
close $out;
is($?, 0, 'luajit ran the fuzz cases successfully') or BAIL_OUT('luajit failed; no reference results');
chomp @expected;
# Errors raised inside the Lua-side gmatch collector carry a file:line prefix.
s/\AERR \Q$lua_file\E:\d+: /ERR / for @expected;
is(scalar @expected, scalar @cases, 'luajit produced one result per case')
    or BAIL_OUT('luajit output is incomplete');
my @malformed = grep { !/\A(?:OK|ERR) / } @expected;
is(scalar @malformed, 0, 'every luajit result line is well-formed')
    or BAIL_OUT("unexpected luajit output: $malformed[0]");

my $eval = PureLua::Eval->new;
PureLua::Stdlib->install($eval);
my $string = $eval->{globals}->get(PureLua::Table::wrap_str('string'));
my %fn = map { $_ => $string->get(PureLua::Table::wrap_str($_)) } qw(find match gmatch gsub);
my $str = sub { return $eval->lua_str($_[0]) };

my $perl_repl_fn = sub {
    my @args  = @_;
    my $first = $eval->str_value($args[0]);
    if (ref $args[0] eq 'PureLua::Str') {
        return undef                   if $first eq 'a';
        return $eval->lua_bool(0)      if $first eq 'b';
        return 7                       if $first eq '1';
        return PureLua::Table->new     if $first eq 'c';
    }
    return $str->( join '|', map { $eval->_tostring($_) } @args );
};
my $perl_repl_tbl = PureLua::Table->new;
$perl_repl_tbl->set($str->('a'), $str->('X'));
$perl_repl_tbl->set($str->('b'), $eval->lua_bool(0));
$perl_repl_tbl->set($str->('1'), $str->('one'));
$perl_repl_tbl->set(2, $str->('two'));
$perl_repl_tbl->set($str->('c'), PureLua::Table->new);

sub enc {
    my ($v) = @_;
    return 'nil' unless defined $v;
    return 's' . unpack('H*', $$v) if ref $v eq 'PureLua::Str';
    return $$v ? 'true' : 'false' if ref $v eq 'PureLua::Boolean';
    die "unexpected result value: $v\n" if ref $v;
    return 'n' . sprintf('%.14g', $v);
}

sub perl_result {
    my ($c) = @_;
    my $s = $str->($c->{s});
    my $p = $str->($c->{p});
    my @r = eval {
        if ($c->{kind} eq 'find') {
            my $plain = !defined $c->{plain} ? undef : $eval->lua_bool($c->{plain});
            return join ',', map { enc($_) } $fn{find}->($s, $p, $c->{init}, $plain);
        }
        if ($c->{kind} eq 'match') {
            return join ',', map { enc($_) } $fn{match}->($s, $p, $c->{init});
        }
        if ($c->{kind} eq 'gmatch') {
            my $it = $fn{gmatch}->($s, $p);
            my @iters;
            for (1 .. 64) {
                my @vals = $it->();
                last unless @vals && defined $vals[0];
                push @iters, join ',', map { enc($_) } @vals;
            }
            return 's' . unpack('H*', '[' . join(';', @iters) . ']');
        }
        my $repl = $c->{kind} eq 'gsub_str' ? $str->($c->{template})
                 : $c->{kind} eq 'gsub_fn'  ? $perl_repl_fn
                 :                            $perl_repl_tbl;
        return join ',', map { enc($_) } $fn{gsub}->($s, $p, $repl, $c->{max_n});
    };
    if (my $err = $@) {
        chomp $err;
        return "ERR $err";
    }
    return "OK $r[0]";
}

sub describe {
    my ($c) = @_;
    my @fields = map { "$_=" . (defined $c->{$_} ? ($_ =~ /\A(?:s|p|template)\z/ ? lua_literal($c->{$_}) : $c->{$_}) : 'nil') }
        grep { exists $c->{$_} } qw(s p init plain template max_n);
    return join ' ', $c->{kind}, @fields;
}

my (@mismatches, $matched, $errors);
for my $i (0 .. $#cases) {
    my $got  = perl_result($cases[$i]);
    my $want = $expected[$i];
    $errors++ if $want =~ /\AERR /;
    # A real match: not a lone nil, not an empty gmatch, not a gsub count of 0.
    $matched++ if $want =~ /\AOK (?!nil\z)(?!s5b5d\z)(?!.*,n0\z)/;
    push @mismatches, "case $i: " . describe($cases[$i]) . "\n    luajit: $want\n    ours:   $got"
        if $got ne $want;
}

is($expected[0], 'OK s' . unpack('H*', 'key') . ',s' . unpack('H*', 'value'), 'canary case matches in luajit');
cmp_ok($matched, '>', $CASES * 0.1, 'a meaningful share of cases produce a match');
cmp_ok($errors,  '>', 0,            'some cases exercise error paths');
is(scalar @mismatches, 0, "all $CASES fuzz cases agree with luajit (seed $SEED)")
    or diag join "\n", @mismatches[ 0 .. ($#mismatches < 19 ? $#mismatches : 19) ];
note "cases: " . scalar(@cases) . ", with a match: $matched, errors: $errors";

done_testing;
