#!/usr/bin/env perl
use strict;
use warnings;

use Test::More;
use FindBin qw($Bin);
use lib "$Bin/../lua";
use File::Spec;
use File::Temp qw(tempfile tempdir);
use File::Find ();
use JSON::PP ();
use POSIX ();
use B ();

use PureLua::Parser;
use PureLua::Eval;
use PureLua::Stdlib;

# Runs every device script of a protocol-script corpus (a checkout of
# midea-lua-lib, not part of this repository) through both this engine
# and luajit, feeding jsonToData and dataToJson the same generated
# inputs, and requires the same outcome for every call: the same frame
# bytes, the same decoded JSON structure, or an error on both sides.
# math.random and os.time are replaced by deterministic stand-ins in
# both engines so frames compare exactly.
#
# MIDEA_LUA_CORPUS points at the corpus (default: corpus/midea-lua-lib),
# CORPUS_FILTER restricts it to paths matching a regex, CORPUS_JOBS sets
# the number of parallel workers (default 4).

my ($luajit) = grep { -x } map { File::Spec->catfile($_, 'luajit') } File::Spec->path;
plan skip_all => 'luajit not installed - cannot cross-check against the real interpreter' unless $luajit;

my $corpus = $ENV{MIDEA_LUA_CORPUS} // "$Bin/../corpus/midea-lua-lib";
plan skip_all => "protocol-script corpus not present: $corpus" unless -d $corpus;

my $jobs   = $ENV{CORPUS_JOBS} // 4;
my $filter = $ENV{CORPUS_FILTER};

my @files;
File::Find::find({ no_chdir => 1, wanted => sub { push @files, $_ if /\.lua\z/ && -f } }, $corpus);
@files = sort grep { !defined $filter || /$filter/ } @files;
plan skip_all => 'no corpus scripts selected' unless @files;

my $JSON = JSON::PP->new->canonical;
my $RESULT_MARK = '@@R ';
my $LUAJIT_RERUNS = 8;

my $PRELUDE = <<'LUA';
local __seed = 12345
math.randomseed = function() end
math.random = function(m, n)
  __seed = (__seed * 1103515245 + 12345) % 2147483648
  local r = __seed / 2147483648
  if m == nil then return r end
  if n == nil then return math.floor(r * m) + 1 end
  return math.floor(r * (n - m + 1)) + m
end
os.time = function() return 1700000000 end
LUA

# Encodes one pcall result; control bytes and '%' are percent-escaped so
# every result fits on one line.
my $DRIVER_HEAD = <<'LUA';
local __R = {}
local function __enc(ok, r)
  if not ok then return "ERR\t" .. (tostring(r):gsub("[%z\1-\31]", " ")) end
  if type(r) == "string" then
    return "S" .. (r:gsub("[%z\1-\31%%\127]", function(c) return string.format("%%%02x", c:byte()) end))
  end
  if type(r) == "number" then return "N" .. string.format("%.17g", r) end
  return "T" .. type(r)
end
LUA

my $DRIVER_TAIL = <<'LUA';
if not __okload then
  __R[1] = "LOADERR"
else
  local j2d = jsonToData or (type(__M) == "table" and __M.jsonToData) or nil
  local d2j = dataToJson or (type(__M) == "table" and __M.dataToJson) or nil
  local frames = {}
  for i = 1, #__J do
    local ok, r = pcall(j2d, __J[i])
    __R[#__R + 1] = "J" .. __enc(ok, r)
    if ok and type(r) == "string" and #r >= 22 and (r:sub(1, 2) == "aa" or r:sub(1, 2) == "AA") then
      frames[#frames + 1] = r
    end
  end
  for i = 1, #frames do
    for _, mt in pairs({ "02", "03", "04", "05" }) do
      __D[#__D + 1] = '{"deviceinfo":' .. __DEVICEINFO .. ',"msg":{"data":"' .. frames[i]:sub(1, 18) .. mt .. frames[i]:sub(21) .. '"}}'
    end
  end
  for i = 1, #__D do
    __R[#__R + 1] = "D" .. __enc(pcall(d2j, __D[i]))
  end
end
LUA

sub lua_long_string {
    my ($s) = @_;
    my $eq = '=';
    $eq .= '=' while index($s, "]$eq]") >= 0;
    return "[$eq\[$s]$eq]";
}

# Quoted identifiers in the script: the vocabulary its control and query
# JSON is written in.
sub script_vocabulary {
    my ($src) = @_;
    my %seen;
    $seen{$1} = 1 while $src =~ /["']([a-z][a-z0-9_]{2,40})["']/g;
    my @words = sort keys %seen;
    return @words ? @words : ('power');
}

sub device_type_of {
    my ($path) = @_;
    my ($dir) = $path =~ m{([^/]+)/[^/]+\z};
    $dir //= 'ac';
    $dir =~ s/\Ax//;
    return $dir =~ /\A[0-9a-fA-F]{2}\z/ ? lc $dir : 'ac';
}

sub generate_inputs {
    my ($path, $src) = @_;
    my $seed = unpack('%32C*', $path);
    srand($seed);
    my @vocab = script_vocabulary($src);
    my ($model) = $path =~ /T_\d+_[0-9A-Za-z]+_([0-9A-Za-z]+)/;
    $model //= '00000000';
    my $deviceinfo = $JSON->encode({ deviceSubType => 1 + int rand 3, deviceSN => '0000000000000' . substr($model . '00000', 0, 5) });
    my @values = ('on', 'off', 0, 1, 2, 24, 50, 102, 'auto', 'cool', 'heat', 'dry', 'fan', 'invalid', 26.5, -1, 255, 65535);
    my $pick = sub { $_[int rand @_] };

    my @json;
    push @json, '{"deviceinfo":' . $deviceinfo . ',"control":'
        . '{"power":"on","mode":"cool","temperature":24,"small_temperature":0,"wind_speed":50}}';
    push @json, '{"deviceinfo":' . $deviceinfo . ',"query":{}}';
    # Scripts read the whole device state from the control object, so
    # most cases give every word of the vocabulary a value: all zero, all
    # "off", or mixed.
    my @fills = (sub { 0 }, sub { 'off' }, sub { $pick->(0, 1, 'on', 'off') }, sub { $pick->(@values) });
    for my $i (1 .. 18) {
        my %obj;
        if ($i <= 12) {
            my $fill = $fills[ $i % @fills ];
            $obj{$_} = $fill->() for @vocab;
        }
        $obj{ $pick->(@vocab) } = $pick->(@values) for 1 .. 1 + int rand 6;
        my $section = $i % 6 == 0 ? 'query' : 'control';
        push @json, '{"deviceinfo":' . $deviceinfo . ',"' . $section . '":' . $JSON->encode(\%obj) . '}';
    }

    my @decode;
    my $type = device_type_of($path);
    for (1 .. 16) {
        my @body = ( $pick->(0xc0, 0xc1, 0xa0, 0xa1, 0xb0, 0xb1, 0xb5, 0x41, 0x40, 0x01, 0x02, int rand 256) );
        push @body, int rand 256 for 1 .. 5 + int rand 40;
        my @frame = (0xaa, 0, hex($type), 0, 0, 0, 0, 0, 0, $pick->(0x02, 0x03, 0x04, 0x05), @body);
        $frame[1] = @frame;
        my $sum = 0;
        $sum += $_ for @frame[1 .. $#frame];
        push @frame, (-$sum) & 0xff;
        push @decode, '{"deviceinfo":' . $deviceinfo . ',"msg":{"data":"' . unpack('H*', pack 'C*', @frame) . '"}}';
    }
    return ($deviceinfo, \@json, \@decode);
}

sub build_program {
    my ($src, $deviceinfo, $json, $decode) = @_;
    my $tables = 'local __DEVICEINFO = ' . lua_long_string($deviceinfo) . "\n"
        . 'local __J = {' . join(",\n", map { lua_long_string($_) } @$json) . "}\n"
        . 'local __D = {' . join(",\n", map { lua_long_string($_) } @$decode) . "}\n";
    return $PRELUDE
        . "local __okload, __M = pcall(function(...)\n$src\nend)\n"
        . $DRIVER_HEAD . $tables . $DRIVER_TAIL;
}

sub luajit_results {
    my ($program, $dir) = @_;
    my ($fh, $path) = tempfile(DIR => $dir, SUFFIX => '.lua');
    # Scripts print debug output of their own; results carry a marker.
    print {$fh} $program, "\nfor i = 1, #__R do io.stdout:write('$RESULT_MARK', __R[i], '\\n') end\n";
    close $fh;
    local $ENV{LUA_PATH} = "$Bin/../lua/?.lua;;";
    local $ENV{LC_ALL} = 'C';
    my $out = qx{'$luajit' '$path' 2>&1};
    my $status = $?;
    unlink $path;
    # luajit refuses to compile some scripts at all (a function with more
    # than 60 upvalues, a LuaJIT limit); there is no reference for those.
    return ['NOREF'] if $status != 0 && $out =~ /\A[^\n]*luajit: [^\n]*:\d+: function at line \d+ has more than \d+ upvalues/;
    return ['SYNTAX'] if $status != 0 && $out =~ /\A[^\n]*luajit: [^\n]*:\d+: .* near /;
    die "luajit failed (status $status): $out\n" if $status != 0;
    return [ map { /\A\Q$RESULT_MARK\E(.*)\z/s ? $1 : () } split /\n/, $out ];
}

sub our_results {
    my ($program) = @_;
    my $ast = eval { PureLua::Parser->parse("$program\nreturn __R\n") };
    return ['SYNTAX'] unless $ast;
    my $eval = PureLua::Eval->new;
    PureLua::Stdlib->install($eval);
    my @r = $eval->run($ast);
    return [ 'NORESULT' ] unless @r;
    my $t = $r[0];
    return [ map { $eval->str_value($t->get($_)) } 1 .. $t->lua_length ];
}

sub normalize_json {
    my ($v) = @_;
    return 'null' unless defined $v;
    if (ref $v eq 'HASH') {
        return '{}' unless %$v;
        return '{' . join(',', map { "$_:" . normalize_json($v->{$_}) } sort keys %$v) . '}';
    }
    if (ref $v eq 'ARRAY') {
        return '{}' unless @$v;
        return '[' . join(',', map { normalize_json($_) } @$v) . ']';
    }
    return $v ? 'true' : 'false' if JSON::PP::is_bool($v);
    my $flags = B::svref_2object(\$v)->FLAGS;
    return sprintf('n%.17g', $v) if $flags & (B::SVf_IOK() | B::SVf_NOK()) && !($flags & B::SVf_POK());
    return "s$v";
}

# Results agree when equal as text or, for strings holding JSON, equal as
# decoded structures (the two cjson implementations order keys differently).
sub same_result {
    my ($l, $o) = @_;
    return 1 if $l eq $o;
    # Error texts differ between the engines; only the fact of an error counts.
    return 1 if $l =~ /\A[JD]?ERR\t/ && $o =~ /\A[JD]?ERR\t/ && substr($l, 0, 1) eq substr($o, 0, 1);
    my ($lt, $ot) = ($l =~ /\A[JD]S(.*)\z/s, $o =~ /\A[JD]S(.*)\z/s);
    return 0 unless defined $lt && defined $ot && substr($l, 0, 1) eq substr($o, 0, 1);
    s/%([0-9a-f]{2})/chr hex $1/ge for $lt, $ot;
    my $codec = JSON::PP->new->allow_nonref;
    my $lj = eval { $codec->decode($lt) };
    my $oj = eval { $codec->decode($ot) };
    return 0 unless defined $lj && defined $oj;
    return normalize_json($lj) eq normalize_json($oj);
}

sub check_file {
    my ($path, $dir) = @_;
    open my $fh, '<:raw', $path or die "$path: $!";
    my $src = do { local $/; <$fh> };
    close $fh;
    my $program = build_program($src, generate_inputs($path, $src));
    my $expected = luajit_results($program, $dir);
    return { noref => 1 } if $expected->[0] eq 'NOREF';
    my $got = eval {
        local $SIG{ALRM} = sub { die "timeout\n" };
        alarm 600;
        my $r = our_results($program);
        alarm 0;
        $r;
    };
    return { error => "engine died: $@" } unless $got;

    my $n = @$expected > @$got ? @$expected : @$got;
    my @differing = grep { !same_result($expected->[$_] // '<missing>', $got->[$_] // '<missing>') } 0 .. $n - 1;

    # Scripts that loop over a string-keyed table with pairs() can depend
    # on its order, which luajit randomizes per process. A call counts as
    # agreeing if any of several luajit runs produced our result.
    my $varying = 0;
    if (@differing) {
        my @runs = map { luajit_results($program, $dir) } 1 .. $LUAJIT_RERUNS;
        my @still = grep {
            my $i = $_;
            !grep { same_result($_->[$i] // '<missing>', $got->[$i] // '<missing>') } @runs;
        } @differing;
        $varying = @differing - @still;
        @differing = @still;
    }
    my @diff = map {
        sprintf("#%d\n  luajit: %s\n  ours:   %s", $_,
            substr($expected->[$_] // '<missing>', 0, 300), substr($got->[$_] // '<missing>', 0, 300))
    } @differing;
    my %outcome;
    $outcome{ $_ =~ /\A([JD]?)(ERR|S|N|T|LOADERR|SYNTAX)/ ? "$1$2" : 'other' }++ for @$expected;
    return { diff => \@diff, outcome => \%outcome, cases => scalar @$expected, varying => $varying };
}

my $tmp = tempdir(CLEANUP => 1);
my %result;
my @queue = @files;
my %running;
while (@queue || %running) {
    while (@queue && keys %running < $jobs) {
        my $file = shift @queue;
        my $out  = File::Spec->catfile($tmp, scalar(keys %result) . '-' . scalar(keys %running) . '-' . $$ . '-' . int(rand 1e9));
        my $pid  = fork // die "fork: $!";
        if (!$pid) {
            my $r = eval { check_file($file, $tmp) } // { error => "harness died: $@" };
            open my $w, '>', $out or POSIX::_exit(2);
            print {$w} JSON::PP->new->encode($r);
            close $w;
            POSIX::_exit(0);
        }
        $running{$pid} = [ $file, $out ];
    }
    my $pid = waitpid(-1, 0);
    last if $pid < 0;
    my ($file, $out) = @{ delete $running{$pid} // next };
    my $r = -s $out ? do { open my $f, '<', $out; local $/; JSON::PP->new->decode(<$f>) } : { error => "worker exited with status $?" };
    $result{$file} = $r;
}

my %total;
for my $file (@files) {
    my $r = $result{$file};
    (my $name = $file) =~ s{\A\Q$corpus\E/?}{};
    if ($r->{noref}) {
        SKIP: { skip("$name: luajit cannot compile it, no reference result", 1) }
        next;
    }
    if ($r->{error}) {
        fail("$name: $r->{error}");
        next;
    }
    $total{$_} += $r->{outcome}{$_} for keys %{ $r->{outcome} };
    $total{cases} += $r->{cases};
    $total{varying_in_luajit} += $r->{varying};
    ok(!@{ $r->{diff} }, "$name agrees with luajit ($r->{cases} calls)")
        or diag(join("\n", scalar(@{ $r->{diff} }) . ' mismatches, first ones:', @{ $r->{diff} }[0 .. ($#{ $r->{diff} } < 4 ? $#{ $r->{diff} } : 4)]));
}
diag('luajit outcomes: ' . join(', ', map { "$_=$total{$_}" } sort keys %total));

done_testing;
