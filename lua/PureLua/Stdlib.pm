package PureLua::Stdlib;

use strict;
use warnings;

use Scalar::Util ();
use POSIX ();

use PureLua::Number;
use PureLua::Table;
use PureLua::Pattern;
use PureLua::Cjson;

# Installs the stdlib surface the device scripts use: math.random/
# randomseed/floor/ceil/modf/fmod, os.time, string.char/sub/format/gsub/
# rep/reverse/byte/match/find/gmatch/len/upper/lower, table.insert/
# remove/concat, pairs, ipairs, pcall, assert, tonumber, tostring, type,
# bit.band/bor/bxor/lshift/rshift/bnot, and require for 'cjson' and 'bit'. Each function follows LuaJIT 2.1's semantics,
# including its argument coercion and its errors; any other library
# function is absent, so calling it fails loudly. t/engine_fuzz.t
# checks the behavior against luajit.

my $MAX_STR = 0x7fffff00; # LuaJIT's LJ_MAX_STR

sub _bad_arg {
    my ($argn, $fname, $msg) = @_;
    die "bad argument #$argn to '$fname' ($msg)\n";
}

sub _got {
    my ($eval, $args, $i) = @_;
    return $i > $#$args ? 'no value' : $eval->_typename($args->[$i]);
}

# Numbers, and strings that convert to one; anything else is an error.
sub _check_num {
    my ($eval, $args, $i, $fname) = @_;
    my $v = $args->[$i];
    if (defined $v) {
        return $v unless ref $v;
        if (ref($v) eq 'PureLua::Str') {
            my $n = PureLua::Number::scan($$v);
            return $n if defined $n;
        }
    }
    _bad_arg($i + 1, $fname, 'number expected, got ' . _got($eval, $args, $i));
}

sub _check_int { return PureLua::Number::to_int32(_check_num(@_)) }

sub _opt_int {
    my ($eval, $args, $i, $fname, $default) = @_;
    return defined $args->[$i] ? _check_int($eval, $args, $i, $fname) : $default;
}

# Strings, and numbers converted to their tostring() text.
sub _check_str {
    my ($eval, $args, $i, $fname) = @_;
    my $v = $args->[$i];
    return $$v if ref($v) eq 'PureLua::Str';
    return PureLua::Number::to_string($v) if defined($v) && !ref($v);
    _bad_arg($i + 1, $fname, 'string expected, got ' . _got($eval, $args, $i));
}

sub _check_any {
    my ($args, $i, $fname) = @_;
    _bad_arg($i + 1, $fname, 'value expected') if $i > $#$args;
}

sub install {
    my ($class, $eval) = @_;
    my $g = $eval->{globals};

    $g->set(PureLua::Table::wrap_str('tonumber'), sub { return _tonumber($eval, [@_]); });
    $g->set(PureLua::Table::wrap_str('tostring'), sub {
        _check_any(\@_, 0, 'tostring');
        return $eval->lua_str($eval->_tostring($_[0]));
    });
    $g->set(PureLua::Table::wrap_str('type'), sub {
        _check_any(\@_, 0, 'type');
        return $eval->lua_str($eval->_typename($_[0]));
    });
    $g->set(PureLua::Table::wrap_str('print'),    sub { return; }); # debug output only; not consumed by anything downstream.
    $g->set(PureLua::Table::wrap_str('pairs'),    sub { my ($t) = @_; return _pairs($t); });
    $g->set(PureLua::Table::wrap_str('require'),  sub { my ($name) = @_; return _require($eval, $name); });
    $g->set(PureLua::Table::wrap_str('ipairs'), sub {
        my $args = [@_];
        _bad_arg(1, 'ipairs', 'table expected, got ' . _got($eval, $args, 0)) unless ref($args->[0]) eq 'PureLua::Table';
        my $iter = sub {
            my ($t, $i) = @_;
            my $v = $t->get($i + 1);
            return defined $v ? ($i + 1, $v) : ();
        };
        return ( $iter, $args->[0], 0 );
    });
    $g->set(PureLua::Table::wrap_str('assert'), sub {
        my $args = [@_];
        _check_any($args, 0, 'assert');
        return @$args if PureLua::Eval::_is_truthy($args->[0]);
        die "assertion failed!\n" if @$args < 2;
        die $eval->_tostring($args->[1]) . "\n";
    });
    $g->set(PureLua::Table::wrap_str('pcall'),    sub {
        my ($fn, @args) = @_;
        _check_any(\@_, 0, 'pcall');
        my @r = eval { $eval->_call_value($fn, \@args) };
        if (my $err = $@) {
            $err =~ s/\n\z//;
            return ( $eval->lua_bool(0), $eval->lua_str($err) );
        }
        return ( $eval->lua_bool(1), @r );
    });

    $g->set(PureLua::Table::wrap_str('math'),   _build_math($eval));
    $g->set(PureLua::Table::wrap_str('os'),     _build_os());
    $g->set(PureLua::Table::wrap_str('bit'),    _build_bit($eval));
    $g->set(PureLua::Table::wrap_str('string'), _build_string($eval));
    $g->set(PureLua::Table::wrap_str('table'),  _build_table($eval));

    return;
}

my %MODULES = ( cjson => \&_cjson_module, bit => \&_build_bit );

sub _require {
    my ($eval, $name) = @_;
    $name = $eval->str_value($name);
    my $builder = $MODULES{$name};
    die "PureLua::Stdlib: module '$name' is not available (no general module loader - only 'cjson' is built in)\n"
        unless $builder;
    return $builder->($eval);
}

sub _cjson_module {
    my ($eval) = @_;
    my $m = PureLua::Table->new;
    $m->set(PureLua::Table::wrap_str('encode'), sub { my ($v) = @_; return $eval->lua_str( PureLua::Cjson::encode($eval, $v) ); });
    $m->set(PureLua::Table::wrap_str('decode'), sub { my ($s) = @_; return PureLua::Cjson::decode($eval, $eval->str_value($s)); });
    return $m;
}

# tonumber(v [, base]). Base 10 (the default) is Lua's full number
# syntax; any other base is LuaJIT's strtoul()-based parse. The real
# device script relies on the latter for hex byte pairs
# (tonumber(doublebytestr, 16)).
sub _tonumber {
    my ($eval, $args) = @_;
    my $base = _opt_int($eval, $args, 1, 'tonumber', 10);
    if ($base == 10) {
        _check_any($args, 0, 'tonumber');
        return $eval->_tonumber($args->[0]);
    }
    _bad_arg(2, 'tonumber', 'base out of range') if $base < 2 || $base > 36;
    return _strtoul_number(_check_str($eval, $args, 0, 'tonumber'), $base);
}

# LuaJIT's tonumber(s, base): optional whitespace and one sign, then
# strtoul(), which accepts a 0x prefix for base 16 and (glibc 2.38+) 0b
# for base 2, and saturates at 2^64-1; only whitespace may follow. The C
# string ends at the first NUL byte.
sub _strtoul_number {
    my ($s, $base) = @_;
    $s =~ s/\0.*//s;
    $s =~ /\A[ \t\n\x0b\f\r]*([+-]?)(.*)\z/s or return undef;
    my ($sign, $rest) = ($1, $2);
    return undef unless $rest =~ /\A[0-9A-Za-z]/;
    $rest =~ s/\A0[xX](?=[0-9A-Fa-f])// if $base == 16;
    $rest =~ s/\A0[bB](?=[01])//         if $base == 2;

    my @digits;
    for my $c (split //, $rest) {
        my $d = $c =~ /[0-9]/ ? ord($c) - 48 : $c =~ /[A-Za-z]/ ? ord(lc $c) - 87 : 99;
        last if $d >= $base;
        push @digits, $d;
    }
    return undef unless @digits;
    return undef unless substr($rest, scalar @digits) =~ /\A[ \t\n\x0b\f\r]*\z/;

    my $n;
    if (@digits * log($base) / log(2) < 52) {
        $n = 0;
        $n = $n * $base + $_ for @digits;
    }
    else {
        require Math::BigInt;
        my $big = Math::BigInt->new(0);
        $big->bmul($base)->badd($_) for @digits;
        my $max = Math::BigInt->new('18446744073709551615');
        $big = $max if $big->bcmp($max) > 0;
        $n = 0 + $big->bstr;
    }
    $n = PureLua::Number::num($n);
    return $sign eq '-' ? PureLua::Number::unm($n) : $n;
}

sub _pairs {
    my ($t) = @_;
    die "PureLua::Stdlib: bad argument to 'pairs' (table expected)\n" unless ref($t) eq 'PureLua::Table';
    my $list = $t->pairs_list;
    my $i = 0;
    my $iter = sub {
        return () if $i > $#$list;
        my $pair = $list->[ $i++ ];
        return ( $pair->[0], $pair->[1] );
    };
    return ( $iter, $t, undef );
}

sub _build_math {
    my ($eval) = @_;
    my $math = PureLua::Table->new;
    $math->set(PureLua::Table::wrap_str('floor'), sub {
        return PureLua::Number::floor(_check_num($eval, [@_], 0, 'floor'));
    });
    $math->set(PureLua::Table::wrap_str('ceil'), sub {
        return PureLua::Number::num(POSIX::ceil(_check_num($eval, [@_], 0, 'ceil')));
    });
    $math->set(PureLua::Table::wrap_str('modf'), sub {
        my ($frac, $int) = POSIX::modf(_check_num($eval, [@_], 0, 'modf'));
        return ( PureLua::Number::num($int), PureLua::Number::num($frac) );
    });
    $math->set(PureLua::Table::wrap_str('fmod'), sub {
        my $args = [@_];
        my $x = _check_num($eval, $args, 0, 'fmod');
        my $y = _check_num($eval, $args, 1, 'fmod');
        return PureLua::Number::num(POSIX::fmod($x, $y));
    });
    # The generator differs from LuaJIT's; the scaling of the result matches.
    $math->set(PureLua::Table::wrap_str('random'), sub {
        my $args = [@_];
        my $r = rand();
        return $r unless @$args;
        my $m = _check_num($eval, $args, 0, 'random');
        return PureLua::Number::floor($r * $m) + 1 if @$args == 1;
        my $n = _check_num($eval, $args, 1, 'random');
        return PureLua::Number::floor($r * ($n - $m + 1)) + $m;
    });
    $math->set(PureLua::Table::wrap_str('randomseed'), sub {
        srand(_check_num($eval, [@_], 0, 'randomseed'));
        return;
    });
    return $math;
}

sub _build_os {
    my $os = PureLua::Table->new;
    $os->set(PureLua::Table::wrap_str('time'), sub { return time(); });
    return $os;
}

# LuaJIT's bit library: every operand goes through bit.tobit (numeric
# strings included, anything else an error), results are signed 32-bit.
sub _build_bit {
    my ($eval) = @_;
    my $bit = PureLua::Table->new;
    my $u32 = sub {
        my ($args, $i, $fname) = @_;
        return PureLua::Number::tobit(_check_num($eval, $args, $i, $fname)) & 0xFFFFFFFF;
    };
    my $s32 = sub { my ($x) = @_; return $x >= 0x80000000 ? $x - 4_294_967_296 : $x; };
    my $fold = sub {
        my ($fname, $op) = @_;
        return sub {
            my $args = [@_];
            my $r = $u32->($args, 0, $fname);
            $r = $op->($r, $u32->($args, $_, $fname)) for 1 .. $#$args;
            return $s32->($r);
        };
    };
    $bit->set(PureLua::Table::wrap_str('band'), $fold->('band', sub { $_[0] & $_[1] }));
    $bit->set(PureLua::Table::wrap_str('bor'),  $fold->('bor',  sub { $_[0] | $_[1] }));
    $bit->set(PureLua::Table::wrap_str('bxor'), $fold->('bxor', sub { $_[0] ^ $_[1] }));
    $bit->set(PureLua::Table::wrap_str('bnot'), sub { return $s32->( ~$u32->([@_], 0, 'bnot') & 0xFFFFFFFF ); });
    $bit->set(PureLua::Table::wrap_str('lshift'), sub {
        my $args = [@_];
        my $x = $u32->($args, 0, 'lshift');
        return $s32->( ( $x << ( $u32->($args, 1, 'lshift') & 31 ) ) & 0xFFFFFFFF );
    });
    $bit->set(PureLua::Table::wrap_str('rshift'), sub {
        my $args = [@_];
        my $x = $u32->($args, 0, 'rshift');
        return $s32->( $x >> ( $u32->($args, 1, 'rshift') & 31 ) );
    });
    return $bit;
}

# Lua's string positions: negative counts from the end, then clamped.
sub _str_range {
    my ($len, $i, $j) = @_;
    $i = $len + $i + 1 if $i < 0;
    $j = $len + $j + 1 if $j < 0;
    $i = 1 if $i < 1;
    $j = $len if $j > $len;
    return ($i, $j);
}

# LuaJIT's %q: '"', '\' and newline get a backslash; other control
# characters become decimal escapes, three digits wide when a digit follows.
sub _quote {
    my ($s) = @_;
    my $out = '"';
    my $len = length $s;
    for my $i (0 .. $len - 1) {
        my $c = substr($s, $i, 1);
        my $o = ord $c;
        if ($c eq '"' || $c eq '\\' || $c eq "\n") {
            $out .= "\\$c";
        }
        elsif ($o < 32 || $o == 127) {
            my $next_is_digit = $i + 1 < $len && substr($s, $i + 1, 1) =~ /[0-9]/;
            $out .= $next_is_digit ? sprintf('\\%03d', $o) : "\\$o";
        }
        else {
            $out .= $c;
        }
    }
    return $out . '"';
}

sub _pad {
    my ($s, $width, $flags) = @_;
    my $fill = ' ' x ($width > length $s ? $width - length $s : 0);
    return index($flags, '-') >= 0 ? $s . $fill : $fill . $s;
}

# printf for inf and nan, spelled and signed the way LuaJIT does.
sub _format_nonfinite {
    my ($n, $flags, $width, $conv) = @_;
    my ($word, $prefix);
    if (PureLua::Number::is_nan($n)) {
        $word   = 'nan';
        $prefix = index($flags, ' ') >= 0 ? ' ' : '';
    }
    else {
        $word   = 'inf';
        $prefix = $n < 0 ? '-' : index($flags, '+') >= 0 ? '+' : index($flags, ' ') >= 0 ? ' ' : '';
    }
    $word = uc $word if $conv =~ /[A-Z]/;
    return _pad($prefix . $word, $width || 0, $flags);
}

# LuaJIT's string.format: flags, at most two digits each of width and
# precision, and only the conversions it knows.
sub _format {
    my ($eval, $args) = @_;
    my $fmt = _check_str($eval, $args, 0, 'format');
    my $out = '';
    my $ai  = 1;
    my $len = length $fmt;
    my $i   = 0;

    while ($i < $len) {
        my $c = substr($fmt, $i, 1);
        if ($c ne '%') { $out .= $c; $i++; next; }
        if (substr($fmt, $i + 1, 1) eq '%') { $out .= '%'; $i += 2; next; }

        my $start = $i++;
        my $flags = '';
        $flags .= substr($fmt, $i++, 1) while $i < $len && substr($fmt, $i, 1) =~ /[-+ #0]/;
        my $width = '';
        $width .= substr($fmt, $i++, 1) while length($width) < 2 && $i < $len && substr($fmt, $i, 1) =~ /[0-9]/;
        my $prec;
        if ($i < $len && substr($fmt, $i, 1) eq '.') {
            $i++;
            $prec = '';
            $prec .= substr($fmt, $i++, 1) while length($prec) < 2 && $i < $len && substr($fmt, $i, 1) =~ /[0-9]/;
        }
        my $conv = $i < $len ? substr($fmt, $i++, 1) : '';
        my $spec = substr($fmt, $start, $i - $start);
        die "invalid option '$spec' to 'format'\n" unless $conv ne '' && index('diouxXaAeEfFgGcsqp', $conv) >= 0;

        my $argi = $ai++;
        _check_any($args, $argi, 'format');
        my $printf = '%' . $flags . $width . (defined $prec ? ".$prec" : '');

        if ($conv eq 'd' || $conv eq 'i') {
            $out .= sprintf "${printf}d", PureLua::Number::to_int64(_check_num($eval, $args, $argi, 'format'));
        }
        elsif ($conv =~ /[ouxX]/) {
            $out .= sprintf "$printf$conv", PureLua::Number::to_uint64(_check_num($eval, $args, $argi, 'format'));
        }
        elsif ($conv =~ /[aAeEfFgG]/) {
            my $n = _check_num($eval, $args, $argi, 'format');
            $out .= PureLua::Number::is_nan($n) || abs($n) == PureLua::Number::INF
                ? _format_nonfinite($n, $flags, $width, $conv)
                : sprintf("$printf$conv", $n);
        }
        elsif ($conv eq 'c') {
            my $code = PureLua::Number::to_int32(_check_num($eval, $args, $argi, 'format')) & 0xFF;
            $out .= _pad(chr $code, $width || 0, $flags);
        }
        elsif ($conv eq 's') {
            my $s = $eval->_tostring($args->[$argi]);
            $s = substr($s, 0, $prec) if defined $prec && $prec ne '' && length($s) > $prec;
            $s = '' if defined $prec && $prec eq '';
            $out .= _pad($s, $width || 0, $flags);
        }
        elsif ($conv eq 'q') {
            $out .= _quote($eval->_tostring($args->[$argi]));
        }
        else {
            my $v = $args->[$argi];
            my $ptr = ref($v) && ref($v) ne 'PureLua::Boolean' ? sprintf('%#x', Scalar::Util::refaddr($v)) : 'NULL';
            $out .= _pad($ptr, $width || 0, $flags);
        }
    }
    return $out;
}

sub _build_string {
    my ($eval) = @_;
    my $str = PureLua::Table->new;

    $str->set(PureLua::Table::wrap_str('char'), sub {
        my $args = [@_];
        my $out  = '';
        for my $i (0 .. $#$args) {
            my $code = _check_int($eval, $args, $i, 'char');
            _bad_arg($i + 1, 'char', 'invalid value') if $code < 0 || $code > 255;
            $out .= chr $code;
        }
        return $eval->lua_str($out);
    });
    $str->set(PureLua::Table::wrap_str('sub'), sub {
        my $args = [@_];
        my $s = _check_str($eval, $args, 0, 'sub');
        my ($i, $j) = _str_range(length $s, _check_int($eval, $args, 1, 'sub'), _opt_int($eval, $args, 2, 'sub', -1));
        return $eval->lua_str( $i > $j ? '' : substr($s, $i - 1, $j - $i + 1) );
    });
    $str->set(PureLua::Table::wrap_str('rep'), sub {
        my $args = [@_];
        my $s   = _check_str($eval, $args, 0, 'rep');
        my $n   = _check_int($eval, $args, 1, 'rep');
        my $sep = defined $args->[2] ? _check_str($eval, $args, 2, 'rep') : '';
        return $eval->lua_str('') if $n <= 0;
        die "string length overflow\n" if length($s) * $n + length($sep) * ($n - 1) > $MAX_STR;
        return $eval->lua_str( length $sep ? join($sep, ($s) x $n) : $s x $n );
    });
    $str->set(PureLua::Table::wrap_str('reverse'), sub {
        return $eval->lua_str( scalar reverse _check_str($eval, [@_], 0, 'reverse') );
    });
    $str->set(PureLua::Table::wrap_str('len'), sub {
        return length _check_str($eval, [@_], 0, 'len');
    });
    $str->set(PureLua::Table::wrap_str('upper'), sub {
        (my $s = _check_str($eval, [@_], 0, 'upper')) =~ tr/a-z/A-Z/;
        return $eval->lua_str($s);
    });
    $str->set(PureLua::Table::wrap_str('lower'), sub {
        (my $s = _check_str($eval, [@_], 0, 'lower')) =~ tr/A-Z/a-z/;
        return $eval->lua_str($s);
    });
    $str->set(PureLua::Table::wrap_str('format'), sub { return $eval->lua_str( _format($eval, [@_]) ); });
    $str->set(PureLua::Table::wrap_str('byte'), sub {
        my $args = [@_];
        my $s = _check_str($eval, $args, 0, 'byte');
        my $i = _opt_int($eval, $args, 1, 'byte', 1);
        my ($from, $to) = _str_range(length $s, $i, _opt_int($eval, $args, 2, 'byte', $i));
        return () if $from > $to;
        return map { ord( substr($s, $_ - 1, 1) ) } $from .. $to;
    });

    # PureLua::Pattern marks position captures as references to a number.
    my $capture_value = sub { return ref $_[0] ? ${ $_[0] } : $eval->lua_str($_[0]); };
    my $replacement_text = sub {
        my ($v) = @_;
        return undef unless PureLua::Eval::_is_truthy($v);
        return $$v if ref($v) eq 'PureLua::Str';
        return $eval->_tostring($v) unless ref $v;
        die "invalid replacement value (a " . $eval->_typename($v) . ")\n";
    };

    $str->set(PureLua::Table::wrap_str('find'), sub {
        my $args = [@_];
        my ($start, $end, @caps) = PureLua::Pattern::find(
            _check_str($eval, $args, 0, 'find'), _check_str($eval, $args, 1, 'find'),
            _opt_int($eval, $args, 2, 'find', 1), PureLua::Eval::_is_truthy($args->[3]));
        return undef unless defined $start;
        return ( $start, $end, map { $capture_value->($_) } @caps );
    });
    $str->set(PureLua::Table::wrap_str('match'), sub {
        my $args = [@_];
        my @caps = PureLua::Pattern::match(
            _check_str($eval, $args, 0, 'match'), _check_str($eval, $args, 1, 'match'),
            _opt_int($eval, $args, 2, 'match', 1));
        return undef unless @caps;
        return map { $capture_value->($_) } @caps;
    });
    $str->set(PureLua::Table::wrap_str('gmatch'), sub {
        my $args = [@_];
        my $it = PureLua::Pattern::gmatch_iterator(_check_str($eval, $args, 0, 'gmatch'), _check_str($eval, $args, 1, 'gmatch'));
        return sub { return map { $capture_value->($_) } $it->(); };
    });
    $str->set(PureLua::Table::wrap_str('gsub'), sub {
        my $args = [@_];
        my $src  = _check_str($eval, $args, 0, 'gsub');
        my $pat  = _check_str($eval, $args, 1, 'gsub');
        my $repl = $args->[2];
        my ($perl_repl, $first_only);
        if (ref($repl) eq 'PureLua::Str' || (defined($repl) && !ref($repl))) {
            $perl_repl = _check_str($eval, $args, 2, 'gsub');
        }
        elsif (ref($repl) eq 'PureLua::Table') {
            $first_only = 1;
            $perl_repl  = sub { return $replacement_text->( $repl->get( $capture_value->($_[0]) ) ); };
        }
        elsif (ref($repl) eq 'PureLua::Function' || ref($repl) eq 'CODE') {
            $perl_repl = sub {
                my @r = $eval->_call_value($repl, [ map { $capture_value->($_) } @_ ]);
                return $replacement_text->($r[0]);
            };
        }
        else {
            _bad_arg(3, 'gsub', 'string/function/table expected');
        }
        my ($out, $count) = PureLua::Pattern::gsub(
            $src, $pat, $perl_repl, _opt_int($eval, $args, 3, 'gsub', undef), $first_only);
        return ( $eval->lua_str($out), $count );
    });
    return $str;
}

sub _build_table {
    my ($eval) = @_;
    my $table = PureLua::Table->new;
    $table->set(PureLua::Table::wrap_str('insert'), sub {
        my $args = [@_];
        my $t = $args->[0];
        _bad_arg(1, 'insert', 'table expected, got ' . _got($eval, $args, 0)) unless ref($t) eq 'PureLua::Table';
        my $i = $t->lua_length + 1;
        if (@$args == 3) {
            my $pos = _check_int($eval, $args, 1, 'insert');
            for (; $i > $pos; $i--) {
                $t->set($i, $t->get($i - 1));
            }
            $i = $pos;
        }
        elsif (@$args != 2) {
            die "wrong number of arguments to 'insert'\n";
        }
        $t->set($i, $args->[-1]);
        return;
    });
    $table->set(PureLua::Table::wrap_str('remove'), sub {
        my $args = [@_];
        my $t = $args->[0];
        _bad_arg(1, 'remove', 'table expected, got ' . _got($eval, $args, 0)) unless ref($t) eq 'PureLua::Table';
        my $len = $t->lua_length;
        if (!defined $args->[1]) {
            return if $len == 0;
            my $old = $t->get($len);
            $t->set($len, undef);
            return $old;
        }
        # LuaJIT range-checks the position as given but indexes with it truncated.
        my $pos = _check_num($eval, $args, 1, 'remove');
        return unless $pos >= 1 && $pos <= $len;
        my $old = $t->get(int $pos);
        for (my $i = $pos + 1; $i <= $len; $i++) {
            $t->set(int($i - 1), $t->get(int $i));
        }
        $t->set($len, undef);
        return $old;
    });
    $table->set(PureLua::Table::wrap_str('concat'), sub {
        my $args = [@_];
        my $t = $args->[0];
        _bad_arg(1, 'concat', 'table expected, got ' . _got($eval, $args, 0)) unless ref($t) eq 'PureLua::Table';
        my $sep   = defined $args->[1] ? _check_str($eval, $args, 1, 'concat') : '';
        my $first = _opt_int($eval, $args, 2, 'concat', 1);
        my $last  = defined $args->[3] ? _check_int($eval, $args, 3, 'concat') : $t->lua_length;
        my @parts;
        for my $i ($first .. $last) {
            my $v = $t->get($i);
            die 'invalid value (' . $eval->_typename($v) . ") at index $i in table for 'concat'\n"
                unless defined $v && (!ref $v || ref($v) eq 'PureLua::Str');
            push @parts, ref $v ? $$v : PureLua::Number::to_string($v);
        }
        return $eval->lua_str(join $sep, @parts);
    });
    return $table;
}

1;
