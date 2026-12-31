package PureLua::Number;

use strict;
use warnings;

use POSIX ();

# LuaJIT's number semantics in one place: every Lua number is an IEEE
# double, but Perl silently keeps integer-valued results as exact 64-bit
# integers (losing double rounding above 2^53 and the sign of zero) and
# dies on division by zero. Arithmetic, string<->number conversion and
# the integer conversions LuaJIT's library functions apply all go
# through here. t/engine_fuzz.t checks them against luajit.

use constant {
    INF       => 9**9**9,
    INT32_MIN => -2147483648,
    INT64_MIN => -9223372036854775808,
    TWO_63    => 9223372036854775808,
    TWO_64    => 18446744073709551616,
};
use constant NAN => -sin(INF);

my $NEG_ZERO = unpack 'd<', "\0\0\0\0\0\0\0\x80";

# Rounds to an IEEE double (a no-op for values that already are one).
sub num { return unpack 'd', pack 'd', $_[0] }

sub signbit { return ord(substr(pack('d<', $_[0]), 7, 1)) & 0x80 ? 1 : 0 }

sub is_nan { return $_[0] != $_[0] }

sub neg_zero { return $NEG_ZERO }

sub add {
    my ($x, $y) = @_;
    my $r = num($x + $y);
    return $r unless $r == 0;
    return signbit($x) && signbit($y) ? $NEG_ZERO : 0.0;
}

sub sub_ {
    my ($x, $y) = @_;
    my $r = num($x - $y);
    return $r unless $r == 0;
    return signbit($x) && !signbit($y) ? $NEG_ZERO : 0.0;
}

sub mul {
    my ($x, $y) = @_;
    my $r = num($x * $y);
    return $r unless $r == 0;
    return signbit($x) != signbit($y) ? $NEG_ZERO : 0.0;
}

sub div {
    my ($x, $y) = @_;
    if ($y == 0) {
        return NAN if $x == 0 || is_nan($x);
        return signbit($x) != signbit($y) ? -(INF) : INF;
    }
    my $r = num($x / $y);
    return $r unless $r == 0;
    return signbit($x) != signbit($y) ? $NEG_ZERO : 0.0;
}

sub floor { return num(POSIX::floor($_[0])) }

# Lua's a % b, computed as LuaJIT does: a - floor(a / b) * b.
sub mod {
    my ($x, $y) = @_;
    return sub_($x, mul(floor(div($x, $y)), $y));
}

# Perl's integer fast path drops the sign of a zero base for positive
# integer exponents; C's pow keeps it for odd ones.
sub pow {
    my ($x, $y) = @_;
    return _is_odd_integer($y) ? num($x) : 0.0 if $x == 0 && $y > 0;
    return num(POSIX::pow($x, $y));
}

sub _is_odd_integer { my ($y) = @_; return $y == int($y) && abs($y) < TWO_63 && POSIX::fmod($y, 2) != 0 }

sub unm {
    my ($x) = @_;
    return signbit($x) ? 0.0 : $NEG_ZERO if $x == 0;
    return num(-$x);
}

# tostring() of a number: "%.14g", with LuaJIT's spelling of inf and nan.
sub to_string {
    my ($x) = @_;
    return 'nan' if is_nan($x);
    return $x > 0 ? 'inf' : '-inf' if $x == INF || $x == -(INF);
    return sprintf '%.14g', $x;
}

# Canonical, collision-free table key text for a number.
sub key_string {
    my ($x) = @_;
    return '0' if $x == 0;
    return int($x) if $x == int($x) && abs($x) < 1e15;
    return sprintf '%.17g', $x;
}

my $SPACE = qr/[ \t\n\x0b\f\r]/;

# lj_strscan: the number syntax shared by tonumber(), arithmetic on
# strings and numeric literals. Returns a number or undef. Surrounding
# whitespace is allowed; an embedded NUL is not.
sub scan {
    my ($s) = @_;
    return undef unless defined $s;
    $s =~ s/\A$SPACE+//;
    $s =~ s/$SPACE+\z//;
    my $neg = 0;
    if ($s =~ s/\A([+-])//) {
        $neg = $1 eq '-';
    }
    return undef if $s eq '';
    # LuaJIT rejects an exponent whose value reaches 2^20.
    my $exp_mark = $s =~ /\A0[xX]/ ? '[pP]' : '[eE]';
    return undef if $s =~ /$exp_mark[+-]?0*([0-9]+)\z/ && (length($1) > 7 || $1 >= 1048576);
    my $value;
    if (ord($s) >= ord('A')) {
        if    ($s =~ /\A(?:inf|infinity)\z/i) { $value = INF }
        elsif ($s =~ /\Anan\z/i)              { $value = NAN }
        else                                  { return undef }
    }
    elsif ($s =~ /\A0[xX]((?=\.?[0-9a-fA-F])[0-9a-fA-F]*)(?:\.([0-9a-fA-F]*))?(?:[pP]([+-]?[0-9]+))?\z/) {
        $value = _hex_to_double($1, defined $2 ? $2 : '', defined $3 ? $3 : 0);
    }
    elsif ($s =~ /\A(?=\.?[0-9])[0-9]*(?:\.[0-9]*)?(?:[eE][+-]?[0-9]+)?\z/) {
        my ($n, $unparsed) = POSIX::strtod($s);
        return undef if $unparsed;
        $value = num($n);
    }
    else {
        return undef;
    }
    return $neg ? unm($value) : $value;
}

# Correctly rounded (round-half-even) conversion of a hex mantissa and
# binary exponent, including the reduced precision of subnormals.
sub _hex_to_double {
    my ($int_digits, $frac_digits, $exp) = @_;
    my $digits = $int_digits . $frac_digits;
    my $bits   = unpack 'B*', pack 'H*', (length($digits) % 2 ? "0$digits" : $digits);
    $bits =~ s/\A0+//;
    return 0.0 if $bits eq '';

    my $shift    = $exp - 4 * length($frac_digits);
    my $len      = length $bits;
    my $exponent = $len - 1 + $shift;       # of the leading bit
    my $prec     = 53;
    $prec -= -1022 - $exponent if $exponent < -1022;
    return INF if $exponent > 1023;
    return 0.0 if $prec < 0;

    # oct() warns past 32 bits on principle; these never exceed 53.
    no warnings 'portable';
    return num(POSIX::ldexp(oct("0b$bits"), $shift)) if $len <= $prec;

    my $kept   = substr($bits, 0, $prec);
    my $round  = substr($bits, $prec, 1);
    my $sticky = substr($bits, $prec + 1) =~ /1/;
    my $mantissa = $prec ? oct("0b$kept") : 0;
    $mantissa++ if $round eq '1' && ($sticky || ($mantissa & 1));
    return num(POSIX::ldexp($mantissa, $shift + $len - $prec));
}

# (int32_t)n as LuaJIT's library functions apply it: truncation, and
# INT32_MIN for anything out of range or NaN.
sub to_int32 {
    my $t = int $_[0];
    return $t >= INT32_MIN && $t <= 2147483647 ? $t : INT32_MIN;
}

# (int64_t)n: truncation, INT64_MIN when out of range or NaN. Returned
# as a Perl integer, not a float, so sprintf's integer formats see it exactly.
sub to_int64 {
    my $t = int $_[0];
    $t = INT64_MIN unless $t >= INT64_MIN && $t < TWO_63;
    return 0 + sprintf '%.0f', $t;
}

# (uint64_t)n as LuaJIT computes it, returned as the same 64 bits in a
# signed Perl integer (Perl's %u/%x/%o print it unsigned).
sub to_uint64 {
    my ($x) = @_;
    return $x >= TWO_63 ? to_int64($x - TWO_64) : to_int64($x);
}

# bit.tobit: round to nearest even, then the low 32 bits, signed.
sub tobit {
    return unpack 'l<', pack 'd<', num($_[0] + 6755399441055744.0);
}

1;
