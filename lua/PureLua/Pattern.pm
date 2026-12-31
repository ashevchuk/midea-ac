package PureLua::Pattern;

use strict;
use warnings;
no warnings 'recursion';

# Lua string patterns, as implemented by LuaJIT 2.1: a line-by-line port
# of the matcher in Lua 5.1's lstrlib.c (match, max_expand, min_expand,
# captures, %b, %f, back-references), plus the two places LuaJIT departs
# from 5.1: the %g class and a nesting limit on the recursive matcher
# ("pattern too complex"). t/pattern_fuzz.t checks it against luajit.
#
# The recursion structure deliberately mirrors the C code (recursive
# calls where C recurses, loops where C does `goto init`), because the
# depth limit counts exactly those recursive calls.
#
# Interface conventions: subjects, patterns and results are plain Perl
# strings; a position capture "()" is returned as a reference to its
# 1-based offset, so callers can tell it from a string capture.
#
# Like the C code, the matcher treats a NUL byte in the pattern as its
# end (_pc returns "\0" past the end too), while the plain-search
# shortcut in find() sees the whole pattern.

use constant {
    CAP_UNFINISHED => -1,
    CAP_POSITION   => -2,
    MAX_CAPTURES   => 32,
    MAX_DEPTH      => 200,
};

my $SPECIALS = qr/[\^\$*+?.(\[%\-]/;

sub _new_state {
    my ($s, $p) = @_;
    return {
        s     => $s,
        slen  => length $s,
        p     => $p,
        plen  => length $p,
        level => 0,
        depth => 0,
        cap   => [],
    };
}

sub _reset {
    my ($ms) = @_;
    $ms->{level} = 0;
    $ms->{depth} = 0;
}

# Pattern character at $i; "\0" past the end, as in C.
sub _pc {
    my ($ms, $i) = @_;
    return $i < $ms->{plen} ? substr($ms->{p}, $i, 1) : "\0";
}

# Subject byte at $i; 0 past the end (Lua strings are NUL-terminated).
sub _sc {
    my ($ms, $i) = @_;
    return $i < $ms->{slen} ? ord(substr($ms->{s}, $i, 1)) : 0;
}

# Character classes are those of the C locale: ASCII only.
my %CLASS_TEST = (
    a => sub { ($_[0] >= 65 && $_[0] <= 90) || ($_[0] >= 97 && $_[0] <= 122) },
    c => sub { $_[0] < 32 || $_[0] == 127 },
    d => sub { $_[0] >= 48 && $_[0] <= 57 },
    g => sub { $_[0] >= 33 && $_[0] <= 126 },
    l => sub { $_[0] >= 97 && $_[0] <= 122 },
    p => sub {
        my $c = $_[0];
        ($c >= 33 && $c <= 47) || ($c >= 58 && $c <= 64) || ($c >= 91 && $c <= 96) || ($c >= 123 && $c <= 126);
    },
    s => sub { ($_[0] >= 9 && $_[0] <= 13) || $_[0] == 32 },
    u => sub { $_[0] >= 65 && $_[0] <= 90 },
    w => sub {
        my $c = $_[0];
        ($c >= 48 && $c <= 57) || ($c >= 65 && $c <= 90) || ($c >= 97 && $c <= 122);
    },
    x => sub {
        my $c = $_[0];
        ($c >= 48 && $c <= 57) || ($c >= 65 && $c <= 70) || ($c >= 97 && $c <= 102);
    },
    z => sub { $_[0] == 0 },
);

sub _match_class {
    my ($c, $cl) = @_;
    (my $lower = $cl) =~ tr/A-Z/a-z/;
    my $test = $CLASS_TEST{$lower} or return ord($cl) == $c ? 1 : 0;
    my $res = $test->($c) ? 1 : 0;
    return $cl =~ /\A[a-z]\z/ ? $res : 1 - $res;
}

# $p is the index of '[', $ec the index of the closing ']'.
sub _match_bracket_class {
    my ($ms, $c, $p, $ec) = @_;
    my $sig = 1;
    if (_pc($ms, $p + 1) eq '^') {
        $sig = 0;
        $p++;
    }
    while (++$p < $ec) {
        my $pc = _pc($ms, $p);
        if ($pc eq '%') {
            $p++;
            return $sig if _match_class($c, _pc($ms, $p));
        }
        elsif (_pc($ms, $p + 1) eq '-' && $p + 2 < $ec) {
            $p += 2;
            return $sig if ord(_pc($ms, $p - 2)) <= $c && $c <= ord(_pc($ms, $p));
        }
        elsif (ord($pc) == $c) {
            return $sig;
        }
    }
    return 1 - $sig;
}

sub _single_match {
    my ($ms, $c, $p, $ep) = @_;
    my $pc = _pc($ms, $p);
    return 1 if $pc eq '.';
    return _match_class($c, _pc($ms, $p + 1)) if $pc eq '%';
    return _match_bracket_class($ms, $c, $p, $ep - 1) if $pc eq '[';
    return ord($pc) == $c ? 1 : 0;
}

# Index just past the single-character class starting at $p.
sub _class_end {
    my ($ms, $p) = @_;
    my $c = _pc($ms, $p++);
    if ($c eq '%') {
        die "malformed pattern (ends with '%')\n" if _pc($ms, $p) eq "\0";
        return $p + 1;
    }
    if ($c eq '[') {
        $p++ if _pc($ms, $p) eq '^';
        do {
            die "malformed pattern (missing ']')\n" if _pc($ms, $p) eq "\0";
            my $cc = _pc($ms, $p++);
            $p++ if $cc eq '%' && _pc($ms, $p) ne "\0";
        } while (_pc($ms, $p) ne ']');
        return $p + 1;
    }
    return $p;
}

sub _match_balance {
    my ($ms, $s, $p) = @_;
    die "unbalanced pattern\n" if _pc($ms, $p) eq "\0" || _pc($ms, $p + 1) eq "\0";
    my $open  = ord(_pc($ms, $p));
    my $close = ord(_pc($ms, $p + 1));
    return undef if _sc($ms, $s) != $open;
    my $cont = 1;
    while (++$s < $ms->{slen}) {
        my $c = _sc($ms, $s);
        if ($c == $close) {
            return $s + 1 if --$cont == 0;
        }
        elsif ($c == $open) {
            $cont++;
        }
    }
    return undef;
}

sub _max_expand {
    my ($ms, $s, $p, $ep) = @_;
    my $i = 0;
    $i++ while $s + $i < $ms->{slen} && _single_match($ms, _sc($ms, $s + $i), $p, $ep);
    while ($i >= 0) {
        my $res = _match($ms, $s + $i, $ep + 1);
        return $res if defined $res;
        $i--;
    }
    return undef;
}

sub _min_expand {
    my ($ms, $s, $p, $ep) = @_;
    while (1) {
        my $res = _match($ms, $s, $ep + 1);
        return $res if defined $res;
        return undef unless $s < $ms->{slen} && _single_match($ms, _sc($ms, $s), $p, $ep);
        $s++;
    }
}

sub _start_capture {
    my ($ms, $s, $p, $what) = @_;
    my $level = $ms->{level};
    die "too many captures\n" if $level >= MAX_CAPTURES;
    $ms->{cap}[$level] = [ $s, $what ];
    $ms->{level} = $level + 1;
    my $res = _match($ms, $s, $p);
    $ms->{level}-- unless defined $res;
    return $res;
}

sub _capture_to_close {
    my ($ms) = @_;
    for (my $level = $ms->{level} - 1; $level >= 0; $level--) {
        return $level if $ms->{cap}[$level][1] == CAP_UNFINISHED;
    }
    die "invalid pattern capture\n";
}

sub _end_capture {
    my ($ms, $s, $p) = @_;
    my $l = _capture_to_close($ms);
    $ms->{cap}[$l][1] = $s - $ms->{cap}[$l][0];
    my $res = _match($ms, $s, $p);
    $ms->{cap}[$l][1] = CAP_UNFINISHED unless defined $res;
    return $res;
}

sub _match_capture {
    my ($ms, $s, $digit) = @_;
    my $l = ord($digit) - ord('1');
    die "invalid capture index\n"
        if $l < 0 || $l >= $ms->{level} || $ms->{cap}[$l][1] == CAP_UNFINISHED;
    my ($init, $len) = @{ $ms->{cap}[$l] };
    # A position capture has no text: C compares (size_t)CAP_POSITION, which never fits.
    return undef if $len < 0;
    return undef if $ms->{slen} - $s < $len;
    return undef if substr($ms->{s}, $init, $len) ne substr($ms->{s}, $s, $len);
    return $s + $len;
}

# Returns the subject index just past the match, or undef.
sub _match {
    my ($ms, $s, $p) = @_;
    die "pattern too complex\n" if ++$ms->{depth} > MAX_DEPTH;
    my $res = _match_here($ms, $s, $p);
    $ms->{depth}--;
    return $res;
}

sub _match_here {
    my ($ms, $s, $p) = @_;
    while (1) {
        my $pc = _pc($ms, $p);

        if ($pc eq '(') {
            return _pc($ms, $p + 1) eq ')'
                ? _start_capture($ms, $s, $p + 2, CAP_POSITION)
                : _start_capture($ms, $s, $p + 1, CAP_UNFINISHED);
        }
        return _end_capture($ms, $s, $p + 1) if $pc eq ')';
        return $s if $pc eq "\0";
        if ($pc eq '$' && _pc($ms, $p + 1) eq "\0") {
            return $s == $ms->{slen} ? $s : undef;
        }

        if ($pc eq '%') {
            my $next = _pc($ms, $p + 1);
            if ($next eq 'b') {
                $s = _match_balance($ms, $s, $p + 2);
                return undef unless defined $s;
                $p += 4;
                next;
            }
            if ($next eq 'f') {
                $p += 2;
                die "missing '[' after '%f' in pattern\n" unless _pc($ms, $p) eq '[';
                my $ep       = _class_end($ms, $p);
                my $previous = $s == 0 ? 0 : _sc($ms, $s - 1);
                return undef
                    if _match_bracket_class($ms, $previous, $p, $ep - 1)
                    || !_match_bracket_class($ms, _sc($ms, $s), $p, $ep - 1);
                $p = $ep;
                next;
            }
            if ($next =~ /\A[0-9]\z/) {
                $s = _match_capture($ms, $s, $next);
                return undef unless defined $s;
                $p += 2;
                next;
            }
        }

        my $ep = _class_end($ms, $p);
        my $m  = $s < $ms->{slen} && _single_match($ms, _sc($ms, $s), $p, $ep);
        my $quantifier = _pc($ms, $ep);
        if ($quantifier eq '?') {
            if ($m) {
                my $res = _match($ms, $s + 1, $ep + 1);
                return $res if defined $res;
            }
            $p = $ep + 1;
            next;
        }
        return _max_expand($ms, $s, $p, $ep) if $quantifier eq '*';
        return $m ? _max_expand($ms, $s + 1, $p, $ep) : undef if $quantifier eq '+';
        return _min_expand($ms, $s, $p, $ep) if $quantifier eq '-';
        return undef unless $m;
        $s++;
        $p = $ep;
    }
}

sub _one_capture {
    my ($ms, $i, $s, $e) = @_;
    if ($i >= $ms->{level}) {
        die "invalid capture index\n" unless $i == 0;
        return substr($ms->{s}, $s, $e - $s);
    }
    my ($init, $len) = @{ $ms->{cap}[$i] };
    die "unfinished capture\n" if $len == CAP_UNFINISHED;
    if ($len == CAP_POSITION) {
        my $position = $init + 1;
        return \$position;
    }
    return substr($ms->{s}, $init, $len);
}

# With $whole_if_none, a pattern without captures yields the whole match.
sub _captures {
    my ($ms, $s, $e, $whole_if_none) = @_;
    my $n = ($ms->{level} == 0 && $whole_if_none) ? 1 : $ms->{level};
    return map { _one_capture($ms, $_, $s, $e) } 0 .. $n - 1;
}

# Lua 5.1's posrelat(init) - 1, clamped to [0, length].
sub _start_offset {
    my ($len, $init) = @_;
    $init = defined $init ? int $init : 1;
    my $start = $init >= 0 ? $init - 1 : $len + $init;
    return $start < 0 ? 0 : $start > $len ? $len : $start;
}

sub _search {
    my ($s, $p, $init, $on_match) = @_;
    my $len    = length $s;
    my $s1     = _start_offset($len, $init);
    my $anchor = substr($p, 0, 1) eq '^';
    my $ms     = _new_state($s, $anchor ? substr($p, 1) : $p);
    do {
        _reset($ms);
        my $e = _match($ms, $s1, 0);
        return $on_match->($ms, $s1, $e) if defined $e;
    } while ($s1++ < $len && !$anchor);
    return ();
}

# Returns (start, end, captures...), 1-based inclusive, or () if no match.
sub find {
    my ($s, $p, $init, $plain) = @_;
    if ($plain || $p !~ $SPECIALS) {
        my $at = index($s, $p, _start_offset(length $s, $init));
        return $at < 0 ? () : ($at + 1, $at + length $p);
    }
    return _search($s, $p, $init, sub {
        my ($ms, $s1, $e) = @_;
        return ($s1 + 1, $e, _captures($ms, $s1, $e, 0));
    });
}

# Returns the captures (the whole match if there are none), or () if no
# match; in scalar context, the first of them.
sub match {
    my ($s, $p, $init) = @_;
    my @caps = _search($s, $p, $init, sub {
        my ($ms, $s1, $e) = @_;
        return _captures($ms, $s1, $e, 1);
    });
    return wantarray ? @caps : $caps[0];
}

# Returns an iterator yielding each match's captures, then () once
# exhausted (undef in scalar context). '^' is not an anchor here, as in Lua.
sub gmatch_iterator {
    my ($s, $p) = @_;
    my $ms    = _new_state($s, $p);
    my $start = 0;
    return sub {
        for (my $src = $start; $src <= $ms->{slen}; $src++) {
            _reset($ms);
            my $e = _match($ms, $src, 0);
            next unless defined $e;
            $start = $e == $src ? $e + 1 : $e;
            my @caps = _captures($ms, $src, $e, 1);
            return wantarray ? @caps : $caps[0];
        }
        return wantarray ? () : undef;
    };
}

# Expands a gsub replacement string: %0 is the whole match, %1-%9 the
# captures, % before anything else yields that character. A trailing %
# yields a NUL byte, because LuaJIT reads the string's terminator there.
sub _expand_template {
    my ($ms, $template, $s, $e) = @_;
    my $out = '';
    my $len = length $template;
    for (my $i = 0; $i < $len; $i++) {
        my $c = substr($template, $i, 1);
        if ($c ne '%') {
            $out .= $c;
            next;
        }
        $i++;
        my $d = $i < $len ? substr($template, $i, 1) : "\0";
        if ($d !~ /\A[0-9]\z/) {
            $out .= $d;
        }
        elsif ($d eq '0') {
            $out .= substr($ms->{s}, $s, $e - $s);
        }
        else {
            my $cap = _one_capture($ms, ord($d) - ord('1'), $s, $e);
            $out .= ref $cap ? $$cap : $cap;
        }
    }
    return $out;
}

# $repl is either a template string or a coderef. The coderef receives
# the captures (the whole match if there are none), or with $first_only
# just the first of them (Lua's table lookup reads no others), and
# returns the replacement text or undef to keep the original match.
# Returns (new_string, substitution_count).
sub gsub {
    my ($s, $p, $repl, $max_n, $first_only) = @_;
    my $len = length $s;
    $max_n = defined $max_n ? int $max_n : $len + 1;
    my $anchor = substr($p, 0, 1) eq '^';
    my $ms     = _new_state($s, $anchor ? substr($p, 1) : $p);
    my ($src, $count, $out) = (0, 0, '');

    while ($count < $max_n) {
        _reset($ms);
        my $e = _match($ms, $src, 0);
        if (defined $e) {
            $count++;
            if (ref $repl eq 'CODE') {
                my @args = $first_only ? (_one_capture($ms, 0, $src, $e)) : _captures($ms, $src, $e, 1);
                my $r = $repl->(@args);
                $out .= defined $r ? $r : substr($s, $src, $e - $src);
            }
            else {
                $out .= _expand_template($ms, $repl, $src, $e);
            }
        }
        if (defined $e && $e > $src) {
            $src = $e;
        }
        elsif ($src < $len) {
            $out .= substr($s, $src++, 1);
        }
        else {
            last;
        }
        last if $anchor;
    }
    $out .= substr($s, $src);
    return ($out, $count);
}

1;
