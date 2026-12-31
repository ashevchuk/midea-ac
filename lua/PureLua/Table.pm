package PureLua::Table;

use strict;
use warnings;

use Scalar::Util ();

use PureLua::Number;

# A Lua table laid out exactly as LuaJIT 2.1 lays it out (lj_tab.c): an
# array part for integer keys 0..asize-1 and a power-of-two hash part
# with Brent-style collision chains, resized by the same counting rule at
# the same moments. Values live in {map}; the layout only decides where
# each key sits. It matters because `#t` on a table with holes and the
# pairs() order both follow from the layout, and device scripts rely on
# both (e.g. a checksum loop up to #msgBytes after writing msgBytes[12]
# but not msgBytes[11]).
#
# Integer-keyed tables come out identical to LuaJIT's. LuaJIT hashes
# strings by a randomly seeded interning id and objects by address, so
# where those keys share a hash part with integer keys, LuaJIT's own
# layout varies between runs and no single layout is more correct.

use constant {
    MAX_ABITS => 28,
    MAX_ASIZE => (1 << 27) + 1,
    MAX_HBITS => 26,
    INT32_MAX => 2147483647,
};

# Node fields.
use constant { N_CK => 0, N_KEY => 1, N_NEXT => 2 };

# Value stored in a template table for a key that must survive into
# the copy without a value (see _dup).
our $KEEP_KEY = \'keep-key';

my %STRING_ID;
my $next_string_id = 0;

sub new {
    my ($class, $asize, $hbits) = @_;
    my $self = bless { map => {}, asize => $asize // 0 }, $class;
    $self->_new_hash_part($hbits // 0);
    return $self;
}

# Wraps a plain Perl string as a Lua string value (PureLua::Eval's
# _mkstr delegates here - this is the one place that owns the
# 'PureLua::Str' class tag). Native Perl code that populates a table
# Lua code will also index - stdlib library tables, the cjson module,
# globals by variable name - must wrap its literal keys with this, or
# they land under a different key than Lua's own string indexing produces.
sub wrap_str {
    my ($s) = @_;
    return bless \$s, 'PureLua::Str';
}

# Canonical key string. Lua strings are blessed PureLua::Str refs and
# Lua numbers are plain Perl scalars (see PureLua::Eval), so a numeric-
# looking string key ("5") and the real number key (5) land in distinct
# slots here, matching real Lua - they used to collapse together under
# an earlier, heuristic-only type distinction; see
# .notes/2026-11-16-pure-lua-engine-progress.md for why that broke.
sub _normalize_key {
    my ($key) = @_;
    die "table index is nil\n" unless defined $key;
    return "s:$$key" if ref($key) eq 'PureLua::Str';
    return "r:$key"  if ref $key;
    die "table index is NaN\n" if PureLua::Number::is_nan($key);
    return 'n:' . PureLua::Number::key_string($key);
}

sub get {
    my ($self, $key) = @_;
    return undef unless defined $key;
    return undef if !ref($key) && PureLua::Number::is_nan($key);
    my $entry = $self->{map}{ _normalize_key($key) };
    return defined($entry) ? $entry->[1] : undef;
}

# t[key] = value. Like LuaJIT, storing nil under an absent key still
# creates the key's slot, which can trigger a resize.
sub set {
    my ($self, $key, $value) = @_;
    my $ck = _normalize_key($key);
    $key = 0 if !ref($key) && $key == 0; # Lua stores a -0 key as +0
    $self->_place($ck, $key);
    if (defined $value) { $self->{map}{$ck} = [ $key, $value ]; }
    else                { delete $self->{map}{$ck}; }
    return;
}

# [key, value] pairs in LuaJIT's traversal order: array part, then hash nodes.
sub pairs_list {
    my ($self) = @_;
    my $map = $self->{map};
    my @out;
    for my $i (0 .. $self->{asize} - 1) {
        my $e = $map->{"n:$i"};
        push @out, $e if $e;
    }
    for my $node (@{ $self->{nodes} }) {
        next unless defined $node->[N_CK];
        my $e = $map->{ $node->[N_CK] };
        push @out, $e if $e;
    }
    return \@out;
}

# `#t` by lj_tab_len: a border found from the array part's size, then,
# if the array is full and a hash part exists, by widening search.
sub lua_length {
    my ($self) = @_;
    my $map = $self->{map};
    my $hi = $self->{asize};
    $hi-- if $hi;
    if ($hi > 0 && !exists $map->{"n:$hi"}) {
        my $lo = 0;
        while ($hi - $lo > 1) {
            my $mid = ($lo + $hi) >> 1;
            if (exists $map->{"n:$mid"}) { $lo = $mid } else { $hi = $mid }
        }
        return $lo;
    }
    return $hi unless $self->{hmask};

    my $lo = $hi;
    $hi++;
    while (exists $map->{"n:$hi"}) {
        $lo = $hi;
        $hi += $hi;
        if ($hi > INT32_MAX - 2) {
            $lo = 1;
            $lo++ while exists $map->{"n:$lo"};
            return $lo - 1;
        }
    }
    while ($hi - $lo > 1) {
        my $mid = ($lo + $hi) >> 1;
        if (exists $map->{"n:$mid"}) { $lo = $mid } else { $hi = $mid }
    }
    return $lo;
}

sub asize      { return $_[0]{asize} }
sub hash_bits  { my ($self) = @_; return $self->{hmask} ? _fls($self->{hmask}) + 1 : 0 }

# Gives key a slot without storing a value (lj_tab_set's slot lookup).
sub place {
    my ($self, $key) = @_;
    my $ck = _normalize_key($key);
    $key = 0 if !ref($key) && $key == 0;
    $self->_place($ck, $key);
    return;
}

# Stores into an array slot that is known to exist (BC_TSETM).
sub set_array_slot {
    my ($self, $i, $value) = @_;
    if (defined $value) { $self->{map}{"n:$i"} = [ $i, $value ]; }
    else                { delete $self->{map}{"n:$i"}; }
    return;
}

# Stores a value for a template table, where $KEEP_KEY marks a key that
# the copy keeps without a value.
sub set_template_value {
    my ($self, $key, $value) = @_;
    my $ck = _normalize_key($key);
    $key = 0 if !ref($key) && $key == 0;
    if (defined $value) { $self->{map}{$ck} = [ $key, $value ]; }
    else                { delete $self->{map}{$ck}; }
    return;
}

# A copy with the same layout, as lj_tab_dup makes from a template.
sub dup {
    my ($self) = @_;
    my $copy = bless {
        asize   => $self->{asize},
        hmask   => $self->{hmask},
        freetop => $self->{freetop},
        nodes   => [ map { [@$_] } @{ $self->{nodes} } ],
    }, ref $self;
    my %map;
    while (my ($ck, $e) = each %{ $self->{map} }) {
        $map{$ck} = [@$e] unless ref $e->[1] && $e->[1] == $KEEP_KEY;
    }
    $copy->{map} = \%map;
    return $copy;
}

sub resize {
    my ($self, $asize, $hbits) = @_;
    my $old_asize = $self->{asize};
    my $old_nodes = $self->{nodes};
    my $old_hmask = $self->{hmask};
    die "table overflow\n" if $asize > MAX_ASIZE;
    $self->{asize} = $asize if $asize > $old_asize;
    $self->_new_hash_part($hbits);
    if ($asize < $old_asize) {
        $self->{asize} = $asize;
        for my $i ($asize .. $old_asize - 1) {
            $self->_place("n:$i", $i) if exists $self->{map}{"n:$i"};
        }
    }
    if ($old_hmask > 0) {
        for my $node (@$old_nodes) {
            my $ck = $node->[N_CK];
            $self->_place($ck, $node->[N_KEY]) if defined $ck && exists $self->{map}{$ck};
        }
    }
    return;
}

sub _new_hash_part {
    my ($self, $hbits) = @_;
    if (!$hbits) {
        @$self{qw(hmask nodes freetop)} = (0, [], 0);
        return;
    }
    die "table overflow\n" if $hbits > MAX_HBITS;
    my $hsize = 1 << $hbits;
    @$self{qw(hmask nodes freetop)} = ($hsize - 1, [ map { [ undef, undef, -1 ] } 1 .. $hsize ], $hsize);
    return;
}

sub _array_index {
    my ($key) = @_;
    return undef if ref $key;
    return undef unless $key == int($key) && $key >= -2147483648 && $key <= INT32_MAX;
    return int $key;
}

sub _place {
    my ($self, $ck, $key) = @_;
    my $k = _array_index($key);
    return if defined $k && $k >= 0 && $k < $self->{asize};
    return if defined $self->_find_node($ck, $key);
    $self->_new_key($ck, $key);
    return;
}

sub _find_node {
    my ($self, $ck, $key) = @_;
    return undef unless $self->{hmask};
    my $nodes = $self->{nodes};
    my $i = $self->_main_position($key);
    while ($i >= 0) {
        my $ndck = $nodes->[$i][N_CK];
        return $i if defined $ndck && $ndck eq $ck;
        $i = $nodes->[$i][N_NEXT];
    }
    return undef;
}

sub _live {
    my ($self, $node) = @_;
    return defined $node->[N_CK] && exists $self->{map}{ $node->[N_CK] };
}

# lj_tab_newkey: the key's main node if that is free, otherwise a free
# node taken from the top, moving the occupant if it is out of place.
sub _new_key {
    my ($self, $ck, $key) = @_;
    my $nodes = $self->{nodes};
    my $n = $self->{hmask} ? $self->_main_position($key) : 0;
    if (!$self->{hmask} || $self->_live($nodes->[$n])) {
        my $free = $self->{freetop};
        while (1) {
            if ($free == 0) {
                $self->_rehash($key);
                $self->_place($ck, $key);
                return;
            }
            $free--;
            last unless defined $nodes->[$free][N_CK];
        }
        $self->{freetop} = $free;
        my $collide = $self->_main_position($nodes->[$n][N_KEY]);
        if ($collide != $n) {
            $collide = $nodes->[$collide][N_NEXT] while $nodes->[$collide][N_NEXT] != $n;
            $nodes->[$collide][N_NEXT] = $free;
            @{ $nodes->[$free] } = @{ $nodes->[$n] };
            $nodes->[$n][N_NEXT] = -1;
            $self->_rechain_resurrected($n, $free);
        }
        else {
            $nodes->[$free][N_NEXT] = $nodes->[$n][N_NEXT];
            $nodes->[$n][N_NEXT] = $free;
            $n = $free;
        }
    }
    # The main node's old key, if any, was dead or has just been moved.
    $nodes->[$n][N_CK]  = $ck;
    $nodes->[$n][N_KEY] = $key;
    return;
}

# The "pseudo-resurrected string keys" pass of lj_tab_newkey.
sub _rechain_resurrected {
    my ($self, $n, $f) = @_;
    my $nodes = $self->{nodes};
    while ($nodes->[$f][N_NEXT] >= 0) {
        my $nn = $nodes->[$f][N_NEXT];
        if ($self->_live($nodes->[$nn]) && $self->_main_position($nodes->[$nn][N_KEY]) == $n) {
            $nodes->[$f][N_NEXT]  = $nodes->[$nn][N_NEXT];
            $nodes->[$nn][N_NEXT] = $nodes->[$n][N_NEXT];
            $nodes->[$n][N_NEXT]  = $nn;
            while (($nn = $nodes->[$f][N_NEXT]) >= 0) {
                if ($self->_live($nodes->[$nn])) {
                    my $mn = $self->_main_position($nodes->[$nn][N_KEY]);
                    if ($mn != $f && $mn != $nn) {
                        $nodes->[$f][N_NEXT]  = $nodes->[$nn][N_NEXT];
                        $nodes->[$nn][N_NEXT] = $nodes->[$mn][N_NEXT];
                        $nodes->[$mn][N_NEXT] = $nn;
                    }
                    else {
                        $f = $nn;
                    }
                }
                else {
                    $f = $nn;
                }
            }
            last;
        }
        $f = $nn;
    }
    return;
}

sub _rehash {
    my ($self, $extra_key) = @_;
    my @bins = (0) x MAX_ABITS;
    my $na = $self->_count_array(\@bins);
    my $total = 1 + $na;
    for my $node (@{ $self->{nodes} }) {
        next unless $self->_live($node);
        $na += _count_int($node->[N_KEY], \@bins);
        $total++;
    }
    $na += _count_int($extra_key, \@bins);
    my ($in_array, $asize) = _best_asize(\@bins, $na);
    $self->resize($asize, hbits_for_size($total - $in_array));
    return;
}

sub _count_array {
    my ($self, $bins) = @_;
    my $asize = $self->{asize};
    return 0 unless $asize;
    my ($na, $i) = (0, 0);
    for my $b (0 .. MAX_ABITS - 1) {
        my $top = 2 << $b;
        if ($top >= $asize) {
            $top = $asize - 1;
            last if $i > $top;
        }
        my $n = 0;
        for (; $i <= $top; $i++) {
            $n++ if exists $self->{map}{"n:$i"};
        }
        $bins->[$b] += $n;
        $na += $n;
    }
    return $na;
}

sub _count_int {
    my ($key, $bins) = @_;
    my $k = _array_index($key);
    return 0 unless defined $k && $k >= 0 && $k < MAX_ASIZE;
    $bins->[ $k > 2 ? _fls($k - 1) : 0 ]++;
    return 1;
}

sub _best_asize {
    my ($bins, $nn) = @_;
    my ($na, $sz, $sum) = (0, 0, 0);
    for (my $b = 0; 2 * $nn > (1 << $b) && $sum != $nn; $b++) {
        my $c = $bins->[$b] // 0;
        if ($c > 0 && 2 * ($sum += $c) > (1 << $b)) {
            $sz = (2 << $b) + 1;
            $na = $sum;
        }
    }
    return ($na, $sz);
}

sub hbits_for_size {
    my ($s) = @_;
    return 0 unless $s;
    return $s == 1 ? 1 : 1 + _fls($s - 1);
}

sub _fls {
    my ($x) = @_;
    my $r = 0;
    $r++ while $x >>= 1;
    return $r;
}

sub _rol32 {
    my ($x, $n) = @_;
    return (($x << $n) | ($x >> (32 - $n))) & 0xFFFFFFFF;
}

# hashrot, the x86/x64 variant.
sub _hashrot {
    my ($lo, $hi) = @_;
    $lo ^= $hi;              $hi = _rol32($hi, 14);
    $lo = ($lo - $hi) & 0xFFFFFFFF; $hi = _rol32($hi, 5);
    $hi ^= $lo;              $hi = ($hi - _rol32($lo, 13)) & 0xFFFFFFFF;
    return $hi;
}

sub _main_position {
    my ($self, $key) = @_;
    my $hash;
    if (!ref $key) {
        my ($lo, $hi) = unpack 'VV', pack 'd<', $key;
        $hash = _hashrot($lo, ($hi << 1) & 0xFFFFFFFF);
    }
    elsif (ref($key) eq 'PureLua::Str') {
        $hash = $STRING_ID{$$key} //= $next_string_id++;
    }
    elsif (ref($key) eq 'PureLua::Boolean') {
        $hash = $$key ? 1 : 0;
    }
    else {
        my $addr = Scalar::Util::refaddr($key);
        $hash = _hashrot($addr & 0xFFFFFFFF, ($addr >> 32) & 0xFFFFFFFF);
    }
    return $hash & $self->{hmask};
}

1;
