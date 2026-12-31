#!/usr/bin/env perl
#
# ac-ng.pl — LAN control driven directly by the Midea-cloud-issued,
# device-model-specific protocol script (lua/<model>.lua, from
# ac-check.pl --lua), run through lua/PureLua, a pure-Perl Lua 5.1
# interpreter — instead of a hand-ported byte-offset table or a generated
# protocol map. No CPAN modules, no lua/luajit at runtime.
#
# Network/crypto layer (packet framing, AES-128-ECB, KEY_SIGN) is the same
# approach as ac.pl, duplicated here per this project's convention of
# self-contained scripts.
#
use strict;
use warnings;

use Getopt::Long ();
use POSIX        ();
use List::Util   ();
use Socket       ();
use IO::Socket   ();
use IO::Handle   ();
use IO::Select   ();
use Digest::SHA  ();
use Time::HiRes  ();
use FindBin      ();
use lib "$FindBin::Bin/lua";

use PureLua::Parser;
use PureLua::Eval;
use PureLua::Stdlib;

use constant {
    PORT         => 6444,
    TIMEOUT      => 4,
    RETRY        => 8,
    BLOCK_LEN    => 16,
    RESPONSE_LEN => 256,
    EMPTY_STR    => '',
};

use constant CORE_OPTIONS => ( 'ip=s', 'lua=s', 'sn=s', 'get', 'set', 'debug', 'help', 'token=s', 'key=s', 'device-id=s' );

use constant { KEY_SIGN => 'xhdiwjnchekd4d512chdjx5d8e4c394D2D7S' };
use constant { KEY => '6a92ef406bad2f0359baad994171ea6d' }; # md5(KEY_SIGN)

use constant {
    PACKET => [
        0x5a, 0x5a, 0x01, 0x11, 0x68, 0x00, 0x20, 0x00,
        0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
        0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
        0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
        0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
    ],
    # Generic status query (type 0x41) — not property-specific, same for
    # every model, so this is not part of the generated map.
    STATUS_QUERY => [
        0xaa, 0x20, 0xac, 0x00, 0x00, 0x00, 0x00, 0x00,
        0x00, 0x03, 0x41, 0x81, 0x00, 0xff, 0x03, 0xff,
        0x00, 0x02, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
        0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00
    ],
};

# LAN V3 (0x8370) session framing around the same 5A5A packets.
use constant {
    V3_HANDSHAKE_REQUEST  => 0x0,
    V3_ENCRYPTED_RESPONSE => 0x3,
    V3_ENCRYPTED_REQUEST  => 0x6,
    V3_TOKEN_LEN          => 64,
    V3_KEY_LEN            => 32,
    # A command sent immediately after the session key is derived can be
    # ignored by the module.
    V3_POST_HANDSHAKE_DELAY => 0.25,
};

our $DEBUG = 0;

# Set to { token, key, appliance_id } (token/key binary) to talk LAN V3
# instead of plain V2; every request then goes through one authenticated
# session, re-established after any failure.
our $V3;
my $v3_session;

sub dbg {
    return unless $DEBUG;
    my ( $label, $data ) = @_;
    printf STDERR "[DEBUG] %-10s %s\n", $label,
      ref($data) eq 'ARRAY' ? ahex($data) : $data;
}

sub ahex {
    my ($item) = @_;
    return ref($item) eq 'ARRAY'
      ? join( EMPTY_STR, map { sprintf( '%.2x', $_ ) } @{$item} )
      : unpack( 'H*', $item );
}

# --- Pure Perl AES (128- and 256-bit keys), ECB and CBC ---
{
    package PureAES;
    use strict;
    use warnings;

    my @S = (
        0x63,0x7c,0x77,0x7b,0xf2,0x6b,0x6f,0xc5,0x30,0x01,0x67,0x2b,0xfe,0xd7,0xab,0x76,
        0xca,0x82,0xc9,0x7d,0xfa,0x59,0x47,0xf0,0xad,0xd4,0xa2,0xaf,0x9c,0xa4,0x72,0xc0,
        0xb7,0xfd,0x93,0x26,0x36,0x3f,0xf7,0xcc,0x34,0xa5,0xe5,0xf1,0x71,0xd8,0x31,0x15,
        0x04,0xc7,0x23,0xc3,0x18,0x96,0x05,0x9a,0x07,0x12,0x80,0xe2,0xeb,0x27,0xb2,0x75,
        0x09,0x83,0x2c,0x1a,0x1b,0x6e,0x5a,0xa0,0x52,0x3b,0xd6,0xb3,0x29,0xe3,0x2f,0x84,
        0x53,0xd1,0x00,0xed,0x20,0xfc,0xb1,0x5b,0x6a,0xcb,0xbe,0x39,0x4a,0x4c,0x58,0xcf,
        0xd0,0xef,0xaa,0xfb,0x43,0x4d,0x33,0x85,0x45,0xf9,0x02,0x7f,0x50,0x3c,0x9f,0xa8,
        0x51,0xa3,0x40,0x8f,0x92,0x9d,0x38,0xf5,0xbc,0xb6,0xda,0x21,0x10,0xff,0xf3,0xd2,
        0xcd,0x0c,0x13,0xec,0x5f,0x97,0x44,0x17,0xc4,0xa7,0x7e,0x3d,0x64,0x5d,0x19,0x73,
        0x60,0x81,0x4f,0xdc,0x22,0x2a,0x90,0x88,0x46,0xee,0xb8,0x14,0xde,0x5e,0x0b,0xdb,
        0xe0,0x32,0x3a,0x0a,0x49,0x06,0x24,0x5c,0xc2,0xd3,0xac,0x62,0x91,0x95,0xe4,0x79,
        0xe7,0xc8,0x37,0x6d,0x8d,0xd5,0x4e,0xa9,0x6c,0x56,0xf4,0xea,0x65,0x7a,0xae,0x08,
        0xba,0x78,0x25,0x2e,0x1c,0xa6,0xb4,0xc6,0xe8,0xdd,0x74,0x1f,0x4b,0xbd,0x8b,0x8a,
        0x70,0x3e,0xb5,0x66,0x48,0x03,0xf6,0x0e,0x61,0x35,0x57,0xb9,0x86,0xc1,0x1d,0x9e,
        0xe1,0xf8,0x98,0x11,0x69,0xd9,0x8e,0x94,0x9b,0x1e,0x87,0xe9,0xce,0x55,0x28,0xdf,
        0x8c,0xa1,0x89,0x0d,0xbf,0xe6,0x42,0x68,0x41,0x99,0x2d,0x0f,0xb0,0x54,0xbb,0x16,
    );
    my @Si = (
        0x52,0x09,0x6a,0xd5,0x30,0x36,0xa5,0x38,0xbf,0x40,0xa3,0x9e,0x81,0xf3,0xd7,0xfb,
        0x7c,0xe3,0x39,0x82,0x9b,0x2f,0xff,0x87,0x34,0x8e,0x43,0x44,0xc4,0xde,0xe9,0xcb,
        0x54,0x7b,0x94,0x32,0xa6,0xc2,0x23,0x3d,0xee,0x4c,0x95,0x0b,0x42,0xfa,0xc3,0x4e,
        0x08,0x2e,0xa1,0x66,0x28,0xd9,0x24,0xb2,0x76,0x5b,0xa2,0x49,0x6d,0x8b,0xd1,0x25,
        0x72,0xf8,0xf6,0x64,0x86,0x68,0x98,0x16,0xd4,0xa4,0x5c,0xcc,0x5d,0x65,0xb6,0x92,
        0x6c,0x70,0x48,0x50,0xfd,0xed,0xb9,0xda,0x5e,0x15,0x46,0x57,0xa7,0x8d,0x9d,0x84,
        0x90,0xd8,0xab,0x00,0x8c,0xbc,0xd3,0x0a,0xf7,0xe4,0x58,0x05,0xb8,0xb3,0x45,0x06,
        0xd0,0x2c,0x1e,0x8f,0xca,0x3f,0x0f,0x02,0xc1,0xaf,0xbd,0x03,0x01,0x13,0x8a,0x6b,
        0x3a,0x91,0x11,0x41,0x4f,0x67,0xdc,0xea,0x97,0xf2,0xcf,0xce,0xf0,0xb4,0xe6,0x73,
        0x96,0xac,0x74,0x22,0xe7,0xad,0x35,0x85,0xe2,0xf9,0x37,0xe8,0x1c,0x75,0xdf,0x6e,
        0x47,0xf1,0x1a,0x71,0x1d,0x29,0xc5,0x89,0x6f,0xb7,0x62,0x0e,0xaa,0x18,0xbe,0x1b,
        0xfc,0x56,0x3e,0x4b,0xc6,0xd2,0x79,0x20,0x9a,0xdb,0xc0,0xfe,0x78,0xcd,0x5a,0xf4,
        0x1f,0xdd,0xa8,0x33,0x88,0x07,0xc7,0x31,0xb1,0x12,0x10,0x59,0x27,0x80,0xec,0x5f,
        0x60,0x51,0x7f,0xa9,0x19,0xb5,0x4a,0x0d,0x2d,0xe5,0x7a,0x9f,0x93,0xc9,0x9c,0xef,
        0xa0,0xe0,0x3b,0x4d,0xae,0x2a,0xf5,0xb0,0xc8,0xeb,0xbb,0x3c,0x83,0x53,0x99,0x61,
        0x17,0x2b,0x04,0x7e,0xba,0x77,0xd6,0x26,0xe1,0x69,0x14,0x63,0x55,0x21,0x0c,0x7d,
    );
    my @RCON = ( 0x01,0x02,0x04,0x08,0x10,0x20,0x40,0x80,0x1b,0x36 );

    sub _mul {
        my ( $a, $b ) = @_;
        my $r = 0;
        for ( 1 .. 8 ) {
            $r ^= $a if $b & 1;
            my $h = $a & 0x80;
            $a = ( $a << 1 ) & 0xff;
            $a ^= 0x1b if $h;
            $b >>= 1;
        }
        return $r;
    }

    sub _sub_word {
        my ($t) = @_;
        return ( $S[($t>>24)&0xff] << 24 ) | ( $S[($t>>16)&0xff] << 16 )
             | ( $S[($t>> 8)&0xff] <<  8 ) |   $S[ $t      &0xff];
    }

    # FIPS-197 key expansion for a 16- or 32-byte key: Nk key words,
    # Nk + 6 rounds, 4 * (rounds + 1) schedule words.
    sub _key_expand {
        my @k  = unpack( 'C*', $_[0] );
        my $nk = @k / 4;
        die "AES key must be 16 or 32 bytes\n" unless $nk == 4 || $nk == 8;
        my @w;
        $w[$_] = ( $k[$_*4] << 24 ) | ( $k[$_*4+1] << 16 ) | ( $k[$_*4+2] << 8 ) | $k[$_*4+3]
            for 0 .. $nk - 1;
        for my $i ( $nk .. 4 * ( $nk + 7 ) - 1 ) {
            my $t = $w[$i-1];
            if ( $i % $nk == 0 ) {
                $t = _sub_word( ( ( $t << 8 ) | ( $t >> 24 ) ) & 0xffffffff );
                $t ^= $RCON[$i/$nk-1] << 24;
            }
            elsif ( $nk > 6 && $i % $nk == 4 ) {
                $t = _sub_word($t);
            }
            $w[$i] = ( $w[$i-$nk] ^ $t ) & 0xffffffff;
        }
        return \@w;
    }

    sub _add_rk {
        my ( $s, $w, $rnd ) = @_;
        for my $c ( 0 .. 3 ) {
            my $wrd = $w->[$rnd*4+$c];
            $s->[$c*4]   ^= ( $wrd >> 24 ) & 0xff;
            $s->[$c*4+1] ^= ( $wrd >> 16 ) & 0xff;
            $s->[$c*4+2] ^= ( $wrd >>  8 ) & 0xff;
            $s->[$c*4+3] ^=   $wrd         & 0xff;
        }
    }

    sub _enc_block {
        my ( $in, $w ) = @_;
        my $rounds = @$w / 4 - 1;
        my @s = @$in;
        _add_rk( \@s, $w, 0 );
        for my $rnd ( 1 .. $rounds - 1 ) {
            $s[$_] = $S[$s[$_]] for 0 .. 15;
            @s[1,5,9,13]  = @s[5,9,13,1];
            @s[2,6,10,14] = @s[10,14,2,6];
            @s[3,7,11,15] = @s[15,3,7,11];
            for my $c ( 0 .. 3 ) {
                my ( $a, $b, $cc, $d ) = @s[$c*4 .. $c*4+3];
                $s[$c*4]   = _mul(2,$a) ^ _mul(3,$b) ^       $cc  ^       $d;
                $s[$c*4+1] =      $a   ^ _mul(2,$b)  ^ _mul(3,$cc) ^       $d;
                $s[$c*4+2] =      $a   ^       $b    ^ _mul(2,$cc) ^ _mul(3,$d);
                $s[$c*4+3] = _mul(3,$a) ^      $b   ^       $cc   ^ _mul(2,$d);
            }
            _add_rk( \@s, $w, $rnd );
        }
        $s[$_] = $S[$s[$_]] for 0 .. 15;
        @s[1,5,9,13]  = @s[5,9,13,1];
        @s[2,6,10,14] = @s[10,14,2,6];
        @s[3,7,11,15] = @s[15,3,7,11];
        _add_rk( \@s, $w, $rounds );
        return \@s;
    }

    sub _dec_block {
        my ( $in, $w ) = @_;
        my $rounds = @$w / 4 - 1;
        my @s = @$in;
        _add_rk( \@s, $w, $rounds );
        for my $rnd ( reverse 1 .. $rounds - 1 ) {
            @s[1,5,9,13]  = @s[13,1,5,9];
            @s[2,6,10,14] = @s[10,14,2,6];
            @s[3,7,11,15] = @s[7,11,15,3];
            $s[$_] = $Si[$s[$_]] for 0 .. 15;
            _add_rk( \@s, $w, $rnd );
            for my $c ( 0 .. 3 ) {
                my ( $a, $b, $cc, $d ) = @s[$c*4 .. $c*4+3];
                $s[$c*4]   = _mul(14,$a) ^ _mul(11,$b) ^ _mul(13,$cc) ^ _mul( 9,$d);
                $s[$c*4+1] = _mul( 9,$a) ^ _mul(14,$b) ^ _mul(11,$cc) ^ _mul(13,$d);
                $s[$c*4+2] = _mul(13,$a) ^ _mul( 9,$b) ^ _mul(14,$cc) ^ _mul(11,$d);
                $s[$c*4+3] = _mul(11,$a) ^ _mul(13,$b) ^ _mul( 9,$cc) ^ _mul(14,$d);
            }
        }
        @s[1,5,9,13]  = @s[13,1,5,9];
        @s[2,6,10,14] = @s[10,14,2,6];
        @s[3,7,11,15] = @s[7,11,15,3];
        $s[$_] = $Si[$s[$_]] for 0 .. 15;
        _add_rk( \@s, $w, 0 );
        return \@s;
    }

    sub encrypt_ecb {
        my ( $data, $key ) = @_;
        my @b = unpack( 'C*', $data );
        my $w = _key_expand($key);
        my $out = '';
        $out .= pack( 'C*', @{ _enc_block( [@b[$_*16 .. $_*16+15]], $w ) } ) for 0 .. $#b / 16;
        return $out;
    }

    sub decrypt_ecb {
        my ( $data, $key ) = @_;
        my @b = unpack( 'C*', $data );
        my $w = _key_expand($key);
        my $out = '';
        $out .= pack( 'C*', @{ _dec_block( [@b[$_*16 .. $_*16+15]], $w ) } ) for 0 .. $#b / 16;
        return $out;
    }

    # CBC with an all-zero IV and no padding: the data must already be a
    # whole number of blocks.
    sub encrypt_cbc {
        my ( $data, $key ) = @_;
        die "CBC data is not block-aligned\n" if length($data) % 16;
        my $w    = _key_expand($key);
        my $prev = "\0" x 16;
        my $out  = '';
        for ( my $i = 0; $i < length $data; $i += 16 ) {
            $prev = pack( 'C*', @{ _enc_block( [ unpack( 'C*', substr( $data, $i, 16 ) ^ $prev ) ], $w ) } );
            $out .= $prev;
        }
        return $out;
    }

    sub decrypt_cbc {
        my ( $data, $key ) = @_;
        die "CBC data is not block-aligned\n" if length($data) % 16;
        my $w    = _key_expand($key);
        my $prev = "\0" x 16;
        my $out  = '';
        for ( my $i = 0; $i < length $data; $i += 16 ) {
            my $block = substr( $data, $i, 16 );
            $out .= pack( 'C*', @{ _dec_block( [ unpack 'C*', $block ], $w ) } ) ^ $prev;
            $prev = $block;
        }
        return $out;
    }

    1;
}

sub inflate { return [ map { ord } split //, $_[0] ] }
sub deflate { return join EMPTY_STR, map { defined($_) ? chr($_) : chr(0) } @{ $_[0] } }
sub encrypt { return inflate( PureAES::encrypt_ecb( deflate( $_[0] ), pack( 'H*', KEY ) ) ) }
sub decrypt { return inflate( PureAES::decrypt_ecb( deflate( $_[0] ), pack( 'H*', KEY ) ) ) }

sub md5 {
    my ($msg) = $_[0];
    my ( $a, $b, $c, $d ) = ( 0x67452301, 0xefcdab89, 0x98badcfe, 0x10325476 );
    my @T = map { int( 4294967296 * abs( sin( $_ + 1 ) ) ) } 0 .. 63;
    my @S = ( (7,12,17,22) x 4, (5,9,14,20) x 4, (4,11,16,23) x 4, (6,10,15,21) x 4 );
    my $msg_len = length($msg);
    $msg .= pack( 'C', 0x80 );
    $msg .= pack( 'C', 0 ) while ( length($msg) % 64 != 56 );
    $msg .= pack( 'V2', $msg_len * 8, 0 );
    my $rotl = sub { my ( $x, $n ) = @_; $x &= 0xffffffff; ( ( $x << $n ) | ( $x >> ( 32 - $n ) ) ) & 0xffffffff };
    for ( my $i = 0; $i < length($msg); $i += 64 ) {
        my @M = unpack( 'V16', substr( $msg, $i, 64 ) );
        my ( $A, $B, $C, $D ) = ( $a, $b, $c, $d );
        for my $j ( 0 .. 63 ) {
            my ( $F, $g );
            if ( $j < 16 ) { $F = ( $B & $C ) | ( ( ~$B & 0xffffffff ) & $D ); $g = $j; }
            elsif ( $j < 32 ) { $F = ( $D & $B ) | ( ( ~$D & 0xffffffff ) & $C ); $g = ( 5 * $j + 1 ) % 16; }
            elsif ( $j < 48 ) { $F = $B ^ $C ^ $D; $g = ( 3 * $j + 5 ) % 16; }
            else { $F = $C ^ ( $B | ( ~$D & 0xffffffff ) ); $g = ( 7 * $j ) % 16; }
            $F = ( $F + $A + $T[$j] + $M[$g] ) & 0xffffffff;
            $A = $D; $D = $C; $C = $B; $B = ( $B + $rotl->( $F, $S[$j] ) ) & 0xffffffff;
        }
        $a = ( $a + $A ) & 0xffffffff; $b = ( $b + $B ) & 0xffffffff;
        $c = ( $c + $C ) & 0xffffffff; $d = ( $d + $D ) & 0xffffffff;
    }
    return pack( 'V4', $a, $b, $c, $d );
}

use constant {
    CRC8_TABLE_GEN => sub {
        my ( $p, $v ) = ( 0x00, $_[1] );
        do { $p |= 0x01 << ( $_[0] - $_ ) if $v & 0x01; $v = $v >> 0x01; }
          for 0x01 .. $_[0];
        return map {
            my $i = $_;
            $i = ( $i >> 0x01 ) ^ ( $i & 0x01 && $p ) for 0x00 .. 0x07;
            $i & 0x02**$_[0] - 0x01
        } 0x00 .. 0xff;
    }
};
use constant { CRC8_TABLE => [ CRC8_TABLE_GEN->( 8, 0x0131 ) ] };

sub crc8 {
    my $crc = 0;
    $crc = CRC8_TABLE->[ $crc ^ $_ ] for @{ $_[0] };
    return $crc;
}

# Pads, encrypts and outer-wraps a command that already ends in its own
# trailing checksum — used for a frame built by the device .lua script's
# own jsonToData/getTotalMsg, which computes that checksum itself
# (confirmed identical algorithm to the one `packet()` below adds: both
# are `(~sum(bytes[1..end]) + 1) & 0xff`). Calling `packet()` on such a
# frame would add a second, wrong checksum on top of the real one.
sub wrap_packet {
    my ($command) = @_;
    my $packet = [ @{ +PACKET } ];

    my $pad = BLOCK_LEN - ( scalar(@$command) % BLOCK_LEN );
    push @{$command}, ($pad) x $pad;

    push @{$packet}, @{ encrypt($command) };
    $packet->[0x04] = scalar(@$packet) + BLOCK_LEN;
    if ($V3) {
        @{$packet}[ 12 .. 19 ] = unpack( 'C8', packet_time() );
        @{$packet}[ 20 .. 27 ] = unpack( 'C8', pack( 'Q<', $V3->{appliance_id} ) );
    }
    push @{$packet}, @{ inflate md5( deflate($packet) . KEY_SIGN ) };

    return $packet;
}

# UTC time as a V3 5A5A header carries it in bytes 12..19, one decimal
# field per byte from the least significant: hundredths of a second,
# seconds, minutes, hours, day, month, year % 100, year / 100.
sub packet_time {
    my ($now) = @_;
    $now //= Time::HiRes::time();
    my @t = gmtime int $now;
    my $year = $t[5] + 1900;
    my $hundredths = int( ( $now - int $now ) * 100 );
    return pack( 'C8', $hundredths, @t[ 0 .. 3 ], $t[4] + 1, $year % 100, int( $year / 100 ) );
}

sub packet {
    my ($command) = @_;
    push @{$command}, ( ( ~List::Util::sum0( @{$command}[ 0x01 .. $#$command ] ) + 0x01 ) & 0xff );
    return wrap_packet($command);
}

sub net_request {
    my ( $device_ip, $data, $recv_len ) = @_;
    return v3_net_request( $device_ip, $data ) if $V3;
    $recv_len //= RESPONSE_LEN;

    dbg( '>> TX', $data );

    my $client = IO::Socket->new(
        Domain    => IO::Socket::AF_INET,
        Type      => IO::Socket::SOCK_STREAM,
        Proto     => 'tcp',
        Timeout   => TIMEOUT,
        ReusePort => 1,
        PeerPort  => PORT,
        PeerHost  => $device_ip,
    ) or die "Socket error: $@";

    $client->send( deflate $data ) == scalar @{$data}
      or $client->close(), die "Send error";

    my $buffer = '';
    {
        local $SIG{ALRM} = sub { die "timeout" };
        alarm TIMEOUT;
        eval { $client->recv( $buffer, $recv_len ); 1 } or do {
            alarm 0;
            $client->close();
            die $@ || "timeout";
        };
        alarm 0;
    }
    $client->close();

    my $len = length($buffer);
    die "no response" unless $len;

    my $raw = inflate $buffer;
    dbg( '<< RX', $raw );

    my $enc_end = $len >= 17 ? $len - 17 : 0x27;
    $enc_end = 0x27 if $enc_end < 0x28;
    return [ @{$raw}[ 0x28 .. $enc_end ] ];
}

# --- LAN V3: 0x8370 frames carrying the 5A5A packets ---
#
# Frame: 0x83 0x70, payload size (big-endian), 0x20, padding << 4 | type,
# then a 2-byte big-endian counter and the payload. Encrypted frames pad
# counter + payload to whole AES blocks with random bytes, encrypt them
# with AES-256-CBC under the session key and append SHA-256 over the
# header and the plaintext; the size field counts padding and signature.

sub encode_8370 {
    my ( $data, $type, $session ) = @_;
    my $padding = 0;
    my $size    = length $data;
    if ( $type == V3_ENCRYPTED_REQUEST ) {
        $padding = ( 16 - ( $size + 2 ) % 16 ) % 16;
        $data .= join EMPTY_STR, map { chr int rand 256 } 1 .. $padding;
        $size += $padding + 32;
    }
    my $header = pack( 'CCnCC', 0x83, 0x70, $size, 0x20, ( $padding << 4 ) | $type );
    my $body   = pack( 'n', $session->{count} ) . $data;
    $session->{count} = ( $session->{count} + 1 ) & 0xffff;
    return $header . $body unless $type == V3_ENCRYPTED_REQUEST;
    return $header . PureAES::encrypt_cbc( $body, $session->{tcp_key} ) . Digest::SHA::sha256( $header . $body );
}

# Returns the payload of one frame (counter stripped), decrypting and
# verifying encrypted ones.
sub decode_8370 {
    my ( $frame, $tcp_key ) = @_;
    my ( $magic, $size, $b4, $b5 ) = unpack( 'nnCC', $frame );
    die "not an 8370 frame\n" unless $magic == 0x8370;
    die "8370 frame length mismatch\n" unless length($frame) == $size + 8;
    my $type = $b5 & 0x0f;
    my $body = substr( $frame, 6 );
    if ( $type == V3_ENCRYPTED_RESPONSE || $type == V3_ENCRYPTED_REQUEST ) {
        die "encrypted 8370 frame before the handshake\n" unless $tcp_key;
        my $sign = substr( $body, -32, 32, EMPTY_STR );
        $body = PureAES::decrypt_cbc( $body, $tcp_key );
        die "8370 signature mismatch\n" unless Digest::SHA::sha256( substr( $frame, 0, 6 ) . $body ) eq $sign;
        substr( $body, -( $b5 >> 4 ) ) = EMPTY_STR if $b5 >> 4;
    }
    return substr( $body, 2 );
}

sub read_8370_frame {
    my ($sock) = @_;
    my $buf = EMPTY_STR;
    local $SIG{ALRM} = sub { die "timeout\n" };
    alarm TIMEOUT;
    my $ok = eval {
        while ( length($buf) < 8 || length($buf) < unpack( 'n', substr( $buf, 2, 2 ) ) + 8 ) {
            my $want = length($buf) < 8 ? 8 - length($buf) : unpack( 'n', substr( $buf, 2, 2 ) ) + 8 - length($buf);
            my $n = sysread( $sock, my $chunk, $want );
            die "connection closed\n" unless $n;
            $buf .= $chunk;
            die "not an 8370 frame\n" if length($buf) >= 2 && substr( $buf, 0, 2 ) ne "\x83\x70";
        }
        1;
    };
    alarm 0;
    die $@ unless $ok;
    return $buf;
}

sub v3_drop_session {
    $v3_session->{sock}->close if $v3_session;
    undef $v3_session;
}

# Connects and authenticates: the token goes out in a handshake frame,
# the module answers with 32 bytes encrypted under the device key plus
# their SHA-256, and the session key is those bytes XOR the device key.
sub v3_open_session {
    my ($device_ip) = @_;
    return v3_authenticate( v3_connect($device_ip) );
}

sub v3_connect {
    my ($device_ip) = @_;
    my $sock = IO::Socket->new(
        Domain   => IO::Socket::AF_INET,
        Type     => IO::Socket::SOCK_STREAM,
        Proto    => 'tcp',
        Timeout  => TIMEOUT,
        PeerPort => PORT,
        PeerHost => $device_ip,
    ) or die "Socket error: $@";
    return $sock;
}

sub v3_authenticate {
    my ($sock) = @_;
    my $session = { sock => $sock, count => 0 };
    my $hello = encode_8370( $V3->{token}, V3_HANDSHAKE_REQUEST, $session );
    dbg( '>> V3 auth', [ unpack 'C*', substr( $hello, 0, 8 ) ] );
    syswrite( $sock, $hello ) == length $hello or die "Send error\n";
    my $answer = eval { decode_8370( read_8370_frame($sock) ) };
    unless ( defined $answer ) {
        chomp( my $why = $@ );
        die "no V3 handshake answer from the module ($why). If ac.pl --get works with this unit, "
          . "it is a LAN V2 module: drop --token, --key and --device-id.\n";
    }
    die "V3 handshake rejected by the device (wrong token/key pair?)\n" if $answer eq 'ERROR';
    die "V3 handshake answer is " . length($answer) . " bytes, expected 64\n" unless length($answer) == 64;
    my $plain = PureAES::decrypt_cbc( substr( $answer, 0, 32 ), $V3->{key} );
    die "V3 handshake signature mismatch\n" unless Digest::SHA::sha256($plain) eq substr( $answer, 32 );
    $session->{tcp_key} = $plain ^ $V3->{key};
    $session->{count}   = 0;
    Time::HiRes::sleep(V3_POST_HANDSHAKE_DELAY);
    return $session;
}

# 5A5A message types (bytes 2..3) that carry no reply to a command: the
# module's heartbeat echo and its padding frames.
my %NON_REPLY_5A5A_TYPE = map { $_ => 1 } ( "\x01\x10", "\x01\x00" );

# Same contract as the V2 path of net_request: returns the encrypted
# body of the 5A5A reply (bytes 0x28 up to the MD5 trailer).
sub v3_net_request {
    my ( $device_ip, $data ) = @_;
    local $SIG{PIPE} = 'IGNORE';
    my $reply = eval {
        $v3_session //= v3_open_session($device_ip);
        my $sock = $v3_session->{sock};

        # Frames the module pushed while the session sat idle are stale.
        my $sel = IO::Select->new($sock);
        while ( $sel->can_read(0) ) {
            my $stale = eval { decode_8370( read_8370_frame($sock), $v3_session->{tcp_key} ) };
            die "connection closed\n" unless defined $stale;
            dbg( '<< V3 stale', [ unpack 'C*', $stale ] );
        }

        dbg( '>> TX', $data );
        my $frame = encode_8370( deflate($data), V3_ENCRYPTED_REQUEST, $v3_session );
        syswrite( $sock, $frame ) == length $frame or die "Send error\n";
        my $payload;
        until ( defined $payload ) {
            $payload = decode_8370( read_8370_frame($sock), $v3_session->{tcp_key} );
            die "device rejected the V3 session\n" if $payload eq 'ERROR';
            if ( length($payload) < 56 || $NON_REPLY_5A5A_TYPE{ substr( $payload, 2, 2 ) } ) {
                dbg( '<< V3 skip', [ unpack 'C*', $payload ] );
                undef $payload;
            }
        }
        $payload;
    };
    unless ( defined $reply ) {
        my $err = $@ || "no reply\n";
        v3_drop_session();
        die $err;
    }
    my $raw = inflate $reply;
    dbg( '<< RX', $raw );
    die "not a 5A5A reply\n" unless $raw->[0] == 0x5a && $raw->[1] == 0x5a;
    die "5A5A reply length mismatch\n" unless ( $raw->[4] | ( $raw->[5] << 8 ) ) == @$raw;
    die "5A5A reply checksum mismatch\n"
      unless md5( substr( $reply, 0, -16 ) . KEY_SIGN ) eq substr( $reply, -16 );
    return [ @{$raw}[ 0x28 .. $#$raw - 16 ] ];
}

sub send_request {
    my ( $device_ip, $data, $recv_len ) = @_;
    my $response = decrypt( net_request( $device_ip, $data, $recv_len ) );
    my $unpadded = [ @{$response}[ 0x00 .. $#$response - $response->[-1] ] ];
    dbg( '<< RX/cmd', $unpadded );
    return $unpadded;
}

sub request_with_retry {
    my ( $device_ip, $packet, $validate ) = @_;
    my $last_error;
    my $retry = RETRY;
    while ( --$retry ) {
        my $data = eval {
            my $d = send_request( $device_ip, $packet );
            die "unexpected response type\n" if $validate && !$validate->($d);
            $d;
        };
        if ( !$data ) { $last_error = $@; next; }
        return $data;
    }
    die $last_error;
}

# --- Minimal JSON decoder (reads the generated map only; no encoder needed) ---

sub json_decode {
    my ($text) = @_;
    my $pos = 0;
    my $parse_value;

    my $skip_ws = sub { $pos++ while substr( $text, $pos, 1 ) =~ /^\s$/ };

    my $parse_string = sub {
        $pos++; # opening quote
        my $out = '';
        while (1) {
            my $c = substr( $text, $pos, 1 );
            die "unterminated string" if $c eq '';
            last if $c eq '"';
            if ( $c eq '\\' ) {
                my $e = substr( $text, $pos + 1, 1 );
                my %map = ( n => "\n", r => "\r", t => "\t", '"' => '"', '\\' => '\\', '/' => '/' );
                if ( exists $map{$e} ) { $out .= $map{$e}; $pos += 2; }
                elsif ( $e eq 'u' ) { $out .= chr( hex( substr( $text, $pos + 2, 4 ) ) % 256 ); $pos += 6; }
                else { $out .= $e; $pos += 2; }
            }
            else { $out .= $c; $pos++; }
        }
        $pos++; # closing quote
        return $out;
    };

    $parse_value = sub {
        $skip_ws->();
        my $c = substr( $text, $pos, 1 );
        if ( $c eq '"' ) { return $parse_string->(); }
        if ( $c eq '{' ) {
            $pos++; $skip_ws->();
            my %obj;
            if ( substr( $text, $pos, 1 ) eq '}' ) { $pos++; return \%obj; }
            while (1) {
                $skip_ws->();
                my $k = $parse_string->();
                $skip_ws->();
                $pos++; # colon
                $obj{$k} = $parse_value->();
                $skip_ws->();
                my $d = substr( $text, $pos, 1 );
                $pos++;
                last if $d eq '}';
                die "expected , or } " unless $d eq ',';
            }
            return \%obj;
        }
        if ( $c eq '[' ) {
            $pos++; $skip_ws->();
            my @arr;
            if ( substr( $text, $pos, 1 ) eq ']' ) { $pos++; return \@arr; }
            while (1) {
                push @arr, $parse_value->();
                $skip_ws->();
                my $d = substr( $text, $pos, 1 );
                $pos++;
                last if $d eq ']';
                die "expected , or ] " unless $d eq ',';
            }
            return \@arr;
        }
        if ( substr( $text, $pos, 4 ) eq 'true' )  { $pos += 4; return 1; }
        if ( substr( $text, $pos, 5 ) eq 'false' ) { $pos += 5; return 0; }
        if ( substr( $text, $pos, 4 ) eq 'null' )  { $pos += 4; return undef; }
        my ($num) = ( substr( $text, $pos ) =~ /^(-?\d+\.?\d*(?:[eE][+-]?\d+)?)/ );
        die "bad JSON at pos $pos" unless defined $num;
        $pos += length($num);
        return $num + 0;
    };

    return $parse_value->();
}

# --- Device .lua script engine: runs the real jsonToData/dataToJson ---

# Device scripts take the model code (SN8) from characters 13-17 of the
# appliance serial, and many decode or encode some fields differently for
# specific codes. The placeholder yields "00Q1B", which no such branch
# matches; --sn, or a bundle built with the real serial, replaces it.
use constant PLACEHOLDER_SN => '00000000000000Q1B0';
our $DEVICE_SN = PLACEHOLDER_SN;

sub DEVICE_INFO_LUA { qq[{ deviceSubType = 2, deviceSN = "$DEVICE_SN" }] }

# Bootstrap baseline this model's jsonToModel needs populated on every
# control call to avoid a nil-arithmetic crash (see harness.lua's own
# BASE_CONTROL for the full rationale) — model-specific; a different
# device .lua may need a different baseline.
my %BASE_CONTROL = (
    power             => 'on',  mode          => 'cool', temperature  => 24,
    small_temperature => 0,     wind_speed    => 50,      wind_swing_ud => 'off',
    wind_swing_lr     => 'off', strong_wind   => 'off',   comfort_sleep => 'off',
    purifier          => 'off', eco           => 'off',   dry           => 'off',
    prevent_cold      => 'off', power_saving  => 'off',   ptc           => 'off',
    sleep_status      => 0,
);

# wind_speed's control-side range is a raw 1-102 value, not a name (see
# keyP["fanspeedValue"] = checkBoundary(..., 1, 102) in the device script)
# — same codes this project's old byte-offset table used.
my %WIND_SPEED_CODE = ( auto => 102, high => 80, medium => 60, low => 40, silent => 20 );

sub lua_literal {
    my ($v) = @_;
    return $v if $v =~ /^-?\d+(?:\.\d+)?$/;
    ( my $esc = $v ) =~ s/([\\"])/\\$1/g;
    return qq{"$esc"};
}

sub lua_table_literal {
    my (%h) = @_;
    return '{' . join( ', ', map { "$_ = " . lua_literal( $h{$_} ) } sort keys %h ) . '}';
}

# Runs device_src (the Midea-cloud-issued model .lua script) followed by
# driver_src (a `return ...` calling its jsonToData/dataToJson) in one
# fresh interpreter. A fresh run per call sidesteps the keyP state leak
# documented in harness.lua — this project's CLI only ever makes one such
# call per process anyway.
sub lua_run {
    my ( $device_src, $driver_src ) = @_;
    my $eval = PureLua::Eval->new;
    PureLua::Stdlib->install($eval);
    my $ast = PureLua::Parser->parse("$device_src\n$driver_src");
    my ($result) = $eval->run($ast);
    return $eval->str_value($result);
}

# Extended ("B0/B1") properties this model's own query builder knows how
# to ask for by name, and binToModel knows how to decode the TLV answer
# back into — both confirmed by grepping the device script itself
# (`queryType == "..."` in jsonToData's query branch; the matching
# `messageBytes[cursor+0] == <tag>` in binToModel's B1 decode), not
# guessed. `little_angel` and `gentle_wind_sense` are genuinely
# write-only on this model — no query tag exists for either — so they're
# left out rather than silently queried for nothing.
my @EXTENDED_QUERY_PROPS = qw[
    prevent_super_cool auto_prevent_straight_wind self_clean wind_straight
    wind_avoid yb_wind_avoid intelligent_wind no_wind_sense fa_no_wind_sense
    child_prevent_cold_wind cool_hot_sense security even_wind single_tuyere
    extreme_wind voice_control pre_cool_hot water_pump intelligent_control
    nobody_energy_save
];

# binToModel's B0/B1 decode loop walks a shared byte cursor through every
# tag in one response, advancing it per tag by whatever fixed width the
# *script* assumes for that specific tag (5 bytes for most, more for a
# few). If a tag's real on-wire width on this unit doesn't match that
# assumption, every tag *after* it in the same response reads from the
# wrong offset — confirmed live: querying 10 properties at once decoded
# the first few as plausible small numbers, then degraded into garbage
# (one property came back as the raw tag byte of the *next* one). A tag's
# own value is only reliably at the position the script expects when
# nothing before it in the same response could have been misaligned —
# i.e. when it's the *last* property asked for. So every property here is
# queried in a 2-item batch, always second, behind a single fixed, known-
# stable anchor ("self_clean": confirmed by querying it alone to decode
# to a sane 0, independent of anything else). Costs one round trip per
# property instead of a handful, but is the only arrangement confirmed
# not to silently corrupt a neighbor's value.
use constant EXTENDED_QUERY_ANCHOR => 'self_clean';

# A query body under ~9 bytes (meaning very few properties were asked
# for) trips a different, separate bug: binToModel's own early-exit guard
# is `if (#binData < 8) then return nil end`, but `#` on a table indexed
# from 0 (as every bodyBytes table here is) ignores index 0 and undercounts
# by one — confirmed identical on real luajit, not an engine quirk — so a
# single-property query (whose body is exactly 8 bytes) always measures as
# 7 and always bails out empty, decoding nothing at all. The anchor pairing
# above exists partly for this reason too: a 2-property body is long
# enough to clear this guard.

# --- Device I/O ---

sub get_status {
    my ($ip) = @_;
    my $data = [ @{ +STATUS_QUERY } ];
    push @{$data}, crc8( [ @{$data}[ 0x0a .. $#$data ] ] );
    return request_with_retry(
        $ip, packet($data),
        sub { defined $_[0]->[0x0a] && ( $_[0]->[0x0a] == 0xc0 || $_[0]->[0x0a] == 0xc1 ) }
    );
}

# Builds and sends a B1 query via the device script's own jsonToData (the
# same "query" JSON shape it already supports), the same way cmd_set lets
# it pick 0x40 vs 0xb0 — no hand-rolled tag table here either. The
# returned frame already carries its own trailing checksum (getTotalMsg
# again), hence wrap_packet, not packet(). The device acks a B1 query
# with a B0/B1-typed frame, mirroring the B0 SET ack already confirmed on
# the wire. Queries one property at a time (paired behind
# EXTENDED_QUERY_ANCHOR — see the comments above @EXTENDED_QUERY_PROPS for
# why) and skips any that come back unset: dataToJson's own returned JSON
# never includes extended fields at all (confirmed live — it decodes a B1
# response's TLV tags into keyP, then wipes keyP back to nil as its own
# cleanup before returning, the same self-resetting behavior harness.lua
# already documented for this function), so this calls its `binToModel`
# directly instead — also file-scope-local, so reachable from here in the
# same chunk, and the one piece of dataToJson's preamble that actually
# populates keyP — then reads keyP immediately after, before anything has
# a chance to clear it.
sub get_extended_status {
    my ( $ip, $device_src ) = @_;
    my $device_info = DEVICE_INFO_LUA;
    my %status;

    for my $prop (@EXTENDED_QUERY_PROPS) {
        next if $prop eq EXTENDED_QUERY_ANCHOR;
        my $query_type = EXTENDED_QUERY_ANCHOR . ",$prop";

        my $hex = lua_run(
            $device_src,
            qq{local JSON = require "cjson"\n}
          . qq{local env = { deviceinfo = $device_info, query = { query_type = "$query_type" } }\n}
          . qq{return jsonToData(JSON.encode(env))}
        );

        my @bytes = unpack( 'C*', pack( 'H*', $hex ) );
        my $resp = request_with_retry(
            $ip, wrap_packet( \@bytes ),
            sub { defined $_[0]->[0x0a] && ( $_[0]->[0x0a] == 0xb0 || $_[0]->[0x0a] == 0xb1 ) }
        );

        my $json_text = lua_run(
            $device_src,
            qq{local JSON = require "cjson"\n}
          . qq{local info = string2table("} . ahex($resp) . qq{")\n}
          . qq{dataType = info[10]\n}
          . qq{local msgBytes = {}\n}
          . qq{for i = 1, #info do msgBytes[i - 1] = info[i] end\n}
          . qq{local msgLength = msgBytes[1]\n}
          . qq{local bodyLength = msgLength - keyB["BYTE_PROTOCOL_LENGTH"] - 1\n}
          . qq{local bodyBytes = {}\n}
          . qq{for i = 0, bodyLength do bodyBytes[i] = msgBytes[i + keyB["BYTE_PROTOCOL_LENGTH"]] end\n}
          . qq{binToModel(bodyBytes, nil)\n}
          . qq{return JSON.encode({ val = keyP["$prop"] })}
        );
        # A property the device didn't echo back leaves keyP[prop] nil,
        # so Lua's `{val = nil}` has no "val" key at all — cjson's own
        # ambiguous-empty-table heuristic then encodes it as "[]", not
        # "{}", so json_decode hands back an arrayref here, not a
        # hashref. Check the type rather than assume the shape.
        my $decoded = json_decode($json_text);
        $status{$prop} = $decoded->{val}
          if ref($decoded) eq 'HASH' && defined $decoded->{val};
    }

    return \%status;
}

sub cmd_get {
    my ( $ip, $device_src ) = @_;
    my $hex = ahex( get_status($ip) );
    my $device_info = DEVICE_INFO_LUA;

    my $json_text = lua_run(
        $device_src,
        qq{local JSON = require "cjson"\n}
      . qq{local env = { deviceinfo = $device_info, msg = { data = "$hex" } }\n}
      . qq{return dataToJson(JSON.encode(env))}
    );

    my $decoded = json_decode($json_text);
    my $status  = $decoded->{status} // {};

    # Extended properties are a best-effort add-on — a device that
    # rejects or doesn't answer the B1 query shouldn't take down the
    # regular status this command already has in hand.
    my $extended = eval { get_extended_status( $ip, $device_src ) };
    warn "extended properties unavailable: $@" if $@;
    %$status = ( %$status, %$extended ) if $extended;

    for my $prop ( sort keys %$status ) {
        printf "%s:%s\n", $prop, $status->{$prop};
    }
}

sub cmd_set {
    my ( $ip, $device_src, %want ) = @_;

    if ( exists $want{temperature} ) {
        my $val   = delete $want{temperature};
        my $whole = POSIX::floor($val);
        $want{temperature}       = $whole;
        $want{small_temperature} = ( $val - $whole >= 0.5 ) ? 0.5 : 0;
    }
    if ( exists $want{wind_speed} ) {
        my $val = $want{wind_speed};
        $want{wind_speed} = $WIND_SPEED_CODE{$val}
          // ( $val =~ /^\d+$/ ? $val : die "unknown wind_speed: $val\n" );
    }

    my %control      = ( %BASE_CONTROL, %want );
    my $control_lua  = lua_table_literal(%control);
    my $device_info  = DEVICE_INFO_LUA;

    my $hex = lua_run(
        $device_src,
        qq{local JSON = require "cjson"\n}
      . qq{local env = { deviceinfo = $device_info, control = $control_lua }\n}
      . qq{return jsonToData(JSON.encode(env))}
    );

    my @bytes = unpack( 'C*', pack( 'H*', $hex ) );
    my $resp = request_with_retry( $ip, wrap_packet( \@bytes ) );
    dbg( 'SET/ack', $resp );
    return 1;
}

# --- --set flags, read from the device script itself ---
#
# Device scripts compare the control JSON's fields against constants in
# the functions jsonToData calls, e.g.
#   if (streams[keyT["KEY_MODE"]] == keyV["VALUE_MODE_COOL"]) then
#   keyP["fanspeedValue"] = checkBoundary(streams[keyT["KEY_FANSPEED"]], 1, 102)
# with keys and values written as literals, keyT[...]/keyV[...] entries
# or KEY_* locals. Walking the parsed script for those comparisons gives
# the fields --set can pass and, where the script spells them out, their
# values or bounds. Values are listed as the script compares them, even
# where that is a vendor typo (Q1B compares buzzer against the literal
# "VALUE_FUNCTION_ON").

# Tables whose string-keyed reads are the control JSON in device scripts.
my %CONTROL_TABLE_NAME = map { $_ => 1 } qw(streams control);

sub control_properties {
    my ($device_src) = @_;
    my $ast = PureLua::Parser->parse($device_src);

    my ( %field_const, %name_const );
    lua_ast_walk( $ast, sub {
        my ($n) = @_;
        my ( $targets, $exprs );
        if ( $n->{type} eq 'assign' ) {
            ( $targets, $exprs ) = ( $n->{targets}, $n->{exprs} );
        }
        elsif ( $n->{type} eq 'local' ) {
            ( $targets, $exprs ) = ( [ map { { type => 'name', name => $_ } } @{ $n->{names} } ], $n->{exprs} );
        }
        else {
            return;
        }
        for my $i ( 0 .. $#$targets ) {
            my ( $t, $e ) = ( $targets->[$i], $exprs->[$i] );
            next unless $e && $e->{type} eq 'string';
            if ( $t->{type} eq 'name' ) {
                $name_const{ $t->{name} } = $e->{value};
            }
            elsif ( $t->{type} eq 'index' && $t->{obj}{type} eq 'name' && $t->{key}{type} eq 'string' ) {
                $field_const{"$t->{obj}{name}\0$t->{key}{value}"} = $e->{value};
            }
        }
    } );

    # (1, value) for an expression with a known constant value, () otherwise.
    my $constant = sub {
        my ($e) = @_;
        $e = $e->{expr} while $e->{type} eq 'paren';
        return ( 1, $e->{value} ) if $e->{type} eq 'string' || $e->{type} eq 'number';
        return ( 1, undef ) if $e->{type} eq 'nil';
        return ( 1, -$e->{expr}{value} )
          if $e->{type} eq 'unop' && $e->{op} eq '-' && $e->{expr}{type} eq 'number';
        return ( 1, $name_const{ $e->{name} } ) if $e->{type} eq 'name' && exists $name_const{ $e->{name} };
        if ( $e->{type} eq 'index' && $e->{obj}{type} eq 'name' && $e->{key}{type} eq 'string' ) {
            my $k = "$e->{obj}{name}\0$e->{key}{value}";
            return ( 1, $field_const{$k} ) if exists $field_const{$k};
        }
        return;
    };
    my $control_field = sub {
        my ($e) = @_;
        $e = $e->{expr} while $e->{type} eq 'paren';
        return undef
          unless $e->{type} eq 'index' && $e->{obj}{type} eq 'name' && $CONTROL_TABLE_NAME{ $e->{obj}{name} };
        my ( $known, $key ) = $constant->( $e->{key} );
        return $known && defined $key && $key =~ /\A[a-z][a-z0-9_]*\z/ ? $key : undef;
    };

    my %prop;
    lua_ast_walk( lua_reachable_bodies( $ast, 'jsonToData' ), sub {
        my ($n) = @_;
        if ( $n->{type} eq 'binop' && ( $n->{op} eq '==' || $n->{op} eq '~=' ) ) {
            for my $side ( [ $n->{lhs}, $n->{rhs} ], [ $n->{rhs}, $n->{lhs} ] ) {
                my $field = $control_field->( $side->[0] ) // next;
                my ( $known, $value ) = $constant->( $side->[1] );
                next unless $known;
                $prop{$field}{values} //= {};
                $prop{$field}{values}{$value} = 1 if defined $value;
            }
        }
        elsif ( $n->{type} eq 'call' && $n->{func}{type} eq 'name' && $n->{func}{name} eq 'checkBoundary' ) {
            my $field = $control_field->( $n->{args}[0] // return ) // return;
            my ( $lo_known, $lo ) = $constant->( $n->{args}[1] // return );
            my ( $hi_known, $hi ) = $constant->( $n->{args}[2] // return );
            $prop{$field}{values} //= {};
            $prop{$field}{ranges}{"$lo..$hi"} = [ $lo, $hi ]
              if $lo_known && $hi_known && defined $lo && defined $hi;
        }
    } );
    return \%prop;
}

# Function bodies reachable from $entry through calls by name, or the
# whole chunk if $entry is not defined in it.
sub lua_reachable_bodies {
    my ( $ast, $entry ) = @_;
    my %body;
    lua_ast_walk( $ast, sub {
        my ($n) = @_;
        if ( $n->{type} eq 'function' && $n->{target} && $n->{target}{type} eq 'name' ) {
            $body{ $n->{target}{name} } = $n->{body};
        }
        elsif ( $n->{type} eq 'localfunction' ) {
            $body{ $n->{name} } = $n->{body};
        }
        elsif ( $n->{type} eq 'local' || $n->{type} eq 'assign' ) {
            my @names = $n->{type} eq 'local'
              ? @{ $n->{names} }
              : map { $_->{type} eq 'name' ? $_->{name} : undef } @{ $n->{targets} };
            for my $i ( 0 .. $#names ) {
                my $e = $n->{exprs}[$i];
                $body{ $names[$i] } = $e->{body} if defined $names[$i] && $e && $e->{type} eq 'function';
            }
        }
    } );
    return $ast unless $body{$entry};

    my %seen = ( $entry => 1 );
    my @todo = ($entry);
    while ( defined( my $f = shift @todo ) ) {
        lua_ast_walk( $body{$f}, sub {
            my ($n) = @_;
            return unless $n->{type} eq 'call' && $n->{func}{type} eq 'name';
            my $callee = $n->{func}{name};
            push @todo, $callee if $body{$callee} && !$seen{$callee}++;
        } );
    }
    return [ map { $body{$_} } sort keys %seen ];
}

sub lua_ast_walk {
    my ( $node, $visit ) = @_;
    if ( ref $node eq 'ARRAY' ) {
        lua_ast_walk( $_, $visit ) for @$node;
        return;
    }
    return unless ref $node eq 'HASH';
    $visit->($node) if defined $node->{type};
    lua_ast_walk( $node->{$_}, $visit ) for grep { ref $node->{$_} } sort keys %$node;
}

# cmd_set rewrites these two before handing them to the script.
my %SET_FLAG_NOTE = (
    temperature => 'step 0.5',
    wind_speed  => 'or ' . join( '|', sort keys %WIND_SPEED_CODE ),
);

sub set_flags_help {
    my ($props) = @_;
    my ( @detailed, @on_off, @unspecified );
    for my $name ( sort keys %$props ) {
        my $p      = $props->{$name};
        my @values = sort keys %{ $p->{values} };
        my @ranges = map { $p->{ranges}{$_} } sort keys %{ $p->{ranges} // {} };
        if ( "@values" eq 'off on' && !@ranges ) {
            push @on_off, $name;
        }
        elsif ( @values || @ranges ) {
            my @parts = ( ( @values ? join( '|', @values ) : () ), map { "$_->[0]..$_->[1]" } @ranges );
            my $desc  = join( ' or ', @parts );
            $desc .= ", $SET_FLAG_NOTE{$name}" if $SET_FLAG_NOTE{$name};
            push @detailed, sprintf( "  --%-28s %s\n", $name, $desc );
        }
        else {
            push @unspecified, $name;
        }
    }
    my $help = "--set flags this model's script reads (its own field names):\n" . join( '', @detailed );
    $help .= "  on|off:\n" . wrap_words( 4, @on_off ) if @on_off;
    $help .= "  value format not spelled out in the script:\n" . wrap_words( 4, @unspecified ) if @unspecified;
    return $help;
}

sub wrap_words {
    my ( $indent, @words ) = @_;
    my ( $out, $line ) = ( '', '' );
    for my $w (@words) {
        if ( length($line) && $indent + length($line) + 1 + length($w) > 78 ) {
            $out .= ( ' ' x $indent ) . "$line\n";
            $line = '';
        }
        $line = length($line) ? "$line $w" : $w;
    }
    $out .= ( ' ' x $indent ) . "$line\n" if length $line;
    return $out;
}

sub usage_text {
    my ($props) = @_;
    my $usage = <<'USAGE';
Usage:
  ac-ng.pl --ip <addr> --lua <model.lua> --get
  ac-ng.pl --ip <addr> --lua <model.lua> --set --power on --mode cool --temperature 24

--lua is the Midea-cloud-issued, device-model-specific protocol script for
your device (as downloaded by ac-check.pl --lua). This tool runs its real
jsonToData/dataToJson through a pure-Perl Lua interpreter instead of
guessing byte offsets.

--sn <serial> hands the appliance serial (ac-check.pl --list shows it) to
the script, which picks some field encodings by the model code in it.
Bundles built by download_and_bundle.pl already carry it.

LAN V3 modules (the ones that need a cloud token) take three more flags,
with --get or --set as above:
  --token <hex> --key <hex> --device-id <id>
ac-cloud.pl --token --device-id <id> prints the token/key pairs the cloud
issues for an appliance; ac-cloud.pl --get finds the one the module accepts.

--get with no other flags decodes every field the device reports.

USAGE
    return $usage . ( $props ? set_flags_help($props) : "Add --lua <model.lua> to list the --set flags its script reads.\n" );
}

# --- CLI ---
#
# Guarded by `unless (caller)` so t/ac_ng.t can `require` this file to
# exercise lua_run/lua_table_literal/cmd_get/cmd_set directly (against the
# real device .lua, no network) without Getopt::Long dying on missing
# --ip/--lua or the script trying to hit the network at require time.

unless (caller) {
    my %opt;
    Getopt::Long::Parser->new( config => ['pass_through'] )->getoptions( \%opt, CORE_OPTIONS )
      or die "bad options\n";
    $DEBUG = 1 if $opt{debug};
    if ( defined $opt{sn} ) {
        die "--sn must be the appliance serial: at least 17 letters and digits\n"
          unless $opt{sn} =~ /\A[0-9A-Za-z]{17,}\z/;
        $DEVICE_SN = $opt{sn};
    }

    if ( defined $opt{token} || defined $opt{key} ) {
        die "--token, --key and --device-id are all needed for LAN V3\n"
          unless defined $opt{token} && defined $opt{key} && defined $opt{'device-id'};
        die "--token must be " . V3_TOKEN_LEN . " bytes of hex\n"
          unless $opt{token} =~ /\A[0-9a-fA-F]+\z/ && length $opt{token} == 2 * V3_TOKEN_LEN;
        die "--key must be " . V3_KEY_LEN . " bytes of hex\n"
          unless $opt{key} =~ /\A[0-9a-fA-F]+\z/ && length $opt{key} == 2 * V3_KEY_LEN;
        die "--device-id must be a decimal appliance id\n"        unless $opt{'device-id'} =~ /\A[0-9]+\z/;
        $V3 = {
            token        => pack( 'H*', $opt{token} ),
            key          => pack( 'H*', $opt{key} ),
            appliance_id => $opt{'device-id'},
        };
    }

    my $device_src = defined $opt{lua} ? do {
        open my $fh, '<', $opt{lua} or die "open $opt{lua}: $!\n";
        local $/;
        <$fh>;
    } : undef;
    my $props = defined $device_src ? control_properties($device_src) : undef;

    if ( $opt{help} || !$opt{ip} || !defined $device_src ) {
        print STDERR usage_text($props);
        exit( $opt{help} ? 0 : 2 );
    }

    my %core = map { ( split /=/ )[0] => 1 } CORE_OPTIONS;
    my %want;
    Getopt::Long::GetOptionsFromArray( \@ARGV, \%want, map { "$_=s" } grep { !$core{$_} } sort keys %$props )
      or die "unknown --set flag for this model; see --help\n";
    die "unexpected arguments: @ARGV\n" if @ARGV;

    if ( $opt{get} ) {
        cmd_get( $opt{ip}, $device_src );
    }
    elsif ( $opt{set} ) {
        die "nothing to set (no property flags given)\n" unless %want;
        cmd_set( $opt{ip}, $device_src, %want );
        print "OK\n";
    }
    else {
        die "need --get or --set\n";
    }
}
1;
