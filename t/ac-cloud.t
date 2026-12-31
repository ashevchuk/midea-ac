#!/usr/bin/env perl
use strict;
use warnings;

use Test::More;
use FindBin qw($Bin);

# ac-cloud.pl is a script, not a module, but its CLI/Getopt/network
# driver is guarded by `unless (caller)` precisely so this test can
# `require` it and call its packet-building subs directly, no network
# or real V3 hardware involved — same pattern as t/ac_ng.t.
require "$Bin/../ac-cloud.pl";

# --- crc8(): same CRC-8/854 table as ac.pl/ac-ng.pl's own crc8() ---

is( crc8( [ 0x41, 0x81, 0x00, 0xff, (0x00) x 16, 1 ] ), 0xab,
    'crc8: matches the independently hand-computed value for the StateQuery body' );

# --- v2_status_packet(): byte-exact against a worked example derived
# from midealan/devices/ac/message.py (StateQuery) and message.py
# (MessageRequest), with device protocol version = 0 and message ID = 1
# (this function's fixed default — a one-shot process, not a session) ---

{
    my $captured_inner;
    no warnings qw(once redefine);
    local *main::aes_ecb = sub {
        my ( undef, undef, $data ) = @_;
        $captured_inner = $data;
        return $data;    # skip real padding/encryption, just observe the plaintext
    };
    local *main::md5_bin = sub { return "\x00" x 16 };

    v2_status_packet();

    is( unpack( 'H*', $captured_inner ),
        'aa20ac00000000000003418100ff0000000000000000000000000000000001abc4',
        'v2_status_packet: inner AA-frame matches the midealan-derived worked example byte for byte'
    );
}

# --- encode_8370(): size-field/padding math against a worked example
# (10-byte payload -> padding 4, size field 0x2E, header byte 5 = 0x46,
# total frame 54 bytes) — this is exactly the case the old code got
# wrong when (payload_len+2) was NOT already block-aligned, so it's a
# real regression guard, not just a restatement of the fix. ---

{
    no warnings qw(once redefine);
    local $main::REQ_COUNT = 0;
    local $main::TCP_KEY   = "\x11" x 32;
    local *main::aes_cbc = sub { return $_[2] };    # identity: observe plaintext length only

    my $pkt = encode_8370( 'x' x 10, &main::MSG_ENC_REQUEST );
    is( length($pkt), 54, 'encode_8370: total frame length matches the worked example' );
    my ( $m0, $m1, $size, $b4, $b5 ) = unpack( 'CCnCC', substr( $pkt, 0, 6 ) );
    is( $size, 0x2e, 'encode_8370: size field matches the worked example (padding was needed)' );
    is( $b5,   0x46, 'encode_8370: header byte 5 (padding nibble + msgtype) matches the worked example' );

    # Regression guard for the actual bug: a payload where (len+2) is
    # ALREADY block-aligned needs no padding, but the size field must
    # still gain +32 for the sign — the old code only added +32 inside
    # the "padding needed" branch, so this case came out as 14, not 46.
    my $pkt2 = encode_8370( 'x' x 14, &main::MSG_ENC_REQUEST );
    my ( undef, undef, $size2, undef, $b5_2 ) = unpack( 'CCnCC', substr( $pkt2, 0, 6 ) );
    is( $size2, 46, 'encode_8370: size field still gains +32 when no padding is needed' );
    is( $b5_2 & 0xf0, 0, 'encode_8370: padding nibble is 0 when already block-aligned' );
}

# --- packet_time() and the 5A5A header fields ---

is( unpack( 'H*', packet_time(1798761599.25) ), '193b3b171f0c1a14',
    'packet_time: 2026-12-31 23:59:59.25 UTC as hundredths, s, min, h, day, month, year%100, year/100' );

{
    no warnings qw(once redefine);
    local *main::aes_ecb = sub { return $_[2] };
    my $pkt = v2_status_packet(21990232562018);
    is( unpack( 'Q<', substr( $pkt, 20, 8 ) ), 21990232562018,
        'v2_status_packet: bytes 20..27 carry the appliance id, little-endian' );
    my @t = unpack( 'C8', substr( $pkt, 12, 8 ) );
    ok( $t[0] < 100 && $t[1] < 60 && $t[2] < 60 && $t[3] < 24 && $t[5] >= 1 && $t[5] <= 12 && $t[7] == 20,
        'v2_status_packet: bytes 12..19 carry a well-formed UTC time' );
}

# --- get_cloud_token(): every candidate, LITTLE before BIG ---

{
    no warnings qw(once redefine);
    my @asked;
    local *main::https_json = sub {
        my ( undef, $g ) = @_;
        push @asked, $g->{udpid};
        return qq({"code":0,"data":{"tokenlist":[{"udpId":"$g->{udpid}","token":"T$g->{udpid}","key":"K$g->{udpid}"}]}});
    };
    my $c = get_cloud_token(21990232562018);
    is_deeply( [ map { $_->{method} } @$c ], [ 'little', 'big' ], 'get_cloud_token: returns both candidates, little first' );
    is( $c->[0]{token}, lc "T$asked[0]", 'get_cloud_token: each candidate keeps the token of its own udpId' );
}

# --- the whole V3 exchange against a simulated module ---
#
# The module side below is written independently of ac-cloud.pl's own
# helpers (Digest::SHA/Digest::MD5 and openssl directly) and follows the
# protocol: 8370 frames (magic, big-endian size, 0x20, padding<<4|type,
# 2-byte counter), a handshake answered with AES-256-CBC(random) and its
# SHA-256 keyed by the device key, a session key of random XOR key, and
# encrypted frames signed with SHA-256 over header and plaintext.

use Digest::SHA qw(sha256);
use Digest::MD5 qw(md5);
use Socket;
use IPC::Open2;

sub model_openssl {
    my ( $cipher, $decrypt, $key, $data ) = @_;
    my @cmd = ( 'openssl', 'enc', $cipher, '-nopad', '-K', unpack( 'H*', $key ),
        ( $cipher =~ /cbc/ ? ( '-iv', '00' x 16 ) : () ), ( $decrypt ? '-d' : () ) );
    my $pid = open2( my $out, my $in, @cmd );
    binmode $_ for $in, $out;
    print {$in} $data;
    close $in;
    my $r = do { local $/; <$out> };
    waitpid $pid, 0;
    die "openssl failed\n" if $?;
    return $r;
}

my $SIGN_KEY = 'xhdiwjnchekd4d512chdjx5d8e4c394D2D7S';
my $LAN_KEY  = md5($SIGN_KEY);

sub model_frame {
    my ( $type, $count, $data, $tcp_key ) = @_;
    my $padding = 0;
    my $size    = length $data;
    if ($tcp_key) {
        $padding = ( 16 - ( $size + 2 ) % 16 ) % 16;
        $data .= "\xee" x $padding;
        $size += $padding + 32;
    }
    my $hdr  = pack( 'CCnCC', 0x83, 0x70, $size, 0x20, ( $padding << 4 ) | $type );
    my $body = pack( 'n', $count ) . $data;
    return $hdr . $body unless $tcp_key;
    return $hdr . model_openssl( '-aes-256-cbc', 0, $tcp_key, $body ) . sha256( $hdr . $body );
}

sub model_read_frame {
    my ($sock) = @_;
    my $buf = '';
    while ( length($buf) < 8 || length($buf) < unpack( 'n', substr( $buf, 2, 2 ) ) + 8 ) {
        sysread( $sock, my $chunk, 4096 ) or die "client closed\n";
        $buf .= $chunk;
    }
    return $buf;
}

sub model_5a5a {
    my ( $type, $aa ) = @_;
    my $pad = 16 - length($aa) % 16;
    my $enc = model_openssl( '-aes-128-ecb', 0, $LAN_KEY, $aa . chr($pad) x $pad );
    my $pkt = "\x5a\x5a" . $type . pack( 'v', 40 + length($enc) + 16 ) . "\x00" x 34 . $enc;
    return $pkt . md5( $pkt . $SIGN_KEY );
}

my $REPLY_AA = pack( 'H*', 'aa23ac00000000000203c00044667f7f00000000004fff080007000000000000000086e1' );

# Serves one connection; reports what it saw through $report.
sub model_module {
    my ( $sock, $device_key, $accepted_token, $report ) = @_;
    my $hs = model_read_frame($sock);
    my $token = substr( $hs, 8 );
    if ( $token ne $accepted_token ) {
        syswrite $sock, model_frame( 1, 0, 'ERROR' );
        print {$report} "rejected\n";
        return;
    }
    my $random = pack( 'C*', map { int rand 256 } 1 .. 32 );
    syswrite $sock, model_frame( 1, 0, model_openssl( '-aes-256-cbc', 0, $device_key, $random ) . sha256($random) );
    my $tcp_key = $random ^ $device_key;

    my $req = model_read_frame($sock);
    my ( $size, $b5 ) = ( unpack( 'n', substr( $req, 2, 2 ) ), ord substr( $req, 5, 1 ) );
    my $plain = model_openssl( '-aes-256-cbc', 1, $tcp_key, substr( $req, 6, $size + 2 - 32 ) );
    my $signed = sha256( substr( $req, 0, 6 ) . $plain ) eq substr( $req, -32 ) ? 1 : 0;
    my $pkt = substr( $plain, 2, length($plain) - 2 - ( $b5 >> 4 ) );
    my $md5_ok = md5( substr( $pkt, 0, -16 ) . $SIGN_KEY ) eq substr( $pkt, -16 ) ? 1 : 0;
    my $aa = model_openssl( '-aes-128-ecb', 1, $LAN_KEY, substr( $pkt, 40, -16 ) );
    $aa = substr( $aa, 0, -ord substr( $aa, -1 ) );
    printf {$report} "accepted counter=%d signed=%d md5=%d id=%s query=%s\n",
      unpack( 'n', $plain ), $signed, $md5_ok, unpack( 'Q<', substr( $pkt, 20, 8 ) ), unpack( 'H*', $aa );

    syswrite $sock, model_frame( 6, 1, model_5a5a( "\x01\x10", "\xaa" x 8 ), $tcp_key );
    syswrite $sock, model_frame( 3, 2, model_5a5a( "\x01\x11", $REPLY_AA ), $tcp_key );
}

SKIP: {
    skip 'openssl not available', 7 unless grep { -x "$_/openssl" } split /:/, $ENV{PATH};

    my $device_key = pack( 'C*', map { int rand 256 } 1 .. 32 );
    my $good       = pack( 'C*', map { int rand 256 } 1 .. 64 );
    my $bad        = pack( 'C*', map { int rand 256 } 1 .. 64 );
    my @candidates = (
        { method => 'little', token => unpack( 'H*', $bad ),  key => unpack( 'H*', $device_key ) },
        { method => 'big',    token => unpack( 'H*', $good ), key => unpack( 'H*', $device_key ) },
    );

    pipe( my $report_r, my $report_w ) or die $!;
    my @kids;
    my $connect = sub {
        socketpair( my $ours, my $theirs, AF_UNIX, SOCK_STREAM, PF_UNSPEC ) or die $!;
        my $pid = fork // die $!;
        if ( !$pid ) {
            close $ours;
            close $report_r;
            $report_w->autoflush(1);
            model_module( $theirs, $device_key, $good, $report_w );
            exit 0;
        }
        push @kids, $pid;
        close $theirs;
        return bless $ours, 'IO::Socket';
    };

    my $frame = eval { v3_get_status( \@candidates, $connect, 21990232562018 ) };
    is( $@, '', 'v3_get_status: completes against the simulated module' );
    close $report_w;
    waitpid $_, 0 for @kids;
    my @seen = <$report_r>;

    is( scalar @kids, 2, 'v3_get_status: opens a fresh connection for the second candidate' );
    is( $seen[0], "rejected\n", 'v3_get_status: the first (wrong) token is rejected by the module' );
    like( $seen[1], qr/^accepted counter=0 signed=1 md5=1 id=21990232562018 query=aa20ac/,
        'v3_get_status: the query arrives signed, with counter 0, a valid 5A5A checksum and the appliance id' );
    is( unpack( 'H*', $frame // '' ), unpack( 'H*', $REPLY_AA ),
        'v3_get_status: skips the heartbeat echo and returns the decrypted reply frame' );

    my $tampered = model_5a5a( "\x01\x11", $REPLY_AA );
    substr( $tampered, 50, 1 ) ^= "\x01";
    ok( !eval { decode_5a5a($tampered); 1 } && $@ =~ /checksum mismatch/,
        'decode_5a5a: rejects a reply whose MD5 trailer does not match' );

    my $only_bad = eval { v3_get_status( [ $candidates[0] ], $connect, 1 ); 1 };
    like( $@, qr/handshake ERROR/, 'v3_get_status: reports the rejection when no candidate is accepted' );
    waitpid $_, 0 for @kids;
}

done_testing;
