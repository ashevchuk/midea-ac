#!/usr/bin/env perl
use strict;
use warnings;

use Test::More;
use FindBin qw($Bin);
use lib "$Bin/lib";

use SimulatedV3Module qw(have_openssl serve_pair model_5a5a);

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

SKIP: {
    skip 'openssl not available', 9 unless have_openssl();

    my $REPLY_AA = pack( 'H*', 'aa23ac00000000000203c00044667f7f00000000004fff080007000000000000000086e1' );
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
        serve_pair( key => $device_key, token => $good, reply => sub { $REPLY_AA },
            report => $report_w, kids => \@kids );
    };

    my ( $frame, $accepted ) = eval { v3_get_status( \@candidates, $connect, 21990232562018 ) };
    is( $@, '', 'v3_get_status: completes against the simulated module' );
    is( $accepted && $accepted->{method}, 'big', 'v3_get_status: names the candidate the module accepted' );
    my $only_bad = eval { v3_get_status( [ $candidates[0] ], $connect, 1 ); 1 };
    my $bad_err  = $@;
    close $report_w;
    waitpid $_, 0 for @kids;
    my @seen = <$report_r>;

    is( scalar @kids, 3, 'v3_get_status: opens a fresh connection for the second candidate' );
    is( $seen[0], "rejected\n", 'v3_get_status: the first (wrong) token is rejected by the module' );
    like( $seen[2], qr/^request counter=0 signed=1 md5=1 id=21990232562018 year=20\d\d query=aa20ac/,
        'v3_get_status: the query arrives signed, with counter 0, a valid 5A5A checksum, the appliance id and the time' );
    is( unpack( 'H*', $frame // '' ), unpack( 'H*', $REPLY_AA ),
        'v3_get_status: skips the heartbeat echo and returns the decrypted reply frame' );
    like( $bad_err, qr/handshake ERROR/, 'v3_get_status: reports the rejection when no candidate is accepted' );

    open my $no_report, '>', '/dev/null' or die $!;
    my @v2_kids;
    my $v2_sock = serve_pair( key => $device_key, token => $good, v2 => 1, report => $no_report, kids => \@v2_kids );
    my $v2_ok   = eval { v3_handshake( $v2_sock, unpack( 'H*', $good ), unpack( 'H*', $device_key ) ); 1 };
    my $v2_err  = $@;
    waitpid $_, 0 for @v2_kids;
    like( $v2_ok ? 'handshake succeeded' : $v2_err,
        qr/no V3 handshake answer from the module \(not an 8370 frame\)\. If ac\.pl --get works with this unit, it is a LAN V2 module/,
        'v3_handshake: a module that answers with V2 packets gets a hint instead of a bare error' );

    my $tampered = model_5a5a( "\x01\x11", $REPLY_AA );
    substr( $tampered, 50, 1 ) ^= "\x01";
    ok( !eval { decode_5a5a($tampered); 1 } && $@ =~ /checksum mismatch/,
        'decode_5a5a: rejects a reply whose MD5 trailer does not match' );
}

done_testing;
