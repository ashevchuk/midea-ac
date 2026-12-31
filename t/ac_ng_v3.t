#!/usr/bin/env perl
use strict;
use warnings;

use Test::More;
use FindBin qw($Bin);
use lib "$Bin/../lua", "$Bin/lib";

use SimulatedV3Module qw(have_openssl serve_pair);
use IPC::Open2;

require "$Bin/../ac-ng.pl";

sub openssl_enc {
    my ( $cipher, $key, $data ) = @_;
    my $pid = open2( my $out, my $in, 'openssl', 'enc', $cipher, '-nopad', '-K', unpack( 'H*', $key ), '-iv', '00' x 16 );
    binmode $_ for $in, $out;
    print {$in} $data;
    close $in;
    my $r = do { local $/; <$out> };
    waitpid $pid, 0;
    return $r;
}

# --- PureAES: FIPS-197 appendix C vectors, then CBC against openssl ---

for (
    [ 128, '000102030405060708090a0b0c0d0e0f', '69c4e0d86a7b0430d8cdb78070b4c55a' ],
    [ 256, '000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f', '8ea2b7ca516745bfeafc49904b496089' ],
  )
{
    my ( $bits, $key, $cipher ) = @$_;
    my $plain = pack 'H*', '00112233445566778899aabbccddeeff';
    is( unpack( 'H*', PureAES::encrypt_ecb( $plain, pack 'H*', $key ) ), $cipher, "PureAES: AES-$bits encrypts the FIPS-197 vector" );
    is( PureAES::decrypt_ecb( pack( 'H*', $cipher ), pack 'H*', $key ), $plain, "PureAES: AES-$bits decrypts the FIPS-197 vector" );
}

SKIP: {
    skip 'openssl not available', 2 unless have_openssl();
    my $key  = pack 'C*', map { int rand 256 } 1 .. 32;
    my $data = pack 'C*', map { int rand 256 } 1 .. 80;
    my $enc  = PureAES::encrypt_cbc( $data, $key );
    is( unpack( 'H*', $enc ), unpack( 'H*', openssl_enc( '-aes-256-cbc', $key, $data ) ), 'PureAES: AES-256-CBC matches openssl over five blocks' );
    is( PureAES::decrypt_cbc( $enc, $key ), $data, 'PureAES: AES-256-CBC decrypts what it encrypts' );
}

is( unpack( 'H*', packet_time(1798761599.25) ), '193b3b171f0c1a14',
    'packet_time: 2026-12-31 23:59:59.25 UTC as hundredths, s, min, h, day, month, year%100, year/100' );

# --- 8370 framing round trip and signature check ---

{
    my $session = { count => 5, tcp_key => pack( 'C*', map { int rand 256 } 1 .. 32 ) };
    my $payload = 'x' x 61;
    my $frame   = encode_8370( $payload, &main::V3_ENCRYPTED_REQUEST, $session );
    is( decode_8370( $frame, $session->{tcp_key} ), $payload, 'decode_8370: recovers an encrypted payload (padding stripped)' );
    is( $session->{count}, 6, 'encode_8370: advances the session counter' );
    substr( $frame, 10, 1 ) ^= "\x01";
    ok( !eval { decode_8370( $frame, $session->{tcp_key} ); 1 } && $@ =~ /signature mismatch/,
        'decode_8370: rejects a frame altered in transit' );
}

# --- cmd_set / cmd_get over a simulated V3 module ---

my $device_script = "$Bin/../lua/T_0000_AC_00000Q1B_2024013001.lua";

SKIP: {
    skip 'openssl not available', 15 unless have_openssl();
    skip "device script not present: $device_script", 15 unless -f $device_script;

    my $device_src = do { open my $fh, '<', $device_script or die $!; local $/; <$fh> };

    # A C0 status frame captured from a real unit: power off, cool, 20 C.
    my $status_frame = pack 'H*', 'aa23ac00000000000203c00044667f7f00000000004fff080007000000000000000086e1';

    # The same frame with the power bit set, answering control frames, so
    # a stale copy pushed after a control reply is told apart from the
    # status reply.
    my @on = unpack 'C*', $status_frame;
    $on[11] |= 0x01;
    $on[-2] = crc8( [ @on[ 10 .. $#on - 2 ] ] );
    $on[-1] = ( ~List::Util::sum0( @on[ 1 .. $#on - 1 ] ) + 1 ) & 0xff;
    my $control_reply = pack 'C*', @on;
    my $reply = sub { substr( $_[0], 10, 1 ) eq "\x40" ? $control_reply : $status_frame };

    my $key   = pack 'C*', map { int rand 256 } 1 .. 32;
    my $token = pack 'C*', map { int rand 256 } 1 .. 64;

    my $run = sub {
        my ( $module, $body ) = @_;
        pipe( my $report_r, my $report_w ) or die $!;
        my @kids;
        no warnings 'redefine';
        local *main::v3_connect = sub {
            serve_pair( key => $key, token => $token, reply => $reply,
                report => $report_w, kids => \@kids, %$module );
        };
        local $main::V3 = { token => $token, key => $key, appliance_id => 21990232562018 };
        my $result = eval { $body->() };
        my $err = $@;
        v3_drop_session();
        close $report_w;
        waitpid $_, 0 for @kids;
        my @report = <$report_r>;
        return ( $result, $err, \@report );
    };

    my ( $out, $err, $report ) = $run->(
        { push_after => 1 },
        sub {
            cmd_set( '127.0.0.1', $device_src, power => 'on', mode => 'cool', temperature => 24 );
            no warnings 'redefine';
            local *main::get_extended_status = sub { {} };
            open my $capture, '>', \my $printed or die $!;
            my $stdout = select $capture;
            cmd_get( '127.0.0.1', $device_src );
            select $stdout;
            $printed;
        }
    );
    is( $err, '', 'V3: cmd_set then cmd_get complete against the simulated module' );
    is( scalar( grep { /^authenticated/ } @$report ), 1, 'V3: both commands share one authenticated session' );
    my @requests = grep { /^request/ } @$report;
    is( scalar @requests, 2, 'V3: the module received two requests' );
    like( $requests[0] // '', qr/^request counter=0 signed=1 md5=1 id=21990232562018 year=20\d\d query=aa..ac.{12}0240/,
        'V3: the control frame arrives signed, counter 0, valid 5A5A checksum, appliance id and time in the header' );
    like( $requests[1] // '', qr/^request counter=1 signed=1 md5=1 .* query=aa..ac.{12}0341/,
        'V3: the status query follows on counter 1' );
    like( $out // '', qr/^power:off$/m,       'V3: cmd_get decodes power through the device script' );
    like( $out // '', qr/^mode:cool$/m,       'V3: cmd_get decodes mode through the device script' );
    like( $out // '', qr/^temperature:20$/m,  'V3: cmd_get decodes temperature through the device script' );

    ( undef, $err, $report ) = $run->(
        { close_after => 1 },
        sub { get_status('127.0.0.1'); get_status('127.0.0.1') }
    );
    is( $err, '', 'V3: a request after the module closed the session succeeds' );
    is( scalar( grep { /^authenticated/ } @$report ), 2, 'V3: the closed session is re-established with a new handshake' );

    ( undef, $err, $report ) = $run->(
        { token => 'x' x 64 },
        sub { get_status('127.0.0.1') }
    );
    like( $err, qr/rejected by the device/, 'V3: a rejected token is reported as such' );
    ok( !grep( { /^request/ } @$report ), 'V3: nothing is sent after a rejected handshake' );

    ( undef, $err ) = $run->( { corrupt_md5 => 1 }, sub { get_status('127.0.0.1') } );
    like( $err, qr/checksum mismatch/, 'V3: a reply with a bad 5A5A checksum is refused' );

    for my $case ( [ silent => 'timeout' ], [ v2 => 'not an 8370 frame' ] ) {
        my ( $mode, $why ) = @$case;
        ( undef, $err ) = $run->( { $mode => 1 }, sub { v3_authenticate( main::v3_connect('127.0.0.1') ) } );
        like( $err, qr/no V3 handshake answer from the module \($why\)\. If ac\.pl --get works with this unit, it is a LAN V2 module/,
            "V3: a module that does not speak V3 ($mode) gets a hint instead of a bare error" );
    }
}

done_testing;
