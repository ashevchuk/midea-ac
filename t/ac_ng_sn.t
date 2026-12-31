#!/usr/bin/env perl
use strict;
use warnings;

use Test::More;
use FindBin qw($Bin);
use File::Temp qw(tempdir);
use lib "$Bin/../lua";

require "$Bin/../ac-ng.pl";

my $device_script = "$Bin/../lua/T_0000_AC_00000Q1B_2024013001.lua";
plan skip_all => "device script not present: $device_script" unless -f $device_script;
my $device_src = do { open my $fh, '<', $device_script or die $!; local $/; <$fh> };

# Characters 13-17 of the serial are the model code the script reads.
my $SN_MODEL_50939 = '000000000000' . '50939' . '0000000000';

sub intelligent_wind_query {
    my $info = DEVICE_INFO_LUA();
    return lua_run( $device_src,
        qq{local JSON = require "cjson"\nlocal env = { deviceinfo = $info, query = { query_type = "intelligent_wind" } }\nreturn jsonToData(JSON.encode(env))} );
}

{
    no warnings 'once';
    is( $main::DEVICE_SN, PLACEHOLDER_SN(), 'the placeholder serial is the default' );

    my $placeholder_frame = intelligent_wind_query();
    my $model_frame = do { local $main::DEVICE_SN = $SN_MODEL_50939; intelligent_wind_query() };

    # Q1B line 2988: model 50939 asks for property 0x33 instead of 0x34.
    like( $placeholder_frame, qr/^aa.{18}b1013400/i, 'placeholder serial: intelligent_wind is queried as property 0x34' );
    like( $model_frame,       qr/^aa.{18}b1013300/i, 'model-code serial: the script takes its 50939 branch, property 0x33' );
}

my $ac_ng = "$Bin/../ac-ng.pl";
like( `$^X "$ac_ng" --ip 127.0.0.1 --lua "$device_script" --sn 12345 --get 2>&1`,
    qr/--sn must be the appliance serial/, 'CLI: a serial too short to hold a model code is refused' );
like( `$^X "$ac_ng" --lua "$device_script" --help 2>&1`, qr/^--sn <serial>/m, 'CLI: --help explains --sn' );

# --sn on the command line reaches the script: a fake module on port 6444
# captures the control frame of `--set --wind_avoid on`. Q1B line 3512
# writes wind_avoid as property 0x32 for model 50939 and 0x33 otherwise.
sub captured_set_frame {
    my (@sn_args) = @_;
    my $server = IO::Socket::INET->new( LocalAddr => '127.0.0.2', LocalPort => 6444, Listen => 1, ReuseAddr => 1 )
      or return undef;
    my $pid = fork() // die "fork: $!";
    if ( !$pid ) {
        close $server;
        exec $^X, $ac_ng, '--ip', '127.0.0.2', '--lua', $device_script, @sn_args, '--set', '--wind_avoid', 'on';
        die "exec: $!";
    }
    my $packet = '';
    local $SIG{ALRM} = sub { die "no control frame within 60 s\n" };
    alarm 60;
    if ( my $conn = $server->accept ) {
        my $want = scalar( @{ PACKET() } );
        while ( length($packet) < $want ) {
            my $n = sysread( $conn, my $buf, 4096 ) or last;
            $packet .= $buf;
            $want = unpack( 'v', substr( $packet, 4, 2 ) ) if length($packet) >= 6;
        }
        close $conn;
    }
    alarm 0;
    close $server;
    waitpid $pid, 0;
    my $body = substr( $packet, scalar( @{ PACKET() } ), length($packet) - scalar( @{ PACKET() } ) - 16 );
    return unpack( 'H*', pack( 'C*', @{ decrypt( [ unpack 'C*', $body ] ) } ) );
}

SKIP: {
    require IO::Socket::INET;
    my $placeholder_frame = captured_set_frame();
    skip 'cannot listen on 127.0.0.2:6444', 2 unless defined $placeholder_frame;
    my $model_frame = captured_set_frame( '--sn', $SN_MODEL_50939 );
    like( $placeholder_frame, qr/33000101/, 'CLI without --sn: wind_avoid sent as property 0x33' );
    like( $model_frame,       qr/32000102/, 'CLI with --sn: the script takes its 50939 branch, property 0x32' );
}

my $bundler  = "$Bin/../lua/bundle.pl";
my $work_dir = tempdir( CLEANUP => 1 );

my $out = `$^X "$bundler" "$device_script" "$work_dir/with-sn.pl" $SN_MODEL_50939 2>&1`;
is( $?, 0, 'bundle.pl accepts an appliance serial' ) or diag $out;
my $bundled = do { open my $fh, '<', "$work_dir/with-sn.pl" or die $!; local $/; <$fh> };
like( $bundled, qr/^our \$DEVICE_SN = '\Q$SN_MODEL_50939\E';$/m, 'the serial is embedded in the bundle' );
like( `$^X "$work_dir/with-sn.pl" --help 2>&1`, qr/^--sn <serial>/m, 'the bundle still takes --sn to override it' );

$out = `$^X "$bundler" "$device_script" "$work_dir/no-sn.pl" 2>&1`;
is( $?, 0, 'bundle.pl without a serial still works' ) or diag $out;
$bundled = do { open my $fh, '<', "$work_dir/no-sn.pl" or die $!; local $/; <$fh> };
like( $bundled, qr/^our \$DEVICE_SN = PLACEHOLDER_SN;$/m, 'without a serial the bundle keeps the placeholder' );

$out = `$^X "$bundler" "$device_script" "$work_dir/bad.pl" "x'y" 2>&1`;
isnt( $?, 0, 'bundle.pl refuses a serial that is not letters and digits' );
ok( !-e "$work_dir/bad.pl", 'and writes no bundle for it' );

done_testing;
