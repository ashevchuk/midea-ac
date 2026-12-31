#!/usr/bin/env perl
use strict;
use warnings;

use Test::More;
use FindBin qw($Bin);
use lib "$Bin/../lua";

require "$Bin/../ac-ng.pl";

my $device_script = "$Bin/../lua/T_0000_AC_00000Q1B_2024013001.lua";
plan skip_all => "device script not present: $device_script" unless -f $device_script;
my $device_src = do { open my $fh, '<', $device_script or die $!; local $/; <$fh> };

sub bytes_of { [ unpack 'C*', pack 'H*', $_[0] ] }

# --- b1_entries: entries split by their own length field ---

# A Q1B unit's live answer to self_clean (0x0039), wind_avoid (0x0033) and
# a tag that cannot exist (0x7777): only self_clean carries a value.
my $entries = b1_entries( bytes_of('b1033900000100330000007700000000') );
is_deeply(
    $entries,
    [ [ 0x39, 0, 0, 1, 0 ], [ 0x33, 0, 0, 0 ], [ 0x77, 0, 0, 0 ] ],
    'b1_entries: a zero-length entry is four bytes and does not shift the next one'
);
is_deeply( b1_entries( bytes_of('b100') ), [], 'b1_entries: a reply with no entries' );
ok( !eval { b1_entries( bytes_of('b10239000001') ); 1 }, 'b1_entries: an entry cut off mid-value is an error' );
like( $@, qr/entry 1 of 2 is cut off/, 'b1_entries: the error says which entry' );
ok( !eval { b1_entries( bytes_of('b102390000010042') ); 1 }, 'b1_entries: a missing entry is an error, not an empty result' );

# --- decode_b1_entries: the script decodes only entries with a value ---

is_deeply(
    decode_b1_entries( $device_src, [ [ 0x39, 0, 0, 1, 0 ], [ 0x42, 0, 0, 1, 1 ] ] ),
    { self_clean => 0, prevent_straight_wind => 1 },
    'decode_b1_entries: each entry decoded by the script on its own'
);
is_deeply( decode_b1_entries( $device_src, [] ), {}, 'decode_b1_entries: nothing to decode' );

# Some scripts give extended fields a default at load time, e.g.
# T_0000_AC_22396339's top-level keyP["cool_hot_sense"] = 0. That default
# is not a value the module reported.
is_deeply(
    decode_b1_entries( "$device_src\nkeyP[\"cool_hot_sense\"] = 0\n", [ [ 0x39, 0, 0, 1, 0 ] ] ),
    { self_clean => 0 },
    'decode_b1_entries: a load-time default in the script is not reported as a value'
);

# --- get_extended_status against the replies a Q1B unit gave ---

# Recorded from a unit that answers at most 10 properties per query and
# has a value only for self_clean and prevent_straight_wind.
my @recorded_replies = qw(
  aa37ac00000000000203b10a490000002600000039000001003200000033000000320000003400000018000000430000003a000000003e16
  aa36ac00000000000203b10a21000000290000004e0000004f0000004c0000002000000001000000500000003100000030000000000950
  aa13ac00000000000203b10142000001010064e2
);

my ( @asked_per_query, $status );
{
    no warnings 'redefine';
    my @replies = @recorded_replies;
    local *main::request_with_retry = sub {
        my ( undef, $packet, $validate ) = @_;
        my @encrypted = @{$packet}[ scalar( @{ PACKET() } ) .. $#$packet - 16 ];
        my $frame = decrypt( \@encrypted );
        push @asked_per_query, $frame->[0x0b];
        my $reply = bytes_of( shift @replies // die "more queries than recorded replies\n" );
        die "recorded reply rejected\n" unless $validate->($reply);
        return $reply;
    };
    $status = get_extended_status( '0.0.0.0', $device_src );
}

is_deeply( \@asked_per_query, [ 10, 10, 1 ], 'get_extended_status: 21 properties asked in queries of at most 10' );
is_deeply(
    $status,
    { self_clean => 0, prevent_straight_wind => 1 },
    'get_extended_status: only the properties the module has a value for, none made up from zero-length entries'
);

done_testing;
