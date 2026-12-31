#!/usr/bin/env perl
use strict;
use warnings;

use Test::More;
use FindBin qw($Bin);
use lib "$Bin/../lua";

require "$Bin/../ac-ng.pl";

sub summary {
    my ($props) = @_;
    return {
        map {
            my $p = $props->{$_};
            $_ => join( ' ', ( sort keys %{ $p->{values} } ), map { "[$_]" } sort keys %{ $p->{ranges} // {} } )
        } keys %$props
    };
}

# --- every way a device script spells a control field and its values ---

my $synthetic = <<'LUA';
local keyT = {}
local keyV = {}
keyT["KEY_POWER"] = "power"
keyV["VALUE_ON"] = "on"
local KEY_FAN = "wind_speed"
local function jsonToModel(jsonCmd)
    local streams = jsonCmd
    if (streams[keyT["KEY_POWER"]] == keyV["VALUE_ON"]) then x = 1
    elseif streams[keyT["KEY_POWER"]] == "off" then x = 0 end
    if streams[KEY_FAN] ~= nil then y = checkBoundary(streams[KEY_FAN], 1, 102) end
    if "heat" == streams["mode"] then z = 1 end
    if streams["pmv"] ~= nil then w = checkBoundary(streams["pmv"], -3.5, 3) end
    if streams["sleep"] ~= nil then v = streams["sleep"] end
end
function jsonToData(jsonCmd)
    local control = decode(jsonCmd)["control"]
    if control["ptc"] == 1 then end
    jsonToModel(control)
end
local function decodeOnly(streams)
    if streams["status_only"] == "x" then end
end
LUA

is_deeply(
    summary( control_properties($synthetic) ),
    {
        power      => 'off on',
        wind_speed => '[1..102]',
        mode       => 'heat',
        pmv        => '[-3.5..3]',
        sleep      => '',
        ptc        => '1',
    },
    'control_properties: keyT/keyV, KEY_* locals and literal keys, reversed comparisons, checkBoundary bounds, only code reachable from jsonToData'
);

# --- the real Q1B script, against lines checked by hand in its source ---

my $device_script = "$Bin/../lua/T_0000_AC_00000Q1B_2024013001.lua";
SKIP: {
    skip "device script not present: $device_script", 9 unless -f $device_script;
    my $src   = do { open my $fh, '<', $device_script or die $!; local $/; <$fh> };
    my $props = control_properties($src);
    my $s     = summary($props);

    is( $s->{temperature},    '[10..30] [50..86]', 'Q1B: temperature bounds for Celsius and Fahrenheit (lines 1101, 1103)' );
    is( $s->{wind_speed},     '[1..102]',          'Q1B: wind_speed bounds (line 988)' );
    is( $s->{volume_control}, '[0..100]',          'Q1B: volume_control bounds (line 1435)' );
    is( $s->{mode}, 'auto cool dry fan heat heat_elecheat single_elecheat smart_dry', 'Q1B: every mode jsonToModel compares against' );
    is( $s->{power},  'off on',                'Q1B: power on/off' );
    is( $s->{buzzer}, 'VALUE_FUNCTION_ON off', 'Q1B: buzzer as the script compares it, vendor typo included' );

    my $help = set_flags_help($props);
    like( $help, qr/^  --temperature\s+10\.\.30 or 50\.\.86, step 0\.5$/m, 'help: temperature line carries the cmd_set step note' );
    like( $help, qr/^  --wind_speed\s+1\.\.102, or auto\|high\|low\|medium\|silent$/m, 'help: wind_speed line lists the names cmd_set maps' );
    like( $help, qr/^  on\|off:\n(?:    .*\n)*    .*\bpower\b/m, 'help: on/off fields are grouped' );
}

# --- the command line ---

SKIP: {
    skip "device script not present: $device_script", 4 unless -f $device_script;
    my $help = `$^X "$Bin/../ac-ng.pl" --lua "$device_script" --help 2>&1`;
    is( $? >> 8, 0, 'CLI: --help with --lua exits 0' );
    like( $help, qr/^  --volume_control\s+0\.\.100$/m, 'CLI: --help lists the fields read from the script' );

    my $err = `$^X "$Bin/../ac-ng.pl" --ip 127.0.0.1 --lua "$device_script" --set --no_such_field on 2>&1`;
    like( $err, qr/unknown --set flag for this model/, 'CLI: --set refuses a field the script does not read' );

    like( `$^X "$Bin/../ac-ng.pl" --help 2>&1`, qr/Add --lua <model\.lua> to list the --set flags/,
        'CLI: --help without --lua says how to see the --set flags' );
}

# --- every AC script of the protocol-script corpus, if it is checked out ---

my $corpus = $ENV{MIDEA_LUA_CORPUS} // "$Bin/../corpus/midea-lua-lib";
SKIP: {
    my @scripts = glob "$corpus/ac/*.lua";
    skip "no corpus at $corpus", 1 unless @scripts;
    my @missing;
    for my $f (@scripts) {
        my $src = do { open my $fh, '<', $f or die $!; local $/; <$fh> };
        my $s   = summary( control_properties($src) );
        push @missing, $f unless ( $s->{power} // '' ) =~ /\bon\b/ && ( $s->{mode} // '' ) =~ /\bcool\b/ && ( $s->{temperature} // '' ) =~ /\[/;
    }
    is_deeply( \@missing, [], 'corpus: power, mode and temperature bounds are found in every AC script (' . scalar(@scripts) . ')' );
}

done_testing;
