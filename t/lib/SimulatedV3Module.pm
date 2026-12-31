package SimulatedV3Module;

# The module side of a LAN V3 session, for tests. Written independently
# of the scripts under test: Digest::SHA, Digest::MD5 and openssl
# directly. It follows the protocol: 8370 frames (magic, big-endian
# size, 0x20, padding << 4 | type, 2-byte counter), a handshake answered
# with AES-256-CBC(random 32 bytes) and their SHA-256 under the device
# key, a session key of random XOR device key, encrypted frames signed
# with SHA-256 over header and plaintext, and 5A5A packets inside them.

use strict;
use warnings;

use Digest::SHA qw(sha256);
use Digest::MD5 qw(md5);
use IPC::Open2;
use Socket;
use IO::Socket;

use Exporter 'import';
our @EXPORT_OK = qw(have_openssl serve_pair model_5a5a);

my $SIGN_KEY = 'xhdiwjnchekd4d512chdjx5d8e4c394D2D7S';
my $LAN_KEY  = md5($SIGN_KEY);

sub have_openssl { return grep { -x "$_/openssl" } split /:/, $ENV{PATH} }

sub _openssl {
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

sub _frame {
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
    return $hdr . _openssl( '-aes-256-cbc', 0, $tcp_key, $body ) . sha256( $hdr . $body );
}

sub _read_frame {
    my ($sock) = @_;
    my $buf = '';
    while ( length($buf) < 8 || length($buf) < unpack( 'n', substr( $buf, 2, 2 ) ) + 8 ) {
        sysread( $sock, my $chunk, 4096 ) or return undef;
        $buf .= $chunk;
    }
    return $buf;
}

# A 5A5A packet of the given type (bytes 2..3) carrying an AA frame.
sub model_5a5a {
    my ( $type, $aa ) = @_;
    my $pad = 16 - length($aa) % 16;
    my $enc = _openssl( '-aes-128-ecb', 0, $LAN_KEY, $aa . chr($pad) x $pad );
    my $pkt = "\x5a\x5a" . $type . pack( 'v', 40 + length($enc) + 16 ) . "\x00" x 34 . $enc;
    return $pkt . md5( $pkt . $SIGN_KEY );
}

# Serves one connection on $sock. %opt: key, token (binary), reply (sub
# taking the AA query, returning the AA reply), push_after (send an
# unsolicited status frame after each reply), close_after (requests per
# connection), corrupt_md5 (spoil the 5A5A checksum of replies), silent
# (never answer the handshake) and v2 (answer it with a 5A5A packet, as a
# module without V3 would answer anything). One line per event goes to $opt{report}.
sub serve {
    my ( $sock, %opt ) = @_;
    my $report = $opt{report};
    my $hs = _read_frame($sock) // return;
    if ( $opt{silent} ) {
        1 while sysread( $sock, my $ignored, 4096 );
        return;
    }
    if ( $opt{v2} ) {
        syswrite $sock, model_5a5a( "\x01\x11", "\xaa" x 30 );
        return;
    }
    if ( substr( $hs, 8 ) ne $opt{token} ) {
        syswrite $sock, _frame( 1, 0, 'ERROR' );
        print {$report} "rejected\n";
        return;
    }
    my $random = pack( 'C*', map { int rand 256 } 1 .. 32 );
    syswrite $sock, _frame( 1, 0, _openssl( '-aes-256-cbc', 0, $opt{key}, $random ) . sha256($random) );
    my $tcp_key = $random ^ $opt{key};
    print {$report} "authenticated\n";

    my $served = 0;
    my $count  = 0;
    while ( my $req = _read_frame($sock) ) {
        my ( $size, $b5 ) = ( unpack( 'n', substr( $req, 2, 2 ) ), ord substr( $req, 5, 1 ) );
        my $plain  = _openssl( '-aes-256-cbc', 1, $tcp_key, substr( $req, 6, $size + 2 - 32 ) );
        my $signed = sha256( substr( $req, 0, 6 ) . $plain ) eq substr( $req, -32 ) ? 1 : 0;
        my $pkt    = substr( $plain, 2, length($plain) - 2 - ( $b5 >> 4 ) );
        my $md5_ok = md5( substr( $pkt, 0, -16 ) . $SIGN_KEY ) eq substr( $pkt, -16 ) ? 1 : 0;
        my $aa     = _openssl( '-aes-128-ecb', 1, $LAN_KEY, substr( $pkt, 40, -16 ) );
        $aa = substr( $aa, 0, -ord substr( $aa, -1 ) );
        printf {$report} "request counter=%d signed=%d md5=%d id=%s year=%d query=%s\n",
          unpack( 'n', $plain ), $signed, $md5_ok, unpack( 'Q<', substr( $pkt, 20, 8 ) ),
          ord( substr( $pkt, 19, 1 ) ) * 100 + ord( substr( $pkt, 18, 1 ) ), unpack( 'H*', $aa );

        syswrite $sock, _frame( 6, $count++, model_5a5a( "\x01\x10", "\xaa" x 8 ), $tcp_key );
        my $answer = model_5a5a( "\x01\x11", $opt{reply}->($aa) );
        substr( $answer, -1, 1 ) ^= "\x01" if $opt{corrupt_md5};
        syswrite $sock, _frame( 3, $count++, $answer, $tcp_key );
        syswrite $sock, _frame( 3, $count++, model_5a5a( "\x01\x11", $opt{reply}->($aa) ), $tcp_key )
          if $opt{push_after};
        last if $opt{close_after} && ++$served >= $opt{close_after};
    }
}

# Returns a connected socket whose other end is served by serve() in a
# child process; the child's pid is pushed onto $opt{kids}.
sub serve_pair {
    my (%opt) = @_;
    socketpair( my $ours, my $theirs, AF_UNIX, SOCK_STREAM, PF_UNSPEC ) or die $!;
    my $pid = fork // die $!;
    if ( !$pid ) {
        close $ours;
        $opt{report}->autoflush(1);
        serve( $theirs, %opt );
        exit 0;
    }
    push @{ $opt{kids} }, $pid;
    close $theirs;
    return bless $ours, 'IO::Socket';
}

1;
