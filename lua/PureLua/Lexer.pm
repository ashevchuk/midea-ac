package PureLua::Lexer;

use strict;
use warnings;

use PureLua::Number;

# Lua 5.1 lexer with LuaJIT 2.1's lexical extensions: hex float literals
# and the \xXX, \z and \u{XXX} escapes. Not supported: goto labels and
# FFI number suffixes (5LL, 1i), which fail as syntax errors.

my %KEYWORDS = map { $_ => 1 } qw(
    and break do else elseif end false for function if in
    local nil not or repeat return then true until while
);

# Longest-match-first; required for '...' vs '..' vs '.', etc.
my @SYMBOLS = (
    '...', '..', '==', '~=', '<=', '>=',
    '+', '-', '*', '/', '%', '^', '#', '<', '>', '=',
    '(', ')', '{', '}', '[', ']', ';', ':', ',', '.',
);

sub new {
    my ($class, $src) = @_;
    return bless { src => $src, pos => 0, line => 1 }, $class;
}

sub tokenize {
    my ($class, $src) = @_;
    my $self = $class->new($src);
    my @tokens;
    while (1) {
        my $tok = $self->_next_token;
        push @tokens, $tok;
        last if $tok->{type} eq 'eof';
    }
    return \@tokens;
}

sub _error {
    my ($self, $msg) = @_;
    die "PureLua::Lexer: $msg at line $self->{line}\n";
}

sub _peek_char {
    my ($self, $offset) = @_;
    $offset ||= 0;
    return substr($self->{src}, $self->{pos} + $offset, 1);
}

sub _next_token {
    my ($self) = @_;
    my $src = $self->{src};

    # A '#!' shebang line is only special at the very start of the file.
    if ($self->{pos} == 0 && substr($src, 0, 1) eq '#') {
        $self->_skip_line_comment;
    }

    $self->_skip_whitespace_and_comments;

    if ($self->{pos} >= length($src)) {
        return { type => 'eof', value => undef, line => $self->{line} };
    }

    my $line = $self->{line};
    my $c    = $self->_peek_char;

    if ($c eq '[') {
        my $level = $self->_try_long_bracket_open;
        if (defined $level) {
            my $str = $self->_read_long_bracket_body($level, $line);
            return { type => 'string', value => $str, line => $line };
        }
    }

    if ($c eq '"' || $c eq "'") {
        $self->{pos}++;
        my $str = $self->_read_short_string($c, $line);
        return { type => 'string', value => $str, line => $line };
    }

    if ($c =~ /[0-9]/ || ($c eq '.' && $self->_peek_char(1) =~ /[0-9]/)) {
        return { type => 'number', value => $self->_read_number, line => $line };
    }

    if ($c =~ /[A-Za-z_]/) {
        pos($src) = $self->{pos};
        $src =~ /\G([A-Za-z_][A-Za-z0-9_]*)/g or die; # cannot fail, $c already matched
        my $name = $1;
        $self->{pos} = pos($src);
        if ($KEYWORDS{$name}) {
            return { type => 'keyword', value => $name, line => $line };
        }
        return { type => 'name', value => $name, line => $line };
    }

    for my $sym (@SYMBOLS) {
        my $len = length $sym;
        if (substr($src, $self->{pos}, $len) eq $sym) {
            $self->{pos} += $len;
            return { type => $sym, value => $sym, line => $line };
        }
    }

    $self->_error("unexpected character '$c'");
}

sub _skip_whitespace_and_comments {
    my ($self) = @_;
    my $src = $self->{src};
    while ($self->{pos} < length($src)) {
        my $c = substr($src, $self->{pos}, 1);
        if ($c eq ' ' || $c eq "\t" || $c eq "\f" || $c eq "\x0b") {
            $self->{pos}++;
        }
        elsif ($c eq "\n" || $c eq "\r") {
            $self->_skip_newline;
        }
        elsif ($c eq '-' && substr($src, $self->{pos} + 1, 1) eq '-') {
            $self->{pos} += 2;
            my $level = $self->_try_long_bracket_open;
            if (defined $level) {
                $self->_read_long_bracket_body($level, $self->{line});
            }
            else {
                $self->_skip_line_comment;
            }
        }
        else {
            last;
        }
    }
}

# Treats \r\n and \n\r as a single newline, like real Lua.
sub _skip_newline {
    my ($self) = @_;
    my $src = $self->{src};
    my $first = substr($src, $self->{pos}, 1);
    $self->{pos}++;
    my $second = substr($src, $self->{pos}, 1);
    if (($second eq "\n" || $second eq "\r") && $second ne $first) {
        $self->{pos}++;
    }
    $self->{line}++;
}

sub _skip_line_comment {
    my ($self) = @_;
    my $src = $self->{src};
    while ($self->{pos} < length($src)) {
        my $c = substr($src, $self->{pos}, 1);
        last if $c eq "\n" || $c eq "\r";
        $self->{pos}++;
    }
}

# At a '[', tries to match a long-bracket opener '[' '='* '['. On success
# consumes it and returns the '=' count; on failure consumes nothing.
sub _try_long_bracket_open {
    my ($self) = @_;
    my $src = $self->{src};
    pos($src) = $self->{pos};
    if ($src =~ /\G\[(=*)\[/g) {
        $self->{pos} = pos($src);
        return length($1);
    }
    return undef;
}

sub _read_long_bracket_body {
    my ($self, $level, $open_line) = @_;
    my $src   = $self->{src};
    my $start = $self->{pos};
    my $close = ']' . ('=' x $level) . ']';
    my $idx   = index($src, $close, $start);
    $self->_error("unterminated long bracket opened at line $open_line") if $idx < 0;

    my $content = substr($src, $start, $idx - $start);
    $self->{pos} = $idx + length($close);

    # Every newline sequence reads as "\n", as in real Lua.
    $content =~ s/\r\n|\n\r|\r/\n/g;
    my $nl_count = () = $content =~ /\n/g;
    $self->{line} += $nl_count;

    # A newline right after the opening bracket is dropped.
    $content =~ s/\A\n//;
    return $content;
}

sub _read_short_string {
    my ($self, $quote, $start_line) = @_;
    my $src = $self->{src};
    my @chars;
    while (1) {
        $self->_error("unterminated string opened at line $start_line")
            if $self->{pos} >= length($src);
        my $c = substr($src, $self->{pos}, 1);

        if ($c eq $quote) {
            $self->{pos}++;
            last;
        }
        if ($c eq "\n" || $c eq "\r") {
            $self->_error("unterminated string opened at line $start_line (newline in short string)");
        }
        if ($c eq "\\") {
            $self->{pos}++;
            push @chars, $self->_read_escape($start_line);
            next;
        }
        push @chars, $c;
        $self->{pos}++;
    }
    return join('', @chars);
}

my %SIMPLE_ESCAPES = (
    a => "\a", b => "\b", f => "\f", n => "\n",
    r => "\r", t => "\t", v => "\x0b",
    '\\' => "\\", '"' => '"', "'" => "'",
);

sub _read_escape {
    my ($self, $start_line) = @_;
    my $src = $self->{src};
    my $e   = substr($src, $self->{pos}, 1);

    if (exists $SIMPLE_ESCAPES{$e}) {
        $self->{pos}++;
        return $SIMPLE_ESCAPES{$e};
    }
    if ($e eq "\n" || $e eq "\r") {
        $self->_skip_newline;
        return "\n";
    }
    if ($e eq 'x') {
        my $hex = substr($src, $self->{pos} + 1, 2);
        $self->_error("invalid escape sequence '\\x$hex'") unless $hex =~ /\A[0-9a-fA-F]{2}\z/;
        $self->{pos} += 3;
        return chr(hex $hex);
    }
    if ($e eq 'z') {
        $self->{pos}++;
        while ($self->{pos} < length($src)) {
            my $c = substr($src, $self->{pos}, 1);
            if    ($c eq "\n" || $c eq "\r") { $self->_skip_newline; }
            elsif ($c =~ /[ \t\x0b\f]/)     { $self->{pos}++; }
            else                            { last; }
        }
        return '';
    }
    if ($e eq 'u') {
        pos($src) = $self->{pos} + 1;
        $self->_error("invalid escape sequence '\\u'") unless $src =~ /\G\{([0-9a-fA-F]+)\}/gc;
        my $digits = $1;
        my $code   = hex $digits;
        $self->_error("invalid escape sequence '\\u{$digits}'") if length($digits) > 8 || $code > 0x10FFFF;
        $self->{pos} = pos($src);
        my $char = chr $code;
        utf8::encode($char);
        return $char;
    }
    if ($e =~ /[0-9]/) {
        my $digits = '';
        for (1 .. 3) {
            my $d = substr($src, $self->{pos}, 1);
            last unless $d =~ /[0-9]/;
            $digits .= $d;
            $self->{pos}++;
        }
        my $code = int($digits);
        $self->_error("decimal escape '\\$digits' too large") if $code > 255;
        return chr($code);
    }
    $self->_error("invalid escape sequence '\\$e' (string opened at line $start_line)");
}

# Collects a numeral the way LuaJIT's lexer does (identifier characters,
# dots, and a sign right after the exponent letter), then converts the
# whole text, so "3x" or "1..2" is one malformed number, not two tokens.
sub _read_number {
    my ($self) = @_;
    my $src  = $self->{src};
    my $exp  = substr($src, $self->{pos}, 2) =~ /\A0[xX]/ ? 'p' : 'e';
    my $text = '';
    my $prev = '';
    while ($self->{pos} < length $src) {
        my $c = substr($src, $self->{pos}, 1);
        last unless $c =~ /[0-9A-Za-z_.]/ || ord($c) >= 0x80 || ($c =~ /[+-]/ && lc($prev) eq $exp);
        $text .= $c;
        $prev = $c;
        $self->{pos}++;
    }
    my $value = PureLua::Number::scan($text);
    $self->_error("malformed number near '$text'") unless defined $value && $text =~ /\A[0-9.]/;
    return $value;
}

1;
