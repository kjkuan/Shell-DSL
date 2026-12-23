use v6.d;
unit module IO::PipeFD;

#| Minimal blocking I/O handles over raw pipe file descriptors (see `man 2 pipe`),
#| plus a few helpers for creating and closing such descriptors.
#|
#| These handles are deliberately simple: they never set O_NONBLOCK, and they
#| don't buffer anything themselves; `IO::Handle` does the decoding and line
#| splitting on top of `READ`/`WRITE`.

use NativeCall;

sub c_read (int32, Buf,  size_t --> ssize_t) is native is symbol('read')  { * }
sub c_write(int32, Blob, size_t --> ssize_t) is native is symbol('write') { * }
sub c_close(int32 --> int32)                 is native is symbol('close') { * }
sub c_pipe (CArray[int32] --> int32)         is native is symbol('pipe')  { * }
sub c_ioctl(int32, ulong --> int32)          is native is symbol('ioctl') { * }
sub c_strerror(int32 --> Str)                is native is symbol('strerror') { * }

my class PollFD is repr('CStruct') { has int32 $.fd; has int16 $.events; has int16 $.revents }
sub c_poll(PollFD, ulong, int32 --> int32)   is native is symbol('poll') { * }

# errno is thread-local and only reachable through a function call; the name
# of that function depends on the C library.
sub c_errno_linux(--> Pointer[int32]) is native is symbol('__errno_location') { * }
sub c_errno_bsd  (--> Pointer[int32]) is native is symbol('__error') { * }

my constant EINTR = 4;   # Same value on Linux, macOS and the BSDs.
my constant EPIPE = 32;  # Same value on Linux, macOS and the BSDs.
my constant POLLOUT = 0x04; my constant POLLERR = 0x08; my constant POLLHUP = 0x10;  # Ditto.

sub errno(--> Int:D) {
    ($*KERNEL.name eq 'linux' ?? c_errno_linux() !! c_errno_bsd()).deref
}

#| Thrown when a system call on a pipe descriptor fails.
class X::IO::PipeError is Exception is export {
    has Str $.operation is required;
    has Int $.errno     is required;
    method message { "$!operation failed: {c_strerror($!errno)} (errno $!errno)" }
}

#| Thrown when writing to a pipe whose read end has been closed (EPIPE).
class X::IO::BrokenPipe is X::IO::PipeError is export { }

class X::IO::InvalidOperation is Exception is export {
    has Str $.operation = 'this operation';
    method message { "Can't do $!operation on this end of the pipe" }
}

# Whether the read end of the pipe whose write end is $fd has been closed.
# Asking the kernel is more reliable than errno, which the runtime may have
# overwritten by the time we can read it.
sub reader-gone(Int:D $fd --> Bool:D) {
    my $p = PollFD.new(:$fd, :events(POLLOUT));
    c_poll($p, 1, 0) > 0 && so $p.revents +& (POLLERR +| POLLHUP)
}

sub fail-native(Str:D $operation) {
    my $errno = errno;
    my $class = $errno == EPIPE ?? X::IO::BrokenPipe !! X::IO::PipeError;
    $class.new(:$operation, :$errno).throw;
}

#| Create a pipe; returns its (read-fd, write-fd).
sub make-pipe(--> List:D) is export {
    my $fds = CArray[int32].new(0, 0);
    c_pipe($fds) == 0 or fail-native 'pipe()';
    ($fds[0], $fds[1])
}

#| Close a raw file descriptor.
sub close-fd(Int:D $fd --> Nil) is export {
    c_close($fd) == 0 or fail-native "close($fd)";
}

#| Best effort: mark a descriptor close-on-exec so that child processes
#| spawned later don't inherit it.
sub set-cloexec(Int:D $fd --> Nil) is export {
    # FIOCLEX takes no argument, so it's safe to call the variadic ioctl()
    # through a fixed-arity binding on every ABI.
    c_ioctl($fd, $*KERNEL.name eq 'linux' ?? 0x5451 !! 0x20006601);  # FIOCLEX
}

my role PipeHandle {
    has Int  $.fd is required;
    has Bool $!eof    = False;
    has Bool $!closed = False;

    submethod BUILD(
        Int:D :$!fd,
        Bool  :$bin,
        Str   :$enc,
        Bool:D :$chomp = True,
        :$nl-in is raw,
        Str   :$nl-out,
    ) {
        X::IO::BinaryAndEncoding.new.throw if $bin && $enc;
        self.encoding: $bin ?? Nil !! $enc // 'utf8';
        self.chomp  = $chomp;
        self.nl-in  = $nl-in  if $nl-in.defined;
        self.nl-out = $nl-out if $nl-out.defined;
    }

    method native-descriptor(--> Int:D) { $!fd }
    method opened(--> Bool:D) { !$!closed }
    method EOF(--> Bool:D)    { $!eof }

    method close(--> Bool:D) {
        return True if $!closed;
        $!closed = True;
        close-fd $!fd;
        True
    }

    method open  (|) { X::IO::InvalidOperation.new(:operation<open>).throw }
    method lock  (|) { X::IO::InvalidOperation.new(:operation<lock>).throw }
    method unlock(|) { X::IO::InvalidOperation.new(:operation<unlock>).throw }
    method seek  (|) { X::IO::InvalidOperation.new(:operation<seek>).throw }
    method tell  (|) { X::IO::InvalidOperation.new(:operation<tell>).throw }
    method flush (|) { True }  # Nothing is buffered at this level.
    method READ  (|) { X::IO::InvalidOperation.new(:operation<READ>).throw }
    method WRITE (|) { X::IO::InvalidOperation.new(:operation<WRITE>).throw }
}

#| Read end of a pipe.
class IO::PipeReadFD is IO::Handle does PipeHandle is export {
    method READ(Int:D \bytes --> Buf:D) {
        my $buf = Buf.allocate(bytes);
        loop {
            my $n = c_read($!fd, $buf, bytes);
            if $n < 0 {
                next if errno() == EINTR;
                fail-native "read($!fd)";
            }
            $!eof = True if $n == 0 && bytes > 0;
            return $buf.reallocate($n);
        }
    }
}

#| Write end of a pipe. Throws `X::IO::BrokenPipe` if the reader is gone.
class IO::PipeWriteFD is IO::Handle does PipeHandle is export {
    method WRITE(Blob:D \data --> True) {
        my $left = data.bytes;
        my $blob = data;
        while $left > 0 {
            my $n = c_write($!fd, $blob, $left);
            if $n < 0 {
                my $errno = errno;
                if $errno == EPIPE || reader-gone($!fd) {
                    X::IO::BrokenPipe.new(:operation("write($!fd)"), :errno(EPIPE)).throw;
                }
                next if $errno == EINTR;
                fail-native "write($!fd)";
            }
            $left -= $n;
            $blob  = $blob.subbuf($n) if $left;
        }
    }
}

# vim: syntax=raku ft=raku
