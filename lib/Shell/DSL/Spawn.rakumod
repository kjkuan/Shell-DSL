use v6.d;
unit module Shell::DSL::Spawn;

#| Starting and waiting for child processes with posix_spawn(3) and waitpid(2),
#| through NativeCall. Used by Shell::DSL instead of Proc::Async, because it
#| lets us say exactly which file descriptors the child gets (pipes, redirects),
#| without a wrapper program or a shell.

use NativeCall;

# Opaque libc types. Their sizes differ between platforms (e.g., glibc's
# posix_spawnattr_t is 336 bytes, macOS's is a pointer), so we use buffers that
# are larger than any of them, and 8-byte aligned.
my constant OPAQUE-WORDS = 128;  # 1 KiB
sub opaque(--> CArray[uint64]) { CArray[uint64].allocate(OPAQUE-WORDS) }

sub fa-init   (CArray[uint64] --> int32)                     is native is symbol('posix_spawn_file_actions_init')        { * }
sub fa-destroy(CArray[uint64] --> int32)                     is native is symbol('posix_spawn_file_actions_destroy')     { * }
sub fa-dup2   (CArray[uint64], int32, int32 --> int32)       is native is symbol('posix_spawn_file_actions_adddup2')     { * }
sub fa-close  (CArray[uint64], int32 --> int32)              is native is symbol('posix_spawn_file_actions_addclose')    { * }
sub fa-open   (CArray[uint64], int32, Str, int32, uint32 --> int32)
                                                             is native is symbol('posix_spawn_file_actions_addopen')     { * }
sub fa-chdir  (CArray[uint64], Str --> int32)                is native is symbol('posix_spawn_file_actions_addchdir_np') { * }

sub attr-init   (CArray[uint64] --> int32)                   is native is symbol('posix_spawnattr_init')          { * }
sub attr-destroy(CArray[uint64] --> int32)                   is native is symbol('posix_spawnattr_destroy')       { * }
sub attr-flags  (CArray[uint64], int16 --> int32)            is native is symbol('posix_spawnattr_setflags')      { * }
sub attr-sigdef (CArray[uint64], CArray[uint64] --> int32)   is native is symbol('posix_spawnattr_setsigdefault') { * }
sub attr-sigmask(CArray[uint64], CArray[uint64] --> int32)   is native is symbol('posix_spawnattr_setsigmask')    { * }

sub c-sigemptyset(CArray[uint64] --> int32)        is native is symbol('sigemptyset') { * }
sub c-sigaddset  (CArray[uint64], int32 --> int32) is native is symbol('sigaddset')   { * }

sub c-posix-spawn(CArray[int32], Str, CArray[uint64], CArray[uint64], CArray[Str], CArray[Str] --> int32)
    is native is symbol('posix_spawn') { * }
sub c-waitpid(int32, CArray[int32], int32 --> int32) is native is symbol('waitpid')  { * }
sub c-kill(int32, int32 --> int32)                   is native is symbol('kill')     { * }
sub c-strerror(int32 --> Str)                        is native is symbol('strerror') { * }

# These values are the same on Linux, macOS and the BSDs.
my constant ENOENT = 2;
my constant EACCES = 13;
my constant SIGPIPE = 13;
my constant POSIX_SPAWN_SETSIGDEF  = 0x04;
my constant POSIX_SPAWN_SETSIGMASK = 0x08;
my constant O_RDONLY = 0;
my constant O_WRONLY = 1;

# These ones aren't.
sub open-flags(Str:D $mode --> Int:D) {
    my ($creat, $trunc, $append) = $*KERNEL.name eq 'linux'
        ?? (0o100, 0o1000, 0o2000)    # Linux
        !! (0x200, 0x400,  0x8);      # macOS and the BSDs
    given $mode {
        when 'r' { O_RDONLY }
        when 'w' { O_WRONLY +| $creat +| $trunc  }
        when 'a' { O_WRONLY +| $creat +| $append }
        default  { die "Invalid open mode: $mode" }
    }
}

#| Thrown when a child process can't be started.
class X::Shell::DSL::Spawn is Exception is export {
    has Str $.program;
    has Int $.errno;
    method message { "$!program: {c-strerror($!errno)}" }
    #| The exit status a shell would report for this failure.
    method status(--> Int:D) {
        $!errno == ENOENT ?? 127 !! $!errno == EACCES ?? 126 !! 1
    }
}

#| Find a program the way execvp(3) does, but using the given PATH (the
#| child's, not ours) and resolving relative paths against $dir.
sub find-program(Str:D $name, Str $path, IO::Path:D $dir --> Str) is export {
    return ~$dir.add($name) if $name.contains('/') && !$name.IO.is-absolute;
    return $name            if $name.contains('/');
    for ($path // '/usr/bin:/bin').split(':') -> $d {
        my $base = $d eq '' ?? $dir !! $d.IO.is-absolute ?? $d.IO !! $dir.add($d);
        my $candidate = $base.add($name);
        return ~$candidate if $candidate.f && $candidate.x;
    }
    Str
}

#| Start a program and return its pid. @actions describe, in order, how to set
#| up the child's file descriptors before it runs:
#|
#|   ('dup2', $from, $to)          make $to a copy of $from
#|   ('close', $fd)                close $fd
#|   ('open', $fd, $path, $mode)   open $path ('r', 'w' or 'a') as $fd
#|
#| The child starts in $dir, with exactly the environment %env, and with
#| SIGPIPE set back to its default action (Raku ignores it in-process).
sub spawn-process(Str:D $program, @argv, :%env, IO::Path:D :$dir, :@actions --> Int:D) is export {
    my $fa   = opaque;
    my $attr = opaque;
    fa-init($fa)     == 0 or die 'posix_spawn_file_actions_init failed';
    attr-init($attr) == 0 or die 'posix_spawnattr_init failed';
    LEAVE { fa-destroy($fa); attr-destroy($attr) }

    # First, so that relative paths in the actions are relative to $dir.
    fa-chdir($fa, ~$dir) == 0 or die 'posix_spawn_file_actions_addchdir_np failed';
    # NOTE: Arguments are passed to the native subs one by one, as Ints: under
    # Raku++ 5.12.0, slipping them in (|@args) can pass wrong values.
    for @actions -> $action {
        my $op = $action[0];
        my $rc = do given $op {
            when 'dup2'  { fa-dup2($fa, $action[1].Int, $action[2].Int) }
            when 'close' { fa-close($fa, $action[1].Int) }
            when 'open'  { fa-open($fa, $action[1].Int, ~$action[2], open-flags($action[3]), 0o666) }
            default      { die "Invalid file action: $op" }
        };
        $rc == 0 or die "posix_spawn_file_actions_add$op failed: {c-strerror($rc)}";
    }

    my $sigdef  = opaque; c-sigemptyset($sigdef); c-sigaddset($sigdef, SIGPIPE);
    my $sigmask = opaque; c-sigemptyset($sigmask);
    attr-sigdef($attr, $sigdef);
    attr-sigmask($attr, $sigmask);
    attr-flags($attr, POSIX_SPAWN_SETSIGDEF +| POSIX_SPAWN_SETSIGMASK);

    my $argv = CArray[Str].new(|@argv».Str, Str);
    my $envp = CArray[Str].new(|%env.map({ "{.key}={.value}" }), Str);
    my $pid  = CArray[int32].new(0);

    # posix_spawn returns an error number instead of setting errno.
    my $err = c-posix-spawn($pid, $program, $fa, $attr, $argv, $envp);
    X::Shell::DSL::Spawn.new(:$program, :errno($err)).throw if $err;
    $pid[0]
}

#| Wait (in a thread of its own) for a child started by `spawn-process`.
#| Returns a Promise kept with (exit code, signal number) once it exits.
sub wait-process(Int:D $pid --> Promise:D) is export {
    my $p = Promise.new;
    my $vow = $p.vow;
    # A dedicated thread rather than `start`, so that many long-running
    # commands can't use up the thread pool that PipeBlocks need.
    Thread.start: :app_lifetime, {
        my $status = CArray[int32].new(0);
        my $reaped = False;
        loop {
            my $r = c-waitpid($pid, $status, 0);
            if $r == $pid { $reaped = True; last }
            # Interrupted (we can't rely on errno to tell): retry if the child
            # still exists (a zombie counts), else give up.
            last if c-kill($pid, 0) != 0;
        }
        if $reaped {
            my $st = $status[0];
            my $signal = $st +& 0x7f;
            $vow.keep: $signal ?? (Int, $signal) !! (($st +> 8) +& 0xff, Int);
        } else {
            $vow.break: "Lost track of child process $pid";
        }
    }
    $p
}

# vim: syntax=raku ft=raku
