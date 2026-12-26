NAME
====
`Shell::DSL` - Run and pipe commands from one to another like you would in Bash.

DESCRIPTION
===========
`Shell::DSL` is a module that provides a shell-like experience for running
external commands (without shell's interpretation) and redirecting their I/O's.
A command's standard output can be captured, and commands (and Raku blocks) can
be connected to form a pipeline easily.

Commands and pipelines can be run concurrently, e.g. in `start` blocks. Note
that a `start` block doesn't sink its last statement, so run the command
explicitly there (`.run`, `.capture`, ...).

**Caveat:** It's tested on Linux and macOS, and should work on other Unix-like
systems whose C library has `posix_spawn_file_actions_addchdir_np` (glibc 2.29+,
musl 1.1.24+, macOS 10.15+). Commands are started with `posix_spawn(3)`
through NativeCall; no shell or compiler is needed.

SYNOPSIS
========
```raku
use Shell::DSL;
my @words;
shell :!pipefail, {
    .curl<-fsSL https://en.wikipedia.org/wiki/Special:Random>
      |> .xmllint(«--html --xpath '//*[name()!="script"]/text()' -», (:w2</dev/null>))
      |> .tr<-cs A-Za-z  \n>
      |> .tr<A-Z a-z>
      |> .sort
      |> .uniq<-c>
      |> .sort<-rn>
      |> .head<-30>
      |> pb({
          for .lines {
              my $match = $_ ~~ /\s* \d+ ' ' (\w+)$/;
              next if !$match;
              @words.push: $match[0];
              .put;
          }
      })
      |> .nl;
}
put();
my $i = (^@words).pick;
say "The word, '@words[$i]', is No. {$i+1} in the list.";
```

See [examples/](https://github.com/kjkuan/Shell-DSL/tree/master/examples/) for more usage examples.

QUICK REFERENCE
===============
```raku
shell {                                   # Methods called on the topic create Commands.
    .ls('-l');                            # A sunk Command runs (and throws if it fails).
    .ls<-l -a>;                           # Same as .ls('-l', '-a').
    my $me = .whoami.();                  # Capture stdout (also: .capture, or ~.whoami).
    say 'ok' if .test('-d', '/tmp');      # Boolean context: did it exit with 0?
    .bash(«-c 'echo $X'», :X<hello>);     # Named arguments are environment variables.
    .cd('/tmp'); .export(:LANG<C>);       # Change dir / env for subsequent commands.

    .make((:w2</dev/null>));              # 2>/dev/null   (:2to1 is 2>&1, :a<f> is >>f,
                                          #                :r<f> is <f)
    .ls |> .wc('-l');                     # Pipe commands to each other.
    .ls |> 'files.txt'.IO;                # ... or to a file (|>> appends).
    .sort <| 'files.txt'.IO;              # Redirect stdin from a file.
    .ls |> pb({ .put for .lines.grep(/raku/) }) |> .sort;   # Pipe to/from Raku blocks.
}
shell :!pipefail, { ... }                 # Only the last part of a pipeline counts.
```

RAKU++ (rakupp)
================
The module works on [Raku++](https://raku.online) as well as on Rakudo, and
its test suite passes on both. As of Raku++ 5.13.0, one difference remains:

* A command built with a subscript (`.ls<-l -a>`, `.ls{'-l'}`, `.ls«-l»`) is
  not run when it's used as a statement on its own, because the result isn't
  sunk ([ash/rakupp#384](https://github.com/ash/rakupp/issues/384)). Write
  `.ls('-l', '-a')` or `.ls: <-l -a>` instead, or run it explicitly
  (`.ls<-l -a>.sink`).
