NAME
====
`Shell::DSL` - Run and pipe commands from one to another like you would in Bash.

DESCRIPTION
===========
`Shell::DSL` is a module that provides a shell-like experience for running
external commands (without shell's interpretation) and redirecting their I/O's.
A command's standard output can be captured, and commands (and Raku blocks) can
be connected to form a pipeline easily.

Commands and pipelines can be run concurrently, e.g. in `start` blocks; see
[CONCURRENCY](#concurrency).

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

CONCURRENCY
===========
Commands and pipelines can be run from several threads at once, e.g. in `start`
blocks. Inside a `start` block, the topic is still the shell:

```raku
shell {
    my @jobs = <alpha beta gamma>.map: -> $name {
        start { .rsync('-a', "$name/", "backup/$name/").sink }
    };
    await @jobs;     # The three rsyncs run in parallel.

    my $count = await start { (.find('.', '-name', '*.raku') |> .wc('-l')).capture.Int };
}
```

**End a `start` block with a value, not with a bare command.** A command runs
when it's sunk, or when a value is asked of it. Every statement of a block but
the last is sunk, but the last one becomes the promise's result, so
`start { .make }` just returns an un-run `Command`:

```raku
my $p = start { .sleep(1) };   # Nothing runs in the background.
await $p;                      # The await statement sinks the Command, so it runs
                               # only now, on this thread. (With `await @promises`,
                               # it doesn't run at all.)
```

Instead, end the block with one of these:

| Last statement             | Runs in the background | If the command fails                         |
|----------------------------|------------------------|----------------------------------------------|
| `.make.sink` or `.make; Nil` | yes                  | the promise is broken; `await` rethrows the `CommandError` |
| `.make.capture`            | yes, returns stdout    | the promise is broken (pass `:!check` to not throw) |
| `.make.Bool` / `.make.Numeric` | yes, returns success / exit code | nothing is thrown           |
| `.make.run`                | yes, returns the finished `Command` | nothing is thrown, but the `Command` throws if it's sunk later, e.g. by an `await $p;` statement |

```raku
my $p = start { .make('test').sink };
await $p;
CATCH { when CommandError { note "tests failed with exit code {.command.rc}" } }
```

RAKU++ (rakupp)
================
The module works on [Raku++](https://raku.online) as well as on Rakudo, and
its test suite passes on both. As of Raku++ 5.13.0, two differences remain:

* A command built with a subscript (`.ls<-l -a>`, `.ls{'-l'}`, `.ls«-l»`) is
  not run when it's used as a statement on its own, because the result isn't
  sunk ([ash/rakupp#384](https://github.com/ash/rakupp/issues/384)). Write
  `.ls('-l', '-a')` or `.ls: <-l -a>` instead, or run it explicitly
  (`.ls<-l -a>.sink`).
* In a `start` block inside `shell :!pipefail, { ... }`, the `:!pipefail`
  setting is not seen, so pipelines there fail on any non-zero exit status
  ([ash/rakupp#395](https://github.com/ash/rakupp/issues/395)).
