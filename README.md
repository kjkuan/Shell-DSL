NAME
====
`Shell::DSL` - Run and pipe commands from one to another like you would in Bash.

DESCRIPTION
===========
`Shell::DSL` is a module that provides a shell-like experience for running
external commands (without shell's interpretation) and redirecting their I/O's.
A command's standard output can be captured, and commands (and Raku blocks) can
be connected to form a pipeline easily.

**NOTE:** This module is not thread-safe: pipes are created as ordinary,
inheritable file descriptors, so commands spawned concurrently from other
threads may inherit them.

**Caveat:** It works on Linux. It doesn't work on macOS yet: pipelines pass
pipe file descriptors to child processes by inheritance, which the process
spawning library used by Rakudo (libuv) doesn't allow there. Although an
implementation detail, this module currently depends on Bash to connect the
pipes and to set up user specified I/O redirections for sub processes.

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
The module works on [Raku++](https://raku.online) as well as on Rakudo,
but as of Raku++ 5.11.0, some of the syntax it relies on doesn't work there:

* Imported operators whose names start with `|` or `<` aren't recognized.
  A workaround is to re-bind them right after the `use` (this loses their
  precedence, so parenthesize `|>>` and `<|` expressions):

  ```raku
  use Shell::DSL;
  my &infix:«|>» := &infix:«|>»; my &infix:«|>>» := &infix:«|>>»; my &infix:«<|» := &infix:«<|»;
  ```
* A pipeline used as a statement isn't run (its result isn't sunk); call
  `.run` or `.sink` on it explicitly.
* `.ls<-l>` doesn't add arguments; use `.ls('-l')` instead.
