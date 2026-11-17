# Invoking

```
synapse [OPTIONS] <service> <path...> [--param value ...]
```

A command line has three parts, in this order.

1. **synapse's own options** (`-P`, `-j`, `-o`, `--as`, …). They go before
   the service name. `synapse --help` lists them.
2. **The service name and the path**: activation names, then a method.
3. **The method's parameters**, as flags.

Everything after the service name belongs to the service. `--help` there is
the help of the activation or method named so far.

<!-- plexus-rpc: examples/echo/out/count.txt -->
```console
$ synapse myservice echo count --to 3
n: 1
type: tick
n: 2
type: tick
n: 3
type: tick
```

## The path

Each segment is a name the schema offers at that point: a child activation
or a method. A path that ends on an activation prints its listing. A path
that ends on a method calls it.

- A hyphen in a segment or a flag name is read as an underscore:
  `--blocked-by` is the parameter `blocked_by`. A value is never changed.
- Where a schema has a dynamic child slot, the next segment is one of its
  keys, and synapse asks the service for that key's schema.
- After a method that is a peer slot, the next segment is a peer's name, and
  the path goes on into that peer's activations.
- A name the service does not have is `Command not found`, with what is
  available at that point.

A method with required parameters, called with no parameters at all, prints
its help page and sends nothing.

## Flags

synapse reads each flag by its parameter's type.

| typed | read as |
| -- | -- |
| `--flag VALUE` | the next argument is the value, whatever it begins with: `---`, `--force`, `-5`, `--`, or nothing (`''`) |
| `--flag=VALUE` | everything after the first `=`, which may be empty or contain `=` |
| `--flag @FILE` | the file's contents, UTF-8, exactly as they are |
| `--flag -` | standard input, read once however many values ask for it |
| `--flag @@text` | the text `@text`: one `@` is dropped |
| `--flag` (a boolean) | `true`; it takes the next argument only when that is `true`, `false`, `1` or `0` |
| `--flag=false` (a boolean) | `false` |
| `--a.b VALUE` | the field `b` of the object parameter `a` |
| `--no-such x` (no such parameter) | `Unknown parameter: --no-such`, with the nearest names; nothing is sent |

- An argument that no flag takes is an error, and nothing is sent.
- `--help` is always help, even right after a flag. To send the text
  `--help`, write `--flag=--help`.
- A value from a file or stdin is carried by no argument, so it can be as
  large as the service accepts. A shell argument holds 128 KB at most.
- `~/` and a relative path after `@` resolve as the shell's would. A file
  that cannot be read is a refusal that names the flag and the path.

## Following a file: `--watch`

`--watch`, one of synapse's own options (before the service's name), makes
the call at once and again each time a file it reads with `@` changes:

```
synapse --watch -P 4460 menger ui author --bundle notes \
  --sources.name clock --sources.profile svelte/1 --sources.source @clock.svelte
```

```
synapse: watching clock.svelte — the call is made now, and again on every change; Ctrl-C ends it
synapse: #1 the call as it stands: answered in 507 ms
synapse: #2 clock.svelte changed: answered in 1125 ms, 1157 ms after the save
```

- Each call is the command as written, run again as a process of its own
  with the files read anew: the answer, the exit code and `-o FILE` are
  those of the call run by hand. The connection is the holder's, so a call
  is still one round trip.
- A file is looked at every 20 ms and read once it has stood still for 15
  ms: a truncate and the write after it are one call, and a save by rename
  is seen like any other.
- Changes that arrive while a call runs are one more call when it ends,
  however many they were.
- A call that fails ends nothing; the next change is the next call. A call
  that exits 0 is said `answered`: what a service refuses in band (a source
  that does not compile) is an answer, printed like any other.
- stdout carries the answers alone. What the watch says goes to stderr:
  what it follows, then for each call the file that changed, how it ended,
  how long it took and how long after the save that was.
- Refused with 2, nothing called: a command that reads no file, one that
  reads stdin (`--flag -`), and anything that is not a call to a service.
- It is no faster than the method it calls: a save is one call.

## Path parameters

A parameter named `path`, `working_dir`, `output_dir`, `file_path`, `dir`,
`directory` or `workdir` is a filesystem path. synapse expands `~`, makes a
relative path absolute, and substitutes `$VAR` in it. A required string
parameter of that name that is left out, on a call that gives other flags,
is sent as the current directory. No other value is touched: `--flag 'costs $HOME'` sends `costs $HOME`.

## Lists

A list parameter takes its elements one flag at a time, several to a flag,
or both. Repeated flags append in order: `--flag a,b --flag c` is `a` `b`
`c`.

When the elements are scalars (strings, integers, numbers, booleans, or a
named type that is one of those), each flag value is one comma-separated
record, with double quotes for an element that contains a comma.

| flag value as synapse receives it | elements |
| -- | -- |
| `a,b,c` | `a` `b` `c` |
| `a` | `a` |
| `"a,b,c,d","e,f,g"` | `a,b,c,d` and `e,f,g` |
| `"say ""hi""",b` | `say "hi"` and `b`: `""` inside quotes is one quote |
| `a, b ,c` | `a` `b` `c`: space around an unquoted element is dropped |
| `a,,b,` | `a` `b`: an empty unquoted element is dropped |
| `"",a` | the empty string and `a` |
| `"a,b` or `"a"x,b` | an error naming the parameter and the value; nothing is sent |

Elements are then typed: `--flag 1,2,3` sends `[1,2,3]` for a list of
integers. A list of objects, of lists, or of untyped values is not split:
each flag value is one element. A comma in a parameter that is not a list is
a comma. A method's `--help` marks each list parameter with the forms it
takes.

The shell removes double quotes before synapse runs, so an element that
contains a comma needs its quotes protected by single quotes.

| typed | what synapse receives |
| -- | -- |
| `--flag a,b,c,e` | `a,b,c,e`: four elements |
| `--flag "a,b,c,d","e,f,g"` | `a,b,c,d,e,f,g`: seven elements |
| `--flag '"a,b,c,d","e,f,g"'` | `"a,b,c,d","e,f,g"`: two elements |

A list of records takes one record a field a flag, each field typed by the
record's type, so a field can come from a file:

```
--sources.name clock --sources.profile svelte/1 --sources.source @clock.svelte
```

A field given a second time begins the next record (`--links.id a
--links.kind blocks --links.id b --links.kind relates` is two). A record
missing a required field is refused, naming it. A whole value
(`--sources '{…}'`) keeps its place among them.

## The whole params object: `-p`

`-p JSON` (`--params`) gives the method's parameters as one JSON object,
sent as written. `-p @params.json` reads it from a file and `-p -` from
stdin. `-p` is one of synapse's own options, so it goes before the service
name.

## Without sending: `-n`

`-n` (`--dry-run`) prints the JSON-RPC request the call would send, and
sends nothing.

## A raw request: `-r`

`-r JSON` (`--rpc`) sends a JSON-RPC request as written, without reading the
schema, and prints what comes back.

## Deprecation

A call to a method or an activation its schema marks deprecated prints a
warning on stderr. `--no-deprecation-warnings` leaves it out.

## Logging

`--log-level LEVEL` prints synapse's own log on stderr at `error`, `warn`,
`info` or `debug`. Without it only errors are logged.
