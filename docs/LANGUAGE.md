# kaish Language Reference

Complete reference for kaish syntax and semantics.

## Variables & Data Types

```sh
# Assignment - bash style (no spaces around =)
NAME="value"
local NAME="value"              # local scope

# Data types
COUNT=42                        # integer
PI=3.14159                      # float (extension)
ENABLED=true                    # boolean (extension)
ITEMS="one two three"           # string (space-separated for iteration)
DATA='{"key": "value"}'         # JSON stored as string
KEY=$(dd if=/dev/urandom bs=16 count=1)   # binary bytes (see Binary Data)

# Both $VAR and ${VAR} work
echo $NAME
echo ${NAME}
echo "${NAME} more text"
```

**Why floats?** JSON data often has floats. Kaish supports them natively for easy interop.

**Why lowercase only?** `true` and `false` are the boolean literals. `TRUE`, `Yes`, `yes`, `on`, and `1` are ordinary values — `x=TRUE` binds the string `"TRUE"` and `x=1` binds the number `1`, neither a boolean. Check with `typeof` when it matters.

### A bare number follows JSON rules

```sh
echo 007        # the string 007 — a leading zero is not a JSON number
chmod 0644 f    # the string 0644 — a mode keeps every digit you typed
echo -0         # the number 0 — valid JSON; -0 and 0 are the same number
echo "-0"       # the string -0 — quote it to keep those two characters
break 7         # a loop count is a number — `break 007` is an error
```

`007`, `010`, and `00` are strings: nobody writes `007` expecting the number
7, and `fromjson '007'` already refused it as invalid JSON — the bare word
now agrees. `-0`, `0.10`, and `1.0` are numbers, and kaish prints back the
word you typed (`-0`, not `0`) wherever that word crosses into argv or a
plan. Once the number moves — through a variable, `--json`, arithmetic — it
is a plain typed number again and prints its canonical form: `x=-0; echo
$x` prints `0`. Quote a number (`"-0"`) to keep it a string on purpose.

Where kaish needs a number, a leading zero is an error, and the error names
the number to write. That covers a `break`/`continue` count, arithmetic, a
numeric comparison, and a list index:

```sh
break 007            # error — write `break 7`
echo $((010 + 1))    # error — kaish reads no octal; write `10`
[[ 010 -eq 10 ]]     # error — write `10`
xs=[10 20]
echo ${xs[007]}      # error — a list is indexed by number; write ${xs[7]}
```

`$((010 + 1))` is the case worth stating plainly: bash reads `010` as octal
and answers 9, and reading it as decimal would answer 11. kaish reads no
octal, so it refuses rather than answering a third number. Name the base
instead: `$((8#10))` is 8 and `$((10#$x))` reads text with a leading zero as
decimal (see "Arithmetic"); `printf "%o"` and `printf "%x"` format the other
way.

`printf` reads a number by the same rules. `printf '%d' 255` and `printf '%d'
1e3` print `255` and `1000`; `printf '%d' 0xff` and `printf '%d' 007` are
errors naming the spelling that works, because a conversion that cannot read
its operand refuses instead of printing `0`. An operand that is missing
entirely still converts as `0`, which POSIX requires: `printf '%d'` prints
`0`. `%s` takes any text.

A bare integer must also fit in 64 bits (`-9223372036854775808` to
`9223372036854775807`); a longer numeral is an error naming the limit, and
quoting it keeps the text: `echo 9223372036854775808` errors, `echo
"9223372036854775808"` prints the digits.

Arithmetic refuses the numeral however it arrives, so a variable holding the
text is refused the same way the literal is:

```sh
x=010
echo $((x))          # error — write `10#$x` for decimal or `8#$x` for octal
```

A record key is text, so a leading zero is a key like any other and reads
back under the name it was stored under:

```sh
r={"007":9}
echo ${r[007]}       # 9
```

### Inline environment prefix — `NAME=value command`

One or more assignments placed *before* a command scope those variables to that
command only — they reach the command (its arguments and, for external commands,
its subprocess environment) and are **removed afterward**, matching bash:

```sh
RUST_LOG=debug cargo run        # RUST_LOG set for cargo only
A=1 B=2 ./script                # both scoped to ./script
echo "$RUST_LOG"                # empty — the prefix did not persist
```

A bare assignment with **no** command following (`NAME=value` alone, or
`NAME=value; …`) is a normal persistent assignment, as before. (kaish divergence:
the prefixed variable is visible to the command's own argument expansion, e.g.
`FOO=bar echo $FOO` prints `bar`, because kaish builtins read from scope; bash
expands the args first and prints empty.)

## Parameter Expansion

```sh
NAME=${NAME:-"default"}         # use "default" if NAME unset or empty
echo ${#NAME}                   # string length, in characters

# Positional parameters
echo $0                         # script/tool name
echo $1 $2 $3                   # first three args
echo $@                         # all args
echo $#                         # arg count
echo $?                         # exit code of last command (0-255)
```

Remove a literal prefix or suffix, or replace text in each line:

```sh
printf '%s' "$var" | sed 's/^prefix//'
printf '%s' "$var" | sed 's/suffix$//'
printf '%s' "$var" | sed 's/a/b/g'
```

Split a path or strip a known suffix from its file name:

```sh
basename "$f"
dirname "$f"
basename "$f" .txt
```

Use these builtins for path operations such as `${f##*/}`, `${f%/*}`, and
`${f%.*}`. `basename` removes the directory part and takes a literal suffix,
not a glob. Get the directory separately with `dirname` if you need it.

kaish does not support `${var#prefix}`, `${var%suffix}`, or `${var/a/b}`
(and their doubled forms). The `sed` examples use regular expressions,
not shell patterns. Use `if` with `test -n "$var"` when you need to choose
between values, report an error, or assign a default explicitly.

## Collections (Lists & Records)

Values can be structured JSON — a **list** or a **record** — not only strings.
`fromjson` / `tojson` bridge JSON text in and out; `$(cmd)` that emits structured
data (`jq`, `keys`, `values`, `seq`, …) yields a typed value directly.

```sh
u=$(fromjson '{"name":"amy","tags":["rust","shell"]}')
xs=$(fromjson '[10,20,30]')
```

### Construction — list/record literals

Lists and records also have native syntax, no `fromjson` needed. Commas are
optional in both — whitespace, commas, or a mix all work as separators:

```sh
xs=[apple banana cherry]     # list — space-separated, like shell words
nums=[1 2 3] ≡ [1, 2, 3]     # commas optional
empty=[]
dog=[dog]                    # single-element list (glued `[dog]` still a list, never a glob)

user={name: amy, role: maintainer}     # record — string-keyed map
compact={port:8080}                    # colon may be spaced or unspaced — same value
r={"content-type": x}                  # quoted key for anything that isn't a bareword
d={"$k": x}                            # double-quoted keys interpolate ($k resolves);
                                       # single quotes keep a literal $ ({'$k': x})

nested={tags: [a b], meta: {active: true}}   # nesting works both ways
```

Multi-line literals consume interior newlines instead of ending the statement,
so a trailing comma before the closing brace is fine:

```sh
services={
  web: {port: 8080, replicas: 3},
  api: {port: 9000, replicas: 2},
}
```

A list element or record value is exactly **one** word or **one** quoted
string — `["green apple" banana]`, `{msg: "hello world"}`. An unquoted
multi-word value (`{msg: hello world}`) is a parse error with the quoted fix
in the message, never silently split or joined.

**Spread (`...`) flattens; a bare variable nests.** Inside `[ ]`, a bare
`$var` is ONE element (it nests); `...$var` flattens that list's elements into
the new one:

```sh
xs=[1 2]
ys=[0 $xs 4]        # [0,[1,2],4]     — nests (one element)
new=[...$xs date]   # [1,2,"date"]    — flattens
both=[...$a ...$b]  # concatenates two lists
```

Collection literals are **value-position only** — an assignment RHS, the
`in`/`not in` right-hand operand, or nested inside another literal. They never
appear in a command argument (`ls [dog]` is still a glob) or a `for`-head item
(`for x in [a]` is still a word list) — see "Iteration is `$()`-only" below.
Assigning a `[`-leading glob (`logs=[0-9]*.log`) is a parse error at value
position; use `$(glob '[0-9]*.log')` if you actually want glob expansion there.

### Read access — brackets only, never dots

```sh
${u[name]}          # record key — a bareword is a LITERAL key
${u[$k]}            # dynamic key — $var is evaluated
${u["a key"]}       # quoted key (spaces / punctuation)
${xs[0]}            # list index (0-based)
${xs[-1]}           # negative index counts from the end
${xs[0:2]}          # slice — end-exclusive, yields a list
${s[0:5]}           # the same slice on a string — first five CHARACTERS
${s[-3:]}           # last three characters
${u[tags][0]}       # nested path
${#xs}   ${#u}      # length: list element count / record key count
${#u[tags]}         # length of a nested value (path-aware)
```

**Slicing a string uses the same brackets as slicing a list** — start:end,
end-exclusive, negatives counting from the end. bash's `${s:offset:length}` is
a different convention (offset-and-length rather than start-and-end), so kaish
rejects it loudly and names the bracket form to write instead. A string slices
by **characters, not bytes**, so a multi-byte character is never split. A
string is sliceable but not indexable: `${s[0]}` is an error, because an index
picks an element and a string has no elements.

A subscript that lands on a JSON **scalar** unwraps to a native value, so
comparisons and arithmetic are typed (not stringly):

```sh
c=$(fromjson '{"port":8080,"healthy":false}')
echo $(( ${c[port]} + 1 ))                       # 8081  (integer arithmetic)
[[ ${c[healthy]} == false ]] && echo "down"      # typed bool
xs=$(fromjson '[10,20,30]'); i=1; echo $(( xs[i] ))   # bare subscript reads VARIABLE i → 20
```

Inside `$(( … ))` a bare subscript is a numeric expression, so `xs[i]` reads the
**variable** `i` — the opposite of the interpolation form `${xs[i]}`, where a
bareword is a literal key. Write `${xs[$i]}` for a variable key in interpolation.

**Default with `:-`.** `${path:-default}` yields the default on **absence** — an
unset root, a missing key, an out-of-bounds index — and on an **empty** value
(JSON `null` or empty string), but never on a present-but-falsy value:

```sh
cfg=$(fromjson '{"port":9000}')
echo ${cfg[port]:-8080}       # 9000  (present)
echo ${cfg[host]:-localhost}  # localhost  (missing key → default)
echo ${cfg[flag]:-on}         # if flag is false/0/[]/{} you get that value, not "on"
echo ${X:-${Y:-fallback}}     # defaults nest — first set value wins
```

A **shape** error (integer index on a record, string key on a list, subscripting
a scalar, dotted access) stays loud even with `:-` — misuse is not absence.

Every bad access is a **loud error**, never a silent empty — dotted access
(`${u.name}` → use `[name]`), a missing record key, an out-of-bounds index, a
string key on a list, an integer index on a record, and subscripting a scalar.

### keys / values — iterate any collection

`keys` and `values` turn a collection into a list you iterate with `$(...)`.
They work on **both** shapes (the jq model):

```sh
keys $u             # record → its keys:    ["name","tags"]
values $u           # record → its values
keys $xs            # list   → its indices:  [0,1,2]
values $xs          # list   → its elements: [10,20,30]
```

### Iteration is `$()`-only

There is no word splitting, so a bare `$var`/`${...}` in a for-head is an error
(**E012**) — including a subscript access, which is still a variable reference.
Wrap the collection in `keys`/`values`:

```sh
for x in $(values $xs); do echo $x; done              # each element: 10 20 30
for i in $(keys $xs);   do echo $i; done              # each index:   0 1 2
for k in $(keys $u);    do echo "$k = ${u[$k]}"; done # key + value
for t in $(values ${u[tags]}); do echo $t; done       # nested list
```

### Membership — `in` / `not in`

The right-hand side must be a collection (a string RHS is a loud error — use
`=~` / globs / `case` for substrings):

```sh
if [[ rust in $(values ${u[tags]}) ]]; then echo "has it"; fi   # element present in a list?
if [[ name in $u ]]; then echo "has it"; fi                     # record has key?
if [[ 1 in $(keys $xs) ]]; then echo "in bounds"; fi            # index in bounds?
if [[ tmp not in $u ]]; then echo "absent"; fi                  # absent?
```

Element equality uses the same rule as `==` (a numeric bareword matches a JSON
number). Comparing a whole collection to a scalar with `==`/`!=` is a loud error
— test membership with `in`, or compare structures with `jq`.

### Shape guards — `typeof` / `[[ -list ]]` / `[[ -record ]]`

An API call sometimes returns a list, sometimes a single record — the shape
guard is the antidote: check the shape *before* committing to `keys`/`values`
or a `for` loop over it.

```sh
typeof $x            # "list" | "record" | "string" | "number" | "bool" | "null" | "bytes"
t=$(typeof $x)        # capture the type name
[[ -list $x ]]        # true iff $x is a list
[[ -record $x ]]      # true iff $x is a record

# The guard idiom:
if [[ -record $data ]]; then
  for k in $(keys $data); do echo "$k = ${data[$k]}"; done
elif [[ -list $data ]]; then
  for x in $(values $data); do echo $x; done
fi
```

`typeof` never splits int/float — both are `number`, matching jq/JSON's single
numeric type. `[[ -list ]]` / `[[ -record ]]` evaluate the operand's *value*
(like `-z`/`-n`), not a path stat (unlike `-f`/`-d`). A defined-but-wrong-shaped
value is false; a bare unset `$var` is an undefined-variable error (like
`-z`/`-n`), so a typo doesn't read as a silent false. Use them bare
(`[[ -list $data ]]`) — a quoted `"$data"` would test the collection's JSON
*string*, not its value.

### Assignment — bracket-path lvalues + `push`

The same bracket paths that read also write, in place, with **no
spaces around `=`**:

```sh
xs=[1 2 3]
xs[0]=9                     # in-bounds index update
xs[-1]=7                    # negative index works too

u={port: 8080}
u[host]=localhost           # inserts a new key
u[port]=9090                # updates an existing key

s={web: {port: 8080}}
s[web][port]=9000           # deep path
```

**No autovivification** — every intermediate segment must already exist with
the right shape; the *only* thing a path-set may create is the **final**
record key. An out-of-bounds list index, a missing intermediate key, a
scalar or undefined root, and a slice lvalue (`xs[0:2]=x`) are all loud
errors — `push` is how lists grow, and `x={}` / `x=[]` initializes an
intermediate before you subscript into it:

```sh
xs=[1 2 3]; xs[9]=x                        # error: index out of bounds
s={web: {port: 8080}}; s[api][port]=1      # error: no such key (no autoviv)
y=hi; y[0]=x                                # error: not a collection
z[0]=x                                      # error: z is not defined
```

A dotted assignment target is also rejected — kaish is brackets-only, and the
`Ident` token otherwise admits `.` for other uses (filenames):

```sh
user.email=x     # error — use `user[email]=x`
```

`push` appends to a **list** variable in place — a top-level name or a
bracket path. Like `read`/`unset`, it takes the variable **name** (bareword),
not `$name` — this is what lets it write back to the caller:

```sh
xs=[a b]
push xs c                          # xs is now [a b c] — mutated in place
push xs $rec                       # values push as typed Values, not stringified text
echo ${#xs} ${xs[-1]}              # 3 c

services={web: {tags: []}}
push services[web][tags] canary    # bracket-path target — same lvalue rules as an assignment
echo ${services[web][tags]}        # ["canary"]
```

`push` to an undefined or non-list target is a loud error, never a silent
create. A bracket-path target follows the same lvalue rules as an
assignment — no autovivification: every intermediate segment must already
exist, and the resolved leaf must be a list.

### Crossing the boundary

A collection **displays** as compact JSON (`echo $xs` → `[10,20,30]`), but it
cannot silently cross into an OS environment variable: `export CFG=$cfg` where
`$cfg` is a list/record is a loud error — serialize it first with
`export CFG=$(tojson $cfg)`. Env-prefix assignment (`FOO=bar cmd`) stays
bare-ident-only for the same reason — a subscripted target there
(`user[email]=x cmd`) is never captured as an exported, command-scoped
variable.

## Quoting

```sh
# Double quotes - interpolation works
echo "hello $NAME"
echo "line\nbreak"              # escapes: \n \t \\ \"
echo "literal \$X"              # escaped = no interpolation

# Single quotes - literal strings, no interpolation
echo 'hello $NAME'              # prints: hello $NAME

# A quote inside $( ) belongs to the substitution, at any depth
echo "$(basename "$path")"      # one word, quoted on both levels
echo "$(echo "$(date +%F)")"
```

### Word characters

A bareword or path takes ASCII letters, digits, `_`, `.`, `@`, `-`, `/`, `+`, `^`,
`~`, `%` after the first character, and **any non-ASCII character** — kaish, like
bash, never inspects word bytes for alphabetic-ness. Any script lexes
unquoted, no quoting needed. A word may also start with `%` when a letter, `_`
or `%` follows (`printf %s x`); `%` plus digits is a job spec (`wait %1`).
(ASCII punctuation outside that set is still not a word character.)

```sh
echo HEAD^2 HEAD~1 f.txt~ 9-    # complete literal words
echo 123.txt 1.2.3 true:foo a+b # complete literal words
ls 1.0*                       # glob keeps the written numeric prefix
p=~/x; echo "$p"               # assignment followed by a home-relative path
echo café
cd ~/文書
ls /tmp/日本語
echo 😁
```

**Variable names are identifiers plus emoji** — letters, digits, and `_` in any
script (Unicode [UAX #31]), and emoji. A name is spelled in whatever script you
think in:

[UAX #31]: https://www.unicode.org/reports/tr31/

```sh
café=au-lait;  echo $café       # au-lait
名前=kaish;     echo "${名前}"    # kaish
😁=grin;       echo $😁         # grin
```

### Tilde expansion

`echo ~/src` — expands to `$HOME/src`. Tilde expansion applies only to an
**unquoted** tilde-prefix written directly in the source: a bare word starting
with `~` (`~`, `~/path`, `~user`, `~user/path`), including an assignment's
value (`x=~/a`). It never applies to a quoted string, to a variable's value,
or to a command substitution's output — those are already values, not source
words, by the time kaish sees them.

```sh
echo ~/src                # /home/amy/src — unquoted, expands
echo '~/src'               # ~/src — quoted, stays literal
x='~/src'; echo "$x"       # ~/src — the value was never an unquoted word
x=~/src; echo $x           # /home/amy/src — the assignment's OWN value was unquoted
```

`~user` reads the named user's home directory from `/etc/passwd`, which
needs the `host` capability; without it, `~user` stays literal, the same as
when the string doesn't match a real user. `~` alone reads the session
`HOME` — the kernel never reads the host process's `$HOME`
(`docs/EMBEDDING.md`, "Initial Variables and Hermetic Subprocess Env"). With
no `HOME` in scope, `~`/`~/path` stays literal rather than expanding to
nothing.

`~+` and `~-` are not expanded (bash gives `$PWD` and `$OLDPWD`); write `$PWD` or `$OLDPWD`.

`echo HEAD~1 foo~bar a/~` prints those three words as written: a `~` after the first character is ordinary text. `^` is ordinary text in a word too (`HEAD^2`); `$(( ))` and `${…}` keep their own operators.

Digit-leading words containing a dash stay text, including open ranges (`9-`, `1-3,5-`) and repeated dashes (`1--`). Complete scalar numerals keep their number rules.

A heredoc body never expands `~`, even when the delimiter is unquoted and
the body otherwise interpolates — tilde expansion is a source-word operation,
and a heredoc body is never split into words.

A name holds no ASCII punctuation, even where a *word* may. The `Ident` token
admits `-`, `@`, `.`, and `#` so that words, paths, hostnames, and ids keep
them, and `echo a-b`, `ls -l`, and `my-file.txt` are unaffected — but a name
holding one cannot be read back through every spelling of a reference, so
`a-b=1` is a loud error naming the character. `$a-b` reads `$a` and then the
literal `-b`; `$a@b` is an adjacent-words error; `a:b` has no read spelling at
all. A name that binds one way and cannot be read another is a silent write,
which is the shape this rule removes. Write `a_b`, or quote the word to use it
as a literal string.

A name is **NFC-normalized**. `café` typed as `e` + a combining acute and
`café` typed as the precomposed `é` render identically, so they name one
variable — binding through one spelling and reading through the other finds the
value. Subscript keys are not normalized: a key is data you chose, and its
bytes are its own.

A name has to read as what it is, so a character that does not show itself is
refused and the error names the codepoint: whitespace such as `U+00A0`, which
makes one name look like two words; zero-width characters such as `U+200B`,
which render as nothing while naming a different variable; and bidirectional
controls such as `U+202E`, which reorder the source around them. The zero-width
joiner is the one exception, permitted between emoji because that is what fuses
two glyphs into one.

Typography and mathematics are not names either — `a->b` spelled with an arrow
character, or `a` and `b` joined by a command symbol, are errors. Quote the word
to use any of these as a literal string.

A name spelled in **two scripts** binds, and warns — `W007` on stderr, exit code
0. `PАTH=/bin`, with CYRILLIC CAPITAL LETTER A (U+0410) where Latin `A` belongs,
binds a second variable and leaves `$PATH` alone; the warning names the
character, its codepoint, and the plain spelling the name reads as. The rule is
Unicode [UAX #39]'s Highly Restrictive profile, so `café`, `переменная`, and
`変数x` stay quiet — Latin beside Japanese, Chinese, or Korean is a writing
system, not a confusable. A warning rather than an error, because only the
author knows which name they meant. Every door reports it: an assignment,
`export`, a `for` loop head, `env`, `read`, `unset`, `push`, and
`scatter --as`.

[UAX #39]: https://www.unicode.org/reports/tr39/

This is a deliberate divergence from bash, which restricts names to
`[a-zA-Z_][a-zA-Z0-9_]*`.

**Flag names stay ASCII.** `--café` is ambiguous — a flag no tool defines, or a
word you meant literally — so kaish refuses rather than guessing, and the error
says to quote it. Quoting passes it through as a literal word.

### Comments — `#` starts one only at the start of a word

```sh
echo abc#3                     # prints abc#3 — `#` is an ordinary word character
echo 2d25fb02#3                # prints 2d25fb02#3 — ids keep their #<seq>
echo https://ex.com/p#section  # prints the whole URL, fragment included
echo abc #3                    # prints abc — the space makes `#3` a comment
```

A `#` opens a comment only where a word can start: at the start of input, after
whitespace, or after an operator (`;`, `|`, `&`, `<`, `>`, `(`). Everywhere else
it is a character in the word, as it is in bash and `sh`. Put a space before `#`
to start a comment.

A `#` that can be neither — because it follows something kaish keeps as its own
word — is a lexer error, not a comment:

```sh
echo "$x#3"                    # correct — quote the whole word
echo $x#3                      # error — `#` after a variable reference
echo "$(echo a)#3"             # correct
echo $(echo a)#3               # error — `#` after a closing `)`
```

Commenting from those positions would drop the rest of the line, `;` separators
and whole commands with it, and exit 0 — a script that silently loses two
commands looks exactly like a script whose commands printed nothing. The error
names the quote fix instead.

The accept list is exactly whitespace, start of input, and `; | & < > (`. A
closing `)`, `]`, or `}` is **not** on it, so a comment glued directly to one is
an error where bash accepts it — put a space before the `#`:

```sh
case $x in a) # comment            # correct
case $x in a)# comment             # error — space before #
[[ -f f ]] # comment               # correct
cmd 2>&1 # comment                 # correct — `1` is a word character
```

`$(f)#3` is one word in bash, and a `case` pattern's `)` is not a command
substitution's. The lexer cannot tell those two `)` apart, so it refuses both
rather than guessing — the guess that admits `$(f)#3` as a comment would drop
the rest of the line, which is the defect this rule exists to close.

A name containing `#` is not a valid assignment target: `abc#3=5` is error
`E018`, because `$abc#3` would not read it back. kaish refuses to create a
variable nothing can reference.

### Backslash quoting

```sh
printf '<%s>\n' a\ b          # one literal argument: a b
printf '<%s>\n' \( \)         # literal parentheses
find . -name \*.rs            # find receives the pattern *.rs
case '*' in \*) echo hit;; esac
[[ a.b =~ ^a\.b ]]            # the escaped dot matches a literal dot
```

Outside quotes, a backslash makes the next character literal. It can join
literal text into one word. An escaped leading `~` stays literal; `~/a\ b`
still expands the unescaped `~/`. A trailing backslash is an error.
Backslash followed by a newline continues the line as before.

In `case` patterns and `[[ =~ ]]` operands, escaped characters match
literally while unescaped pattern operators keep their meaning. Quoted
`case` patterns also match literally.

An ordinary argument that mixes escapes with unquoted glob characters is
an error naming the fully quoted literal form. Write `'a *.rs'` to pass
that text. To expand a glob, write a glob without backslash quoting.
Backslashes do not join text to an unquoted expansion; see "Quote to join".
For a short flag with an escaped value, separate the flag and value:
`awk -F 'a b'`. A backslash after a combined short flag is refused.

### Quote to join

```sh
cat .git/HEAD                 # literal path: one argument
cat 2026/report               # numeric directory name: still a path
cat "$dir/HEAD"               # text joined with an expansion: quote the whole word
```

Literal paths need no quotes when their characters are allowed unquoted.
This includes `./`, `../`, dot-prefixed directories, and numeric directory
names. A slash makes the word text: `007/0644` is a path, not a number.
`HEAD:src/main.rs` is one literal argument too.

kaish does not join separate quoted strings, expansions, or adjacent text. `$VAR`,
`$(cmd)`, and globs are each their own word; to build a single word from text
plus interpolation, **quote the whole thing**:

```sh
# Correct — one word each:
"$dir/file.txt"                # path
"out-$(date +%s).log"          # filename: text + command substitution
cat "$HOME/.config/app.toml"

# Rejected — unquoted text adjacent to an expansion is a PARSE ERROR:
echo $dir/file.txt             # error: quote the whole word "$dir/file.txt"
echo /tmp/$(id -u).sock        # error: quote "/tmp/$(id -u).sock"
```

Rather than silently splat such a word into multiple arguments, kaish rejects it
at parse time with a "quote the whole word" hint — fail-loud beats wrong argv.
Literal words such as `file.txt`, `a.b.c`, `v1.2.3`, and `.git/HEAD`
need no quoting.

This is the complement of the no-word-splitting rule: kaish neither splits a
variable's value **nor** pastes neighbouring words. The "always quote
interpolated words" habit is exactly what `shellcheck --enable=all` enforces
(SC2086), so the habit transfers directly. When in doubt, quote.

## Arguments

```sh
# Positional
echo "hello" "world"

# Flags
ls -l                           # short flag
ls -la                          # combined short flags
git commit -m "message"         # short flag with value
git push --force                # long flag
curl --header "Content-Type: json"  # long flag with value
curl --header="Content-Type: json"  # long flag with value (equals form)
gcc -std=c11 -Wl,-rpath,/opt/lib x.c  # one word each: -std=c11, -Wl,-rpath,/opt/lib
sort -t, -k2,2n data.csv        # glued comma lists: -t is `,`, -k is `2,2n`
chmod +x run.sh                 # +x is a word

# Bareword key=value — accepted only by shell-assignment builtins
# (`export FOO=bar`, `alias greet='echo hi'`, `unalias`). For every
# other command, `key=value` is a regular positional bareword:
#   cat foo=bar    # opens a file named `foo=bar`, matches bash
# Use --key value for normal flag passing.
export FOO=bar
alias greet='echo hello'
```

### `--` ends the options

```sh
echo -- --flag=value            # prints --flag=value
echo -- --json hi               # prints --json hi, not JSON
grep -- -pattern file.txt       # search for a pattern starting with `-`
```

Everything after `--` is an operand, including a word shaped like a flag and
including `--json`. The value still expands: `echo -- --greeting=$USER`
prints `--greeting=` followed by the variable.

### One-word flag shapes

`-name=value` is one word when nothing separates the `=` from either side:
`pdflatex -interaction=nonstopmode`, `java -Dkey='a b'`,
`gcc -Wl,-rpath=$dir`, `-I=~/include`. The value takes what `--name=`'s
value takes — `$var`, `${var}`, `$(cmd)`, `$(( ))`, `~`, a quoted string —
and text glued after it is refused, as for `--name=`: write
`"-Dout=$dir.txt"`, not `-Dout=$dir.txt`. The command receives the one word
`-name=value`; a builtin reads it as an operand, not as the `-n` flag. With
a space, `-a = b` and `--a = b` are three words.

A `:` or `,` glued to a short flag continues the word to the next space:
`awk -F:`, `-F:a`, `-Wl,-rpath,/opt/lib`, and `-Wl,-rpath=/x` are one word
each. A builtin reads `cut -d, -f1,3` as `-d ,` and `-f 1,3`, and refuses
`ls -l,a`, where no flag before the `,` takes a value. An expansion inside
the list is refused; quote the whole word (`"-Wl,-rpath,$dir"`).

`+x` and `...` are literal words: `chmod +x run.sh`, `echo ...`. Spread
(`[...$xs]`) exists only inside a list literal.

### Builtin flags and expressions

```sh
find . -type f '(' -name '*.rs' -o -name '*.md' ')'
find . ! -name '*.log' -print
cat -A file                    # same as -vET
ls -d directory                # list the directory itself; overrides -R
grep -x 'ready' file           # match a whole line; overrides -w
find --help                    # print help and exit 0
find . -name --help            # --help is the name to match
```

`find` joins tests with `-a` (or `-and`, also implied by adjacency), `-o` (or `-or`), and `!` (or `-not`). Negation binds before AND, then OR. Quote parentheses to group tests. Tests short-circuit; each reached `-print` prints the entry once, so two reached actions print twice. Without an explicit `-print`, a matching entry prints once. An expression allows at most 256 nodes, counting tests, operators, and groups, with at most 64 nested groups or negations. Larger expressions exit 2 with a smaller-expression hint. See `help find` for the supported tests and depth options.

`cat -v` marks control bytes as `^X`, DEL as `^?`, and bytes above 127 with `M-` plus the same notation; tabs and newlines stay. `-T` marks tabs as `^I`; `-E` adds `$` before each newline and marks a preceding carriage return as `^M`. `-A` enables all three. Display modes buffer the input. `-n` numbers the marked lines; with only `-E` or `-T`, non-UTF-8 input exits 1 and names `-v` as the fix.

`NAME --help` prints builtin help to stdout and exits 0. A declared option value shaped like `--help` or `--json` remains data. Expression tools such as `test` recognize only a leading `--help`. Unsupported builtin flags exit 2 and name `help NAME` for the supported flags. A flag kaish drops on purpose names the reason and the command to run instead: `cp -p a b` prints ``cp: -p is not supported: kaish cannot copy a file's mode, owner, or times; no builtin sets them from another file. Run `cp SRC DST`; the copy gets the current time.`` See `help limits` for every such flag.

## Pipes & Redirects

```sh
tool-a | tool-b | tool-c        # pipe stdout → stdin
tool-a |
  tool-b                      # continue the pipeline on the next line
tool > file                     # redirect stdout
tool >> file                    # append stdout
tool < file                     # stdin from file
tool 2> file                    # redirect stderr
tool &> file                    # stdout + stderr
tool 2>&1                       # merge stderr into stdout
tool 1>&2                       # merge stdout into stderr
{ echo a; echo b; } > log       # redirect the whole group
while read line; do echo "$line"; done < input
cmd 2>&1 | tee log.txt          # capture both streams

# Redirects apply left to right; `2>&1` copies where stdout points then.
cmd > log.txt 2>&1              # both streams to log.txt
cmd 2>&1 > log.txt              # stderr to the old stdout, stdout to log.txt

# Targets open left to right BEFORE the command runs.
mkdir -p out; cmd > out/log.txt # correct — a redirect never creates a directory
cmd > missing-dir/log.txt       # exit 1 — cmd does not run
sort < f > f.tmp; mv f.tmp f    # correct — rewrite a file through a temp file
sort < f > f                    # error — f is both input and output

# A redirect target is a SINGLE word — quote it when it interpolates.
# Command substitution runs in the target (and in here-doc bodies).
echo hi > "$dir/out.log"        # correct
echo hi > "/tmp/$(id -u).log"   # correct — quoted text + substitution
echo hi > $(echo /tmp/x.log)    # ok — bare substitution IS the whole word
echo hi > /tmp/$(id -u).log     # parse error — bare text + substitution
cat < "$(find-config)"          # substitution in a stdin target

# Here-docs
cat <<EOF
multi-line
content here
EOF

# Here-strings — feed an expanded word (plus trailing newline) to stdin
jq -r '.name' <<< "$RESULT"     # canonical JSON field extraction
cat <<< "hello $NAME"           # interpolation works like double quotes
cat <<< 'raw $VAR'              # single quotes stay literal
```

> **Targets open before the command runs.** kaish evaluates every target
> first, then opens them left to right: `>`, `2>`, and `&>` truncate the
> file, and `>>` opens it for append, creating it if missing. If a target
> cannot open, the command does not run and exits 1; the error goes where
> stderr points at that moment (`cmd 2>&1 > /missing/f` sends it to
> stdout). A missing parent directory is an error, never created — run
> `mkdir -p` first. A mount ancestor can be visible with no real directory.
> When the backend can create that parent, the error names `mkdir -p`.
> Outside every mount, or under an immutable overlay ancestor, it names a
> writable mounted path instead, or says none is available. `cat f > f`
> empties `f`, as in bash, because `>` truncates before `cat` reads.
>
> **One file as input and output is refused.** `sort < f > f` exits 1
> with `redirect: f is both input and output (> empties it before it is
> read); write to a temp file, then mv it over f`, and `f` keeps its
> content. bash would empty `f`. `cat < f >> f` is refused too, because the
> command would read its own output without end. Paths are compared after
> symlinks and `.`/`..` resolve. A missing `<` file is not compared; it
> fails with `no such file or directory` when it opens. When both targets
> are literals, the validator reports E023 before anything runs, so
> `kaish --plan` shows it.
>
> **`>` rewrites in place; `sed -i`, `patch`, and `edit` replace.** `>`,
> `tee`, and `write` truncate the file and write into it, as bash does, so
> the file keeps its inode and its hard links. `sed -i`, `patch`, `edit`,
> and `kaish-vfs commit` write a new file beside the target and rename it over
> the old one, as GNU `sed -i` does: a crash leaves the old file or the new
> one, never a partial file. The new file keeps the old file's mode, is
> owned by the user kaish runs as, and is not shared with hard links to the
> old file. The directory must be writable; when it is not, the command
> exits 1 naming the directory, and the file keeps its content.
>
> **Captured merges follow write order.** `2>&1`, `1>&2`, and `&>` interleave
> captured stdout and stderr in the order they were produced when `StreamOrder`
> spans are present. When a spill, capture ring overflow, or non-UTF-8 stderr
> clears the spans, kaish falls back to captured stdout followed by stderr. If
> stderr has already reached a background job stream, `1>&2` keeps those bytes
> first and appends captured stdout; each byte reaches the stream once.
>
> **Known differences from bash.** bash evaluates and opens each target in
> turn; kaish evaluates all of them before opening any, so the same-file
> check sees every target. As a result:
>
> - A `$(...)` in a later target runs even when an earlier target fails
>   to open.
> - A `$(...)` in a target sees the files before any target truncates them.
> - A `$(...)` in a target writes its stderr to the command's stderr, not to
>   a `2>` to its left.
> - A `$(...)` in a target reads the stdin the command started with, not a
>   `<` to its left: `echo piped | cat < in > "out-$(cat)"` writes
>   `out-piped`. bash reads `in` there instead.
> - The same-file refusal happens before any target opens, so a `2>` to
>   its left is not opened and the error goes to stderr.
> - Hard links to one file are not detected as the same file; backends
>   expose no inode.

> **One stdin source per command.** `<`, `<<`, and `<<<` all feed stdin —
> combining two of them on the same command is a parse error (rather than
> silently taking the last one, as bash does).

> **A redirect's input belongs to its command.** `seq 1 3 | jq -c length < f`
> reads `f`, not the pipe. When the command ends, what it left unread of `f`
> is dropped, and the session's stdin is what it was before: `read x < f; cat`
> prints the session's stdin, not the rest of `f`.

> **jq is built-in.** kaish ships a native jq (jaq) in-process — no external
> binary required. The `$VAR → jq <<<` idiom replaces bash's
> `echo "$VAR" | jq` without spawning a subprocess. For structured data,
> jq is the canonical access path.

### Binding kaish variables into jq

kaish's jq speaks real jq's CLI: `--arg NAME VALUE` binds a string and
`--argjson NAME VALUE` binds a JSON value. Use `-n` / `--null-input`
when you only want the bindings (no stdin).

```sh
# Stash JSON, pick a field — no subshell, no <<<
R='{"name":"amy","id":1}'
jq -n --argjson r "$R" -r '$r.name'

# Multiple bindings, in declaration order
jq -n --arg a one --arg b two -r '$a + "-" + $b'
```

Both flags are repeatable. `--argjson` errors loudly on malformed JSON
(matching real jq).

### Read raw text with jq

```sh
printf 'a\nb\n' | jq -R .     # one JSON string per line
printf 'a\nb\n' | jq -R -s .  # one string: "a\nb\n"
jq -R length notes.txt        # file input uses the same rules
```

`-R` / `--raw-input` reads text instead of JSON. A final unterminated line
still counts; a final newline adds no empty input line. Only LF separates
lines; CR stays in the string. With `-s`, the whole input is one string,
including its newlines; empty input is `""`. Without `-s`, empty input
produces no results.

A runtime filter failure exits 1. Without `-s`, the error names its input
line; other lines still run and their output stays. `-n -R` is refused with
exit 2 because kaish jq does not provide `input`/`inputs`; use `jq -R .` or
`jq -R -s .`.

### The text boundary — one document vs. many (JSONL)

`fromjson` / `tojson` and kaish's `jq` all take **exactly one JSON document**
of text — trailing data after it is a loud error, not a silent slurp. A
stream of *many* documents (NDJSON/JSONL: an API response, a log file, kaish's
own `gather` output) needs an explicit door:

```sh
curl -s api/events.ndjson | fromjsonl | scatter -- restart ${ITEM[host]}
cat results.jsonl | fromjsonl | jq '.[] | select(.ok | not)'   # ingress: text → typed list
xs=$(fromjson '[1,2,3]'); tojsonl $xs                          # egress: list → JSONL text
```

`fromjsonl` is strictly line-oriented (one document per line, blank lines
skipped, any bad line — including a truncated trailing one — is a loud error
naming the line number); a pretty-printed multi-line document is a loud error
pointing at `fromjson` (one document) or `jq -s` (below). `tojsonl` is the
egress mirror: a list in, one compact document per line out — a record or
scalar is one document, so that's `tojson`'s job instead.

`jq -s` / `--slurp` also reads a document stream, with real jq framing (so
pretty multi-line documents are fine) and *always* wraps the result in an
array — even a single document (`printf '{"a":1}' | jq -s length` → `1`, the
array length). On the `.data` pipeline path the upstream stage has already
handed over one structured value — that's the single "document" — so `-s`
wraps *that* value in a one-element array, same as the text path
(`fromjson '{"a":1}' | jq -s length` → `1`; `... | jq -s '.[0]'` → the
original value). If plain `jq` (no `-s`) sees JSONL-shaped input, the error
names the document count and points at `fromjsonl` or `jq -s` instead of a
bare parse failure.

## Statement Chaining

```sh
cmd1 && cmd2                    # run cmd2 only if cmd1 succeeds
cmd1 || cmd2                    # run cmd2 only if cmd1 fails
mkdir /tmp/work && cd /tmp/work && echo "ready"
mkdir /tmp/work &&
  cd /tmp/work &&
  echo "ready" ||
  echo "setup failed"

! true                          # negates a pipeline's exit status: 0 → 1
! grep -q pattern file | wc -l  # binds to the WHOLE pipeline, below && / ||
! cmd1 && cmd2                  # ! binds tighter than &&: (! cmd1) && cmd2
!true                           # error — kaish needs a space: write `! true`
f() { ! cmd; }; f &             # negate inside the job, then background the call
! cmd &                         # error — kaish refuses; bash silently drops the negation here
```

A newline after `&&`, `||`, or `|` continues the command. Blank lines and
comments can appear before the next operand.
If the operator ends a heredoc introducer line, put the next operand after
the heredoc delimiter.

> **Output model:** kaish concatenates statement outputs verbatim, like bash — `printf "a"; printf "b"` and `printf "a" && printf "b"` both yield `ab`, with no separator inserted between commands. A line break appears only when a command emits its own (e.g. `echo`, which appends a trailing newline). No implicit per-statement separator is added.

Builtin lists, tables, and trees end their last text line with a newline,
so `ls dir | wc -l` counts every row. Text output keeps its written bytes.
Command substitution strips final newlines; JSON output keeps its structure.

`cat`, `head`, `tail`, `tac`, `cut`, and `file` continue after an unreadable
file, print the other files in order, name each failure on stderr, and exit
1. `sort` stops at an unreadable file with exit 2. `uniq`, `base64`, and
`xxd` accept one input file; extra file operands are refused with exit 1.
Use a redirect for output: `uniq input > output`. `head -c N a b` reads
at most N bytes from each file, including binary prefixes.

> **`!` and `set -e`:** a negated statement is exempt from errexit, whatever
> its flipped status — see "Shell Options" → "`!` and `set -e`" below for the
> assertion hazard this creates.

### Brace groups

```sh
{ echo first; echo second; }
false || { echo failed; exit 1; }
{ cd /tmp; x=2; }; echo "$x"       # cwd and variables stay set
set -e; { false && true; }; echo after
```

`{ statements; }` groups statements in the current shell. Variable, cwd, and function changes stay set. The group's last statement supplies its status; `return`, `exit`, `break`, and `continue` leave the group and reach the enclosing body. A group can be a pipeline stage or a background statement. Earlier pipeline stages are isolated; the final stage keeps the same session-state behavior as other compound statements. A compound stage buffers its output.

Under `set -e`, a failing command inside a group follows the usual errexit rules. The group adds no check of its own: `false && true` and `! true` inside a group permit the next statement. A redirect open or write failure is a failure of the redirected statement.

Redirects after a group, `if`, `for`, `while`, or `case` apply to the whole body. Targets open left to right before the body runs, even if its condition is false. Input belongs to that body and the displaced session input returns afterward. Control-flow exits and output produced before a runtime fault still finish the opened redirects. Captured stream merges preserve recorded write order; see "Pipes & Redirects".

```sh
: > log                           # create an empty file
{ x=1; :; } > log                 # a command anchors a compound redirect
cat <<EOF | while read line; do echo "$line"; done
one
two
EOF
```

A redirect on a compound with no planned command is refused with exit 2, naming a command to carry the redirect. Compound here-docs are also refused with exit 2 and a pipe hint. Both have a runtime check when validation is disabled. These are validation refusals; `plan_program` still parses and plans the source.

## Test Expressions

```sh
# File tests
[[ -f /path/file ]]             # is file
[[ -d /path/dir ]]              # is directory
[[ -e /path/any ]]              # exists
[[ -r /path/file ]]             # readable
[[ -w /path/file ]]             # writable — the mount and the mode must agree
[[ -x /path/file ]]             # executable; on a directory, searchable
[[ -L /path/link ]]             # is a symlink (alias -h); true even for a dangling link

# String tests
[[ -z $VAR ]]                   # empty
[[ -n $VAR ]]                   # non-empty

# Shape guards — see "Collections" → "Shape guards" above
[[ -list $x ]]                  # is a native list
[[ -record $x ]]                # is a native record
# Value-typed like -z/-n (not a path stat like -f/-d). Wrong shape → false;
# a bare unset $var errors (like -z), so a typo isn't silently false.

# Comparisons
[[ $X == "value" ]]             # equality
[[ $X != "other" ]]             # inequality
[[ $NUM -gt 5 ]]                # greater than
[[ $NUM -lt 10 ]]               # less than
[[ $NUM -ge 5 ]]                # greater or equal
[[ $NUM -le 10 ]]               # less or equal
[[ $filename =~ "\.rs$" ]]      # regex match (quotes allowed, unlike bash)
[[ $input !~ "^[0-9]+$" ]]      # regex not match

# Collection membership (list → element, record → key; typed equality, so
# 443 in a list matches the JSON number, not just the string "443")
if [[ banana in $fruits ]]; then echo "have one"; fi          # element in a list
if [[ name in $user ]]; then echo "known"; fi                 # key in a record
if [[ tmp not in $services ]]; then echo "not running"; fi    # negated membership
if [[ 443 in ${servers[web]} ]]; then echo "listening"; fi    # nested path as the RHS
# A scalar/string RHS is a loud error — use =~, glob ([[ $s == *sub* ]]), or
# case for substring tests; `in` is collection-only.

# Compound expressions (with short-circuit evaluation)
[[ -f file && -d dir ]]         # logical AND
[[ -z "$VAR" || -n "$DEFAULT" ]] # logical OR
[[ ! -f /tmp/lock ]]            # logical NOT

# Precedence: ! (highest) > && > ||
[[ ! -f a || -d b && -e c ]]    # parsed as: (! -f a) || ((-d b) && (-e c))
```

### The `test` command

`test EXPR` is the command form of the same conditionals — exit `0` if true, `1`
if false, `2` on a usage or type error. It is a real builtin (VFS-aware,
validated), not a shell-out to the host `/usr/bin/test`:

```sh
test -f config.toml             # file tests: -e -f -d -r -w -x -L (-h)
test -z "$out"                  # string tests: -z -n
test "$mode" = release          # equality: = == != (literal, not glob)
test "$count" -gt 0             # numeric: -eq -ne -gt -lt -ge -le
test ! -d build                 # negation: a single leading !
test -f a && test -f b          # compound: chain with shell && / ||
if test -f "$path"; then …; fi  # the usual home, an `if`/`while` condition
```

A comparison kaish cannot make is a **fault**, not a false reading, and the
three spellings — `[[ ]]`, `test`, and `(( ))` — treat one identically. Where
nothing consumes the result as a boolean, a fault is exit `2` with its message
and the script continues. Where something does — an `if`/`while` condition, a
`!`, or the **left** operand of `&&`/`||` — the statement aborts, because there
is no true or false to give it:

```sh
x=abc
test "$x" -eq 1                 # exit 2, message, execution continues
test "$x" -eq 1 || echo "no"    # aborts — it never prints "no"
if test "$x" -eq 1; then …; fi  # aborts — it never takes `else`
true && test "$x" -eq 1         # exit 2: the right operand is the chain's value
```

Reading a fault as `false` would print a conclusion drawn from a comparison
that never happened. A command that ran and *failed* is not a fault: `grep`
matching nothing still selects `else` and still drives `||`.

`test` follows `[[`'s semantics, with a few deliberate, predictable differences:

- **Numbers are kaish (JSON) numbers**, so `test 1.5 -gt 1` compares (it does not
  error the way POSIX `test` would); a non-numeric operand is a loud error.
- **No `-a` / `-o` / `\( \)`** — rejected by the validator (E020), so the
  statement does not run at all. bash overloads both spellings (`-a FILE` is a
  synonym for `-e`, `-o NAME` asks whether a shell option is on), which is
  what makes the binary form ambiguous; coreutils' own man page points at
  `&&`/`||` instead. Three of bash's operand-count rules also outrank `!`:
  `test ! = x` compares two strings, `test ! -a ""` is an AND, and
  `test ! x -o x` negates the whole expression. Compose with `&&` / `||`, or
  use `[[ ]]`. Ask about a shell option with `set -o`.
- **An operator missing its operand is a loud error** (`test -f` on its own),
  never a surprise-true — this is the one place `test` deliberately differs
  from bash, which reads `-f` as a non-empty string and returns true. kaish
  does no word splitting either, so the classic `test -n $empty` footgun can't
  arise. `test` with no operands at all is false, as in bash.
- **Richer tests stay `[[ ]]`-only**: membership (`in` / `not in`), regex
  (`=~` / `!~`), and the shape guards (`-list` / `-record`).

Prefer `[[ ]]` — it is real grammar the validator checks before runtime, carries
the richer tests, and expresses compound logic (`&&` / `||` / `!`) in one
construct. Use `test` when you want a plain command (a condition builtin, a
`&&` chain), or when the `sh` habit is faster to type. `[ expr ]` (single brackets) remains **not**
kaish syntax — `[` opens a list literal, so use `test` or `[[ ]]`.

## Control Flow

```sh
# Conditional
if CONDITION; then
    ...
elif OTHER_CONDITION; then
    ...
else
    ...
fi

# For loop
for ITEM in one two three; do
    echo $ITEM
done

# While loop
while CONDITION; do
    ...
done

# `!` negates a condition. It binds to the command that follows, so
# `! a && b` is `(! a) && b` — bash's reading.
if ! grep -q TODO notes.md; then echo "clean"; fi
while ! ping -c1 host; do sleep 1; done     # kaish has no `until`

# Case statement (patterns are glob-matched, not expanded)
case $VAR in
    hello) echo "matched hello" ;;
    *.rs) echo "Rust file" ;;
    start|run) echo "starting" ;;
    *) echo "default" ;;
esac

# Control statements
break                           # exit innermost loop
break 2                         # exit 2 levels
continue                        # skip to next iteration
return                          # return from tool
return 1                        # return with exit code
exit                            # exit script
exit 1                          # exit with code
```

### The null command — `:`

`:` does nothing and exits 0. It is another spelling of `true`, for the places a
statement is required and none is wanted:

```sh
if [[ -f log.txt ]]; then :; else touch log.txt; fi   # empty branch
: > log.txt                                           # truncate to zero bytes
```

`:` and `true` are the same command here, and nothing is lost in the aliasing.
bash classifies `:` as a POSIX *special* builtin and `true` as a regular one,
but every behavior that distinguishes them requires `set -o posix` — an
assignment prefixing a special builtin persists, and a redirection failure on
one aborts the shell. kaish has no POSIX mode and no special-builtin class, so
the distinction has nothing to attach to.

Outside a command-name position the colon is an ordinary character: `awk -F:`
and `host:8080` need no quoting, and inside brackets and braces it stays
structural (record entries `{k: v}`, slices `${s[0:5]}`, character classes).

## Command Substitution

```sh
NOW=$(date)
echo "Current time: $NOW"

RESULT=$(cat file.json | jq ".name")
```

A `$(...)` body accepts the **full statement grammar**: pipelines, `&&`/`||`
chains, `;` sequences, multi-line bodies, `#` comments, and control structures
(`if`/`for`/`while`/`case`) — quoted or unquoted, the body parses the same
way. Output accumulates across the statements (no separator inserted, like
`;`), and the body's session changes stay contained — variables, `cd`, `alias`,
function definitions (`f() { ...; }`, `source`), `kaish-ignore`, and
`kaish-output-limit` all revert when the body ends. Only the captured stdout
becomes the value:

```sh
x=$(f() { echo hi; }; f)   # x is "hi"
f                          # command not found, exit 127
```

**stderr is not captured.** A substitution's stderr joins the enclosing
statement's stderr, so a command that fails inside `$(...)` still reports why:

```sh
x=$(cat /nope)     # x is empty, $? is 1, and `cat: /nope: ...` reaches stderr
x=$(cat /nope 2>/dev/null)   # redirect inside the body suppresses it
```

This matches `sh`, where `$(...)` inherits the shell's own stderr. Only stdout
is substituted, so a message written to stderr can never contaminate the value.

```sh
HEAD=$(cd "$repo" && git rev-parse HEAD)   # && chain
BOTH=$(printf a; printf b)                 # ; sequence  → "ab"
VER=$(                                      # multi-line + comment
    grep '^version' Cargo.toml             # find the line
    | cut -d'"' -f2
)
LINES=$(for f in *.txt; do wc -l < "$f"; done)  # control structure, unquoted
```

A control structure can be one stage of a *pipeline*, in any position, inside
`$(...)` or out:

```sh
for f in a b; do echo $f; done | grep a     # compound feeds the pipe
printf "a\nb\n" | while read l; do echo "got $l"; done   # compound consumes it
echo hi | if true; then cat; fi | wc -c     # compound in the middle
```

**A compound stage buffers.** It runs to completion and its whole output goes
to the pipe at once, so `for f in $(seq 1 100000); do echo $f; done | head -n 1`
runs every iteration where `sh` would stop at the first line. The answer is the
same; the work is not. A command stage still streams.

`scatter`/`gather` cannot share a pipeline with a compound stage — that
combination exits 2 and names the condition. Run the compound on its own and
pipe its output in.

For a single interpolated loop item, write `for x in "$(echo foo)/b"; do echo "$x"; done`.
Separate loop items with whitespace. Adjacent text, quotes, and expansions are
rejected before execution; quote the whole word to join them.

### Structured Data and Newline Splitting in Command Substitution

Unlike traditional shells, kaish does **not** perform implicit *word* splitting on command substitution results — `$VAR` and `$(cmd)` carry whole strings, spaces and all. In `for`-loop iteration position, two narrower rules take over:

1. **A typed value wins.** A builtin whose output IS a value — `fromjson`, `fromjsonl`, `jq`, `keys`, `values`, `split`, `gather`, `plan`, `typeof` — carries that value through the substitution, so `$(…)` binds a record or a list and for-loops iterate its elements.
2. **Otherwise, split on newlines.** When `$(cmd)` returns text with `\n` in it, the for-loop iterates per line. Whitespace within a line is never split.

`ls`, `find`, and `glob` refuse (exit 2) rather than report a filename containing a newline as text: one newline is one path boundary, so the split would produce two paths naming no file — `for f in $(ls dir)` counted three items in a two-file directory. The error names the path and `--json`, which reads the name losslessly.

A builtin with a POSIX counterpart returns **text**, so it reads the way its POSIX self does: `y=$(cut -f2 f)` is the text `cut` printed, exactly like `y=$(awk '{print $2}' f)`. Ask for the structure with `--json` — `cut -f2 f --json` is `["b"]`. `seq`, `cut`, `find`, `glob`, and `ls` all work this way; iteration is unaffected, because the newline split does the same job.

```sh
# seq returns text — the newline split iterates over the numbers
for i in $(seq 1 5); do
    echo "Number: $i"
done

# bare glob — expands to matching files
for f in *.rs; do
    echo "File: $f"
done

# Multi-line stdout iterates per line:
for line in $(cat hosts.txt); do echo "host: $line"; done
for hash in $(git log --format=%H | head); do git show $hash; done

# echo with no newline iterates ONCE — whitespace within a line never splits:
for x in $(echo "a b c"); do
    echo "Item: $x"            # prints "Item: a b c" once
done

# Use split for whitespace/delimiter/regex splitting:
for x in $(split "a b c"); do
    echo "Item: $x"            # prints a, b, c separately
done

# jq, cut, seq, find, glob — structured data path, one iteration per element:
for name in $(echo '["alice","bob","carol"]' | jq -r '.[]'); do
    echo "Hello $name"         # 3 iterations
done
for first in $(printf 'a,1\nb,2\n' | cut -d ',' -f 1); do
    echo "Col1: $first"        # 2 iterations
done

# Quoting suppresses the newline split — same as bash's IFS= discipline:
for x in "$(printf 'a\nb\nc')"; do
    echo "$x"                  # one iteration, newlines preserved
done
```

The newline-split rule only fires in for-loop iteration position. Assignment, argv, and string interpolation always keep `$(cmd)` whole:

```sh
RESULT=$(printf 'a\nb')                 # RESULT is "a\nb" (one string)
echo "captured: $(printf 'x\ny')"       # one echo, newline preserved inline
other_cmd $(printf 'a\nb')              # one argv slot, not two
```

**Why?** Implicit *word* splitting is a major source of shell bugs and fails `shellcheck --enable=all` (SC2086/SC2046). The newline-split-in-for rule captures bash's most common line-iteration intent — `for line in $(cat file)` — without resurrecting whitespace-splitting footguns. The "$VAR with spaces just works" promise holds everywhere; line-iteration just works in the one position where it makes sense.

## String Splitting

The `split` builtin provides explicit string splitting:

```sh
# Default: split on whitespace (like Python str.split())
for word in $(split "hello world foo"); do
    echo $word
done

# Split on delimiter
for part in $(split "a:b:c" ":"); do
    echo $part
done

# Split on regex
for part in $(split "a1b2c3" -r "[0-9]"); do
    echo $part
done

# Limit number of splits
for part in $(split "a:b:c:d" ":" --limit=2); do
    echo $part  # outputs: a, b:c:d
done
```

### Migration from Traditional Shells

If you're porting scripts that rely on word splitting:

```sh
# Old: bareword splitting of a whitespace-separated variable
for i in $ITEMS; do echo $i; done                # bash: splits on IFS
# New: explicit split — kaish flags the bareword version (E012)
for i in $(split "$ITEMS"); do echo $i; done

# Old: line iteration over command output
for line in $(cat file); do echo $line; done     # bash: splits on IFS
# New: works as-is in kaish — for-loop $(cmd) splits on newlines
for line in $(cat file); do echo $line; done
```

## Arithmetic

`$(( ))` has two jobs: it reads a number written in another base, and it does
checked 64-bit integer arithmetic.

```sh
echo $((5 + 3 * 2))          # 11
echo $((10 / 3))             # 3     division drops the fraction, toward zero
echo $((-7 % 3))             # -1    remainder takes the sign of the left side
echo $((2 ** 10))            # 1024
x=$((x + 1))                 # the counter idiom; assignment stays outside
```

A result outside `-9223372036854775808..9223372036854775807` is an error,
never a wrapped number. Division by zero is an error.

### Read another base

```sh
echo $((0xff))               # 255   hex, bash spelling; 0XFF works too
echo $((16#ff))              # 255   base#digits, base 2 to 36
echo $((8#17))               # 15    octal
echo $((2#1011))             # 11    binary
echo $((36#z))               # 35    digits a-z are case-insensitive
echo $((-0xff))              # -255  the sign is an operator, before the number
```

A leading zero is not octal. `$((010))` is an error that names both fixes:
write `8#10` for octal (8) or `10` for decimal. `0b101` and `0o17` are not
kaish spellings; the error names `2#101` and `8#17`. `printf '%x'` and
`printf '%o'` format a number the other way.

The digits after `base#` may come from a variable or a command. This is the
fix for text with a leading zero, such as a month from `date`:

```sh
m=$(date +%m)                # "08" — text, a leading zero
echo $((10#$m % 12 + 1))     # 9     read as decimal; next month
echo $((8#$mode))            # a mode like 755 read as octal
echo $((2#$bits))            # a string of binary digits
```

### Variables and expansions

A variable name may omit the `$`. An integer works directly; a variable holding
`true` reads as 1 and `false` as 0; a string holding one number in any spelling
above is read as that number. A bare `true` is a variable name, not a literal —
`$(( true + 1 ))` names `true` as unset unless you set it.

```sh
count=4
echo $((count + 1))          # 5
echo $(($count + 1))         # 5
mask="0xff"
echo $((mask & 16#0f))       # 15
echo $(( $(wc -l < f) * 2 )) # a command that prints one integer is an operand
echo $(( ${limit:-0} + 1 ))  # a parameter default works inside
```

An unset or null variable is an error naming the variable — write
`${name:-0}` when zero is the right default. A float (`2.7`), a list, a
record, or text that is not one number is an error naming the variable.
`$RANDOM` and `$SECONDS` have no value in kaish; the error names the
replacement. A string is a value, never an expression: `x="1 + 2"; $((x))`
is an error — write the expression inside `$(( ))`.

### Operators

Highest precedence first. Shared operators follow C and bash; `**` follows
bash: unary operators bind before it, and it groups to the right.

| operators | meaning |
|---|---|
| `+` `-` `!` `~` (unary) | sign, logical not, bitwise not |
| `**` | power; the exponent must be 0 or greater |
| `*` `/` `%` | multiply, divide, remainder |
| `+` `-` | add, subtract |
| `<<` `>>` | shift; count 0 to 63; `>>` keeps the sign |
| `<` `<=` `>` `>=` | compare |
| `==` `!=` | compare for equality |
| `&` | bitwise and |
| `^` | bitwise xor |
| `\|` | bitwise or |
| `&&` | logical and, short-circuit |
| `\|\|` | logical or, short-circuit |
| `? :` | choose one value |

```sh
echo $((2 ** 3 ** 2))        # 512   (2 ** (3 ** 2))
echo $((-2 ** 2))            # 4     ((-2) ** 2), as in bash
echo $((1 << 2 + 1))         # 8     + binds tighter than <<, as in C
echo $((5 & 3 == 3))         # 1     == binds tighter than &, as in C
echo $((5 > 3))              # 1     comparisons return 1 or 0
echo $((a > b ? a : b))      # the larger of a and b
echo $(( (flags & 8) != 0 )) # 1 if bit 3 is set
```

Zero is false and every other value is true. `&&`, `||`, and `? :` evaluate
only the side they need; a `$(cmd)` on the skipped side does not run.

### Arithmetic as a condition

`(( expr ))` on its own is a command: it succeeds when the value is nonzero.

```sh
i=1
while (( i <= 5 )); do echo $i; i=$((i + 1)); done
if (( n % 2 == 0 )); then echo even; else echo odd; fi
```

### Not supported, and what to write

| written | error names |
|---|---|
| `$((x++))`, `$((x += 1))`, `$((x = 5))` | `x=$((x + 1))`, `x=5` — assignment stays outside |
| `$((a, b))` | one expression per `$(( ))` |
| `$((1.5))`, `$((1e3))` | arithmetic is integer-only; `jq` and `awk` do float math |
| `$((1 <<< 2))` | `<<` — `<<<` is a here-string |
| `$(( ))` | a number or an expression |
| `$((0x))`, `$((16#))` | digits after the prefix |

## Shell Options

```sh
set -e                           # exit on first error
set -o trash                     # move rm'd files to freedesktop.org Trash
set -o glob                      # enable bare glob expansion (on by default)
set -o crossmounts               # recursive walks descend into other mounts
set +o trash                     # disable trash
set +o glob                      # disable bare glob expansion
```

Environment variable `KAISH_TRASH=1` enables trash at kernel startup.

`set -o pipefail` makes a pipeline report its **rightmost** failing stage
rather than only its last stage. `cat missing | wc -l` exits 0 without it and
1 with it. `PIPESTATUS` reports every stage either way, as a list: after
`false | true`, `${PIPESTATUS[0]}` is `1`, `${PIPESTATUS[1]}` is `0`, and
`${#PIPESTATUS}` is `2`. Reading `PIPESTATUS` runs a command, and that command
replaces it — capture it first if you need it twice, which is bash's behavior
too.

### `!` and `set -e`

`!` negates a pipeline's exit status — 0 becomes 1, nonzero becomes 0 — and
the negated statement never trips `set -e`, whatever that flipped status is:

```sh
set -e
! true                            # flips to exit 1 — does not abort the script
echo reached                      # still runs
```

This follows bash exactly, and it is a hazard for a common idiom: `!` used as
an assertion does not stop a `set -e` script — the negated statement is
exempt from errexit whatever its flipped status is. `! grep -q secret f`
exits 1 when `secret` IS in `f` (the case a script wants to catch) and 0
when it is absent, but `set -e` never sees either code, so a script relying
on it to abort never does. Write the check the other way instead —
`grep -q secret f && exit 1` — so the failure `set -e` needs to see is the
one it actually gets.

`set -o <name>` / `set +o <name>` on a name kaish doesn't implement exits
**2** and names the valid set (`crossmounts`, `glob`, `output-limit[=SIZE]`,
`pipefail`, `trash`) — an unknown name is never silently ignored, because a caller that
thinks it turned something on needs to know it didn't. The name is argv the
caller can fix, so it is a usage error, not an operational 1.
`set -o approvals` and `set -o latch` — retired spellings from
the removed approval subsystem and confirmation latch — fail the same way;
they turn nothing on. `set -o output-limit=<unparseable size>` also exits 2
instead of leaving the limit unchanged. A bare unrecognized short flag
(`set -q`, `set -u`, `set -x`) is still silently ignored — bash has dozens
kaish doesn't implement, with no fixed set to check a typo against the way
`-o`'s names allow.

With `trash` enabled, `rm` snapshots the file into Trash before removing it,
and an overwrite (`cp`, `dd`, `edit`, `mv`, `patch`, `sed -i`, `tee`,
`write`) snapshots the prior content first — both are recoverable with
`kaish-trash restore`. `tee -a` append, writing a new file, and
`patch --dry-run` have no prior content to snapshot, so they never trash.

Files under 10MB and all directories go to trash (configurable via
`kaish-trash config max-size`); larger files are deleted permanently. Excluded
paths (`/tmp`, `/v/*`) bypass trash. If the trash operation fails, `rm` returns
an error — it never silently falls through to permanent delete.

**A symlink never goes to trash**: `rm` unlinks the link itself, since
trashing it would move the link's *target* to Trash, and the link is
trivially recreatable while its target may not be.

The `kaish-trash` builtin manages trashed files: `list`, `restore`, `empty`,
`config`. `kaish-trash empty --confirm` is the one operation that always asks
— it discards the recovery net itself, so a bare `kaish-trash empty` refuses
and names the flag; there is no session setting that disables the ask, and the
flag carries no token and is recorded nowhere.

When output is truncated by the limit, the result exits **3** with `did_spill: true` and `original_code` set. The spill file path is in the output. To read it in full:

```sh
set +o output-limit
cat /run/user/1000/kaish/spill/spill-xyz.txt
set -o output-limit=8K
```

## Glob Expansion

Bare glob patterns in argument positions are expanded to matching files before the command runs:

```sh
ls *.txt                        # expands to all .txt files in cwd
cat src/*.rs                    # expands to .rs files in src/
for f in *.json; do             # iterates over matching files
    jq ".name" "$f"
done
for f in **/*.rs; do            # ** recurses into subdirectories
    wc -l "$f"
done
```

Glob expansion is enabled by default (`set -o glob`). Disable it with `set +o glob` to pass patterns literally to tools (the pre-v0.4 behavior).

If a glob matches zero files, the command fails with exit code 1 rather than passing the literal pattern through. This prevents silent bugs where a typo in a pattern goes undetected.

Bare `**` already recurses (above); the `glob` builtin is the exception for
patterns, not for recursion: it consumes patterns as data, so the binder
hands them through as written — no quoting needed, and it accepts multiple
patterns. Reach for it for options like `--exclude`, or to union several
patterns in one call:

```sh
glob **/*.rs --exclude="*_test.rs"   # pattern reaches glob unexpanded
glob **/*.rs **/*.toml               # multiple patterns, deduped union
```

### Hidden files (dotfiles)

kaish follows bash's default (no `dotglob`) rule for entries whose name begins
with `.`: a leading dot is matched **only** by a pattern segment that explicitly
begins with a literal `.`. Bare wildcards never match a leading dot, and `**`
does not descend into hidden directories.

```sh
ls *                # visible entries only — .env, .github are skipped
ls .*               # the dotfiles: .env, .gitignore, …
cat .github/*       # reaches into a named dot dir (but `*` still skips .secret inside)
glob "**/.env"      # every .env, at root or under any *visible* directory
glob "**/*.rs"      # never matches .hidden.rs or files under .git/
```

The `glob` builtin's `-a`/`--hidden` flag (and any hidden-inclusive walk) acts
like `shopt -s dotglob`: bare wildcards then match dotfiles too. `find` includes
hidden entries by default.

### Recursive grep

```sh
grep -rn TODO src
grep -R -l TODO src
grep -r -m 2 TODO src
```

`grep -r` skips symlinks, devices, FIFOs and sockets found inside a directory.
`-R` reads symlinks to regular files, reports broken links, and skips linked
directories and special files. Neither mode enters a linked directory found
inside the walk. A path explicitly given as an operand is read, including a
symlink or device; an explicitly named directory is walked.

Walk and read errors name the path on stderr, retain matches from readable
files and exit 2. `-q` exits 0 on a match even after an error. A completed
search exits 0 with matches or 1 without matches. Recursive and multi-file
searches read 256 KiB chunks; `-q` and `-l` stop on the first match per file,
and `-m N` stops after N selected lines per file. Context flags do not force
full reads for `-q`, `-l` or `-c`. `-m 0` reads no file contents. Ordinary text
scanning retains the unfinished line and output results; context output,
multiline matching, explicit encoding and byte-order marks still require
whole-file buffering.

### Ignore-aware filtering (`.gitignore`, `kaish-ignore`)

The reference REPL is ignore-aware by default: interactive, `-c`, and script
modes load `.gitignore` plus a default ignore list (`.git`, `node_modules`,
`target`, `__pycache__`, `.venv`, `venv`, `dist`, `build`, `.next`) at
**Advisory** scope. "Polite" file-walking tools (`glob`, `tree`, `grep -r`,
`ls -R`) filter these out; `find` stays POSIX-unrestricted and always sees
everything. A bare embedded kernel (`transient`/`named`/`isolated`) keeps the
unfiltered default — only the reference REPL opts in.

```sh
glob '**/*.rs'                  # skips target/, .git/, etc. by default
glob '**/*.rs' --no-ignore      # this call only: no filtering
kaish-ignore clear              # this session: no filtering at all
kaish-ignore                    # show current config
```

See `help ignore` for the full `kaish-ignore` builtin (`add`/`remove`/`clear`/
`defaults`/`auto`/`scope`) and the Agent-mode Enforced scope, where `find`
filters too.

### Walks stay in one mount

A recursive walk stays in the mount where it starts. This covers `grep -r`,
`find`, `ls -R`, `tree`, the `glob` builtin, and bare-glob expansion (`**`).
The walk lists a mount point it reaches, as `find -xdev` does, but does not
descend into it. A builtin whose walk skipped mounts names them once on
stderr, after any errors, and keeps its exit status:
`grep: skipped mounts /dev /tmp /v (use --cross-mounts to enter)`. Bare-glob
expansion skips without a note. This is the reverse of GNU, where `-xdev` and
`--one-file-system` are the opt-in: crawling `/v`, `/dev`, or an embedder's
remote shares from `/` is rarely what a search of `/` wants.

```sh
grep -r TODO /                  # searches /, not /v, /dev, or /tmp
grep -r TODO /v                 # names /v: walks it and every mount under it
find / -name '*.log'            # prints /v and /tmp themselves, nothing below
echo /tmp/*.log                  # a pattern's literal directories are named too
grep -r --cross-mounts TODO /   # this call only: cross every mount
set -o crossmounts              # this session: walks cross every mount
find / -xdev -name '*.log'      # stays in its mount even under crossmounts
```

Mounts nested inside the one a walk starts in belong to it, so a walk from
`/v` also walks the mounts under `/v`. A wildcard does not name a mount:
`/v/**` walks `/v` and its nested mounts, but `/**` from `/` does not enter
`/v`. A followed symlink (`-L`-style walks) is judged by where it points. An
embedder decides which of its mounts count; see `KernelBackend::walk_boundaries`
in `docs/EMBEDDING.md`.

## Error Handling

```sh
set -e                          # exit on first error

some-command || {
    echo "Command failed"
    exit 1
}

source utils.kai                # load utilities
. config.kai                    # dot notation also works
```

## Exit Codes

```sh
grep pat file.txt               # 0 matched · 1 no match · 2 could not search
kaish -c 'grep "[cast:" f'      # 2 — the program was refused, nothing ran
```

`0` is success. Past that, kaish keeps one rule: **exit 1 is a result, exit 2 is
a mistake.**

A builtin that answers a question spends `1` on the negative answer and nothing
else. `grep` exits 1 only when it searched and matched nothing; `test` exits 1
only when the condition was false; `cmp` and `diff` exit 1 only when the inputs
differ; `read` exits 1 only at end of input, which is what ends a `while read`
loop; `glob` exits 1 only when a pattern matched no files. In those builtins
every error — an unreadable file, a missing operand, a pattern that does not
compile — exits `2`, so a caller branching on 1 never reads a broken command as
a negative answer.

```sh
printf 'a\nb\n' | while read l; do echo "$l"; done   # read's 1 ends the loop
read                                                  # 2 — no variable named
```

A builtin where `1` is free keeps the familiar split: `2` for a usage error,
`1` for an operational failure. The split follows what the caller can fix —
argv, or the world:

```sh
rm                              # 2 — missing path argument
rm missing.txt                  # 1 — the path was fine, the file was not
kaish-trash bogus               # 2 — unknown subcommand
find . -type x                  # 2 — a flag value find cannot use
```

A whole program kaish refuses exits `2`. A lex, parse, or validation failure
means no statement ran, which is the same class of mistake as bad argv:

```sh
kaish -c 'if'                   # 2 — parse error
kaish --plan 'if'               # 2 — the same source, the same code
```

**A builtin that ingests text draws the same argv-or-world line by where the
text came from, not by what's wrong with it.** Text the caller typed inline
as a positional argument is argv; data read from stdin or a file is the
world, even though a file *path* is itself an argument:

```sh
fromjson '{not json}'           # 2 — the caller typed this
echo '{not json}' | fromjson    # 1 — the pipe's content, not the invocation
jq . bad.json                   # 1 — bad.json's content, not the path argument
jq . < bad.json                 # 1 — same content, read from stdin instead
```

A jq filter is the same split one level up: a *literal* filter that cannot
compile is caught by the validator before anything runs (a program-refused
`2`, above), but a *computed* one (`jq "$expr"`) or one shadowed by an
`--arg`/`--argjson` name only fails at runtime — still argv, so still `2`,
the same rule a computed `grep` pattern follows. `--argjson NAME VALUE` with
a `VALUE` that isn't JSON is a flag value the builtin cannot use, also `2`.

`124` (timeout) and `123` (a scatter worker failed) are the documented
exceptions; see "Cancellation and Timeouts" and "散・集 (San/Shū)".

### Nonzero JSON results

```sh
echo hi --json                 # "hi\n"
grep --json nomatch file       # {"code":1,"error":""}
false --json                   # {"code":1,"error":""}
diff --json before after       # exit 1, answer under data
```

`--json` keeps successful data unwrapped. An empty success prints nothing. A nonzero formatted result is an object with `code` and `error`, including a negative answer with an empty error. Structured or binary partial results stay under `data`; text without structured data stays under `output`. The error removes one rendering newline and keeps other blank lines. Stderr still carries the same error. Check the exit code before reading the error or answer.

Only the final builtin pipeline stage is formatted; earlier stages feed streams to the next stage. Command substitution captures the formatted result. `true` and `false` honor `--json` and its disabled forms. External commands receive the flag literally. Parse/validation refusals, unresolved commands, and redirect failures before builtin dispatch do not use this formatter. An output spill happens after formatting, so exit 3 keeps the truncated preview and spill metadata; the preview may be incomplete JSON. See "Shell Options".

### Line anchors (`--hashline`)

```sh
cat --hashline main.rs                 # 1:d246:use std::io;
grep --hashline TODO src/a.rs src/b.rs # src/b.rs:12:5b0b:    // TODO: retry
grep -o --hashline main main.rs        # 3:1d48:main — the anchor names the whole line
head -n 1 main.rs --json               # [{"TEXT":"use std::io;","line":1,"hash":"d246"}]
```

`--hashline` prints each row as `LINE:HASH:TEXT`, after any file name `grep` adds. `LINE:HASH` is the anchor `edit` takes. The hash covers the line without its terminator (`\n` or `\r\n`); a lone `\r` at the end of the file is text. By default it is FNV-1a, 4 hex digits; an embedder can choose another hash. Under `--json`, the same rows carry `"hash"` beside `"line"`, and `--json` wins when both flags are given.

An anchor exists only for a line read from a named file. `cat`, `head`, `tail`, and `grep` produce them; `grep -A/-B/-C` context lines are anchored too. These exit 2 and name the form that works, because their line numbers are not lines of one file: input from stdin (`cat f | grep --hashline x`), more than one file to `cat`, `head`, or `tail` (`grep` takes several and names each), `head -c` and `tail -c`, `cat -v/-E/-T/-A`, `grep -U` (a match can span lines) and `grep --encoding` (decoded text is not the file's bytes), and any builtin whose output has no anchors (`ls --hashline`). These checks apply with `--json` too. Under `--json` a row that is not a line of one file, or a line `grep` could only decode lossily, keeps `"line"` and has no `"hash"`.


### Editing by anchor (`edit`)

```sh
cat --hashline config.toml                        # 3:a8c7:port = 8080
edit config.toml 3:a8c7 'port = 9090'             # 3:<new hash>:port = 9090
edit config.toml 3:a8c7..4:45be 'port = 9090
timeout = 60'                                     # a range; a newline in TEXT makes two lines
edit config.toml --delete 6:8d62..10:2325         # delete lines 6 to 10
edit config.toml --after 2:7f4b 'workers = 4'     # insert after line 2
edit config.toml --before 1:63d0 '# app'          # insert before line 1
edit config.toml 12:5f5e 'enabled = true' 13:fbb6 'size = 512'   # one batch
```

`edit FILE ANCHOR TEXT` replaces the anchored line, or the range `ANCHOR..ANCHOR` (both ends included), with TEXT. `--delete`, `--after`, and `--before` delete and insert. Every anchor in one call refers to the file as it was read, so line numbers do not shift between the edits of a batch. Before writing, `edit` hashes each anchored line as it is now. If any anchor no longer matches, it writes nothing, exits 1, and names each line with its current text: `line 12 changed since you read it (now: enabled = maybe); nothing was written. Read it again before editing: cat --hashline config.toml`.

TEXT is the next word after an anchor, even when it starts with `-`. `''` is one empty line, and one trailing newline does not add a line. kaish has no `$'...'` quoting; put a real newline inside the quotes. New lines use the file's line ending (`\r\n` when the file has one), and the file keeps its final newline, or lack of one.

On success, `edit` prints the new and changed lines with their new anchors, ready for the next edit. When more than 40 lines changed, it prints one summary line that names `tail -n +START --hashline FILE | head -n COUNT` instead. Deleted lines print nothing. `-q` prints nothing; `--json` gives the same rows with `line` and `hash`.

Exit 2, writing nothing: a word that is not `LINE:HASH`, an anchor without TEXT (the error names `--delete`), a range given to `--after` or `--before`, two edits that touch the same line, and an insert anchored on a line the same call deletes or replaces. Exit 1, writing nothing: a stale anchor, a missing file, or a file that is not UTF-8 text.

The write is an atomic replace, as for `sed -i` (see "Pipes & Redirects"): after a crash the file is old or new, never partial. `edit` re-reads the file just before replacing it and refuses if it changed since it was read. Under `set -o trash`, the prior content goes to the trash first.
## Background Jobs

```sh
slow-task &                     # run in background
jobs                            # list jobs
wait                            # wait for all
wait %1 %2                      # wait for specific
```

Background jobs run in an **isolated kernel fork** (`Kernel::fork()`).
The fork snapshots the parent's session state (scope, cwd, aliases, user tools)
at the moment the job is spawned. This provides two key benefits:
1. **Full Dispatch:** Background jobs can run user-defined functions, `.kai` scripts, and command substitutions in their arguments — something traditional backgrounding often limits.
2. **Isolation:** Mutations inside a background job (e.g. `VAR=new; cd /tmp`) stay within the job's fork and do **not** leak back to the parent kernel.

## Functions

Shell-style functions using positional parameters:

```sh
# POSIX-style: name() { body }
greet() {
    echo "Hello, $1!"
}
greet "Amy"  # → Hello, Amy!

# Bash-style: function name { body }
function count_args {
    echo "Got $# arguments: $@"
}
count_args a b c  # → Got 3 arguments: a b c
```

Positional parameters: `$0` (function name), `$1`-`$9` (args), `$@` (all args), `$#` (count)

Functions execute in **shared scope** (sh-compatible) — they can read and modify parent variables. Use `local` for function-local variables.

### Script Execution via PATH

Scripts with `.kai` extension can be called by name when in a `PATH` directory:

```sh
# Create a script
write "/scripts/fetch.kai" 'echo "Fetching $1..."'

# Add to PATH
PATH="/scripts:/bin"

# Call by name (without .kai extension)
fetch "example.com"  # → Fetching example.com...
```

Scripts execute in **isolated scope** (like a subshell) — they cannot access or modify parent variables.

### External Commands

When a command is not a builtin or user-defined tool, kaish searches `PATH` for an executable:

```sh
# External commands work transparently
cargo build --release
git status
npm install

# Absolute and relative paths work directly (no PATH lookup)
/bin/echo hello                    # absolute path
./myscript.sh                      # relative path
.git/hooks/pre-commit              # dot-prefixed directory
../bin/check                      # parent directory

# Virtual bin path runs builtins explicitly
/v/bin/echo hello                  # builtin via virtual path
ls /v/bin                          # list all builtins

# Pipelines work with external commands
cat file.txt | sort | uniq         # builtin | external | external
cargo test 2>&1 | grep FAILED      # external | builtin

# Format strings work (+ and - followed by non-letter are bare words)
date +%s                           # unix timestamp
date +%s%N                         # nanoseconds (%N is translated for you)
date +%Y-%m-%d                     # formatted date

# `date` follows the GNU dialect (-d, -I, -R, -r) and emits --json.
# An unknown specifier fails loud (exit 2), never panics.
date                               # Tue Nov 14 22:13:20 UTC 2023 (GNU's default)
date +%Z                           # the zone abbreviation: EST, JST, -03
date -u                            # UTC
date -I                            # ISO 8601 date (2026-06-14)
date -R                            # RFC 2822
date -d "2 days ago" +%Y-%m-%d     # relative dates
date -d "next friday"              # weekdays
date -d @1700000000                # decode an epoch (a leading @ is a bareword)
date -d "2026-06-01 -1 day"        # absolute date + offset
date --tz Asia/Tokyo               # honor an IANA timezone (also reads $TZ)
TZ=UTC0 date                       # TZ also takes :/etc/localtime, a zoneinfo
                                   # path, and a POSIX zone without DST rules
date -r file.txt                   # the file's last-modified time
date --json                        # {"iso":…,"epoch":…,"weekday":…, …}
```

**How it works:**
A command name is literal. Put a space between the command name and its
first argument; attached text cannot become a separate argument.

1. Kaish parses the command (handling quotes, variables, flags)
2. If the name contains `/`, it's used as a direct path (absolute or relative)
3. `/v/bin/name` dispatches to the builtin `name`
4. Otherwise, kaish searches `PATH` for the executable
5. Arguments are passed as a clean argv array (no shell re-parsing)
6. stdin/stdout flow correctly through pipelines

**Constraints:**
- External commands require a real filesystem working directory (not `/v/`)
- No PTY/TTY support — interactive tools like `vim` won't work
- Output is captured (not streamed) — large outputs may be truncated

**Subprocess environment (hermetic by default):**

External commands receive **only the variables kaish has marked as exported**.
The kernel does not pass through the host process's OS environment — even
`PATH` is not implicitly inherited. `export` (and the equivalent
`KernelConfig::initial_vars` on the embedder side) is the *only* way variables
reach external commands.

```sh
FOO="hello"                         # local to kaish
printenv FOO                        # → exit 1; child env has no FOO

export FOO                          # mark exported
printenv FOO                        # → "hello"
```

The bundled `kaish-repl` binary populates `initial_vars` from your shell
environment at startup, so `cargo`/`git`/`echo $PATH` work as expected
interactively. An embedder can do the same, and layer per-request `env` on top.
Embedders that want isolated execution simply leave `initial_vars` empty — see
`docs/EMBEDDING.md` for the API.

### Scope Summary

| Method | Scope | Can modify parent vars? |
|--------|-------|------------------------|
| `myfunc args` | shared | ✓ yes |
| `source script.kai` | shared | ✓ yes |
| `scriptname` (via PATH) | isolated | ✗ no |
| `cargo build` (external) | isolated | ✗ no |

## 散・集 (San/Shū) — Scatter/Gather

The kaish-native **typed parallel map** (GH #73; panel-validated 2026-07-03).
A future `xargs` builtin will own the POSIX bare-lines flavor; scatter/gather
is unapologetically structured.

```sh
# 散 (scatter) fans structured input out to workers; 集 (gather) collects
# one JSONL result record per worker, in item order, FAILURES INCLUDED:
cat hosts.txt | scatter --as H --limit 8 | ping -c1 "$H" | gather
#   {"i":0,"item":"web1","ok":true,"code":0,"out":"…","err":""}
#   {"i":1,"item":"db1","ok":false,"code":1,"out":"","err":"…"}

# ITEM is TYPED — a JSON-array element keeps its real type:
jq '.jobs' jobs.json | scatter --limit 4 \
    | deploy --id "${ITEM[id]}" --host "${ITEM[host]}" | gather

# Consume: kaish jq receives the records as ONE ARRAY — stream with .[] :
… | gather | jq -r '.[] | select(.ok) | .out'
# or iterate typed records:
for r in $(… | gather); do
  if [[ ${r[ok]} == false ]]; then retry "${r[item]}"; fi
done

… | gather --json     # one JSON array instead of JSONL
… | gather --lines    # raw successful outputs; HARD ERROR if any worker failed
```

- **Row schema**: `i`, `item` (typed), `ok`, `code`, `out` (stdout, trailing
  newline stripped), `err` (stderr, always present) on every row; `data` (the
  worker's structured output) and `timed_out:true` when present. Timeout →
  `code` 124. Read `ok`, not `code`: `code` is the worker's own, and a worker
  whose stdout is binary is `ok:false` with `code` 0.
- **Exit codes**: `0` all workers ok · `123` any worker failed (partial or
  total — the rows carry which) · `2` usage. A worker can exit `123` itself;
  `$?` cannot tell that apart from the aggregate, so read the rows —
  gather's `123` means at least one row has `ok:false`.
- **Ingress**: a JSON array fans out typed, element-by-element (`1` and `"1"`
  stay distinct); plain text is one string item per line (blank lines skipped,
  whitespace within a line never split). A single non-array object errors
  loudly with a select-the-array hint; `null` items and binary input error
  loudly. Empty input exits 0 with no rows.
- Quote `"$ITEM"` at command boundaries — a bare record at an external
  command's argv is the usual loud boundary error.

Each **scatter worker** runs in its own **parallel kernel fork**. This means
workers can run the full resolution chain: user-defined functions, `.kai`
scripts, and command substitutions in their arguments. Each worker gets its
own snapshotted scope/cwd/aliases, ensuring they don't race against each
other or the parent. A worker's `code` is its pipeline segment's last
command's exit code; all workers run to completion (gather never
short-circuits the rest on a failure).

## Cancellation and Timeouts

Kaish has a single, uniform cancellation discipline that reaches every spawned external child:

- **`timeout DURATION COMMAND`** (builtin) — runs `COMMAND` with a deadline; flags after the duration belong to `COMMAND` (`timeout 5 sh -c 'exit 3'`). On elapsed, the child's process group receives **SIGTERM**, then after `kill_grace` (default 2s) **SIGKILL**, then `timeout` returns exit code **124** (coreutils convention).
- **`scatter ... --timeout DUR ...`** — per-worker timeout. Hung workers are cancelled and their externals killed; the result row is tagged `"timed_out": true` with `code` 124.
- **`Kernel::cancel()`** (embedder API) — fires the kernel's cancellation token; running externals get SIGTERM/SIGKILL via the same path. The REPL wires this to Ctrl-C.
- **`KernelConfig::request_timeout`** (embedder default) and **`ExecuteOptions::timeout`** (per-call) — apply at the kernel-call boundary; same kill behaviour, return code 124.
- **`ExecuteOptions::cancel_token`** (per-call) — embedders can pass an externally-owned `tokio_util::sync::CancellationToken` that's *raced* against the kernel's internal token. The kernel does not retain it past the call.

Cascade rules:

- **Foreground forks** (concurrent pipeline stages, scatter workers, `$(...)` cmdsubs) inherit the parent kernel's cancellation via `fork_attached`. A parent timeout/cancel kills externals running in any stage.
- **Background `&` jobs** are *detached* — they survive parent cancellation. Signal them explicitly with `kill %N`. `kill %N` (or `kill --signal TERM/KILL/INT/HUP/QUIT %N`) stops *any* job: a job that wraps external processes is signalled via their process group(s), and a pure in-process job (e.g. `sleep &`, a kaish builtin, which has no OS process group) is stopped through its cancellation token. A non-terminating signal (`--signal STOP/CONT/USR1/…`) is delivered only to jobs that spawned real external processes; sending one to a pure-builtin job is refused (there is nothing to receive it). The bash/POSIX shorthand also works as a leading token: `kill -9 %N` (numeric) or `kill -KILL %N`/`kill -SIGKILL %N` (name — case-insensitive, `SIG` prefix optional). Only the fixed set above (`TERM KILL INT HUP QUIT STOP CONT USR1 USR2`) is recognized either way; anything else is a loud usage error naming what IS supported, never a silent fallback.

When `kill %N` targets external processes it signals their **process group**, so shell wrappers like `bash -c '...'` do not protect their grandchildren. SIGTERM-trapping processes are escalated to SIGKILL after `kill_grace`.

`kill %N` confirms the death: it waits (bounded by `kill_grace` + 3 seconds, **per target** — `kill %1 %2` can wait that long twice) for the job to actually unwind, so exit 0 means the job is dead, and the output names the terminal status (`kill: job 1 exited (killed:130)`). `kill --no-wait %N` returns as soon as the signal is dispatched. The killed job **stays in `jobs`** with status `Killed` and its result/output intact until reaped (`jobs --cleanup`, or automatically at the next REPL prompt) — so `wait %N` after a kill returns the job's result, and a second `kill %N` is a clean no-op naming the status rather than `not found`. A stopped (Ctrl-Z) job is the exception: it has no result to keep, so a terminating kill delivers the signal plus `CONT` (a suspended process cannot act on a pending signal) and untracks it.

## Virtual Filesystem

VFS mounts provide unified resource access:

```
/                  → host filesystem (Passthrough/REPL) or in-memory root (Sandboxed/isolated)
/tmp/              → real /tmp (local mount)
/v/                → in-memory scratch storage
/v/bin/            → read-only builtin listing (invocable: /v/bin/echo hi)
/v/blobs/          → in-memory blob storage
/v/jobs/<id>/      → background job state (status, command, stdout, stderr)
/dev/              → synthetic devices: /dev/null, /dev/zero, /dev/urandom, /dev/random
```

In Sandboxed and isolated (NoLocal) modes the host's real `/dev` isn't reachable,
so `/dev` is software-backed by DevFs: `/dev/null` sinks writes and reads empty,
`/dev/zero` and `/dev/urandom`/`/dev/random` are endless. The endless devices have
no whole-device read (kaish reads whole files into memory), so `cat /dev/urandom`
is a loud error — use a counted read like `head -c 32 /dev/urandom` or `dd`. In
Passthrough/REPL mode the host's real `/dev` is used.

Embedders can mount additional prefixes (e.g. `/mnt/<name>/`) via `Kernel::with_backend`.
Git is an ordinary external command (`git status`, `git log`) that runs via the
`subprocess` capability against your system `git` — there is no git builtin or VFS mount.

## Binary Data

kaish carries binary as a first-class typed value (`Value::Bytes`) that flows
through pipes intact. A bytes value **coerces to text only if it is valid UTF-8**;
otherwise an operation that requires text fails loudly rather than corrupting data.
[docs/binary-data.md](binary-data.md) is the full design writeup — this section
is the language-level summary.

```sh
# Produce bytes and copy them with explicit block sizing
dd if=/dev/urandom of=key.bin bs=16 count=1     # 16 random bytes to a file
dd if=/dev/zero of=/dev/null bs=1k count=10     # discard a measured stream

# Bridge text <-> bytes (no generic encode/decode — base64 and xxd cover it)
echo -n hello | base64                          # text -> base64
echo 'aGVsbG8=' | base64 -d                      # base64 -> bytes (quote padding '=')
printf '%s' hi | xxd                             # hex dump
xxd -r -p <<< 6869                               # hex -> bytes

# Inspect and measure
file key.bin                                     # identify type by magic bytes (content, not extension)
checksum key.bin                                 # hash arbitrary bytes
wc -c key.bin                                    # exact byte count
cmp a.bin b.bin                                  # byte-compare, early-exits on first diff
```

**Rendering at the boundary.** Bytes that aren't valid UTF-8 render as a hex dump
in the REPL and as a base64 envelope under `--json` (and any embedder's structured
output), so binary never garbles a terminal or a JSON channel.

**Text builtins refuse binary.** `grep`, `sed`, `awk`, `sort`, `cut`, `tr`, `jq`,
and the other text tools **error** on non-UTF-8 input instead of silently
replacing bytes with `U+FFFD`. The byte-aware movers (`cat`, `dd`, `base64`,
`xxd`, `checksum`, `tee`, `head -c`, `tail -c`, `cmp`, `file`) consume binary
directly. `wc -c`/`wc -l` are pure byte-level counts (exact length, raw `\n`
scan) and consume binary directly too; `wc -m`/`-w`/default need a text view
and **error** on non-UTF-8 input like the other text tools rather than
over-counting via `U+FFFD`. External commands keep binary intact in both
directions, so `curl url > out.bin` and `... | gzip` round-trip. A `< file`
redirect (or an embedder's `ExecuteOptions::with_stdin`) forwards binary intact
too — only the command actually reading it decides whether that's fine.

## What's Intentionally Missing

These bash features are omitted because they're confusing, error-prone, or ambiguous:

| Feature | Reason | ShellCheck |
|---------|--------|------------|
| Shell brace expansion `echo {a,b,c}` | Tools support globs with braces internally | SC1083 |
| Process substitution `<(cmd)` | Use temp files | — |
| Backtick substitution `` `cmd` `` | Use `$(cmd)` — a bare backtick is a lexer error, not silently accepted | SC2006 |
| Single bracket tests `[ ]` | Does not exist; use `[[ ]]` or the `test` builtin, which share one set of operators | SC2039 |
| `eval` | Explicit is better | SC2091 |

## ShellCheck Alignment

**ShellCheck cannot check a kaish script. It shaped the language; it does not
validate it.**

The Bourne-shaped core is built so the classic warnings cannot arise: word
splitting and backticks are not in the grammar. Glob expansion is on by default;
`set +o glob` turns it off.

The extensions sit outside every ShellCheck dialect. `[[ ]]` is bash (SC3010
under `sh`), here-strings `<<<` are bash (SC3011), and typed data, structured
`$()`, and collections are modeled by no dialect at all. **ShellCheck reports
nothing about these. The kaish validator is the only checker that sees them.**

The table below records which lint shaped which design decision.

| SC Code | Warning | Kaish Approach |
|---------|---------|----------------|
| SC2006 | Use `$()` instead of backticks | Backticks don't exist — the lexer rejects them with a dedicated error |
| SC2086 | Double quote to prevent word splitting | No implicit word splitting on whitespace; `$VAR` is always one value |
| SC2046 | Quote this to prevent word splitting | `$(cmd)` is one value in argv/assignment/interp; for-loop iteration splits on newlines only |
| SC2035 | Use `./*` so globs don't expand | Bare globs expand; use `set +o glob` to disable |
| SC2039 | Use `[[ ]]` in POSIX sh | `[[ ]]` is the only test form; `[ ]` and `test` are not kaish |
| SC1083 | Escape literal braces | No shell-level brace expansion |

## Beyond Bourne

| Feature | POSIX/Bourne | Kaish | Rationale |
|---------|--------------|-------|-----------|
| **Floats** | Integer only | Native `3.14` | JSON interop |
| **Booleans** | Exit codes | Native `true`/`false` | JSON interop, clearer conditions |
| **Typed params** | None | `name:string` | Tool definitions with validation |
| **Arithmetic** | `$(( ))` | `$((expr))`, `(( expr ))` | Checked 64-bit integers, bases via `0x`/`base#`, C precedence, no assignment inside |
| **Scatter/gather** | None | `散/集` | Built-in parallelism *(experimental)* |
| **VFS** | None | `/tmp/`, `/v/` | Unified resource access |
| **Pre-validation** | None | `kaish-validate` builtin | Catch errors before execution |
| **Strict validation** | Guesses | Rejects word splitting, `eval`, adjacent unquoted tokens | Agent-friendly, fail-fast |

## Known Limitations

These are documented limitations of the current implementation:

### Lexing

- **Arithmetic doesn't paste onto words** — `echo $((1+2))abc` is a loud parse
  error with a quoting hint (bash prints `3abc`; kaish never pastes adjacent
  tokens). Quote the whole word instead: `echo "$((1+2))abc"` prints `3abc`.
- **No arithmetic inside a bare `${...}`** — `${X:-$((1+2))}` is a loud error
  (`ArithmeticInVarRef`); assign the expression to a variable first
  (`N=$((expr)); ${X:-$N}`). Inside a double-quoted string the same construct
  works via string interpolation.

### Validator

- **Lexical scoping** — The validator uses static analysis with ShellCheck-like strictness. It may warn about variables that would be defined at runtime if the definition isn't lexically visible. This is intentional—better to be strict than miss errors.

### Builtins

- **`set` supports `-e`, `-o pipefail`, `-o trash`, `-o glob`, `-o crossmounts`, `-o output-limit[=SIZE]`** — Unlike bash, only these options are implemented. `set -o output-limit=8K` caps command output (see Output Size Limits); `set +o output-limit` disables it. A bare unrecognized short flag (`-u`, `-x`) is silently ignored for compatibility, but an unrecognized `-o`/`+o` name exits 2 and names the valid set instead of no-opping (see Shell Options).
- **`ls -l` and `stat` print GNU's formats for the fields a filesystem reports** — `LocalFs` reports them all on Unix. A filesystem that does not track links, blocks, owner, or group (MemoryFs, such as `/v`) prints `?` there, and `ls -l` leaves out its `total` line unless every entry reports blocks. `stat` leaves out GNU's `Device:`, `Inode:`, and `IO Block:` fields and its access, change, and birth times, and prints a link as `File: link -> target`, unquoted.
- **`TZ` with daylight-saving rules is an error** — `date`, `ls -l`, and `stat` read `TZ` as an IANA name, `:/etc/localtime`, a zoneinfo path, or a POSIX zone without rules (`UTC0`, `JST-9`). `TZ='EST5EDT,M3.2.0,M11.1.0'` exits 1 and names `America/New_York`.
- **`ps` is Linux-only** — The process listing builtin reads from `/proc` and only works on Linux systems.
- **`grep` reads GNU BRE by default, exactly as GNU grep does** — `grep 'fn consult('` matches the text `fn consult(`: bare `( ) { } | + ?` are literal, and `\(…\)`, `\|`, `\{n,m\}`, `\+`, `\?` are operators. `*` at the start of a pattern or group and `^`/`$` in the middle of a pattern are literal; every character inside `[...]` is literal, backslash included; a backslash before an ordinary character (`\d`) is that character, with GNU's `grep: warning: stray \ before d` on stderr. `grep -E` is ERE (`grep -E 'a|b'`) — the same escape table applies there too: `grep -E -o '\d' f` still matches the letter `d`, not the regex engine's own digit class, and still warns. `grep -F` is a fixed string. Two GNU behaviors the regex engine cannot reach: back-references (`\1` is refused with exit 2, in BRE and in `-E` alike, even though GNU's `-E` runs one when a group precedes it), and the longest-alternative rule for `-o` (`grep -o 'a\|ab'` prints `a` on the line `ab`; GNU prints `ab`).
- **`[[:alpha:]]` and its eleven siblings are Unicode-aware, matching GNU grep in a UTF-8 locale** — `grep -o '[[:alpha:]]' <<< 'héllo 日本語'` prints every letter, not just the ASCII ones (`grep -E` translates the same way). `[:digit:]` stays ASCII-only, as GNU's does. One gap remains: a combining mark (`e` + U+0301) is a word character for `-w`/`\w`/`\W` here (Unicode's mark property continues a word) but not for glibc's (it ends one).
- **`head`/`tail -c` counts bytes** — POSIX semantics, deliberately. A byte count can split a multi-byte UTF-8 sequence; use line-based forms (`-n`) for text.
- **`sed` is a "muscle-memory" subset, not full sed** — kaish's `sed` deliberately implements the slice of GNU/BSD (AT&T) `sed` that humans and agents actually reach for by reflex — closest in spirit to **busybox** `sed`, which is a strong influence (the supported set was [chosen from a cross-model usability panel](designing-syntax-with-llms.md)). It covers:
  - **Substitution** `s/pat/rep/[flags]` with capture groups (`\1`–`\9`, `&`) and flags `g` (global), `i`/`I` (case-insensitive), `p` (print), `m`/`M` (multiline anchors), and a numeric `N` for the Nth match (`s/x/Y/2`; combine as `Ng` for "Nth onward").
  - **Commands** `d` (delete), `p` (print), `q` (quit), `a TEXT`/`i TEXT`/`c TEXT` (append/insert/change line — the `a\TEXT`, `a TEXT`, and `aTEXT` forms all work), and `y/abc/xyz/` (transliterate).
  - **Addresses** line number `N`, last line `$`, `/regex/`, and ranges `N,M` / `/start/,/end/`.
  - **Chaining** multiple commands with `;` *or* repeated `-e` (applied in order); both forms compose into one program.
  - **Regex is GNU BRE by default, exactly as GNU sed does** — same dialect as `grep` (see the `grep` entry above): bare `( ) { } | + ?` are literal, `\(…\)` (groups), `\|` (alternation), `\{N,M\}` (intervals), and `\+`/`\?` (quantifiers) are operators, so `s/fn consult(/x/` matches the literal text and agent-idiomatic `s/cat\|dog/X/` / `s/\(a\)\(b\)/\2\1/` alternate/capture. `\n \t \r \a \f \v` are real control characters, in both dialects (unlike `grep`, which reads them as a stray backslash + the literal letter). Pass **`-E`/`-r`** for strict ERE, where the bare forms are the operators and those escapes are literal — the escape hatch for a literal `|`/`+` — and the same GNU escape table applies there too: `s/\d/X/` under `-E` still matches the literal `d`, exactly as `grep -E`'s does, unlike the regex engine's own Perl-style digit class. A pattern-side backreference (`\1` in the pattern) is still rejected in both dialects — the linear-time engine has none, though real GNU sed supports one under `-E` when a group precedes it. `awk` does **not** share this dialect: it has no BRE at all and reads gawk's ERE instead (see the `awk` entry below).
  - **In-place edit** `-i` rewrites one or more file operands instead of streaming to stdout (no operands is a loud error). It routes through the trash snapshot like `tee`/`patch`. The GNU glued backup suffix `-i.bak` is **not** supported (kaish's lexer splits it at the dot); `set -o trash` keeps a recoverable copy instead.
  - **Out of scope** (errors loudly, never half-runs): hold space (`h`/`H`/`g`/`G`/`x`), labels/branching (`b`/`t`/`:`), `w`/`r` file I/O, the `-i.bak` backup suffix, and GNU address extensions (`1~2`, `0,/re/`, `/re/,+N`). Run an external `sed` when you need those.
- **`awk` reads gawk's ERE exactly, exactly as gawk does** — awk has no BRE at all, unlike `grep`/`sed`, so this is the *opposite* reading of the same escapes: bare `( ) { } | + ?` are operators (`/(GET|POST)/`, `/a{2,5}/`), and `\( \) \{N,M\} \| \+ \?` match the literal character (`/fn consult\(/`, `gsub(/a\|b/, "X")` on the literal text `a|b`). A bare `{` is literal unless a digit follows it immediately (`/a{x}/` is literal, `/a{2}/` is the interval). `\<` `\>` `` \` `` `\'` `\y` are GNU word/buffer-boundary escapes; `\b` is a literal backspace, not a word boundary (`\y` is). `\d`/`\D` are not gawk regexp operators — the literal letter. `-F` and `-v` run through the same string-escape rules as a program string literal before the value is used, so `-F '\|'` is a literal `|`. **No back-references** (`\1`-`\9`) — the regex engine has none, and real gawk reads those as octal escapes rather than back-references anyway. **No operand `var=value` assignment** — real gawk reads `awk '{print x}' x=1 file` as an assignment that runs when gawk reaches that operand (so it can sit between file operands, setting a variable partway through); kaish reads `x=1` as a file path instead, a documented gap, not a silent stand-in for gawk's behavior.

### Execution

- **Scatter results are in item order** — The 散 (scatter) construct runs items in parallel but returns their results in the order the items were given, never the order the jobs finished. A row's position identifies its item, so a caller can zip results back to inputs without an index.
- **Redirect targets are a single word** — Command substitution *works* in redirect targets and here-doc bodies (`cmd > $(gen-path)`, `cat < $(find-cfg)`). Because the target is one word and kaish doesn't paste adjacent tokens, quote any target that mixes literal text with an expansion: `> "/tmp/$(id -u).log"`, not the unquoted `> /tmp/$(id -u).log` (which is a parse error). See [Quoting](#quoting).
- **Recursion is depth-guarded** — Command substitution (`$(...)`), shell-function calls, `.kai` script execution, and `source`/`.` all re-enter the interpreter on the native stack; a runaway or mutually recursive script (`f() { f; }; f`) hits a cap (`MAX_RECURSION_DEPTH`, 48 levels) and fails loudly with `maximum recursion depth exceeded` instead of overflowing the stack. See `docs/EMBEDDING.md` for the embedder-side stack-sizing contract.

### Performance

- **Globstar `**` can be slow** — Deep directory trees with `**/*.rs` patterns may take time due to exponential matching. Consider using more specific prefixes.

### Build/Development

- **Fuzz tests require nightly** — The fuzz testing infrastructure requires Rust nightly compiler.
