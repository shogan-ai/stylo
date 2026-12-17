# The design

Stylo formats OCaml code by
1. parsing its input into a Concrete Syntax Tree.
   Which is roughly the compiler's Parsetree, with extra constructors to keep
   all the information the compiler discards (e.g. the presence of parentheses)
2. pretty printing this CST.
   A good introduction to the design of the pretty printing engine used by stylo is [Wadler's paper](https://homepages.inf.ed.ac.uk/wadler/papers/prettier/prettier.pdf).
   N.B. OCaml's standard implementation is of this model [PPrint](https://github.com/fpottier/pprint).

## Pretty printing comments

Comments in OCaml can appear in between two tokens, and are usually not stored
in the AST.

In stylo we leverage the algebraic/concatenative structure of the documents
built by the pretty printer to handle comments.

A key observation is that the leaves of a our documents are either a whitespace
or a string corresponding to a token in the source.
So, if we were to do a left-handed DFS traversal of our document, collecting the
non-whitespace leaves, we'd end up with a list matching the list of tokens as
produced by the lexer.

So in stylo, we build a document using only the CST, without any comments. And
then we traverse that document in sync with the list of tokens (comments
included) as produced by the lexer, and simply insert new nodes in the document
whenever we encounter a comment in the token stream.

This has the nice property of keeping comments in the same relative position in
the output as in the input, that is between the same two tokens.

Further reading:
- the above only explains how to print comments, not how to "pretty" print.
  Refer to the comments in [`Comments.Insert`](./lib/comments/insert.ml)
  for details regarding spacing and layout.
- the above is simplistic and can lead to a combinatorial explosion in presence
  of PPrint's [`ifflat`](https://cambium.inria.fr/~fpottier/pprint/doc/pprint/PPrint/index.html#val-ifflat) operator.
  See the comments in [`lib/document/`](./lib/document/document.ml) for more details.

## Code style normalisation

By normalisation we mean: taking away the choice between the different but semantically equivalent syntaxes available to users, and consolidating around one of the options for each choice/context.

With an expressive/complete enough CST, normalisations should be expressible as
functions mapping a CST value to another.

However, given our handling of comments, stopping there would break the
correspondance between our document and the input's token stream (as indeed the
normalisation breaks the correspondance between the CST and the token stream).

To retain that correspondance, we require our CST mappers to also map the
underlying portion of the token stream (the relevant code is in
[`normalize`](./normalize)).
To facilitate that rewrite, the attaches to each CST node the list of tokens it
"consumed" to produce that particular node, and the tokens used to produce the
node's children are represented using [`Tokens.Child_node`](lib/parsing/tokens.ml).

For comment's insertion purposes instead of using the input tokens, we just
flatten / stitch back together these token lists which we retrieve from the
(potentially rewritten) CST.

## Guidelines for changing layouts

### A comment can appear between any two tokens

Don't join tokens with a bare `nbsp` (`a ^^ nbsp ^^ b`). It looks right as long
as there's no comment between `a` and `b`, but when there is one:
- the comment and the whitespace around it are inserted by the generic code in
  [`Comments.Insert`](./lib/comments/insert.ml), which knows nothing about the
  layout you had in mind. The comment, or what follows it, can end up in an
  unexpected place or with the wrong indentation;
- the output can be unstable: it changes again when formatted a second time.

For instance, package types used to be printed with
`S.lparen ^^ module_ ^^ nbsp ^^ Module_type.pp mty ^^ S.rparen`. Here is what
happened when formatting the following, with a width of 24:
```ocaml
type t = (module (* some comment *) S)
```
`(module (* some comment *)` is 26 columns wide, so it can't fit on one line. The
code inserting comments added a line break before the comment, but the `nbsp`
doesn't allow one after it, so `S` was stuck to the comment:
```ocaml
type t =
  (module
  (* some comment *) S)
```
Now the comment isn't on the same line as `module` anymore, so the lexer doesn't
attach it to the same token as the first time. Formatting that output again gave
a different result:
```ocaml
type t =
  (module (* some
       comment *)
    S)
```
With `Preceeding` (see below), the last version is printed right away, and
doesn't change when formatted again.

Even without comments, a `nbsp` removes a place where the line could be broken
(see the next section).

Most of the time what you want is a `group` or a `flow`, with regular breaks. If
you do want a `nbsp`, then be explicit about what happens to comments. The
correct way to do that is usually to go through
[`Preceeding`](./lib/styles/janestreet/printing/preceeding.mli):
```ocaml
let a = Preceeding.spaced a in
fst (Preceeding.group_with (Some a) b)
```
Without comments, `a` and `b` are separated by a `nbsp`. Otherwise the comments
are printed right after `a`, and are separated from `b` by `after_comments` (by
default `break 1`). When `b` has its own printing function, pass it the
`Preceeding.t` (most of them take a `?preceeding` argument) rather than calling
`group_with` yourself.

Similarly, closing delimiters and separators which stick to what precedes them
should go through `hugging`.

### Every long construct needs somewhere to break

Before removing a break, or replacing it with a `nbsp`, check what the construct
looks like when it doesn't fit on the line.

### Use groups first

Breaks that should change together go in the same group, the others get their
own. Only use flatness trackers, vanishing whitespace or `hardline` if the layout
can't be expressed with nested groups. Don't inspect or rewrite a document after
building it.

### Fix problems where they come from

A layout issue in one construct belongs in
[`print.ml`](./lib/styles/janestreet/printing/print.ml). Only change the lexer,
the insertion of comments or the document printer if the new rule holds for every
construct, and not just for a specific list of tokens.

### The output is also an input

A comment must be attached to the same token when the output is formatted again.
If you change where newlines or blank lines go around comments, check that the
lexer agrees.

### Test what's around the layout too

Besides the layout itself, test:
- a comment in each gap between two tokens: a short one, one that doesn't fit on
  the line, and one on its own line;
- widths just below, at, and just above the limit;
- the construct after tokens such as `[`, `::` or `(`.

Add these tests to `test/layout` in a commit before the change, so that its diff
shows the effect of the change. If you can't fix an instability or an AST change,
add a minimal example to `test/correctness-checks/failing`.

Keep one layout change per commit.
