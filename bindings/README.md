# Binding documentation

The JSON files in this directory connect model-language names and arguments to their implementations.
They also supply reference documentation for terminal help and the website. Changes should keep the
binding, implementation, and documentation consistent.

## Audience and purpose

Write accurate, useful reference documentation for an intelligent non-specialist or semi-specialist.
Readers should understand what a binding does, what its arguments control, and the details needed to
use it or interpret its results. Entries may assume relevant background: they are not tutorials or
introductions to statistics, phylogenetics, or the programming language.

Terse does not mean unexplained. Keep technical details that describe the particular binding, and
give enough context to make them understandable. An entry need not explain every concept it uses.

## Reviewing a binding

Read the implementation as well as the JSON. Check that the call, imports, argument types, defaults,
and examples agree with the intended behavior. Identify actual functional errors separately from
documentation gaps and possible cleanup. An unusual implementation choice may be intentional; an
unused-looking argument may be needed to satisfy a common interface.

For a published model, check what this implementation actually shares with the paper. Differences
such as Gamma versus freely estimated rate categories, Bayesian versus likelihood-ratio testing, or
fixed versus estimated frequencies can matter to users. A citation can acknowledge an application or
method without attributing invention of the underlying mathematical model.

## Writing an entry

### Main description

Begin with the purpose. For a model, identify the biological process or variation it represents.
For a simple function, one sentence may suffice. Follow with behavior that matters to using the
binding or interpreting its output.

Preserve useful existing explanations. Correct inaccurate passages and add missing information
where it belongs. Prefer focused edits to a complete rewrite. If a recent expansion made a passage
worse, returning to its original wording may be the clearest improvement.

Do not repeat general background in every entry. Type-variable explanations, language syntax lessons,
and introductions to probability or phylogenetics usually belong elsewhere. Model-specific details
such as how a null model treats a selection category can still be essential reference information.

The argument display already gives default values and priors.  The main description should generally
discuss the function, model or distribution in view, not its default values or priors unless it
changes how readers should use the binding or interpret a result. For example, if default arguments
differ from conventions or if default priors let readers interpret posterior odds as a Bayes factor.

### Arguments

Describe what each argument means or controls. Use meaningful labels rather than phrases such as
"the additional category" or "the first two categories" that require the reader to reconstruct a
scheme described elsewhere. Terminal help presents arguments before the main description.

Not every argument needs descriptive prose. For a simple operation such as `exp(x)`, the signature
and main description may already explain everything useful. "The operand" would add little.

Include domain information when it resolves a plausible ambiguity or identifies a surprising
boundary. For example:

- Probabilities summing to one differ from relative weights normalized automatically by the function.
- Mean indel length is measured in alignment symbols and must be at least one.
- "Number of categories" usually does not need the additional phrase "must be positive."

Distinguish the mathematical domain, supported behavior, and validation performed by the software.
Documenting a requirement does not establish that invalid values produce a helpful error message.

### Precision and terminology

Describe the implementation, including important defaults and differences from related bindings.
Do not repeat defaults in the prose merely because they appear in the signature or argument display.
Keep explanations near the claims they qualify when separating them would mislead the reader.

Use terminology that respects the relationships between concepts. For example, "triplet alphabet,
including a codon alphabet" makes inclusion explicit without suggesting that the two are disjoint.

Clear, substantive claims should be supported, not automatically weakened. If a claim appears
questionable, examine its evidence before proposing a correction. Conversely, do not infer behavior
from the binding's name, a related model, or another language's implementation.

### Examples and related entries

Use small examples that demonstrate ordinary use or a non-obvious behavior. Prefer examples that
work as written, including valid comment syntax such as `#`. An example and its expected result can
often replace a paragraph explaining basic syntax. Avoid turning examples into a tutorial sequence.

Related-entry links can point readers to alternatives and supporting concepts without duplicating
their documentation.

### Choosing “See also” links

Use the `see` list to help readers follow up on the binding they are reading. Choose and order links
using the following criteria, from highest to lowest priority. When several criteria apply to a link,
use the highest one.

1. Explain part of this binding’s functionality. Link to another binding when this entry refers to it to
explain how the current binding works or how to use it. For example, `LG_freq` explains how to use `LG` with
the published amino-acid frequencies. An incidental appearance in an example carries little weight. The
`sample` example could use many distributions in place of `UniformInt`.

2. Answer the reader’s next question. Prefer links that answer a specific question prompted by the entry.
For example, `x3` uses the same nucleotide model at all three positions. A reader who wants a different 
model at each position can follow `x3x3`.

3. Link back from a related entry. When another binding refers to this one, consider whether readers would 
benefit from following that relationship in reverse. A binding used by many others can be selective about
which ones it links back to.

4. Help readers discover a closely related topic. Include a close alternative or companion that readers might
not know to look for. Prefer one that introduces a distinct choice, especially when several candidates
would serve much the same purpose.

5. Once a list has around three to five entries, be selective about adding lower-priority links. A short,
recognizable family of alternatives can justify a longer list when readers can scan it as a group. A simple
binding may need only one link, or none.

Note that the `see` links are intended to explain the binding itself, as opposed to merely its default
arguments or priors.

## Checking a revision

Read each complete revised entry, including its argument descriptions and examples. Check accuracy,
coherence, repetition, and whether the amount of explanation fits its purpose. A useful question is:
"Does this sentence help the reader use or interpret this particular binding?"

When assessing changes to the text, identify what points the origina text intended to make, and whether
these points have been accidentially lost.  If so, rewrite the changes more carefully so that original
points are not lost unintentionally or changed without a reason.

Validate the JSON and inspect both terminal help and generated website documentation. Exercise new
or changed examples in the appropriate alphabet and model context. Keep testing proportionate to
the change and use existing coverage where it is sufficient.

The website reference generator is `doc/generate-reference.py`. Terminal help is available through
`bali-phy help NAME`. Rendering checks do not by themselves authorize publishing website changes.

## Computed reports and the binding result

A pure binding can refer to `@result` in a `computed` expression. This is the value returned by its
`call`, shared with the caller rather than constructed again. For example:

```json
"computed": [
    {"name": "eqFrequencies", "value": "labelledEqFrequencies(@result)"}
]
```

Computed fields may refer to earlier computed fields. Constructor prerequisites are emitted first;
reports that depend directly or indirectly on `@result` follow the shared result. The constructor,
argument defaults, and argument alphabet expressions must not depend on `@result`, including through
computed fields. This deliberately excludes recursive construction even when Haskell laziness could
make a particular recursive definition work. Result references are not supported for bindings with
`perform: true`, or in `reported_value`. The name `result` is reserved for this purpose.

Using `@result` does not suppress argument or hyperparameter logging. Prefer existing named-map
argument reports when they already describe the desired quantity; computed reports are useful for
derived quantities such as equilibrium frequencies and flux in a non-reversible model.

## Substitution-model state names

Substitution models retain an ordered vector of String state names separately from the observable
alphabet and the state-to-letter mapping. `stateNames(model)` returns these names in matrix order.
Ordinary models use alphabet symbols. Modulation prefixes each component's names with its one-based
regime index; Tuffley–Steel uses `OFF:` and `ON:`. Nested constructions retain existing prefixes.
Names follow state identities and are preserved by operations such as scaling and changing root
frequencies. A constructor supplying names must provide a unique name for each matrix row.

`nonEq` uses the submodel's names both to define its default Dirichlet key set and to order a supplied
frequency map. Named frequency reports describe individual CTMC states, including hidden states;
they do not sum frequencies over states emitting the same observable letter.
