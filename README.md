# Konbine

I don't know, I sometimes say "combinator" like it's Japanese, hence the name... Or maybe "I go to the 'konbine' for tools?"

I handrolled some parser combinator primitives, because I couldn't understand why Megaparsec worked the way it did.

It is partly inspired by Tsoding's "JSON Parser 100% from scratch in Haskell" (Watch it here: https://www.youtube.com/watch?v=N9RUqGYuGfw).

`Konbine.hs` and `JsonParser.hs` all follow that video while I struggle to wrap my head around new concepts. The JSON parser part is sort of a side effect - I mainly followed along for the combinator content.

# Try out the tiny functional language!

<img width="400" height="129" alt="Demo with let polymorphism." src="https://github.com/user-attachments/assets/b95d238b-638d-4c57-ae98-6d6e824fb6dc" />

The four functions aren't supported. But simply functions are...

1. Clone this repository locally.
2. Boot up GHCi via Cabal, then load the mini type inference REPL in GHCi:

```
cabal repl
```
```
ghci> :l HM/Main.hs
...
ghci> main
>> (<- If you see this sign, it's done!)
```

3. Start playing around, or try out a few examples!
```
>> :examples

Try:
  :examples I / :examples K / :examples ChurchTwo
  / :examples LetPoly / :examples Y / :examples W.

```
---

With `Konbine.hs` I then further made a tiny parser, and played around with HM type inference - namely implementing Robinson's unification algorithm, then Algorithm W and M.
Following this: https://steshaw.org/hm/hindley-milner.pdf (only covers Algorithm W, for some reason) and this: https://www.youtube.com/watch?v=gad3K2feDO4&list=PLoyEIY-nZq_uipRkxG79uzAgfqDuHzot-&index=30 (for the Algorithm M readthrough, skipping the later videos because TypeScript confused me downstream)
