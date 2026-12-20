# Konbine

(***Current progress: backfilling tests, writing a top-level for the mini language!***)

I don't know, I sometimes say "combinator" like it's Japanese, hence the name... Or maybe "I go to the 'konbine' for tools?"

I handrolled some parser combinator primitives, because I couldn't understand why Megaparsec worked the way it did.

It is partly inspired by Tsoding's "JSON Parser 100% from scratch in Haskell" (Watch it here: https://www.youtube.com/watch?v=N9RUqGYuGfw).

`Konbine.hs` and `JsonParser.hs` all follow that video while I struggle to wrap my head around new concepts. The JSON parser part is sort of a side effect - I mainly followed along for the combinator content.

Then with `Konbine.hs` I made a tiny lambda calculus parser (check out `HM/`), and play around with HM type inference - namely implementing Robinson's unification algorithm, then Algorithm W and M.
Following this: https://steshaw.org/hm/hindley-milner.pdf (only covers Algorithm W, for some reason) and this: https://www.youtube.com/watch?v=gad3K2feDO4&list=PLoyEIY-nZq_uipRkxG79uzAgfqDuHzot-&index=30 (for the Algorithm M readthrough, skipping the later videos because TypeScript confused me downstream)
