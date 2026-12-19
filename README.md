# Konbine

(***Current progress: HM type inference - Algorithm W***)

I don't know, I sometimes say "combinator" like it's Japanese, hence the name... Or maybe "I go to the 'konbine' for tools?"

I handrolled some parser combinator primitives, because I couldn't understand why Megaparsec worked the way it did.

It is partly inspired by Tsoding's "JSON Parser 100% from scratch in Haskell" (Watch it here: https://www.youtube.com/watch?v=N9RUqGYuGfw).

`Konbine.hs` and `JsonParser.hs` all follow that video while I struggle to wrap my head around new concepts. The JSON parser part is sort of a side effect - I mainly followed along for the combinator content.

Then with `Konbine.hs` I made a tiny lambda calculus parser (check out `HM/`), and play around with HM type inference - namely implementing Robinson's unification algorithm, then Algorithm W and M.
Following this: https://steshaw.org/hm/hindley-milner.pdf
