# nuni/parser

Read a small language or format of your own, in [nuni](https://github.com/nuni-lang/nuni): a parser reads some text, and larger ones are made of smaller ones.

```sh
nuni add github.com/nuni-lang/parser
```

```nuni
module Main exposing (main)

import Parser exposing (Parser, Step(..))


type Expression
    = Number Int
    | Add Expression Expression


expression : Parser Expression
expression =
    do
        first <- term
        Parser.loop first
            (\left ->
                Parser.oneOf
                    [ do
                        token "+"
                        right <- term
                        Parser.succeed (Again (Add left right))
                    , Parser.succeed (Done left)
                    ]
            )


term : Parser Expression
term =
    Parser.oneOf
        [ do
            n <- Parser.int
            Parser.spaces
            Parser.succeed (Number n)
        , do
            token "("
            inner <- expression
            token ")"
            Parser.succeed inner
        ]


token : String -> Parser ()
token text =
    do
        Parser.symbol text
        Parser.spaces


value : Expression -> Int
value one =
    case one of
        Number n ->
            n

        Add left right ->
            value left + value right


answer : String -> String
answer text =
    case Parser.run expression text of
        Ok found ->
            String.fromInt (value found)

        Err error ->
            Parser.errorToString error


main : String
main =
    [ "1 + (2 + 3)", "1 + ", "(1 + 2" ] |> List.map answer |> String.join "\n"
```

```
6
line 1, column 5: expected a whole number or `(`
line 1, column 7: expected `+` or `)`
```

- **Errors say what could have been there**, at the furthest place, without anything to be done for it. `expecting` gives a part a name, `fail` and `failAt` are for reasons of your own.
- **`oneOf` does not go back by itself**: once a parser has read something, it has to be right. `try` allows it to go back.
- **No text ends the program**: what is nested too deeply is an error, and so is a repetition that would go on for ever. But `try` around what two parsers begin with can take
  very long, as it is read again at each level.
- **Speed**: a JSON file of 9.4 MB in 0.21 s, where the same with Rust's `nom` takes 0.06 s and nuni's own `Json` 0.02 s. For JSON, CSV, TOML, YAML and XML there are readers
  already.

All of it: `nuni doc Parser`.

## Status

nuni is an alpha version, so both the language and this package may change.

It is under the [MIT licence](LICENSE).
