{-| A module doc comment.
-}
port module Main exposing (Model, Msg(..), main, send)

{- A block
   {- nested -}
   comment.
-}
import Browser
import Html exposing (Html, div, text) as H
import Json.Decode as D

-- A line comment: with -- and {" and ' in it.
type alias Model =
	{ count : Int
	, label : String
	}


type Msg
    = Increment
    | Decrement
    | ShowCount (Maybe Int)


port send : String -> Cmd msg


update : Msg -> Model -> Model
update msg model =
    case msg of
        Increment ->
            { model | count = model.count + 1 }

        Decrement ->
            let
                n =
                    model.count - 1
            in
            if n < 0 then
                { model | count = 0 }

            else
                { model | count = n }


numbers =
    [ 0, 42, 1.5, -7 ]


chars =
    [ 'a', '\n', '\\', '\u{1F600}', 'é', '\'', '"' ]


strings =
    [ "escaped: \" \\ and a tab	here"
    , """two
lines, with " and {- not a comment"""
    , "no end
