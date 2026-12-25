{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
module Main where

import Miso
import qualified Miso.Html.Element as H
import qualified Miso.Html.Event as E
import Miso.Lens

data Action = AddOne | SubtractOne
  deriving (Show, Eq)

main :: IO ()
main = startApp defaultEvents app

app :: App Int Action
app = component 0 update_ view_

update_ :: Action -> Effect context props Int Action
update_ = \case
  AddOne -> this += 1
  SubtractOne -> this -= 1

view_ :: Int -> View context props Int Action
view_ n = H.div_ []
  [ H.h1_ [] [ "\127836 my-counter" ]
  , H.button_ [ E.onClick SubtractOne ] [ "-" ]
  , text (ms n)
  , H.button_ [ E.onClick AddOne ] [ "+" ]
  ]
