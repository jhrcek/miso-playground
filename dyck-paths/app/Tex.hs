{-# LANGUAGE OverloadedStrings #-}
-- | Maths typeset by KaTeX, through the custom element in static/tex-math.js.
module Tex (tex, texBlock) where

import Miso

-- | A formula in a line of text, in LaTeX notation.
tex :: MisoString -> View context props model action
tex s = node HTML "tex-math" [ textProp "tex" s ] []

-- | A formula on a line of its own.
texBlock :: MisoString -> View context props model action
texBlock s = node HTML "tex-math" [ textProp "tex" s, textProp "display" "block" ] []
