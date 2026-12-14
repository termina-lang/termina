module Utils.Printer where

import Prettyprinter.Render.Terminal
import qualified Data.Text as T
import Prettyprinter

type DocStyle = Doc AnsiStyle

render :: DocStyle -> T.Text
render = renderStrict . layoutSmart defaultLayoutOptions

unboundedRender :: DocStyle -> T.Text
unboundedRender = renderStrict . layoutSmart (LayoutOptions Unbounded)

-- | Parameters in parentheses, filled up to the width of the line and aligned
-- after the parenthesis on the lines below.
filledParams :: [DocStyle] -> DocStyle
filledParams = parens . align . fillSep . punctuate comma

class ShowText a where
    showText :: a -> T.Text