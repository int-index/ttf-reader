module Codec.TTF.Reader.DSL.Alts where


(>>) :: a -> [a] -> [a]
(>>) = (:)

endAlts :: [a]
endAlts = []
