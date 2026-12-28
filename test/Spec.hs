{-# LANGUAGE OverloadedStrings #-}

import Control.Monad (unless)
import RainbowHash (mediaTypeName, mediaTypeToText, parseMediaType)

main :: IO ()
main = do
  let check label ok = unless ok (fail label)

  -- Metadata written before the switch to http-media has a space after ';'.
  let legacy = parseMediaType "text/plain; charset=utf-8"
  check "legacy metadata" $
    fmap mediaTypeName legacy == Just "text/plain"
  check "optional whitespace before charset" $
    parseMediaType "text/plain;charset=utf-8" == legacy
  check "legacy charset is preserved" $
    fmap mediaTypeToText legacy == Just "text/plain;charset=utf-8"
  check "media type without parameters" $
    fmap mediaTypeToText (parseMediaType "image/png") == Just "image/png"
  check "invalid media type" $
    parseMediaType "not-a-media-type" == Nothing

  case parseMediaType "Text/Plain; charset=utf-8; format=flowed" of
    Nothing -> fail "expected a media type with multiple parameters"
    Just mt -> do
      check "type name excludes parameters and ignores case" $
        mediaTypeName mt == "text/plain"
      check "parameters survive rendering and parsing" $
        parseMediaType (mediaTypeToText mt) == Just mt
      check "additional parameters are retained" $
        Just mt /= legacy
