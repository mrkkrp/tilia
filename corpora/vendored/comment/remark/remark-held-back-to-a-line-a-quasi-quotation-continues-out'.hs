{-# LANGUAGE QuasiQuotes #-}

module Press.Plate where

plate :: Text -> Text
plate title = render -- in the house style
    $ \width -> [banner|
  ${title}
|]

proof :: Text -> Text
proof title = render -- before the final run
    $ do [banner|
  ${title}
|]
