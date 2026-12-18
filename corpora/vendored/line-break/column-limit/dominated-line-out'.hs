-- A line dominated by a fragment of 70% of the column limit or more stays
-- as it is, however far it runs past the limit: breaking it would leave
-- the fragment as wide on a line of its own.
module Loom.Report where

warp loom = reportLine "the warp threads are under tension and ready for the shuttle" loom

weft loom = describe $ "the weft is woven from the left selvedge to the right one" <> show loom

spec = it "keeps the selvedge straight when the tension changes between two passes" $ do
    weave loom
    check loom

shuttle = Loom.Machinery.Shuttle.Configuration.defaultShuttleConfigurationForWideLooms 4

threads loom =
    tie
        (bind (edgeThreads loom) (selvedgeWidth loom) (selvedgeTension loom))
        "short"
