(* Tests of Kernel\HarmonicBaseline.wl: the vertices, the edges, the summaries and the comparison with the patterns. Made-up segments and rows: no data needed.
   Run: TestReport["<package>\\Tests\\HarmonicBaseline.wlt"]. The file loads the study itself if it is not loaded. *)
With[{root = If[StringQ[$TestFileName], ParentDirectory[DirectoryName[$TestFileName]], Directory[]]},
  (* the test file is read as a whole, so the symbols exist before this line runs: look for a definition, not a name *)
  If[DownValues[Evaluate[Symbol["StockAnalyzer`Studies`HarmonicBaseline`harmonicBaselineVertices"]]] === {},
    Get[FileNameJoin[{root, "Kernel", "HarmonicBaseline.wl"}]]]];

vertices = StockAnalyzer`Studies`HarmonicBaseline`harmonicBaselineVertices;
edges = StockAnalyzer`Studies`HarmonicBaseline`harmonicBaselineEdges;
compare = StockAnalyzer`Studies`HarmonicBaseline`harmonicBaselineCompare;
summary = StockAnalyzer`Studies`HarmonicBaseline`harmonicBaselineSummary;

seg[from_, to_, fromPrice_, toPrice_] := <|"FromIndex" -> from, "ToIndex" -> to, "FromPrice" -> fromPrice, "ToPrice" -> toPrice|>;
(* prices: 1: 10, 2: 20, 3: 12, 4: 18, 5: 8, 6: 15, 8: 14 ; eight candlesticks *)
segments = {seg[1, 2, 10, 20], seg[2, 3, 20, 12], seg[3, 4, 12, 18], seg[4, 5, 18, 8], seg[2, 5, 20, 8], seg[5, 6, 8, 15], seg[5, 8, 8, 14]};
candles8 = Table[<|"Date" -> DateObject[{2024, 1, i}, "Day"]|>, {i, 8}];
rows = vertices["TST", 1, DateObject[{2024, 1, 1}], 1, candles8, segments];

(* the peaks and valleys that have a leg arriving and an edge leaving the other way: 2 (peak), 3 (valley), 4 (peak), 5 (valley) *)
VerificationTest[
  Sort[Lookup[#, {"Index", "Price", "Direction"}] & /@ rows],
  {{2, 20, "Bearish"}, {3, 12, "Bullish"}, {4, 18, "Bearish"}, {5, 8, "Bullish"}}, TestID -> "the vertices that count"]

(* the longest edge by span: from 2 it is 2 -> 5 (3 candlesticks, not 2 -> 3), from 5 it is 5 -> 8 *)
VerificationTest[
  Lookup[SelectFirst[rows, #["Index"] == 5 &], {"Incoming", "Edges", "Span", "SpanBase", "PriceChange", "HeightPercent", "ToLastCandlestick"}],
  {2, 2, 3, 3, 6, 75, True}, TestID -> "the longest edge from a valley"]

VerificationTest[
  Lookup[SelectFirst[rows, #["Index"] == 2 &], {"Incoming", "Edges", "Span", "PriceChange", "HeightPercent", "ToLastCandlestick"}],
  {1, 2, 3, -12, 60, False}, TestID -> "the longest edge from a peak"]

(* the level multiplies the span; an edge that ends at the last candlestick is marked *)
VerificationTest[
  SelectFirst[vertices["TST", 1, DateObject[{2024, 1, 1}], 3, candles8, segments], #["Index"] == 5 &][[{"Group", "Span", "SpanBase"}]],
  <|"Group" -> 4, "Span" -> 3, "SpanBase" -> 12|>, TestID -> "the length in candlesticks of the base period"]

VerificationTest[
  vertices["TST", 1, DateObject[{2024, 1, 1}], 1, candles8, {}], {}, TestID -> "no segments, no vertices"]

(* a vertex with edges that leave in the same direction as the one that arrived does not count: 1 -> 2 up and 2 -> 7 up *)
VerificationTest[
  vertices["TST", 1, DateObject[{2024, 1, 1}], 1, candles8, {seg[1, 2, 10, 20], seg[2, 7, 20, 25]}], {}, TestID -> "an edge in the same direction does not count"]

(* all the edges: {level, direction, span in the base period, height in percent of the start, ends at the last candlestick} *)
VerificationTest[
  Sort[edges[1, candles8, segments]],
  Sort[{{1, 1, 1, 100, 0}, {1, -1, 1, 40, 0}, {1, 1, 1, 50, 0}, {1, -1, 1, 100 10/18, 0}, {1, -1, 3, 60, 0}, {1, 1, 1, 100 7/8, 0}, {1, 1, 3, 75, 1}}], TestID -> "all the edges"]

(* the summary of the vertices *)
VerificationTest[
  Normal[summary[rows, "By" -> {"Direction"}]][[All, {"Direction", "Count", "SpanMedian", "ShareToLast"}]],
  {<|"Direction" -> "Bearish", "Count" -> 2, "SpanMedian" -> 2, "ShareToLast" -> 0.|>, <|"Direction" -> "Bullish", "Count" -> 2, "SpanMedian" -> 2, "ShareToLast" -> 0.5|>}, TestID -> "the summary by direction"]

(* the comparison: a bullish pattern at vertex 5 (span 3, height 75) among the other bullish vertices of the cell: only vertex 3 (span 1, height 50) *)
patternRow[span_, height_, candidates_] := <|"Ticker" -> "TST", "Window" -> 1, "Level" -> 1, "Direction" -> "Bullish", "Pattern" -> "Crab", "DIndex" -> 5, "Prices" -> {10, 20, 14, 18, 8},
  "SpanBase" -> span, "HeightPercent" -> height, "CandidatesWithEdge" -> candidates|>;

VerificationTest[
  Normal[compare[{patternRow[3, 75., 1]}, rows, "MinBaseline" -> 1]][[1, {"Count", "Used", "SpanPercentile", "HeightPercentile", "SpanLow", "SpanHigh", "MatchedSpanMedian", "MatchedHeightMedian"}]],
  <|"Count" -> 1, "Used" -> 1, "SpanPercentile" -> 1., "HeightPercentile" -> 1., "SpanLow" -> 1., "SpanHigh" -> 1., "MatchedSpanMedian" -> 1, "MatchedHeightMedian" -> 50|>, TestID -> "a pattern above the others is at the top"]

(* a tie counts half, below counts 0 *)
VerificationTest[
  Normal[compare[{patternRow[1, 50., 1]}, rows, "MinBaseline" -> 1]][[1, {"SpanPercentile", "HeightPercentile"}]],
  <|"SpanPercentile" -> 0.5, "HeightPercentile" -> 0.5|>, TestID -> "a tie counts half"]

VerificationTest[
  Normal[compare[{patternRow[0, 10., 1]}, rows, "MinBaseline" -> 1]][[1, {"SpanPercentile", "HeightPercentile"}]],
  <|"SpanPercentile" -> 0., "HeightPercentile" -> 0.|>, TestID -> "a pattern below the others is at the bottom"]

(* too few other vertices: the row is counted but not used *)
VerificationTest[
  Normal[compare[{patternRow[3, 75., 1]}, rows]][[1, {"Count", "Used", "SpanPercentile"}]],
  <|"Count" -> 1, "Used" -> 0, "SpanPercentile" -> Missing[]|>, TestID -> "too few vertices to compare with"]

(* a pattern in another ticker has no cell *)
VerificationTest[
  Normal[compare[{Join[patternRow[3, 75., 1], <|"Ticker" -> "OTHER"|>]}, rows, "MinBaseline" -> 1]][[1, "Used"]], 0, TestID -> "no cell, not used"]

(* the rows with several candidates are left out of the single-candidate columns; the other columns use them all *)
VerificationTest[
  Normal[compare[{patternRow[3, 75., 1], patternRow[1, 50., 2]}, rows, "MinBaseline" -> 1, "By" -> {"Pattern"}]][[1, {"Count", "Used", "SingleCount", "SpanPercentile", "SingleSpanPercentile"}]],
  <|"Count" -> 2, "Used" -> 2, "SingleCount" -> 1, "SpanPercentile" -> 0.75, "SingleSpanPercentile" -> 1.|>, TestID -> "the single-candidate rows"]

(* the interval is a bootstrap over tickers: it stays inside the range of the values and contains the mean for equal values *)
VerificationTest[
  With[{r = Normal[compare[{patternRow[3, 75., 1], patternRow[1, 50., 1]}, rows, "MinBaseline" -> 1, "Resamples" -> 200]][[1]]},
    0. <= r["SpanLow"] <= r["SpanPercentile"] <= r["SpanHigh"] <= 1.],
  True, TestID -> "the interval contains the mean"]

(* the legs that arrive, in percent of the price of the vertex: vertex 5 (price 8) has two, 4 -> 5 (10, one candlestick) and 2 -> 5 (12, three candlesticks) *)
VerificationTest[
  Lookup[SelectFirst[rows, #["Index"] == 5 &], {"LegNearest", "LegLargest"}],
  {125, 150}, TestID -> "the nearest and the largest arriving leg"]

VerificationTest[
  Lookup[SelectFirst[rows, #["Index"] == 3 &], {"Incoming", "LegNearest", "LegLargest"}],
  {1, 200/3, 200/3}, TestID -> "a vertex with one arriving leg"]

(* matching on the leg: the pattern's leg C -> D is |8 - 18| / 8 = 125 percent; with the band 1.25 only the legs between 100 and 156.25 count, and the other bullish vertex (leg 66.7) is outside *)
VerificationTest[
  Normal[compare[{patternRow[3, 75., 1]}, rows, "MinBaseline" -> 1, "MatchOn" -> {"Ticker", "Leg"}]][[1, {"Count", "Used"}]],
  <|"Count" -> 1, "Used" -> 0|>, TestID -> "no vertex with a similar leg"]

VerificationTest[
  Normal[compare[{patternRow[3, 75., 1]}, rows, "MinBaseline" -> 1, "MatchOn" -> {"Ticker", "Leg"}, "LegBand" -> 2]][[1, {"Used", "SpanPercentile"}]],
  <|"Used" -> 1, "SpanPercentile" -> 1.|>, TestID -> "a wider band reaches the other vertex"]

(* all the tickers together: the same vertices under the ticker OTHER (spans 1 and 3 among the bullish ones, the vertex of D itself left out): the pattern (span 3) is above 1 and 1 and ties with 3 *)
VerificationTest[
  With[{both = Join[rows, Append[#, "Ticker" -> "OTHER"] & /@ rows]},
    Round[Normal[compare[{patternRow[3, 75., 1]}, both, "MinBaseline" -> 1, "MatchOn" -> {"Leg"}, "LegBand" -> 2]][[1, "SpanPercentile"]], 0.0001]],
  0.8333, TestID -> "all the tickers together"]

(* LegBy -> "Largest" uses the largest arriving leg of each vertex (vertex 3 has only one, 66.7, inside the band 62.5 - 250) *)
VerificationTest[
  Normal[compare[{patternRow[3, 75., 1]}, rows, "MinBaseline" -> 1, "MatchOn" -> {"Leg"}, "LegBy" -> "Largest", "LegBand" -> 2]][[1, "Used"]],
  1, TestID -> "the largest leg"]
