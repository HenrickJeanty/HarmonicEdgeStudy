(* Tests of harmonicStatisticsRows and harmonicStatisticsSummary (Kernel\HarmonicStatistics.wl). Made-up completions and rows: no data needed.
   Run: TestReport["<package>\\Tests\\HarmonicStatistics.wlt"]. The file loads the study itself if it is not loaded. *)
With[{root = If[StringQ[$TestFileName], ParentDirectory[DirectoryName[$TestFileName]], Directory[]]},
  (* the test file is read as a whole, so the symbols exist before this line runs: look for a definition, not a name *)
  If[DownValues[Evaluate[Symbol["StockAnalyzer`Studies`HarmonicStatistics`harmonicStatisticsRows"]]] === {},
    Get[FileNameJoin[{root, "Kernel", "HarmonicStatistics.wl"}]]]];

rowsOf = StockAnalyzer`Studies`HarmonicStatistics`harmonicStatisticsRows;
summary = StockAnalyzer`Studies`HarmonicStatistics`harmonicStatisticsSummary;

(* a completed crab as findHarmonicCompletions gives it: D = 7 (price 6), the leg C -> D from 18 to 6, the longest edge from D to candlestick 9 (price 12) *)
completion = <|"Pattern" -> "Crab", "Direction" -> "Bullish", "Indices" -> {1, 2, 3, 4, 7}, "Prices" -> {10, 20, 14, 18, 6}, "DIndex" -> 7, "CompletionIndex" -> 8,
  "Candidates" -> 3, "CandidatesWithEdge" -> 1, "ReversalEdges" -> 2, "LongestEdge" -> <|"FromIndex" -> 7, "ToIndex" -> 9, "Span" -> 2, "PriceChange" -> 6, "ToPrice" -> 12|>|>;
candles10 = Table[<|"Date" -> DateObject[{2024, 1, i}, "Day"]|>, {i, 10}];

(* the row: the length (also in candlesticks of the base period) and the height of the longest edge from D *)
VerificationTest[
  With[{r = First[rowsOf["TST", 1, DateObject[{2024, 1, 1}], 2, candles10, {completion}]]},
    Lookup[r, {"Ticker", "Window", "Level", "Group", "Candlesticks", "Pattern", "DIndex", "CompletionIndex", "Span", "SpanBase", "PriceChange", "HeightPercent", "HeightOverLastLeg", "ToLastCandlestick"}]],
  {"TST", 1, 2, 2, 10, "Crab", 7, 8, 2, 4, 6, 100, 1/2, False}, TestID -> "the row of a completed pattern"]

VerificationTest[
  First[rowsOf["TST", 1, DateObject[{2024, 1, 1}], 2, candles10, {completion}]]["DDate"], DateObject[{2024, 1, 7}, "Day"], TestID -> "the date of D"]

(* level 3: a candlestick of the level is 4 candlesticks of the base period *)
VerificationTest[
  With[{r = First[rowsOf["TST", 1, DateObject[{2024, 1, 1}], 3, candles10, {completion}]]}, {r["Group"], r["SpanBase"]}], {4, 8}, TestID -> "the length in candlesticks of the base period"]

(* an edge that ends at the last candlestick of the data *)
VerificationTest[
  First[rowsOf["TST", 1, DateObject[{2024, 1, 1}], 1, Take[candles10, 9], {completion}]]["ToLastCandlestick"], True, TestID -> "the edge reaches the last candlestick"]

VerificationTest[
  rowsOf["TST", 1, DateObject[{2024, 1, 1}], 1, candles10, {}], {}, TestID -> "no patterns, no rows"]

(* the summary *)
makeRow[ticker_, pattern_, level_, span_, height_, ratio_, toLast_] := <|"Ticker" -> ticker, "Pattern" -> pattern, "Direction" -> "Bullish", "Level" -> level, "SpanBase" -> span, "HeightPercent" -> height,
  "HeightOverLastLeg" -> ratio, "ToLastCandlestick" -> toLast|>;
rows4 = {makeRow["A", "Crab", 1, 2, 10., 0.5, False], makeRow["B", "Crab", 2, 6, 20., 1.5, True], makeRow["A", "Bat", 1, 4, 30., 1., False], makeRow["C", "Crab", 1, 4, 40., 2., False]};

VerificationTest[
  Normal[summary[rows4]][[All, {"Pattern", "Count", "Tickers"}]],
  {<|"Pattern" -> "Bat", "Count" -> 1, "Tickers" -> 1|>, <|"Pattern" -> "Crab", "Count" -> 3, "Tickers" -> 3|>}, TestID -> "the summary by pattern: counts"]

VerificationTest[
  With[{crab = Select[Normal[summary[rows4]], #["Pattern"] == "Crab" &][[1]]}, Lookup[crab, {"SpanMedian", "SpanMean", "HeightMedian", "HeightMean", "HeightOverLastLegMedian", "ShareToLast"}]],
  {4, 4., 20., 70./3, 1.5, 1./3}, TestID -> "the summary by pattern: the statistics of the Crab"]

VerificationTest[
  With[{crab = Select[Normal[summary[rows4]], #["Pattern"] == "Crab" &][[1]]}, Lookup[crab, {"SpanQ1", "SpanQ3"}]],
  Quantile[{2., 6., 4.}, {0.25, 0.75}], TestID -> "the summary: the quartiles"]

VerificationTest[
  Normal[summary[rows4, "By" -> {"Pattern", "Level"}]][[All, {"Pattern", "Level", "Count"}]],
  {<|"Pattern" -> "Bat", "Level" -> 1, "Count" -> 1|>, <|"Pattern" -> "Crab", "Level" -> 1, "Count" -> 2|>, <|"Pattern" -> "Crab", "Level" -> 2, "Count" -> 1|>}, TestID -> "the summary by pattern and level"]

(* a Dataset is accepted *)
VerificationTest[
  Length[summary[Dataset[rows4]]], 2, TestID -> "the summary of a Dataset"]
