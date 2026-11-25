(* ::Package:: *)

(* ====================================================================== *)
(* HarmonicBaseline.wl                                                     *)
(* ====================================================================== *)
(*
  Is the edge that starts at the last point D of a completed harmonic pattern different from the edge that starts at any other peak or valley?

  HarmonicStatistics.wl measures, for each completed pattern, the LONGEST edge that leaves D in the direction opposite to the last leg C -> D. This file measures the same thing for every
  vertex of the same graphs, pattern or not, so that the two can be compared:

    * a vertex is a candlestick number with a price (a peak or a valley);
    * it counts when a leg arrives at it (a leg down makes it a valley, a leg up a peak) and an edge leaves it in the opposite direction (the pattern's completion edge, the same rule);
    * for each such vertex the longest of those edges is recorded (by span, ties by price change), exactly as for the patterns. "Bullish" = a valley with an edge up, "Bearish" = a peak with an edge down;
    * all the edges of the graph are also recorded (compactly) to give the distribution of the lengths and heights of all edges up and all edges down.

  The comparison is matched: each pattern's value is ranked among the other vertices of the same ticker, window, level and direction (a mid-rank percentile, 0.5 on average if the pattern
  makes no difference); the mean percentile gets a confidence interval from a bootstrap over tickers.

    Get["<project>\\Studies\\HarmonicBaseline.wl"];
    vertices = harmonicBaselineAll["Kernels" -> 8];
    harmonicBaselineCompare[patternRows, vertices, "By" -> {"Pattern"}]

  Note: a pattern keeps, among several candidate D, the one with the longest edge; this selection pushes its percentile up a little. The comparison therefore also gives the rows that had a single
  candidate with an edge ("CandidatesWithEdge" -> 1), which have no selection.
*)

Scan[Function[name, If[Names["Global`" <> name] =!= {}, ClearAll[Evaluate["Global`" <> name]]]],
  {"harmonicBaselineVertices", "harmonicBaselineEdges", "harmonicBaselineOfTicker", "harmonicBaselineAll", "harmonicBaselineSummary", "harmonicBaselineEdgeSummary", "harmonicBaselineCompare"}];

BeginPackage["StockAnalyzer`Studies`HarmonicBaseline`"];

harmonicBaselineVertices::usage =
  "harmonicBaselineVertices[ticker, window, windowStart, level, levelCandlesticks, segments] gives one row (an Association) for each peak or valley of one level that has a leg arriving and an edge leaving in the opposite direction: " <>
  "Ticker, Window, WindowStart, Level, Group, Candlesticks, Index, Date, Price, Direction (\"Bullish\": a valley with an edge up; \"Bearish\": a peak with an edge down), Incoming (the legs that arrive), Edges (the edges that leave in the opposite direction), " <>
  "Span, SpanBase, PriceChange (of the longest of those edges, as for the patterns), HeightPercent (|price change| in percent of the price of the vertex) and ToLastCandlestick. segments are the Segments of the feature set (FromIndex, ToIndex, FromPrice, ToPrice).";

harmonicBaselineEdges::usage =
  "harmonicBaselineEdges[level, levelCandlesticks, segments] gives one short list {level, direction, spanBase, heightPercent, toLast} for every edge of the graph (direction 1: the price goes up, -1: down; toLast 1: the edge ends at the last candlestick).";

harmonicBaselineOfTicker::usage =
  "harmonicBaselineOfTicker[ticker, cacheFolder, options] does what harmonicStatisticsOfTicker does (same windows and levels) but for all the vertices and edges, and saves <|\"Vertices\" -> rows, \"Edges\" -> lists|> in cacheFolder/ticker.wxf " <>
  "(nothing is done if the file exists). It gives the number of vertex rows or $Failed. Options: \"Period\" -> \"weekly\", \"StartDate\" -> DateObject[{2024, 12, 1}], \"EndDate\" -> DateObject[{2026, 11, 11}], " <>
  "\"WindowSize\" -> All, \"MinCandlesticks\" -> 20, \"Levels\" -> All.";

harmonicBaselineAll::usage =
  "harmonicBaselineAll[options] runs harmonicBaselineOfTicker on every ticker (several kernels at a time) and gives the vertex rows of all of them as a Dataset. Options: \"Tickers\" -> Automatic, \"Kernels\" -> 6, " <>
  "\"CacheFolder\" -> Automatic (Results/HarmonicBaseline of this project) and the options of harmonicBaselineOfTicker.";

harmonicBaselineSummary::usage =
  "harmonicBaselineSummary[vertices, \"By\" -> {\"Level\", \"Direction\"}] summarises the vertex rows like harmonicStatisticsSummary summarises the patterns: Count, Tickers, the median, mean and quartiles of SpanBase and HeightPercent and ShareToLast.";

harmonicBaselineEdgeSummary::usage =
  "harmonicBaselineEdgeSummary[cacheFolder] summarises ALL the edges of the saved tickers by level and direction (\"Bullish\" = edges up, \"Bearish\" = edges down): Count, the median, mean and quartiles of the span (in candlesticks of the base period) and of the height " <>
  "(in percent of the price where the edge starts) and ShareToLast. cacheFolder -> Automatic is Results/HarmonicBaseline of this project.";

harmonicBaselineCompare::usage =
  "harmonicBaselineCompare[patternRows, vertices, \"By\" -> {\"Pattern\"}] compares the longest edge from D of the patterns (rows of harmonicStatisticsAll) with the other vertices of the same ticker, window, level and direction: each pattern value is replaced by its mid-rank " <>
  "percentile among them (0.5 on average if the patterns make no difference) and the mean percentile gets a 95% interval from a bootstrap over tickers. Options: \"MinBaseline\" -> 3 (the smallest number of other vertices), \"Resamples\" -> 2000, \"Seed\" -> 1, " <>
  "\"MatchOn\" -> {\"Ticker\"} (the vertices of the same ticker and window; {\"Leg\"}: all the tickers together, but only the vertices whose leg that arrives is about as large as the pattern's last leg C -> D; " <>
  "{\"Ticker\", \"Leg\"}: both), \"LegBy\" -> \"Nearest\" (the leg of a vertex is its arriving leg with the fewest candlesticks; \"Largest\": its largest arriving leg) and \"LegBand\" -> 1.25 " <>
  "(the leg of a vertex must be between the pattern's leg divided by 1.25 and times 1.25). " <>
  "Columns: Count, Used, SpanPercentile, SpanLow, SpanHigh, HeightPercentile, HeightLow, HeightHigh, the same for the rows with a single candidate (SingleCount, SingleSpanPercentile, ..., SingleHeightHigh), " <>
  "SpanMedian and HeightMedian of the patterns and MatchedSpanMedian and MatchedHeightMedian (the median, over the rows, of the median of their matched vertices).";

Begin["`Private`"];

$studiesDirectory = DirectoryName[$InputFileName];
$projectDirectory = ParentDirectory[$studiesDirectory];

If[DownValues[Evaluate[Symbol["StockAnalyzer`Studies`StockStructure`buildLevelFeatureSet"]]] === {},
  Get[FileNameJoin[{$studiesDirectory, "StockStructure.wl"}]]];

(* the version of the saved files: 2 has the legs that arrive at the vertices (LegNearest, LegLargest); a file of an older version is made again *)
$fileVersion = 2;
upToDate[file_String] := FileExistsQ[file] && Lookup[Import[file, "WXF"], "Version", 1] == $fileVersion;

(* one segment per {From, To, prices} *)
baselineSegments[segments_] :=
  Module[{list = If[ListQ[segments], segments, Normal[segments]]},
    DeleteDuplicatesBy[Select[list, AssociationQ], {#["FromIndex"], #["ToIndex"], #["FromPrice"], #["ToPrice"]} &]];

(* ---------------------------------------------------------------------------------------------------- the vertices *)

harmonicBaselineVertices[ticker_String, window_Integer, windowStart_, level_Integer, levelCandlesticks_List, segments_] :=
  Module[{segs = baselineSegments[segments], byFrom, arrivals, n = Length[levelCandlesticks]},
    byFrom = GroupBy[segs, #["FromIndex"] &];
    (* a vertex: candlestick number, price and the direction of the leg that arrives (+1 up, -1 down); how many legs arrive *)
    arrivals = GroupBy[segs, {#["ToIndex"], #["ToPrice"], Sign[#["ToPrice"] - #["FromPrice"]]} &];
    Flatten[Reap[
      KeyValueMap[
        Function[{vertex, legs},
          With[{i = vertex[[1]], p = vertex[[2]], a = vertex[[3]]},
            If[a != 0 && p != 0,
              Module[{reversal = Select[Lookup[byFrom, i, {}], #["FromPrice"] == p && Sign[#["ToPrice"] - p] == -a &], longest, nearest, largest},
                If[reversal =!= {},
                  longest = First[SortBy[reversal, {-(#["ToIndex"] - #["FromIndex"]), -Abs[#["ToPrice"] - #["FromPrice"]], #["ToIndex"]} &]];
                  (* the legs that arrive: the nearest one (the fewest candlesticks, the larger on a tie) and the largest one, as a percent of the price of the vertex *)
                  nearest = First[SortBy[legs, {#["ToIndex"] - #["FromIndex"], -Abs[#["ToPrice"] - #["FromPrice"]]} &]];
                  largest = First[SortBy[legs, -Abs[#["ToPrice"] - #["FromPrice"]] &]];
                  Sow[<|"Ticker" -> ticker, "Window" -> window, "WindowStart" -> windowStart, "Level" -> level, "Group" -> 2^(level - 1), "Candlesticks" -> n,
                    "Index" -> i, "Date" -> levelCandlesticks[[i]]["Date"], "Price" -> p, "Direction" -> If[a < 0, "Bullish", "Bearish"],
                    "Incoming" -> Length[legs], "LegNearest" -> 100 Abs[nearest["ToPrice"] - nearest["FromPrice"]]/Abs[p], "LegLargest" -> 100 Abs[largest["ToPrice"] - largest["FromPrice"]]/Abs[p],
                    "Edges" -> Length[reversal],
                    "Span" -> longest["ToIndex"] - longest["FromIndex"], "SpanBase" -> (longest["ToIndex"] - longest["FromIndex"]) 2^(level - 1),
                    "PriceChange" -> longest["ToPrice"] - longest["FromPrice"], "HeightPercent" -> 100 Abs[longest["ToPrice"] - longest["FromPrice"]]/Abs[p],
                    "ToLastCandlestick" -> longest["ToIndex"] == n|>]]]]]],
        arrivals]][[2]], 1]];

(* ---------------------------------------------------------------------------------------------------- all the edges *)

harmonicBaselineEdges[level_Integer, levelCandlesticks_List, segments_] :=
  With[{n = Length[levelCandlesticks]},
    {level, Sign[#["ToPrice"] - #["FromPrice"]], (#["ToIndex"] - #["FromIndex"]) 2^(level - 1), 100 Abs[#["ToPrice"] - #["FromPrice"]]/Abs[#["FromPrice"]], Boole[#["ToIndex"] == n]} & /@
      Select[baselineSegments[segments], #["FromPrice"] != 0 && #["ToPrice"] != #["FromPrice"] &]];

(* ---------------------------------------------------------------------------------------------------- one ticker *)

Options[harmonicBaselineOfTicker] = {"Period" -> "weekly", "StartDate" -> DateObject[{2024, 12, 1}], "EndDate" -> DateObject[{2026, 11, 11}], "WindowSize" -> All,
  "MinCandlesticks" -> 20, "Levels" -> All};

harmonicBaselineOfTicker[ticker_String, cacheFolder_String, OptionsPattern[]] :=
  Module[{file = FileNameJoin[{cacheFolder, ticker <> ".wxf"}], candles, windows, parts, start = OptionValue["StartDate"], end = OptionValue["EndDate"], size = OptionValue["WindowSize"], minimum = OptionValue["MinCandlesticks"]},
    If[upToDate[file], Return[Length[Import[file, "WXF"]["Vertices"]]]];
    parts = Check[
      candles = Select[Association /@ Normal[Symbol["StockAnalyzer`Studies`StockStructure`loadCandlesticks"][ticker, OptionValue["Period"]]], start <= #["Date"] <= end &];
      windows = If[size === All, {candles}, Table[Take[candles, {i, Min[i + size - 1, Length[candles]]}], {i, 1, Length[candles], size}]];
      windows = Select[windows, Length[#] >= minimum &];
      Flatten[
        MapIndexed[
          Function[{window, position},
            Module[{levels = Symbol["StockAnalyzer`Candlesticks`mergeCandlestickLevels"][Tabular[window], 2, "Remainder" -> "Drop", "MaxLevels" -> All], numbers},
              numbers = If[OptionValue["Levels"] === All, Range[Length[levels]], Select[OptionValue["Levels"], # <= Length[levels] &]];
              Table[
                With[{levelCandlesticks = Normal[levels[[k]]]},
                  If[Length[levelCandlesticks] < 5,
                    {{}, {}},
                    With[{segments = Symbol["StockAnalyzer`Studies`StockStructure`buildLevelFeatureSet"][levels[[k]]]["Segments"]},
                      {harmonicBaselineVertices[ticker, First[position], First[window]["Date"], k, levelCandlesticks, segments],
                        harmonicBaselineEdges[k, levelCandlesticks, segments]}]]],
                {k, numbers}]]],
          windows], 1],
      $Failed];
    If[parts === $Failed, Return[$Failed]];
    (* parts: {vertices, edges} for each level and window *)
    With[{vertices = Flatten[parts[[All, 1]], 1], edges = Flatten[parts[[All, 2]], 1]},
      Export[file, <|"Version" -> $fileVersion, "Vertices" -> vertices, "Edges" -> edges|>, "WXF"];
      Length[vertices]]];

(* ---------------------------------------------------------------------------------------------------- all the tickers *)

harmonicBaselineAll::failed = "`1` tickers failed and are not in the result; run it again to retry them.";

Options[harmonicBaselineAll] = Join[{"Tickers" -> Automatic, "Kernels" -> 6, "CacheFolder" -> Automatic}, Options[harmonicBaselineOfTicker]];

harmonicBaselineAll[OptionsPattern[]] :=
  Module[{folder = If[OptionValue["CacheFolder"] === Automatic, FileNameJoin[{$projectDirectory, "Results", "HarmonicBaseline"}], OptionValue["CacheFolder"]],
      tickers = If[OptionValue["Tickers"] === Automatic, Symbol["StockAnalyzer`Studies`StockStructure`availableTickers"][], OptionValue["Tickers"]],
      workerOptions, todo, init, file, kernels = OptionValue["Kernels"], results = {}},
    workerOptions = Table[name -> OptionValue[name], {name, Keys[Options[harmonicBaselineOfTicker]]}];
    If[! DirectoryQ[folder], CreateDirectory[folder, CreateIntermediateDirectories -> True]];
    todo = Select[tickers, ! upToDate[FileNameJoin[{folder, # <> ".wxf"}]] &];
    If[todo =!= {},
      If[kernels > 1,
        init = FileNameJoin[{$projectDirectory, "Kernel", "init.m"}];
        file = FileNameJoin[{$studiesDirectory, "HarmonicBaseline.wl"}];
        CloseKernels[]; LaunchKernels[kernels];
        (* Sessions` hides the variables of this session from the subkernels: the values are put into the expressions *)
        With[{i = init, f = file}, ParallelEvaluate[Quiet[Get[i]]; Quiet[Get[f]]; Null]];
        With[{fol = folder, wo = workerOptions},
          results = ParallelMap[Function[t, Symbol["StockAnalyzer`Studies`HarmonicBaseline`harmonicBaselineOfTicker"][t, fol, Sequence @@ wo]], todo, Method -> "FinestGrained"]],
        results = (harmonicBaselineOfTicker[#, folder, Sequence @@ workerOptions] &) /@ todo]];
    If[Count[results, $Failed] > 0, Message[harmonicBaselineAll::failed, Count[results, $Failed]]];
    Dataset[Flatten[Import[FileNameJoin[{folder, # <> ".wxf"}], "WXF"]["Vertices"] & /@ Select[tickers, upToDate[FileNameJoin[{folder, # <> ".wxf"}]] &], 1]]];

(* ---------------------------------------------------------------------------------------------------- the summaries *)

quartiles[list_List] := If[list === {}, {Missing[], Missing[]}, Quantile[N[list], {0.25, 0.75}]];

Options[harmonicBaselineSummary] = {"By" -> {"Level", "Direction"}};

harmonicBaselineSummary[data_, OptionsPattern[]] :=
  Module[{rows = If[Head[data] === Dataset, Normal[data], data], by = Flatten[{OptionValue["By"]}]},
    Dataset[
      KeyValueMap[
        Function[{key, group},
          With[{span = group[[All, "SpanBase"]], height = group[[All, "HeightPercent"]]},
            Join[AssociationThread[by, key],
              <|"Count" -> Length[group], "Tickers" -> Length[DeleteDuplicates[group[[All, "Ticker"]]]],
                "SpanMedian" -> Median[span], "SpanMean" -> N[Mean[span]], "SpanQ1" -> quartiles[span][[1]], "SpanQ3" -> quartiles[span][[2]],
                "HeightMedian" -> Median[height], "HeightMean" -> N[Mean[height]], "HeightQ1" -> quartiles[height][[1]], "HeightQ3" -> quartiles[height][[2]],
                "ShareToLast" -> N[Count[group[[All, "ToLastCandlestick"]], True]/Length[group]]|>]]],
        KeySort[GroupBy[rows, Function[row, Lookup[row, by]]]]]]];

harmonicBaselineEdgeSummary[cacheFolder_: Automatic] :=
  Module[{folder = If[cacheFolder === Automatic, FileNameJoin[{$projectDirectory, "Results", "HarmonicBaseline"}], cacheFolder], files, spans = <||>, heights = <||>, toLast = <||>, tickers = <||>},
    files = FileNames["*.wxf", folder];
    Do[
      With[{edges = Import[file, "WXF"]["Edges"], ticker = FileBaseName[file]},
        If[edges =!= {},
          Do[
            With[{key = {group[[1, 1]], If[group[[1, 2]] > 0, "Bullish", "Bearish"]}},
              spans[key] = Join[Lookup[spans, Key[key], {}], group[[All, 3]]];
              heights[key] = Join[Lookup[heights, Key[key], {}], group[[All, 4]]];
              toLast[key] = Lookup[toLast, Key[key], 0] + Total[group[[All, 5]]];
              tickers[key] = Lookup[tickers, Key[key], 0] + 1],
            {group, GatherBy[edges, #[[{1, 2}]] &]}]]],
      {file, files}];
    Dataset[
      KeyValueMap[
        Function[{key, span},
          With[{height = heights[key]},
            <|"Level" -> key[[1]], "Direction" -> key[[2]], "Count" -> Length[span], "Tickers" -> tickers[key],
              "SpanMedian" -> Median[span], "SpanMean" -> N[Mean[span]], "SpanQ1" -> quartiles[span][[1]], "SpanQ3" -> quartiles[span][[2]],
              "HeightMedian" -> Median[height], "HeightMean" -> N[Mean[height]], "HeightQ1" -> quartiles[height][[1]], "HeightQ3" -> quartiles[height][[2]],
              "ShareToLast" -> N[toLast[key]/Length[span]]|>]],
        KeySort[spans]]]];

(* ---------------------------------------------------------------------------------------------------- the comparison *)

(* the mid-rank percentile of value among the numbers of list: 0.5 if it is in the middle, ties count half *)
midRank[value_, list_List] := (Count[list, x_ /; x < value] + Count[list, x_ /; x == value]/2)/Length[list];

(* the mean of the pairs {ticker, value} and its 95% interval from a bootstrap over tickers *)
bootstrapMean[pairs_List, resamples_Integer, seed_Integer] :=
  Module[{byTicker, sums, counts, m, draws},
    If[pairs === {}, Return[{Missing[], Missing[], Missing[]}]];
    byTicker = GroupBy[pairs, First -> Last];
    sums = Total /@ Values[byTicker]; counts = Length /@ Values[byTicker]; m = Length[sums];
    SeedRandom[seed];
    draws = Table[With[{i = RandomInteger[{1, m}, m]}, Total[sums[[i]]]/Total[counts[[i]]]], {resamples}];
    Join[{N[Total[sums]/Total[counts]]}, Quantile[N[draws], {0.025, 0.975}]]];

Options[harmonicBaselineCompare] = {"By" -> {"Pattern"}, "MinBaseline" -> 3, "Resamples" -> 2000, "Seed" -> 1, "MatchOn" -> {"Ticker"}, "LegBy" -> "Nearest", "LegBand" -> 1.25};

harmonicBaselineCompare[patternData_, vertexData_, OptionsPattern[]] :=
  Module[{patterns = If[Head[patternData] === Dataset, Normal[patternData], patternData], vertices = If[Head[vertexData] === Dataset, Normal[vertexData], vertexData],
      by = Flatten[{OptionValue["By"]}], minimum = OptionValue["MinBaseline"], resamples = OptionValue["Resamples"], seed = OptionValue["Seed"],
      matchOn = Flatten[{OptionValue["MatchOn"]}], legKey = "Leg" <> OptionValue["LegBy"], band = OptionValue["LegBand"], matchTicker, matchLeg, cellKey, cells, patternLeg, pool, ranked, summarise},
    matchTicker = MemberQ[matchOn, "Ticker"]; matchLeg = MemberQ[matchOn, "Leg"];
    (* the cell of a row: its level and direction, and its ticker and window when matching on the ticker *)
    cellKey[row_] := Join[Lookup[row, {"Level", "Direction"}], If[matchTicker, Lookup[row, {"Ticker", "Window"}], {}]];
    (* when matching on the leg, the vertices of a cell are sorted by the size of the leg that arrives (percent of the price of the vertex) *)
    cells = Map[
      Function[rows, If[matchLeg, With[{sorted = SortBy[rows, #[legKey] &]}, <|"Rows" -> sorted, "Legs" -> Developer`ToPackedArray[N[sorted[[All, legKey]]]]|>], <|"Rows" -> rows, "Legs" -> {}|>]],
      GroupBy[vertices, cellKey]];
    (* the leg of a pattern: C -> D, in percent of the price at D *)
    patternLeg[row_] := With[{d = Last[row["Prices"]], c = row["Prices"][[-2]]}, If[d == 0, 0., 100. Abs[d - c]/Abs[d]]];
    (* the vertices of the cell of a row to compare with: all of them, or those whose leg is within the band around the leg of the pattern *)
    pool[row_] :=
      Module[{cell = Lookup[cells, Key[cellKey[row]], <|"Rows" -> {}, "Legs" -> {}|>], leg = patternLeg[row], lo, hi, first, last},
        If[! matchLeg, cell["Rows"],
          If[leg <= 0 || cell["Rows"] === {}, {},
            lo = leg/band; hi = leg band;
            first = 1 + Total[1 - UnitStep[cell["Legs"] - lo]]; last = Total[UnitStep[hi - cell["Legs"]]];
            If[last < first, {}, cell["Rows"][[first ;; last]]]]]];
    (* each pattern row gets its percentiles among the other vertices of its pool (the vertex of D itself is left out) *)
    ranked = Map[
      Function[row,
        Module[{others = Select[pool[row], ! (#["Ticker"] == row["Ticker"] && #["Window"] == row["Window"] && #["Index"] == row["DIndex"] && #["Price"] == Last[row["Prices"]]) &]},
          If[Length[others] < minimum,
            Join[row, <|"SpanPercentile" -> Missing[], "HeightPercentile" -> Missing[], "MatchedSpan" -> Missing[], "MatchedHeight" -> Missing[]|>],
            Join[row, <|"SpanPercentile" -> midRank[row["SpanBase"], others[[All, "SpanBase"]]], "HeightPercentile" -> midRank[row["HeightPercent"], others[[All, "HeightPercent"]]],
              "MatchedSpan" -> Median[others[[All, "SpanBase"]]], "MatchedHeight" -> Median[others[[All, "HeightPercent"]]]|>]]]],
      patterns];
    summarise[group_List] :=
      Module[{used = Select[group, ! MissingQ[#["SpanPercentile"]] &], single, pairs, ci},
        single = Select[used, #["CandidatesWithEdge"] == 1 &];
        pairs[rows_, key_] := {#["Ticker"], #[key]} & /@ rows;
        ci[rows_, key_, prefix_] := With[{r = bootstrapMean[pairs[rows, key], resamples, seed]},
          {prefix <> "Percentile" -> r[[1]], prefix <> "Low" -> r[[2]], prefix <> "High" -> r[[3]]}];
        Join[
          <|"Count" -> Length[group], "Used" -> Length[used], "Tickers" -> Length[DeleteDuplicates[used[[All, "Ticker"]]]]|>,
          Association[ci[used, "SpanPercentile", "Span"]], Association[ci[used, "HeightPercentile", "Height"]],
          <|"SingleCount" -> Length[single]|>,
          Association[ci[single, "SpanPercentile", "SingleSpan"]], Association[ci[single, "HeightPercentile", "SingleHeight"]],
          <|"SpanMedian" -> If[used === {}, Missing[], Median[used[[All, "SpanBase"]]]], "MatchedSpanMedian" -> If[used === {}, Missing[], Median[used[[All, "MatchedSpan"]]]],
            "HeightMedian" -> If[used === {}, Missing[], Median[used[[All, "HeightPercent"]]]], "MatchedHeightMedian" -> If[used === {}, Missing[], Median[used[[All, "MatchedHeight"]]]]|>]];
    Dataset[
      KeyValueMap[
        Function[{key, group}, Join[AssociationThread[by, key], summarise[group]]],
        KeySort[GroupBy[ranked, Function[row, Lookup[row, by]]]]]]];

End[];

EndPackage[];

Scan[
  Function[listedName,
    With[{short = If[StringStartsQ[listedName, "StockAnalyzer`Studies`HarmonicBaseline`"], StringDrop[listedName, StringLength["StockAnalyzer`Studies`HarmonicBaseline`"]], listedName]},
      If[Names["Global`" <> short] =!= {},
        ClearAll[Evaluate["Global`" <> short]];
        With[{g = Symbol["Global`" <> short], p = Symbol["StockAnalyzer`Studies`HarmonicBaseline`" <> short]}, g = p]]]],
  Names["StockAnalyzer`Studies`HarmonicBaseline`*"]];
