(* ::Package:: *)

(* ====================================================================== *)
(* HarmonicStatistics.wl                                                   *)
(* ====================================================================== *)
(*
  How far does the edge that starts at the last point of a completed harmonic pattern go?

  For every ticker, the candlesticks of a window are merged into levels (mergeCandlestickLevels), the completed harmonic patterns of each level are found
  (findHarmonicCompletions of HarmonicCompletions.wl: the graphs with the chord and the confirmation edge D->E, C->E for the Shark) and, for each pattern, the
  LONGEST edge that starts at D (at C for the Shark) is recorded: its length (the number of candlesticks it spans, also in the candlesticks of the base period) and its height
  (the price change, in percent of the price at D, and against the last leg of the pattern). One file for each ticker is saved in a cache folder as soon as the ticker is done,
  so a run that is stopped goes on where it stopped. The patterns are not common, so the rows of all the stocks are put together and summarised by pattern (and level).

    Get["<project>\\Studies\\HarmonicStatistics.wl"];
    rows = harmonicStatisticsAll["Kernels" -> 8];
    harmonicStatisticsSummary[rows, "By" -> {"Pattern"}]

  Note: the longest edge may end at the last candlestick of the data (the move may not be over): "ToLastCandlestick" marks these rows, and the summary gives their share.
*)

Scan[Function[name, If[Names["Global`" <> name] =!= {}, ClearAll[Evaluate["Global`" <> name]]]],
  {"harmonicStatisticsRows", "harmonicStatisticsOfTicker", "harmonicStatisticsAll", "harmonicStatisticsSummary"}];

BeginPackage["StockAnalyzer`Studies`HarmonicStatistics`"];

harmonicStatisticsRows::usage =
  "harmonicStatisticsRows[ticker, window, windowStart, level, levelCandlesticks, completions] gives one row (an Association) for each completed pattern of completions (the result of findHarmonicCompletions for one level): " <>
  "Ticker, Window, WindowStart, Level, Group (the candlesticks of the base period in one candlestick of the level), Candlesticks, Pattern, Direction, Indices, Prices, DIndex, CompletionIndex, DDate, Candidates, CandidatesWithEdge, ReversalEdges, " <>
  "Span (the number of candlesticks of the longest edge from D), SpanBase (the same in candlesticks of the base period), PriceChange (signed), HeightPercent (|price change| in percent of the price at D), " <>
  "HeightOverLastLeg (|price change| against the last leg of the pattern) and ToLastCandlestick (the edge ends at the last candlestick of the data).";

harmonicStatisticsOfTicker::usage =
  "harmonicStatisticsOfTicker[ticker, cacheFolder, options] finds the completed harmonic patterns of every level of the candlesticks of one ticker and saves their rows (see harmonicStatisticsRows) in cacheFolder/ticker.wxf " <>
  "(nothing is done if the file exists). It gives the number of rows, 0 if the ticker has too few candlesticks, or $Failed. Options: \"Period\" -> \"weekly\", \"StartDate\" -> DateObject[{2024, 12, 1}], \"EndDate\" -> DateObject[{2026, 11, 11}], " <>
  "\"WindowSize\" -> All (or a number of candlesticks: the history is cut into consecutive windows of that size, each one analysed on its own), \"MinCandlesticks\" -> 20, \"Levels\" -> All (or a list of level numbers), \"Tolerance\" -> 0.05, " <>
  "\"Method\" -> \"PathSearch\" (or \"Isomorphism\"), \"RequireChord\" -> Automatic, \"LongestBy\" -> \"Span\".";

harmonicStatisticsAll::usage =
  "harmonicStatisticsAll[options] runs harmonicStatisticsOfTicker on every ticker (several kernels at a time) and gives all the rows as a Dataset. Every ticker is saved in \"CacheFolder\" as soon as it is done, so a run that is stopped goes on where it stopped. " <>
  "Options: \"Tickers\" -> Automatic (every ticker that has a saved file in Data/Candlesticks), \"Kernels\" -> 6, \"CacheFolder\" -> Automatic (Results/HarmonicStatistics of this project) and the options of harmonicStatisticsOfTicker.";

harmonicStatisticsSummary::usage =
  "harmonicStatisticsSummary[rows] summarises the rows of harmonicStatisticsAll (a Dataset or a list of associations) by the keys of \"By\" -> {\"Pattern\"} (for example {\"Pattern\", \"Level\"} or {\"Pattern\", \"Direction\"}): " <>
  "the number of patterns and of tickers, and for the length of the longest edge from D (SpanBase, in candlesticks of the base period) and for its height (HeightPercent, in percent of the price at D) the median, the mean and the quartiles, " <>
  "the median of HeightOverLastLeg and the share of the edges that end at the last candlestick of the data.";

Begin["`Private`"];

$studiesDirectory = DirectoryName[$InputFileName];
$projectDirectory = ParentDirectory[$studiesDirectory];

(* the study files this one needs *)
If[DownValues[Evaluate[Symbol["StockAnalyzer`Studies`StockStructure`buildLevelFeatureSet"]]] === {},
  Get[FileNameJoin[{$studiesDirectory, "StockStructure.wl"}]]];
If[DownValues[Evaluate[Symbol["StockAnalyzer`Studies`HarmonicCompletions`findHarmonicCompletions"]]] === {},
  Get[FileNameJoin[{$studiesDirectory, "HarmonicCompletions.wl"}]]];

(* ---------------------------------------------------------------------------------------------------- the rows *)

harmonicStatisticsRows[ticker_String, window_Integer, windowStart_, level_Integer, levelCandlesticks_List, completions_List] :=
  Map[
    Function[c,
      Module[{edge = c["LongestEdge"], d = c["DIndex"], dPrice = Last[c["Prices"]], cPrice = c["Prices"][[-2]]},
        <|"Ticker" -> ticker, "Window" -> window, "WindowStart" -> windowStart, "Level" -> level, "Group" -> 2^(level - 1), "Candlesticks" -> Length[levelCandlesticks],
          "Pattern" -> c["Pattern"], "Direction" -> c["Direction"], "Indices" -> c["Indices"], "Prices" -> c["Prices"], "DIndex" -> d, "CompletionIndex" -> c["CompletionIndex"],
          "DDate" -> levelCandlesticks[[d]]["Date"], "Candidates" -> c["Candidates"], "CandidatesWithEdge" -> c["CandidatesWithEdge"], "ReversalEdges" -> c["ReversalEdges"],
          "Span" -> edge["Span"], "SpanBase" -> edge["Span"] 2^(level - 1), "PriceChange" -> edge["PriceChange"],
          "HeightPercent" -> 100 Abs[edge["PriceChange"]]/Abs[dPrice], "HeightOverLastLeg" -> Abs[edge["PriceChange"]]/Abs[dPrice - cPrice],
          "ToLastCandlestick" -> edge["ToIndex"] == Length[levelCandlesticks]|>]],
    completions];

(* ---------------------------------------------------------------------------------------------------- one ticker *)

Options[harmonicStatisticsOfTicker] = {"Period" -> "weekly", "StartDate" -> DateObject[{2024, 12, 1}], "EndDate" -> DateObject[{2026, 11, 11}], "WindowSize" -> All,
  "MinCandlesticks" -> 20, "Levels" -> All, "Tolerance" -> 0.05, "Method" -> "PathSearch", "RequireChord" -> Automatic, "LongestBy" -> "Span"};

harmonicStatisticsOfTicker[ticker_String, cacheFolder_String, OptionsPattern[]] :=
  Module[{file = FileNameJoin[{cacheFolder, ticker <> ".wxf"}], candles, windows, rows, start = OptionValue["StartDate"], end = OptionValue["EndDate"], size = OptionValue["WindowSize"], minimum = OptionValue["MinCandlesticks"]},
    If[FileExistsQ[file], Return[Length[Import[file, "WXF"]]]];
    rows = Check[
      candles = Select[Association /@ Normal[Symbol["StockAnalyzer`Studies`StockStructure`loadCandlesticks"][ticker, OptionValue["Period"]]], start <= #["Date"] <= end &];
      (* one window, or consecutive windows of the same size (a last short one is kept if it has enough candlesticks) *)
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
                    {},
                    harmonicStatisticsRows[ticker, First[position], First[window]["Date"], k, levelCandlesticks,
                      Symbol["StockAnalyzer`Studies`HarmonicCompletions`findHarmonicCompletions"][
                        Symbol["StockAnalyzer`Studies`StockStructure`buildLevelFeatureSet"][levels[[k]]],
                        All, "Tolerance" -> OptionValue["Tolerance"], "Method" -> OptionValue["Method"], "RequireChord" -> OptionValue["RequireChord"]
                        ,"LongestBy" -> OptionValue["LongestBy"]]]]],
                {k, numbers}]]],
          windows], 2],
      $Failed];
    If[rows === $Failed, Return[$Failed]];
    Export[file, rows, "WXF"];
    Length[rows]];

(* ---------------------------------------------------------------------------------------------------- all the tickers *)

harmonicStatisticsAll::failed = "`1` tickers failed and are not in the result; run it again to retry them.";

Options[harmonicStatisticsAll] = Join[{"Tickers" -> Automatic, "Kernels" -> 6, "CacheFolder" -> Automatic}, Options[harmonicStatisticsOfTicker]];

harmonicStatisticsAll[OptionsPattern[]] :=
  Module[{folder = If[OptionValue["CacheFolder"] === Automatic, FileNameJoin[{$projectDirectory, "Results", "HarmonicStatistics"}], OptionValue["CacheFolder"]],
      tickers = If[OptionValue["Tickers"] === Automatic, Symbol["StockAnalyzer`Studies`StockStructure`availableTickers"][], OptionValue["Tickers"]],
      workerOptions, todo, init, file, kernels = OptionValue["Kernels"], results = {}},
    workerOptions = Table[name -> OptionValue[name], {name, Keys[Options[harmonicStatisticsOfTicker]]}];
    If[! DirectoryQ[folder], CreateDirectory[folder, CreateIntermediateDirectories -> True]];
    todo = Select[tickers, ! FileExistsQ[FileNameJoin[{folder, # <> ".wxf"}]] &];
    If[todo =!= {},
      If[kernels > 1,
        init = FileNameJoin[{$projectDirectory, "Kernel", "init.m"}];
        file = FileNameJoin[{$studiesDirectory, "HarmonicStatistics.wl"}];
        CloseKernels[]; LaunchKernels[kernels];
        (* Sessions` hides the variables of this session from the subkernels: the values are put into the expressions *)
        With[{i = init, f = file}, ParallelEvaluate[Quiet[Get[i]]; Quiet[Get[f]]; Null]];
        With[{fol = folder, wo = workerOptions},
          results = ParallelMap[Function[t, Symbol["StockAnalyzer`Studies`HarmonicStatistics`harmonicStatisticsOfTicker"][t, fol, Sequence @@ wo]], todo, Method -> "FinestGrained"]],
        results = (harmonicStatisticsOfTicker[#, folder, Sequence @@ workerOptions] &) /@ todo]];
    If[Count[results, $Failed] > 0, Message[harmonicStatisticsAll::failed, Count[results, $Failed]]];
    Dataset[Flatten[Import[FileNameJoin[{folder, # <> ".wxf"}], "WXF"] & /@ Select[tickers, FileExistsQ[FileNameJoin[{folder, # <> ".wxf"}]] &], 1]]];

(* ---------------------------------------------------------------------------------------------------- the summary *)

Options[harmonicStatisticsSummary] = {"By" -> {"Pattern"}};

harmonicStatisticsSummary[data_, OptionsPattern[]] :=
  Module[{rows = If[Head[data] === Dataset, Normal[data], data], by = Flatten[{OptionValue["By"]}], quartiles},
    quartiles[list_List] := If[list === {}, {Missing[], Missing[]}, Quantile[N[list], {0.25, 0.75}]];
    Dataset[
      KeyValueMap[
        Function[{key, group},
          With[{span = group[[All, "SpanBase"]], height = group[[All, "HeightPercent"]]},
            Join[AssociationThread[by, key],
              <|"Count" -> Length[group], "Tickers" -> Length[DeleteDuplicates[group[[All, "Ticker"]]]],
                "SpanMedian" -> Median[span], "SpanMean" -> N[Mean[span]], "SpanQ1" -> quartiles[span][[1]], "SpanQ3" -> quartiles[span][[2]],
                "HeightMedian" -> Median[height], "HeightMean" -> N[Mean[height]], "HeightQ1" -> quartiles[height][[1]], "HeightQ3" -> quartiles[height][[2]],
                "HeightOverLastLegMedian" -> Median[group[[All, "HeightOverLastLeg"]]],
                "ShareToLast" -> N[Count[group[[All, "ToLastCandlestick"]], True]/Length[group]]|>]]],
        KeySort[GroupBy[rows, Function[row, Lookup[row, by]]]]]]];

End[];

EndPackage[];

Scan[
  Function[listedName,
    With[{short = If[StringStartsQ[listedName, "StockAnalyzer`Studies`HarmonicStatistics`"], StringDrop[listedName, StringLength["StockAnalyzer`Studies`HarmonicStatistics`"]], listedName]},
      If[Names["Global`" <> short] =!= {},
        ClearAll[Evaluate["Global`" <> short]];
        With[{g = Symbol["Global`" <> short], p = Symbol["StockAnalyzer`Studies`HarmonicStatistics`" <> short]}, g = p]]]],
  Names["StockAnalyzer`Studies`HarmonicStatistics`*"]];
