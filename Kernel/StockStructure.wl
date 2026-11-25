(* ::Package:: *)

(* ===========================================================================
   StockStructure.wl  --  the candlesticks of a stock (from your own FinancialData access), and its graph: the segments between its peaks and valleys

   downloadCandlesticks[...]        reads the daily prices of the tickers with FinancialData, merges them into weekly candlesticks (weeks start on Monday) and saves them in Data/Candlesticks
                                    (the prices are NOT part of the package: FinancialData's terms apply, so everybody downloads their own)
   loadCandlesticks[ticker, period] reads them back; availableTickers[] lists the tickers that have a file
   strictSegments[highs, lows]      the segments (edges) of the graph of a series of candlesticks, from the highs and lows alone
   buildLevelFeatureSet[candles]    <|"Candlesticks", "Segments", "Graph"|> of a list of candlesticks: the input of the pattern finders

   The graph. A candlestick whose High is above both neighbours is a peak, one whose Low is below both neighbours is a valley (each known one candlestick later). When candlestick m arrives,
   every confirmed valley v with a strict "up" range to m gives an edge v -> m (from the Low of v to the High of m), and every confirmed peak with a strict "down" range gives an edge
   (from the High of the peak to the Low of m). "Strict" is the rule of the original project (StrictRanges -> True): the position of the lowest and the highest candlestick of the span
   v .. m, and of the second lowest and second highest, decide (strictSegmentQ). The edges go forward in time; a segment is an Association with Direction, FromIndex, ToIndex, FromPrice, ToPrice.
   This code was checked against the full pipeline of the original project: the same segments, and (Tests, notebook) the same patterns.
   =========================================================================== *)

BeginPackage["StockAnalyzer`Studies`StockStructure`"];

downloadCandlesticks::usage =
  "downloadCandlesticks[options] reads the daily prices of stocks with FinancialData (an internet connection is needed), merges them into candlesticks of one period and saves each ticker in " <>
  "the folder \"Folder\" (file <ticker>_<period>.wxf: Date, Open, High, Low, Close). Options: \"Tickers\" -> Automatic (the list in Tickers.txt of the package, or a list of names), " <>
  "\"Period\" -> \"weekly\" (\"daily\", \"weekly\" (weeks start on Monday), \"monthly\" or \"yearly\"), \"StartDate\" -> {2024, 11, 1}, \"EndDate\" -> {2026, 11, 13}, " <>
  "\"Folder\" -> Automatic (Data/Candlesticks of the package), \"Retries\" -> 2, \"Overwrite\" -> False (a ticker that has a file is kept). It gives <|\"Done\", \"Kept\", \"Failed\"|>. " <>
  "A few seconds for each ticker; try 10 tickers first.";

loadCandlesticks::usage =
  "loadCandlesticks[ticker, period] gives the saved candlesticks of a ticker (a list of associations with Date, Open, High, Low, Close), or {} if there is no file. " <>
  "Option: \"Folder\" -> Automatic (Data/Candlesticks of the package).";

availableTickers::usage =
  "availableTickers[] gives the sorted list of the tickers that have a saved file for the period (default \"weekly\"). Options: \"Period\" -> \"weekly\", \"Folder\" -> Automatic.";

strictSegments::usage =
  "strictSegments[highs, lows] gives the segments of the graph of a series of candlesticks from its Highs and Lows (lists of numbers): a list of associations with Direction (\"U\" or \"D\"), " <>
  "FromIndex, ToIndex, FromPrice, ToPrice, ordered by ToIndex. strictSegments[candles] takes a list of associations (or a Tabular or Dataset) with High and Low.";

buildLevelFeatureSet::usage =
  "buildLevelFeatureSet[candles] gives <|\"Candlesticks\" -> candles as a list of associations, \"Segments\" -> strictSegments, \"Graph\" -> the directed graph of the segments (vertices: the candlestick numbers, " <>
  "EdgeWeight: ToIndex - FromIndex + I (ToPrice - FromPrice)); computed when it is read)|>, the input of the pattern finders. candles: a list of associations, a Tabular or a Dataset with High and Low.";

weeklyFromDaily::usage =
  "weeklyFromDaily[daily, period] merges daily candlesticks (a list of associations with Date, Open, High, Low, Close in date order) into \"weekly\" (from Monday), \"monthly\" or \"yearly\" candlesticks: " <>
  "Open of the first, highest High, lowest Low, Close of the last. \"daily\" gives the list unchanged.";

Begin["`Private`"];

$packageDirectory = ParentDirectory[DirectoryName[$InputFileName]];
$defaultFolder = FileNameJoin[{$packageDirectory, "Data", "Candlesticks"}];

(* ---------------------------------------------------------------------------------------------------- the data from FinancialData *)

(* the daily candlesticks of a ticker as a list of associations, or {} when nothing could be read *)
financialDailyRows[ticker_String, start_List, end_List] :=
  Module[{series, magnitude},
    series = Quiet[FinancialData[ticker, "OHLCV", {start, end}]];
    If[! MatchQ[series, _TimeSeries], Return[{}]];
    magnitude[x_Quantity] := QuantityMagnitude[x];
    magnitude[x_] := x;
    Select[
      Map[With[{v = Association[Normal[#[[2]]]]}, <|"Date" -> #[[1]], "Open" -> magnitude[v["Open"]], "High" -> magnitude[v["High"]], "Low" -> magnitude[v["Low"]], "Close" -> magnitude[v["Close"]]|>] &, Normal[series]],
      AllTrue[{#["Open"], #["High"], #["Low"], #["Close"]}, NumberQ] &]];

weeklyFromDaily[daily_List, period_String] :=
  Module[{key, groups},
    key = Switch[period,
      "weekly", Function[d, Floor[Floor[AbsoluteTime[d]/86400]/7]],    (* 1900-01-01 was a Monday *)
      "monthly", Function[d, DateValue[d, {"Year", "Month"}]],
      "yearly", Function[d, DateValue[d, "Year"]],
      _, None];
    If[key === None, Return[daily]];
    groups = GatherBy[daily, key[#["Date"]] &];
    Map[<|"Date" -> First[#]["Date"], "Open" -> First[#]["Open"], "High" -> Max[#["High"] & /@ #], "Low" -> Min[#["Low"] & /@ #], "Close" -> Last[#]["Close"]|> &, groups]];

downloadCandlesticks::tickers = "The option \"Tickers\" must be Automatic or a list of names, not `1`.";
downloadCandlesticks::period = "The option \"Period\" must be \"daily\", \"weekly\", \"monthly\" or \"yearly\", not `1`.";

Options[downloadCandlesticks] = {"Tickers" -> Automatic, "Period" -> "weekly", "StartDate" -> {2024, 11, 1}, "EndDate" -> {2026, 11, 13}, "Folder" -> Automatic, "Retries" -> 2, "Overwrite" -> False};

downloadCandlesticks[OptionsPattern[]] :=
  Module[{period = ToLowerCase[OptionValue["Period"]], folder = Replace[OptionValue["Folder"], Automatic -> $defaultFolder], tickers = OptionValue["Tickers"],
      retries = OptionValue["Retries"], overwrite = TrueQ[OptionValue["Overwrite"]], start, end, done = {}, kept = {}, failed = {}, rows, file, total, tickersFile},
    If[! MemberQ[{"daily", "weekly", "monthly", "yearly"}, period], Message[downloadCandlesticks::period, OptionValue["Period"]]; Return[$Failed]];
    If[tickers === Automatic,
      tickersFile = FileNameJoin[{$packageDirectory, "Tickers.txt"}];
      tickers = If[FileExistsQ[tickersFile], Select[StringTrim /@ Import[tickersFile, "List"], # =!= "" &], $Failed]];
    If[! (ListQ[tickers] && tickers =!= {} && AllTrue[tickers, StringQ]), Message[downloadCandlesticks::tickers, OptionValue["Tickers"]]; Return[$Failed]];
    start = Take[Flatten[{OptionValue["StartDate"]}], 3]; end = Take[Flatten[{OptionValue["EndDate"]}], 3];
    If[! DirectoryQ[folder], CreateDirectory[folder, CreateIntermediateDirectories -> True]];
    total = Length[tickers];
    Do[
      file = FileNameJoin[{folder, tickers[[i]] <> "_" <> period <> ".wxf"}];
      If[FileExistsQ[file] && ! overwrite,
        AppendTo[kept, tickers[[i]]],
        rows = {};
        Do[rows = financialDailyRows[tickers[[i]], start, end]; If[rows =!= {}, Break[]], {retries + 1}];
        If[rows === {},
          AppendTo[failed, tickers[[i]]],
          Export[file, weeklyFromDaily[rows, period], "WXF"]; AppendTo[done, tickers[[i]]]]];
      If[TrueQ[$Notebooks], Null, If[Mod[i, 25] == 0, Print[i, " of ", total, " tickers"]]],
      {i, total}];
    <|"Done" -> done, "Kept" -> kept, "Failed" -> failed|>];

Options[loadCandlesticks] = {"Folder" -> Automatic};
loadCandlesticks[ticker_String, period_String : "weekly", OptionsPattern[]] :=
  With[{file = FileNameJoin[{Replace[OptionValue["Folder"], Automatic -> $defaultFolder], ticker <> "_" <> ToLowerCase[period] <> ".wxf"}]},
    If[FileExistsQ[file], Import[file, "WXF"], {}]];

Options[availableTickers] = {"Period" -> "weekly", "Folder" -> Automatic};
availableTickers[OptionsPattern[]] :=
  With[{folder = Replace[OptionValue["Folder"], Automatic -> $defaultFolder], suffix = "_" <> ToLowerCase[OptionValue["Period"]]},
    Sort[StringDrop[FileBaseName[#], -StringLength[suffix]] & /@ FileNames["*" <> suffix <> ".wxf", folder]]];

(* ---------------------------------------------------------------------------------------------------- the segments *)

(* Does the span (highs hs, lows ls, at least two candlesticks) make a strict segment in direction dir ("U" or "D")? The position of the lowest, the highest, the second lowest and the second
   highest candlestick of the span decide: the span is an up segment when its lowest candlestick is at the start and the highest at the end, with the variations for plateaus and two-candlestick spans. *)
strictSegmentQ[dir_String, hs_List, ls_List] :=
  Module[{m = Length[hs], oL, oH, pLow, pHigh, p2Low, p2High, inside},
    oL = Ordering[ls]; oH = Ordering[hs];
    pLow = oL[[1]]; pHigh = oH[[-1]]; p2Low = oL[[2]]; p2High = oH[[-2]];
    inside = (pLow == 1 && pHigh == 1);
    If[dir === "U",
      (inside && p2High == m) || (pLow == 1 && pHigh == m) || (pLow == m && pHigh == m && p2Low == 1) || (pLow == m && m == 2 && p2Low == 1) ||
        (p2High == 1 && p2Low == 1 && pHigh == m && pLow == m),
      (inside && p2Low == m) || (pHigh == 1 && pLow == m) || (pHigh == m && pLow == m && p2High == 1) || (pHigh == m && m == 2 && p2High == 1) ||
        (p2High == 1 && p2Low == 1 && pHigh == m && pLow == m)]];

strictSegments[highs_List, lows_List] :=
  Module[{n = Length[highs], peak, valley, peaks = {}, valleys = {}, segments = {}},
    If[n != Length[lows] || n < 2, Return[{}]];
    (* a peak: High above both neighbours; a valley: Low below both neighbours; the first and the last candlestick are not decided *)
    peak = Table[k > 1 && k < n && highs[[k]] > highs[[k - 1]] && highs[[k]] > highs[[k + 1]], {k, n}];
    valley = Table[k > 1 && k < n && lows[[k]] < lows[[k - 1]] && lows[[k]] < lows[[k + 1]], {k, n}];
    Do[
      (* candlestick m arrives: candlestick m - 1 is now confirmed as a peak or a valley *)
      If[peak[[m - 1]], AppendTo[peaks, m - 1]];
      If[valley[[m - 1]], AppendTo[valleys, m - 1]];
      Do[If[strictSegmentQ["U", highs[[v ;; m]], lows[[v ;; m]]],
          AppendTo[segments, <|"Direction" -> "U", "FromIndex" -> v, "ToIndex" -> m, "FromPrice" -> lows[[v]], "ToPrice" -> highs[[m]]|>]], {v, valleys}];
      Do[If[strictSegmentQ["D", highs[[p ;; m]], lows[[p ;; m]]],
          AppendTo[segments, <|"Direction" -> "D", "FromIndex" -> p, "ToIndex" -> m, "FromPrice" -> highs[[p]], "ToPrice" -> lows[[m]]|>]], {p, peaks}],
      {m, 2, n}];
    segments];

strictSegments[candles_] := With[{rows = candleRows[candles]}, strictSegments[rows[[All, "High"]], rows[[All, "Low"]]]];

candleRows[t_Tabular] := Association /@ Normal[t];
candleRows[d_Dataset] := Association /@ Normal[d];
candleRows[l_List] := Association /@ l;

(* ---------------------------------------------------------------------------------------------------- the feature set *)

segmentGraph[segments_List] :=
  Module[{unique = DeleteDuplicatesBy[segments, {#["FromIndex"], #["ToIndex"]} &]},
    Graph[Sort[DeleteDuplicates[Flatten[{#["FromIndex"], #["ToIndex"]} & /@ unique]]],
      DirectedEdge[#["FromIndex"], #["ToIndex"]] & /@ unique,
      EdgeWeight -> ((#["ToIndex"] - #["FromIndex"] + I (#["ToPrice"] - #["FromPrice"])) & /@ unique)]];

buildLevelFeatureSet[candles_] :=
  Module[{rows = candleRows[candles], segments},
    segments = strictSegments[rows[[All, "High"]], rows[[All, "Low"]]];
    <|"Candlesticks" -> rows, "Segments" -> segments, "Graph" :> segmentGraph[segments]|>];

End[];
EndPackage[];
