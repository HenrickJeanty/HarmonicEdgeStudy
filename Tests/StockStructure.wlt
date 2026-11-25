(* Tests of Kernel\StockStructure.wl: the segments of the graph, the feature set, the weekly merging and the saved files. Made-up candlesticks: no data and no internet needed.
   Run: TestReport["<package>\Tests\StockStructure.wlt"]. The file loads the code itself if it is not loaded. *)
With[{root = If[StringQ[$TestFileName], ParentDirectory[DirectoryName[$TestFileName]], Directory[]]},
  If[DownValues[Evaluate[Symbol["StockAnalyzer`Studies`StockStructure`strictSegments"]]] === {},
    Get[FileNameJoin[{root, "Kernel", "StockStructure.wl"}]]]];

segments = StockAnalyzer`Studies`StockStructure`strictSegments;
featureSet = StockAnalyzer`Studies`StockStructure`buildLevelFeatureSet;
resample = StockAnalyzer`Studies`StockStructure`weeklyFromDaily;
download = StockAnalyzer`Studies`StockStructure`downloadCandlesticks;
load = StockAnalyzer`Studies`StockStructure`loadCandlesticks;
tickersOf = StockAnalyzer`Studies`StockStructure`availableTickers;

(* six candlesticks: a peak at 2 (High 12) and a valley at 4 (Low 7) *)
highs = {10, 12, 11, 9, 10, 13}; lows = {8, 9, 8.5, 7, 8, 10};
key[s_] := Lookup[s, {"Direction", "FromIndex", "ToIndex", "FromPrice", "ToPrice"}];

(* the peak 2 is followed by two down segments (to 3: High of 2 to Low of 3; to 4: the lowest Low so far), the valley 4 by two up segments (to 5 and to 6, the new High) *)
VerificationTest[
  key /@ segments[highs, lows],
  {{"D", 2, 3, 12, 8.5}, {"D", 2, 4, 12, 7}, {"U", 4, 5, 7, 10}, {"U", 4, 6, 7, 13}}, TestID -> "the segments of six candlesticks"]

(* a series that only rises has no peak and no valley: no segment *)
VerificationTest[segments[{1, 2, 3, 4, 5}, {0, 1, 2, 3, 4}], {}, TestID -> "no peak, no valley, no segment"]

VerificationTest[segments[{1}, {0}], {}, TestID -> "one candlestick"]

(* the segments go forward in time and are ordered by the candlestick that completes them *)
VerificationTest[
  With[{s = segments[highs, lows]}, OrderedQ[s[[All, "ToIndex"]]] && AllTrue[s, #["FromIndex"] < #["ToIndex"] &]],
  True, TestID -> "forward in time, ordered by ToIndex"]

(* candlesticks as associations, a Tabular or a Dataset give the same segments as the lists *)
VerificationTest[
  With[{rows = Table[<|"High" -> highs[[i]], "Low" -> lows[[i]]|>, {i, 6}]},
    Equal[segments[rows], segments[Tabular[rows]], segments[Dataset[rows]], segments[highs, lows]]],
  True, TestID -> "the forms of the candlesticks"]

(* the feature set: the candlesticks, the segments and, when it is read, the graph with the complex weights ToIndex - FromIndex + I (ToPrice - FromPrice) *)
VerificationTest[
  With[{fs = featureSet[Table[<|"High" -> highs[[i]], "Low" -> lows[[i]]|>, {i, 6}]]},
    {Sort[Keys[fs]], Length[fs["Segments"]], VertexList[fs["Graph"]], EdgeCount[fs["Graph"]], DirectedGraphQ[fs["Graph"]],
     Sort[PropertyValue[{fs["Graph"], DirectedEdge[2, 4]}, EdgeWeight]]}],
  {{"Candlesticks", "Graph", "Segments"}, 4, {2, 3, 4, 5, 6}, 4, True, Sort[PropertyValue[{Graph[{2 \[DirectedEdge] 4}, EdgeWeight -> {2 - 5 I}], 2 \[DirectedEdge] 4}, EdgeWeight]]}, TestID -> "the feature set"]

(* weekly candlesticks from daily ones: weeks start on Monday (2024-12-02 was a Monday); Open of the first day, highest High, lowest Low, Close of the last *)
daily = {
  <|"Date" -> DateObject[{2024, 11, 29}], "Open" -> 5, "High" -> 6, "Low" -> 4, "Close" -> 5.5|>,
  <|"Date" -> DateObject[{2024, 12, 2}], "Open" -> 10, "High" -> 12, "Low" -> 9, "Close" -> 11|>,
  <|"Date" -> DateObject[{2024, 12, 3}], "Open" -> 11, "High" -> 15, "Low" -> 10, "Close" -> 14|>,
  <|"Date" -> DateObject[{2024, 12, 6}], "Open" -> 14, "High" -> 14, "Low" -> 8, "Close" -> 9|>,
  <|"Date" -> DateObject[{2024, 12, 9}], "Open" -> 9, "High" -> 10, "Low" -> 7, "Close" -> 8|>};

VerificationTest[
  Lookup[#, {"Open", "High", "Low", "Close"}] & /@ resample[daily, "weekly"],
  {{5, 6, 4, 5.5}, {10, 15, 8, 9}, {9, 10, 7, 8}}, TestID -> "weekly candlesticks from daily ones"]

VerificationTest[First[resample[daily, "weekly"]]["Date"] === DateObject[{2024, 11, 29}] && resample[daily, "weekly"][[2]]["Date"] === DateObject[{2024, 12, 2}], True, TestID -> "the date is the first day of the week"]

VerificationTest[Length[resample[daily, "monthly"]], 2, TestID -> "monthly candlesticks"]
VerificationTest[resample[daily, "daily"], daily, TestID -> "daily stays daily"]

(* saved files: written to a folder of its own, read back, listed *)
VerificationTest[
  Module[{folder = FileNameJoin[{$TemporaryDirectory, "HarmonicEdgeStudyTest" <> ToString[RandomInteger[10^9]]}], result},
    CreateDirectory[folder];
    Export[FileNameJoin[{folder, "ZZZ_weekly.wxf"}], daily, "WXF"];
    Export[FileNameJoin[{folder, "AAA_weekly.wxf"}], daily, "WXF"];
    Export[FileNameJoin[{folder, "MMM_monthly.wxf"}], daily, "WXF"];
    result = {tickersOf["Folder" -> folder], tickersOf["Folder" -> folder, "Period" -> "monthly"], load["ZZZ", "weekly", "Folder" -> folder] === daily, load["NONE", "weekly", "Folder" -> folder]};
    DeleteDirectory[folder, DeleteContents -> True];
    result],
  {{"AAA", "ZZZ"}, {"MMM"}, True, {}}, TestID -> "saved candlesticks: list and read"]

(* wrong options are refused with a message, before anything is downloaded *)
VerificationTest[Quiet[download["Period" -> "hourly"]], $Failed, TestID -> "wrong period"]
VerificationTest[Quiet[download["Tickers" -> 5]], $Failed, TestID -> "wrong tickers"]
