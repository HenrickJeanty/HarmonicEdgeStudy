(* Loads the package: the candlestick merging, the pattern finder, the stock structure (data and segments) and the three studies.
   Get["<package>/Kernel/init.m"] is all that is needed; every other file can also be loaded on its own. *)

With[{dir = DirectoryName[$InputFileName]},
  Get[FileNameJoin[{dir, "Candlesticks.wl"}]];
  Get[FileNameJoin[{dir, "HarmonicPatterns.wl"}]];
  Get[FileNameJoin[{dir, "StockStructure.wl"}]];
  Get[FileNameJoin[{dir, "HarmonicCompletions.wl"}]];
  Get[FileNameJoin[{dir, "HarmonicStatistics.wl"}]];
  Get[FileNameJoin[{dir, "HarmonicBaseline.wl"}]]];

(* A notebook cell is parsed as a whole before it runs, so in a cell that loads this file and then calls its functions, each name is already a symbol of Global` when the packages are loaded;
   and a notebook-local helper may have definitions under the same name. A Global` symbol comes before the package in the context path, so the call would stay unevaluated. Here every such
   symbol gets its old definitions cleared and then stands for the function of the package. (The three studies do the same for their own names.) *)
Scan[
  Function[context,
    Scan[
      Function[listedName,
        With[{short = If[StringStartsQ[listedName, context], StringDrop[listedName, StringLength[context]], listedName]},
          If[Names["Global`" <> short] =!= {},
            ClearAll[Evaluate["Global`" <> short]];
            With[{g = Symbol["Global`" <> short], p = Symbol[context <> short]}, g = p]]]],
      Names[context <> "*"]]],
  {"StockAnalyzer`Candlesticks`", "StockAnalyzer`HarmonicPatterns`", "StockAnalyzer`Studies`StockStructure`"}];
