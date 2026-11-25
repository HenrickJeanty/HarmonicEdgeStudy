(* MakeFigures.wl: the three figures of the post (Documentation/Figures) from the table of numbers Documentation/HarmonicBaseline_numbers.wl.
   The numbers file holds only the aggregated results (mean percentiles and their intervals), so the figures can be redrawn without any data.
   To recompute the numbers from your own run (Results/HarmonicStatistics and Results/HarmonicBaseline, about 2 minutes), set $recompute = True before running this file.
   Run: Get["<package>/Documentation/MakeFigures.wl"] *)

root = ParentDirectory[DirectoryName[$InputFileName]];
out = FileNameJoin[{root, "Documentation", "Figures"}];
numbersFile = FileNameJoin[{root, "Documentation", "HarmonicBaseline_numbers.wl"}];
If[! DirectoryQ[out], CreateDirectory[out]];

If[FileExistsQ[numbersFile] && ! TrueQ[$recompute],
  (* the numbers were computed before: read them *)
  {overall, byPatternTicker, byPatternLeg, byPatternNearest} = Lookup[Get[numbersFile], {"Overall", "ByPatternTicker", "ByPatternLargest", "ByPatternNearest"}],
  Quiet[Get[FileNameJoin[{root, "Kernel", "init.m"}]]];
  (* the data saved by the study *)
  vertices = Flatten[#["Vertices"] & /@ (Import[#, "WXF"] & /@ FileNames["*.wxf", FileNameJoin[{root, "Results", "HarmonicBaseline"}]]), 1];
  patterns = Flatten[Import[#, "WXF"] & /@ FileNames["*.wxf", FileNameJoin[{root, "Results", "HarmonicStatistics"}]], 1];

  (* one comparison: the mean percentile and its 95 % interval, for span and height *)
  cmp[by_, opts___] := Normal[harmonicBaselineCompare[patterns, vertices, "By" -> by, "Resamples" -> 2000, "Seed" -> 1, opts]];

  overall = {
    {"same ticker, window, level, direction", cmp[{}, "MatchOn" -> {"Ticker"}, "MinBaseline" -> 3][[1]]},
    {"+ arriving leg of similar size (nearest leg, all tickers)", cmp[{}, "MatchOn" -> {"Leg"}, "LegBy" -> "Nearest", "LegBand" -> 1.25, "MinBaseline" -> 20][[1]]},
    {"+ arriving leg of similar size (largest leg, all tickers)", cmp[{}, "MatchOn" -> {"Leg"}, "LegBy" -> "Largest", "LegBand" -> 1.25, "MinBaseline" -> 20][[1]]},
    {"same ticker + similar nearest leg (band 1.5)", cmp[{}, "MatchOn" -> {"Ticker", "Leg"}, "LegBy" -> "Nearest", "LegBand" -> 1.5, "MinBaseline" -> 3][[1]]}};
  byPatternTicker = cmp[{"Pattern"}, "MatchOn" -> {"Ticker"}, "MinBaseline" -> 3];
  byPatternLeg = cmp[{"Pattern"}, "MatchOn" -> {"Leg"}, "LegBy" -> "Largest", "LegBand" -> 1.25, "MinBaseline" -> 20];
  byPatternNearest = cmp[{"Pattern"}, "MatchOn" -> {"Leg"}, "LegBy" -> "Nearest", "LegBand" -> 1.25, "MinBaseline" -> 20];
  Put[<|"Overall" -> overall, "ByPatternTicker" -> byPatternTicker, "ByPatternLargest" -> byPatternLeg, "ByPatternNearest" -> byPatternNearest|>, numbersFile]];

(* ---- style ---- *)
spanColor = RGBColor[0.16, 0.44, 0.86]; heightColor = RGBColor[0.85, 0.45, 0.05];
ink = GrayLevel[0.15]; grid = GrayLevel[0.85];
fontStyle = {FontFamily -> "Arial", FontSize -> 13, ink};

(* x is stretched by 25 so that a circle is round: the percentile axis spans only 0.3 *)
sx[x_] := 25 x;

forest[rows_, labels_, xRange_, size_, title_, labelWidth_ : 0.0] :=
  Module[{n = Length[rows], xs = Range[xRange[[1]], xRange[[2]], 0.05]},
    Graphics[{
      grid, Table[Line[{{sx[x], 0.3}, {sx[x], n + 0.2}}], {x, xs}],
      Dashed, ink, Thickness[0.002], Line[{{sx[0.5], 0.3}, {sx[0.5], n + 0.2}}], Thickness[0.004],
      Table[{
         {spanColor, Thickness[0.004], Dashing[None], Line[{{sx[rows[[i]]["SpanLow"]], n + 1 - i + 0.2}, {sx[rows[[i]]["SpanHigh"]], n + 1 - i + 0.2}}], Disk[{sx[rows[[i]]["SpanPercentile"]], n + 1 - i + 0.2}, 0.09]},
         {heightColor, Thickness[0.004], Dashing[None], Line[{{sx[rows[[i]]["HeightLow"]], n + 1 - i - 0.2}, {sx[rows[[i]]["HeightHigh"]], n + 1 - i - 0.2}}],
          Polygon[{sx[rows[[i]]["HeightPercentile"]], n + 1 - i - 0.2} + # & /@ {{-0.11, 0}, {0, 0.12}, {0.11, 0}, {0, -0.12}}]}}, {i, n}],
      ink, Table[Text[Style[labels[[i]], fontStyle], {sx[xRange[[1]]] - 0.15, n + 1 - i}, {1, 0}], {i, n}],
      Table[Text[Style[NumberForm[x, {2, 2}], fontStyle], {sx[x], 0.1}, {0, 1}], {x, xs}],
      Text[Style[title, Bold, FontSize -> 14, ink], {Mean[sx /@ xRange] - labelWidth/2, n + 0.7}]},
     PlotRange -> {{sx[xRange[[1]]] - labelWidth, sx[xRange[[2]]] + 0.2}, {-0.4, n + 1}},
     ImageSize -> size, ImagePadding -> {{5, 5}, {5, 5}}, Background -> White]];

legend = Row[{Graphics[{spanColor, Disk[{0, 0}, 0.5]}, ImageSize -> 14], " length of the edge (candlesticks)      ", Graphics[{heightColor, Polygon[{{-0.5, 0}, {0, 0.7}, {0.5, 0}, {0, -0.7}}]}, ImageSize -> 14], " height of the edge (% of the price at D)"}, BaseStyle -> fontStyle];

(* ---- Figure 2: the four ways of choosing the comparison vertices ---- *)
fig2 = forest[overall[[All, 2]], overall[[All, 1]], {0.40, 0.60}, 1000, "Mean percentile of the pattern's edge among its matched vertices (0.5 = no difference)", 11];
Export[FileNameJoin[{out, "Fig_HarmonicBaseline_Overall.png"}], Rasterize[Column[{fig2, legend}, Alignment -> Center, Background -> White], Background -> White, ImageResolution -> 150]];

(* ---- Figure 3: pattern by pattern, same ticker only against largest leg matched ---- *)
names = byPatternTicker[[All, "Pattern"]];
left = forest[byPatternTicker, names, {0.40, 0.70}, 560, "Same ticker only", 3.2];
right = forest[byPatternLeg, names, {0.40, 0.70}, 560, "+ largest arriving leg of similar size", 3.2];
Export[FileNameJoin[{out, "Fig_HarmonicBaseline_ByPattern.png"}],
  Rasterize[Grid[{{left, right}, {SpanFromLeft}, {Item[legend, ItemSize -> Full]}}, Alignment -> Center, Background -> White, Spacings -> {0, 0.5}], Background -> White, ImageResolution -> 150]];

(* ---- Figure 1: what is compared (a schematic) ---- *)
xa = {{0, 0}, {1, 3}, {2, 1.4}, {3, 2.4}, {4, 0.6}};   (* X A B C D, bullish pattern: A is the high, D the low *)
pat = Graphics[{
    {GrayLevel[0.6], Thickness[0.004], Line[{{-1, 2.2}, {0, 0}}]},
    {ink, Thickness[0.006], Line[xa]},
    {GrayLevel[0.55], Dashed, Thickness[0.003], Line[{xa[[2]], xa[[5]]}]},
    {spanColor, Thickness[0.008], Arrowheads[0.04], Arrow[{xa[[5]], {9, 3.1}}]},
    {ink, PointSize[0.025], Point[xa]},
    MapIndexed[Text[Style[{"X", "A", "B", "C", "D"}[[#2[[1]]]], Bold, 15, ink], #1 + If[#2[[1]] == 1 || #2[[1]] == 3 || #2[[1]] == 5, {0, -0.3}, {0, 0.3}]] &, xa],
    Text[Style["dashed: the chord A to D", 12, GrayLevel[0.4]], {2.3, -0.3}],
    Text[Style["longest edge from D", 13, spanColor], {7.2, 1.0}],
    Text[Style["completed harmonic pattern", Bold, 14, ink], {3.5, 4.0}]},
  PlotRange -> {{-1.3, 9.5}, {-0.6, 4.4}}, ImageSize -> 440, Background -> White];
base = Graphics[{
    {ink, Thickness[0.006], Line[{{0, 3.2}, {1.5, 2.6}, {3, 0.7}}]},
    {spanColor, Thickness[0.008], Arrowheads[0.04], Arrow[{{3, 0.7}, {9, 3.1}}]},
    {ink, PointSize[0.025], Point[{{0, 3.2}, {3, 0.7}}]},
    Text[Style["a leg arrives", 12, GrayLevel[0.4]], {0.9, 1.4}],
    Text[Style["longest edge from the valley", 13, spanColor], {7.0, 1.0}],
    Text[Style["any other valley (or peak)", Bold, 14, ink], {3.5, 4.0}]},
  PlotRange -> {{-1.3, 9.5}, {-0.6, 4.4}}, ImageSize -> 440, Background -> White];
Export[FileNameJoin[{out, "Fig_HarmonicBaseline_Idea.png"}], Rasterize[Row[{pat, base}, Background -> White], Background -> White, ImageResolution -> 150]];
