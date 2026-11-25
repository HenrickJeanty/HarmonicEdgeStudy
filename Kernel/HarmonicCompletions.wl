(* ::Package:: *)

(* ====================================================================== *)
(* HarmonicCompletions.wl                                                  *)
(* ====================================================================== *)
(*
  Harmonic patterns as small directed graphs that also have a chord, and that count only when they are COMPLETED by a new edge D -> E.

    Gartley, Bat, Butterfly, Crab, DeepCrab, ABCD:  X->A, A->B, B->C, C->D and A->D   (ABCD has no X)
    Cypher:                                         X->A, A->B, B->C, C->D and X->C
  The chord joins the ends of the outer envelope: in the bullish Gartley, Bat, Butterfly, Crab, DeepCrab and ABCD the highest vertex is A and D is the lowest point after
  it, so A -> D is a segment; in the bullish Cypher C is above A, so X -> C is a segment (the bearish patterns are the converse). The Shark (Scott Carney's O, X, A, B, C; it looks like the Cypher with other ratios) has the chord O->B and is confirmed by C->E:
    Shark:                                          O->X, X->A, A->B, B->C and O->B
  It is not in the table of HarmonicPatterns.wl, so findSharkMatches finds it here.

  Why a completion: the leg C -> D can keep going (candlestick N, N+1, N+2, ...) while its ratios stay inside the range, and the graph has an edge C -> D and an
  edge A -> D for each of these candlesticks. The pattern is not finished until the price turns: the new edge D -> E (in the direction opposite to C -> D) marks the
  completion, E is the first candlestick of such an edge. Among the candidate D of the same X, A, B, C, the one counted is the one with the longest edge starting at it.

  The graph is NOT simplified: every vertex and edge is kept (E must stay in the graph).

    Get["<project>\\Studies\\HarmonicCompletions.wl"];
    harmonicGraphDefinitions[]
    findHarmonicCompletions[featureSet, All]
*)

Scan[Function[name, If[Names["Global`" <> name] =!= {}, ClearAll[Evaluate["Global`" <> name]]]],
  {"harmonicGraphDefinitions", "completeHarmonicMatches", "findHarmonicCompletions", "findSharkMatches", "findHarmonicMatchesByGraph"}];

BeginPackage["StockAnalyzer`Studies`HarmonicCompletions`"];

findSharkMatches::usage =
  "findSharkMatches[segments] finds the Shark patterns (Scott Carney's O, X, A, B, C) in the segments (associations with FromIndex, ToIndex, FromPrice, ToPrice): a path O->X->A->B->C of alternating legs in which A retraces 0.382-0.50 of OX, " <>
  "B is 1.13-1.618 of OX measured from O (beyond X), C is 1.618-2.24 of AB and C lies 0.886-1.13 of OX from X (on the side of O). The ranges are in $sharkRules of the file. " <>
  "The matches have the keys of the other patterns (\"Pattern\" -> \"Shark\", \"Points\" -> {\"O\", \"X\", \"A\", \"B\", \"C\"}, \"Indices\", \"Prices\", \"Measures\", \"Violation\") and go to completeHarmonicMatches. " <>
  "Options: \"Tolerance\" -> 0.05 (absolute, added to every range, as in findHarmonicPatterns), \"RatioScale\" -> 1 (every range multiplied by it).";

harmonicGraphDefinitions::usage =
  "harmonicGraphDefinitions[] gives an Association from the pattern name (\"Gartley\", \"Bat\", \"Butterfly\", \"Crab\", \"DeepCrab\", \"Cypher\", \"ABCD\", \"Shark\") to its directed Graph, with the vertices named by the points X, A, B, C, D (O, X, A, B, C for the Shark, with the chord O->B): " <>
  "the legs X->A, A->B, B->C, C->D and the chord: A->D for the Gartley, Bat, Butterfly, Crab, DeepCrab and ABCD (the highest vertex of the bullish pattern is A, the lowest of the bearish one), X->C for the Cypher (the highest vertex is C). " <>
  "The graph also has the confirmation edge from the last point to the vertex E (D->E, C->E for the Shark): a pattern is complete only when this edge exists. " <>
  "Options: \"RequireChord\" -> Automatic (every pattern has its chord; False leaves it out), \"Confirm\" -> True (False leaves out the vertex E and its edge). " <>
  "The Gartley, Bat, Butterfly, Crab and DeepCrab graphs are isomorphic, and so are the Cypher and the Shark: only the ratio ranges tell them apart.";

completeHarmonicMatches::usage =
  "completeHarmonicMatches[matches, segments] keeps, among the matches (associations with \"Pattern\", \"Indices\", \"Prices\" like the matches of findHarmonicPatterns), only the completed ones: " <>
  "the segments (associations with FromIndex, ToIndex, FromPrice, ToPrice; a list, a Dataset or a Tabular) must have the chord of the pattern (A->D, or X->C for the Cypher; if required) and an edge D->E that leaves D in the direction opposite to C->D. " <>
  "Of the candidate D of the same pattern, X, A, B and C only the one with the longest edge starting at it is kept. Each result has the keys of the match and \"DIndex\", \"CompletionIndex\" (E, the first candlestick reached by an edge D->E), " <>
  "\"LongestEdge\" (an Association with FromIndex, ToIndex, Span, PriceChange, ToPrice), \"ReversalEdges\" (how many edges D->E), \"Candidates\" (the D that satisfy the ratios and the chord) and \"CandidatesWithEdge\" (those that also have an edge D->E). " <>
  "Each result also has \"ChordEdge\". Options: \"RequireChord\" -> Automatic (every pattern needs its chord; False: not needed), \"LongestBy\" -> \"Span\" (the number of candlesticks of the edge; \"Price\": the size of its price change; the other one breaks ties).";

findHarmonicMatchesByGraph::usage =
  "findHarmonicMatchesByGraph[featureSet, names] finds the harmonic patterns as isomorphic subgraphs of featureSet[\"Graph\"]: the graph of each pattern has its legs, its chord and the confirmation edge D->E (C->E for the Shark), and the patterns whose graphs are isomorphic " <>
  "share one FindIsomorphicSubgraph search; the ratio ranges (the rules of the table, and $sharkRules for the Shark) tell them apart afterwards. The matches go to completeHarmonicMatches. " <>
  "names: All, a name or a list of names. Options: \"Tolerance\" -> 0.05, \"RatioScale\" -> 1, \"RequireChord\" -> Automatic.";

findHarmonicCompletions::usage =
  "findHarmonicCompletions[featureSet, names] finds the harmonic patterns in featureSet (the result of buildLevelFeatureSet: an Association with \"Segments\", and \"Graph\" for the method \"Isomorphism\") and keeps the completed ones (see completeHarmonicMatches). " <>
  "names: All, a name or a list of names (\"Shark\" is found by findSharkMatches, the others by findHarmonicPatterns of HarmonicPatterns.wl). \"DIndex\" is the last point of the pattern (C for the Shark). The graph is not simplified. Options: \"Tolerance\" -> 0.05, \"Method\" -> \"PathSearch\" (the walk of findHarmonicPatterns, the default; \"FindIsomorphicSubgraph\" is its search of a plain path; \"Isomorphism\" searches the graphs of findHarmonicMatchesByGraph, with the chord and the confirmation edge, all the patterns including the Shark), \"RatioScale\" -> 1, \"RequireChord\" -> Automatic, \"LongestBy\" -> \"Span\", " <>
  "";

Begin["`Private`"];

$studiesDirectory = DirectoryName[$InputFileName];

(* the table and the finder of the patterns *)
If[DownValues[Evaluate[Symbol["StockAnalyzer`HarmonicPatterns`findHarmonicPatterns"]]] === {},
  Get[FileNameJoin[{$studiesDirectory, "HarmonicPatterns.wl"}]]];

(* the points of each pattern, as in the table of HarmonicPatterns.wl *)
$points = <|
  "Gartley" -> {"X", "A", "B", "C", "D"}, "Bat" -> {"X", "A", "B", "C", "D"}, "Butterfly" -> {"X", "A", "B", "C", "D"},
  "Crab" -> {"X", "A", "B", "C", "D"}, "DeepCrab" -> {"X", "A", "B", "C", "D"}, "Cypher" -> {"X", "A", "B", "C", "D"},
  "ABCD" -> {"A", "B", "C", "D"},
  (* Scott Carney's labels; the confirmation edge leaves the last point, C *)
  "Shark" -> {"O", "X", "A", "B", "C"}|>;

(* The chord of a pattern is the edge from the first to the last point of the outer envelope. In a bullish pattern the highest vertex is A for the Gartley, Bat, Butterfly,
   Crab, DeepCrab and ABCD (D is the lowest point after A, so A -> D is a segment), and it is C for the Cypher (C is above A, so X -> C is a segment); the bearish versions
   are the converse. The edge always goes from the earlier to the later vertex, so the chord is the same for the bullish and the bearish pattern. *)
$chordPoints = <|"Gartley" -> {"A", "D"}, "Bat" -> {"A", "D"}, "Butterfly" -> {"A", "D"}, "Crab" -> {"A", "D"}, "DeepCrab" -> {"A", "D"}, "Cypher" -> {"X", "C"}, "ABCD" -> {"A", "D"}, "Shark" -> {"O", "B"}|>;

(* the positions, in the list of the points of the pattern, of the two ends of its chord *)
chordPositions[name_String] :=
  With[{points = Lookup[$points, name, {"X", "A", "B", "C", "D"}], ends = Lookup[$chordPoints, name, {"A", "D"}]},
    Flatten[Position[points, #] & /@ ends]];

(* is the chord required for this pattern? *)
requireChord[option_] := option =!= False;

(* ---------------------------------------------------------------------------------------------------- the graphs *)

Options[harmonicGraphDefinitions] = {"RequireChord" -> Automatic, "Confirm" -> True};

(* the graph of a pattern: its legs, its chord and the confirmation edge from its last point to the extra vertex E *)
harmonicGraphDefinitions[OptionsPattern[]] :=
  Association[
    KeyValueMap[
      Function[{name, points},
        name -> Graph[
          Join[points, If[OptionValue["Confirm"] =!= False, {"E"}, {}]],
          Join[DirectedEdge @@@ Partition[points, 2, 1],
            If[requireChord[OptionValue["RequireChord"]], {DirectedEdge @@ $chordPoints[name]}, {}],
            If[OptionValue["Confirm"] =!= False, {DirectedEdge[Last[points], "E"]}, {}]],
          VertexLabels -> "Name"]],
      $points]];

(* ---------------------------------------------------------------------------------------------------- the completion *)

Options[completeHarmonicMatches] = {"RequireChord" -> Automatic, "LongestBy" -> "Span"};

(* one segment per {From, To} with the keys that are needed *)
cleanSegments[segments_] :=
  Module[{list = If[ListQ[segments], segments, Normal[segments]]},
    DeleteDuplicatesBy[Select[list, AssociationQ], {#["FromIndex"], #["ToIndex"], #["FromPrice"], #["ToPrice"]} &]];

completeHarmonicMatches[matches_List, segments_, OptionsPattern[]] :=
  Module[{segs = cleanSegments[segments], byFrom, chords, longestBy = OptionValue["LongestBy"], records, groups, chosen},
    byFrom = GroupBy[segs, #["FromIndex"] &];
    chords = Association[(({#["FromIndex"], #["ToIndex"], #["FromPrice"], #["ToPrice"]} -> True) & /@ segs)];
    (* one record for each match that has its chord: the edges D -> E that leave D in the direction opposite to C -> D *)
    records = Reap[
      Do[
        Module[{idx = m["Indices"], pr = m["Prices"], n, d, dPrice, cPrice, reversal, longest, hasChord, chordEnds, chordEdge},
          n = Length[idx]; d = idx[[n]]; dPrice = pr[[n]]; cPrice = pr[[n - 1]];
          (* the chord of this pattern: its two ends, as candlestick numbers and prices *)
          chordEnds = chordPositions[m["Pattern"]];
          chordEdge = {idx[[chordEnds[[1]]]], idx[[chordEnds[[2]]]]};
          hasChord = Lookup[chords, Key[{chordEdge[[1]], chordEdge[[2]], pr[[chordEnds[[1]]]], pr[[chordEnds[[2]]]]}], False];
          If[! requireChord[OptionValue["RequireChord"]] || hasChord,
            reversal = Select[Lookup[byFrom, d, {}], #["FromPrice"] == dPrice && (#["ToPrice"] - dPrice) (dPrice - cPrice) < 0 &];
            longest = If[reversal === {}, Missing["NoEdge"],
              First[SortBy[reversal,
                If[longestBy === "Price",
                  {-Abs[#["ToPrice"] - #["FromPrice"]], -(#["ToIndex"] - #["FromIndex"]), #["ToIndex"]},
                  {-(#["ToIndex"] - #["FromIndex"]), -Abs[#["ToPrice"] - #["FromPrice"]], #["ToIndex"]}] &]]];
            Sow[<|"Match" -> m, "Key" -> {m["Pattern"], Most[idx]}, "D" -> d, "DPrice" -> dPrice, "Reversal" -> reversal, "Longest" -> longest, "HasChord" -> hasChord, "ChordEdge" -> chordEdge|>]]],
        {m, matches}]][[2]];
    records = If[records === {}, {}, First[records]];
    groups = GroupBy[records, #["Key"] &];
    chosen = Map[
      Function[group,
        Module[{withEdge = Select[group, ! MissingQ[#["Longest"]] &], best},
          If[withEdge === {},
            Nothing,
            best = First[SortBy[withEdge,
              With[{l = #["Longest"]},
                If[longestBy === "Price",
                  {-Abs[l["ToPrice"] - l["FromPrice"]], -(l["ToIndex"] - l["FromIndex"]), #["D"]},
                  {-(l["ToIndex"] - l["FromIndex"]), -Abs[l["ToPrice"] - l["FromPrice"]], #["D"]}]] &]];
            With[{m = best["Match"], l = best["Longest"], first = Min[#["ToIndex"] & /@ best["Reversal"]]},
              Join[m,
                <|"Edges" -> If[best["HasChord"], Append[Lookup[m, "Edges", Partition[m["Indices"], 2, 1]], best["ChordEdge"]], Lookup[m, "Edges", Partition[m["Indices"], 2, 1]]],
                  "ChordEdge" -> best["ChordEdge"],
                  "DIndex" -> best["D"], "CompletionIndex" -> first,
                  "LongestEdge" -> <|"FromIndex" -> l["FromIndex"], "ToIndex" -> l["ToIndex"], "Span" -> l["ToIndex"] - l["FromIndex"],
                    "PriceChange" -> l["ToPrice"] - l["FromPrice"], "ToPrice" -> l["ToPrice"]|>,
                  "ReversalEdges" -> Length[best["Reversal"]],
                  "Candidates" -> Length[group], "CandidatesWithEdge" -> Length[withEdge]|>]]]]],
      Values[groups]];
    SortBy[chosen, {#["CompletionIndex"], #["Pattern"]} &]];

(* ---------------------------------------------------------------------------------------------------- the Shark *)

(* The Shark of Scott Carney (2011), points O, X, A, B, C. It looks like the Cypher (its highest vertex, in the bullish version, is B, so the chord is O -> B) with other ratios:
     A   retraces OX:                      |AX| / |OX| in 0.382 - 0.50
     B   is an extension of OX from O:     |BO| / |OX| in 1.13 - 1.618, beyond X
     C   against AB:                       |CB| / |BA| in 1.618 - 2.24
     C   against OX, measured from X:      |CX| / |OX| in 0.886 - 1.13, on the side of O
   (the 0.886 retracement and the 1.13 reciprocal ratio of the completion zone). Change the ranges here. *)
$sharkRules = <|"AofOX" -> {0.382, 0.5}, "BofOX" -> {1.13, 1.618}, "CofAB" -> {1.618, 2.24}, "CofOX" -> {0.886, 1.13}|>;

(* how far a ratio is outside its range (0 inside) *)
outside[value_, {lo_, hi_}] := Max[lo - value, value - hi, 0.];

Options[findSharkMatches] = {"Tolerance" -> 0.05, "RatioScale" -> 1};

findSharkMatches[segments_, OptionsPattern[]] :=
  Module[{segs = cleanSegments[segments], tol = OptionValue["Tolerance"], scale = OptionValue["RatioScale"], rules, out, results = {}, extend},
    rules = Map[scale # &, $sharkRules, {2}];
    out = GroupBy[segs, #["FromIndex"] &];
    (* idx and pr: the candlestick numbers and prices of O, X, A, ... so far; the legs alternate and each starts at the price where the last one ended *)
    extend[idx_List, pr_List] :=
      Module[{n = Length[idx], viol = 0., ok = True, measures = <||>},
        If[n == 3,
          (* A: between O and X, a retracement of OX *)
          ok = (pr[[3]] - pr[[1]]) (pr[[2]] - pr[[3]]) > 0;
          measures = <|"AofOX" -> Abs[pr[[3]] - pr[[2]]]/Abs[pr[[2]] - pr[[1]]]|>;
          viol = outside[measures["AofOX"], rules["AofOX"]]];
        If[n == 4,
          (* B: beyond X, an extension of OX from O *)
          ok = (pr[[4]] - pr[[2]]) (pr[[2]] - pr[[1]]) > 0;
          measures = <|"AofOX" -> Abs[pr[[3]] - pr[[2]]]/Abs[pr[[2]] - pr[[1]]], "BofOX" -> Abs[pr[[4]] - pr[[1]]]/Abs[pr[[2]] - pr[[1]]]|>;
          viol = Max[outside[measures["AofOX"], rules["AofOX"]], outside[measures["BofOX"], rules["BofOX"]]]];
        If[n == 5,
          (* C: on the side of O, 1.618 - 2.24 of AB and 0.886 - 1.13 of OX from X *)
          ok = (pr[[5]] - pr[[2]]) (pr[[2]] - pr[[1]]) < 0;
          measures = <|"AofOX" -> Abs[pr[[3]] - pr[[2]]]/Abs[pr[[2]] - pr[[1]]], "BofOX" -> Abs[pr[[4]] - pr[[1]]]/Abs[pr[[2]] - pr[[1]]],
            "CofAB" -> Abs[pr[[5]] - pr[[4]]]/Abs[pr[[4]] - pr[[3]]], "CofOX" -> Abs[pr[[5]] - pr[[2]]]/Abs[pr[[2]] - pr[[1]]]|>;
          viol = Max[outside[measures["AofOX"], rules["AofOX"]], outside[measures["BofOX"], rules["BofOX"]], outside[measures["CofAB"], rules["CofAB"]], outside[measures["CofOX"], rules["CofOX"]]]];
        If[ok && viol <= tol,
          If[n == 5,
            AppendTo[results, <|"Pattern" -> "Shark", "Direction" -> If[pr[[5]] < pr[[4]], "Bullish", "Bearish"], "Points" -> $points["Shark"],
              "Indices" -> idx, "Prices" -> pr, "Edges" -> Partition[idx, 2, 1], "Measures" -> measures, "Violation" -> viol|>],
            Do[
              If[s["FromPrice"] == Last[pr] && (n < 2 || (s["ToPrice"] - Last[pr]) (Last[pr] - pr[[-2]]) < 0),
                extend[Append[idx, s["ToIndex"]], Append[pr, s["ToPrice"]]]],
              {s, Lookup[out, Last[idx], {}]}]]]];
    Do[extend[{s["FromIndex"], s["ToIndex"]}, {s["FromPrice"], s["ToPrice"]}], {s, segs}];
    results];

(* ---------------------------------------------------------------------------------------------------- the isomorphism method *)

(* the legs of a path must alternate in direction *)
alternating[prices_List] := And @@ Table[(prices[[i + 1]] - prices[[i]]) (prices[[i + 2]] - prices[[i + 1]]) < 0, {i, Length[prices] - 2}];

(* consecutive legs share their price at the joint (a candlestick that is a peak and a valley has two prices) *)
continuous[legs_List] := And @@ Table[legs[[i]]["ToPrice"] == legs[[i + 1]]["FromPrice"], {i, Length[legs] - 1}];

(* the Shark as one record from the candlestick numbers and the prices of O, X, A, B, C: all the directions and ranges at once (Nothing if one fails) *)
sharkRecord[idx_List, pr_List, tol_, scale_] :=
  Module[{rules = Map[scale # &, $sharkRules, {2}], measures, viol},
    If[(pr[[3]] - pr[[1]]) (pr[[2]] - pr[[3]]) > 0 && (pr[[4]] - pr[[2]]) (pr[[2]] - pr[[1]]) > 0 && (pr[[5]] - pr[[2]]) (pr[[2]] - pr[[1]]) < 0 && alternating[pr],
      measures = <|"AofOX" -> Abs[pr[[3]] - pr[[2]]]/Abs[pr[[2]] - pr[[1]]], "BofOX" -> Abs[pr[[4]] - pr[[1]]]/Abs[pr[[2]] - pr[[1]]],
        "CofAB" -> Abs[pr[[5]] - pr[[4]]]/Abs[pr[[4]] - pr[[3]]], "CofOX" -> Abs[pr[[5]] - pr[[2]]]/Abs[pr[[2]] - pr[[1]]]|>;
      viol = Max[outside[measures["AofOX"], rules["AofOX"]], outside[measures["BofOX"], rules["BofOX"]], outside[measures["CofAB"], rules["CofAB"]], outside[measures["CofOX"], rules["CofOX"]]];
      If[viol <= tol,
        <|"Pattern" -> "Shark", "Direction" -> If[pr[[5]] < pr[[4]], "Bullish", "Bearish"], "Points" -> $points["Shark"], "Indices" -> idx, "Prices" -> pr,
          "Edges" -> Partition[idx, 2, 1], "Measures" -> measures, "Violation" -> viol|>,
        Nothing],
      Nothing]];

(* a pattern of the table of HarmonicPatterns.wl as one record (its rules, alternation and geometry are those of the finder) *)
oldRecord[name_String, idx_List, pr_List, tol_, scale_] :=
  Module[{old = Function[n, Symbol["StockAnalyzer`HarmonicPatterns`Private`" <> n]], spec = Symbol["StockAnalyzer`HarmonicPatterns`$harmonicPatterns"][name], pts, viol},
    pts = AssociationThread[spec["Points"], pr];
    If[TrueQ[old["alternatesQ"][pr]] && TrueQ[old["geometryOK"][name, pts]],
      viol = old["violation"][old["scaledRules"][spec["Rules"], scale], pts];
      If[viol <= tol, old["makeMatch"][name, idx, pr, viol], Nothing],
      Nothing]];

Options[findHarmonicMatchesByGraph] = {"Tolerance" -> 0.05, "RatioScale" -> 1, "RequireChord" -> Automatic};

(* The patterns as isomorphic subgraphs of the stock graph. The graph of a pattern has its legs, its chord and the confirmation edge D -> E; the patterns whose graphs are isomorphic
   (the Gartley, Bat, Butterfly, Crab and DeepCrab; the Cypher and the Shark; ABCD alone) share ONE FindIsomorphicSubgraph search, and the ratio ranges tell them apart afterwards. *)
findHarmonicMatchesByGraph[featureSet_, names_, OptionsPattern[]] :=
  Module[{g = featureSet["Graph"], segs, lookup, defs, wanted, classes = {}, results = {}, tol = OptionValue["Tolerance"], scale = OptionValue["RatioScale"]},
    If[Head[g] === Dataset, g = Normal[g]];
    segs = DeleteDuplicatesBy[cleanSegments[featureSet["Segments"]], {#["FromIndex"], #["ToIndex"]} &];
    lookup = Association[(({#["FromIndex"], #["ToIndex"]} -> #) & /@ segs)];
    defs = harmonicGraphDefinitions["RequireChord" -> OptionValue["RequireChord"], "Confirm" -> True];
    wanted = Which[names === All, Keys[$points], StringQ[names], {names}, True, names];
    (* the patterns whose graphs are isomorphic make one class *)
    Do[
      Module[{pos = SelectFirst[Range[Length[classes]], IsomorphicGraphQ[defs[First[classes[[#]]]], defs[name]] &, None]},
        If[pos === None, AppendTo[classes, {name}], AppendTo[classes[[pos]], name]]],
      {name, wanted}];
    Do[
      Do[
        (* all the edges go forward in time and the path has one order, so the sorted vertices are the points in order *)
        Module[{vertices = Sort[VertexList[sub]]},
          Do[
            Module[{k = Length[$points[name]], idx, legs, pr, record},
              idx = Take[vertices, k];
              legs = Lookup[lookup, Partition[idx, 2, 1], Missing[]];
              If[FreeQ[legs, _Missing] && continuous[legs],
                pr = Prepend[#["ToPrice"] & /@ legs, First[legs]["FromPrice"]];
                record = If[name === "Shark", sharkRecord[idx, pr, tol, scale], oldRecord[name, idx, pr, tol, scale]];
                If[AssociationQ[record], AppendTo[results, record]]]],
            {name, class}]],
        {sub, FindIsomorphicSubgraph[g, defs[First[class]], All]}],
      {class, classes}];
    DeleteDuplicatesBy[results, {#["Pattern"], #["Indices"]} &]];

(* ---------------------------------------------------------------------------------------------------- the finder *)

Options[findHarmonicCompletions] = {"Tolerance" -> 0.05, "Method" -> "PathSearch", "RatioScale" -> 1, "RequireChord" -> Automatic, "LongestBy" -> "Span"};

findHarmonicCompletions[featureSet_, names_, OptionsPattern[]] :=
  Module[{matches = {}, segments = featureSet["Segments"], sharkWanted, oldNames},
    (* the Shark is found here (the table of HarmonicPatterns.wl has none); the other patterns by the finder *)
    sharkWanted = names === All || names === "Shark" || (ListQ[names] && MemberQ[names, "Shark"]);
    oldNames = Which[names === All, All, names === "Shark", {}, ListQ[names], DeleteCases[names, "Shark"], True, names];
    If[OptionValue["Method"] === "Isomorphism",
      (* the patterns as isomorphic subgraphs of the graph with the confirmation edge: the Shark and the patterns of the table in one search *)
      matches = findHarmonicMatchesByGraph[featureSet, names, "Tolerance" -> OptionValue["Tolerance"], "RatioScale" -> OptionValue["RatioScale"], "RequireChord" -> OptionValue["RequireChord"]];
      sharkWanted = False;
      oldNames = {}];
    If[oldNames =!= {},
      (* the harmonic finder (HarmonicPatterns.wl) *)
      matches = Symbol["StockAnalyzer`HarmonicPatterns`findHarmonicPatterns"][featureSet, oldNames,
        "Tolerance" -> OptionValue["Tolerance"], "Method" -> OptionValue["Method"], "RatioScale" -> OptionValue["RatioScale"]]];
    If[sharkWanted,
      matches = Join[matches, findSharkMatches[segments, "Tolerance" -> OptionValue["Tolerance"], "RatioScale" -> OptionValue["RatioScale"]]]];
    completeHarmonicMatches[matches, segments, "RequireChord" -> OptionValue["RequireChord"], "LongestBy" -> OptionValue["LongestBy"]]];

End[];

EndPackage[];

Scan[
  Function[listedName,
    With[{short = If[StringStartsQ[listedName, "StockAnalyzer`Studies`HarmonicCompletions`"], StringDrop[listedName, StringLength["StockAnalyzer`Studies`HarmonicCompletions`"]], listedName]},
      If[Names["Global`" <> short] =!= {},
        ClearAll[Evaluate["Global`" <> short]];
        With[{g = Symbol["Global`" <> short], p = Symbol["StockAnalyzer`Studies`HarmonicCompletions`" <> short]}, g = p]]]],
  Names["StockAnalyzer`Studies`HarmonicCompletions`*"]];
