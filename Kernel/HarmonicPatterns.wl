(* ::Package:: *)

(* ===========================================================================
   HarmonicPatterns.wl  --  the harmonic patterns (Gartley, Bat, Butterfly, Crab, DeepCrab, Cypher, ABCD) found in the segments of a stock

   A pattern is a path X -> A -> B -> C -> D of consecutive segments (A -> B -> C -> D for the ABCD) that alternate in direction and whose leg ratios are inside the
   published ranges (a tolerance of 0.05 is added to every range). Two finders give the same matches: "PathSearch" (default: walks the segments, prunes by the ratios)
   and "FindIsomorphicSubgraph" (the path as a small graph, searched in featureSet["Graph"]).

   Leg ratios (names used in the rules)
     BofXA  = |AB| / |XA|      B retracement of XA
     CofAB  = |BC| / |AB|      C retracement of AB
     DofXA  = |AD| / |XA|      D as a retracement (< 1) or extension (> 1) of XA, measured from A
     CDofBC = |CD| / |BC|      CD extension of BC            (measured, not filtered)
     CDofAB = |CD| / |AB|      CD against AB (1 for ABCD)
     CofXA, DofXC              the Cypher
   A rule {name, lo, hi} holds when lo - tol <= ratio <= hi + tol. The Violation of a match is the largest distance of a filtered ratio outside its range.
   The ranges are the commonly quoted ones (thinkmarkets, forexbee, dhan, forextraininggroup, ebc.com as of 2026-11-08); edit $harmonicPatterns to change them.

   WARNING (look-ahead): the peaks and valleys of the graph are only known in hindsight. A match describes the chart; it does not predict it.
   =========================================================================== *)

BeginPackage["StockAnalyzer`HarmonicPatterns`"];

$harmonicPatterns::usage =
  "$harmonicPatterns is an Association: pattern name -> <|\"Points\", \"Rules\" (filters, {ratio, lo, hi}), \"Info\" (measured only)|>. " <>
  "Defined: Gartley, Bat, Butterfly, Crab, DeepCrab, Cypher, ABCD. Edit or add a row to define another pattern.";

harmonicPatternGraph::usage =
  "harmonicPatternGraph[name] gives the directed path graph of a pattern (vertices labelled X, A, B, C, D).";

harmonicMeasures::usage =
  "harmonicMeasures[prices] gives the leg ratios (BofXA, CofAB, DofXA, CDofBC, CDofAB) that can be computed from the prices of the points " <>
  "{X, A, B, C, D} (or {A, B, C, D} for 4 points, taken as A..D).";

findHarmonicPatterns::usage =
  "findHarmonicPatterns[featureSet, name, opts] gives the matches (a list of Associations) of a pattern (a name, a list of names or All) " <>
  "in the strict graph of a featureSet. Each match has Pattern, Direction (Bullish when D is a low), Points, Indices, Prices, Edges, " <>
  "CompletionIndex, Measures and Violation. Options: \"Tolerance\" (0.05), \"Method\" (\"PathSearch\" or \"FindIsomorphicSubgraph\"), " <>
  "\"RatioScale\" (1; every ratio range multiplied by this factor, for the placebo scan).";

Begin["`Private`"];

(* ---- leg ratios ------------------------------------------------------------------------------------------------------------------------- *)

(* name -> {points needed, function of the Association of prices} *)
$measureDefs = <|
  "BofXA"  -> {{"X", "A", "B"},      Abs[#B - #A]/Abs[#A - #X] &},
  "CofAB"  -> {{"A", "B", "C"},      Abs[#C - #B]/Abs[#B - #A] &},
  "DofXA"  -> {{"X", "A", "D"},      Abs[#D - #A]/Abs[#A - #X] &},
  "CDofBC" -> {{"B", "C", "D"},      Abs[#D - #C]/Abs[#C - #B] &},
  "CDofAB" -> {{"A", "B", "C", "D"}, Abs[#D - #C]/Abs[#B - #A] &},
  (* Cypher: C beyond A, |XC| against |XA|; D retraces XC: |CD| against |XC| *)
  "CofXA"  -> {{"X", "A", "C"},      Abs[#C - #X]/Abs[#A - #X] &},
  "DofXC"  -> {{"X", "C", "D"},      Abs[#D - #C]/Abs[#C - #X] &}
|>;

measureValue[name_String, pts_Association] :=
  Module[{v = Quiet[Check[$measureDefs[name][[2]][pts], Infinity]]},
    If[NumericQ[v], N[v], Infinity]];

(* every measure whose points are all present *)
allMeasures[pts_Association] :=
  Association @ KeyValueMap[
    If[SubsetQ[Keys[pts], #2[[1]]], #1 -> measureValue[#1, pts], Nothing] &, $measureDefs];

harmonicMeasures[prices_List] :=
  allMeasures[AssociationThread[Take[If[Length[prices] == 4, {"A", "B", "C", "D"}, {"X", "A", "B", "C", "D"}], Length[prices]], prices]];

(* ---- pattern table ---------------------------------------------------------------------------------------------------------------------- *)

$harmonicPatterns = <|
  "Gartley" -> <|"Points" -> {"X", "A", "B", "C", "D"},
    "Rules" -> {{"BofXA", 0.618, 0.618}, {"CofAB", 0.382, 0.886}, {"DofXA", 0.786, 0.786}},
    "Info"  -> {{"CDofBC", 1.272, 1.618}}|>,
  "Bat" -> <|"Points" -> {"X", "A", "B", "C", "D"},
    "Rules" -> {{"BofXA", 0.382, 0.5}, {"CofAB", 0.382, 0.886}, {"DofXA", 0.886, 0.886}},
    "Info"  -> {{"CDofBC", 1.618, 2.618}}|>,
  "Butterfly" -> <|"Points" -> {"X", "A", "B", "C", "D"},
    "Rules" -> {{"BofXA", 0.786, 0.786}, {"CofAB", 0.382, 0.886}, {"DofXA", 1.27, 1.618}},
    "Info"  -> {{"CDofBC", 1.618, 2.24}}|>,
  "Crab" -> <|"Points" -> {"X", "A", "B", "C", "D"},
    "Rules" -> {{"BofXA", 0.382, 0.618}, {"CofAB", 0.382, 0.886}, {"DofXA", 1.618, 1.618}},
    "Info"  -> {{"CDofBC", 2.24, 3.618}}|>,
  "DeepCrab" -> <|"Points" -> {"X", "A", "B", "C", "D"},
    "Rules" -> {{"BofXA", 0.886, 0.886}, {"CofAB", 0.382, 0.886}, {"DofXA", 1.618, 1.618}},
    "Info"  -> {{"CDofBC", 2.24, 3.618}}|>,
  "Cypher" -> <|"Points" -> {"X", "A", "B", "C", "D"},
    "Rules" -> {{"BofXA", 0.382, 0.618}, {"CofXA", 1.272, 1.414}, {"DofXC", 0.786, 0.786}},
    "Info"  -> {}|>,
  (* C of AB: 0.382 to 0.886 (ebc.com; 0.618 and 0.786 are the cleanest, the ratio is recorded, so the narrower range is a filter on the result) *)
  "ABCD" -> <|"Points" -> {"A", "B", "C", "D"},
    "Rules" -> {{"CofAB", 0.382, 0.886}, {"CDofAB", 1., 1.}},
    "Info"  -> {{"CDofBC", 1.27, 1.618}}|>
|>;

pathGraphN[n_Integer] := Graph[Range[n], DirectedEdge @@@ Partition[Range[n], 2, 1]];

harmonicPatternGraph[name_String] :=
  With[{pts = $harmonicPatterns[name]["Points"]},
    Graph[Range[Length[pts]], DirectedEdge @@@ Partition[Range[Length[pts]], 2, 1],
      VertexLabels -> Thread[Range[Length[pts]] -> pts]]];

(* ---- rule checks ------------------------------------------------------------------------------------------------------------------------ *)

(* distance of a ratio outside its range, 0 when inside *)
ruleViolation[{m_String, lo_, hi_}, pts_Association] :=
  With[{v = measureValue[m, pts]}, If[v === Infinity, Infinity, Max[lo - v, v - hi, 0.]]];

(* largest violation among the rules whose points are all present *)
violation[rules_List, pts_Association] :=
  Max[Append[
    ruleViolation[#, pts] & /@ Select[rules, SubsetQ[Keys[pts], $measureDefs[#[[1]]][[1]]] &],
    0.]];

(* consecutive legs must alternate in direction *)
alternatesQ[prices_List] :=
  And @@ Table[(prices[[i + 1]] - prices[[i]]) (prices[[i + 2]] - prices[[i + 1]]) < 0, {i, Length[prices] - 2}];

(* structural validity, independent of the ratio ranges (which imply it only for the published ratios): B lies between X and A, and C lies
   between B and A (a bullish C cannot go below X, a bearish C cannot go above X). Cypher is exempt from the C rule (C is beyond A). *)
geometryOK[name_String, pts_Association] :=
  And[
    If[SubsetQ[Keys[pts], {"X", "A", "B"}], (pts["B"] - pts["X"]) (pts["A"] - pts["B"]) > 0, True],
    If[name =!= "Cypher" && SubsetQ[Keys[pts], {"A", "B", "C"}], (pts["C"] - pts["B"]) (pts["A"] - pts["C"]) > 0, True]];

(* placebo: every ratio range of the rules multiplied by one factor (1 = the published ratios) *)
scaledRules[rules_List, scale_] := {#[[1]], #[[2]] scale, #[[3]] scale} & /@ rules;

(* ---- the match record ------------------------------------------------------------------------------------------------------------------- *)

makeMatch[name_String, idx_List, pr_List, viol_] :=
  Module[{spec = $harmonicPatterns[name], labels, pts},
    labels = spec["Points"]; pts = AssociationThread[labels, pr];
    <|"Pattern" -> name,
      "Direction" -> If[pr[[-1]] < pr[[-2]], "Bullish", "Bearish"],
      "Points" -> labels, "Indices" -> idx, "Prices" -> pr,
      "Edges" -> Partition[idx, 2, 1],
      "CompletionIndex" -> Last[idx],
      "Measures" -> allMeasures[pts],
      "Violation" -> viol|>];

(* ---- finder 1: walk the segments -------------------------------------------------------------------------------------------------------- *)

pathSearch[segs_List, name_String, tol_, scale_ : 1] :=
  Module[{spec = $harmonicPatterns[name], labels, n, rules, out, results = {}, extend},
    labels = spec["Points"]; n = Length[labels]; rules = scaledRules[spec["Rules"], scale];
    out = GroupBy[segs, #["FromIndex"] &];
    extend[idx_List, pr_List] :=
      Module[{pts = AssociationThread[Take[labels, Length[idx]], pr], viol},
        viol = violation[rules, pts];
        If[viol <= tol && geometryOK[name, pts],
          If[Length[idx] == n,
            AppendTo[results, makeMatch[name, idx, pr, viol]],
            Do[
              (* the next segment must start at the price where the last one ended: a candle that is both a peak and a valley has two
                 prices (its High and its Low), and a leg may not arrive at one and leave from the other *)
              If[s["FromPrice"] == Last[pr] && (s["ToPrice"] - Last[pr]) (Last[pr] - pr[[-2]]) < 0,
                extend[Append[idx, s["ToIndex"]], Append[pr, s["ToPrice"]]]],
              {s, Lookup[out, Last[idx], {}]}]]]];
    Do[
      extend[{s["FromIndex"], s["ToIndex"]}, {s["FromPrice"], s["ToPrice"]}],
      {s, segs}];
    results];

(* ---- finder 2: FindIsomorphicSubgraph on the stock graph -------------------------------------------------------------------------------- *)

isoSearch[fs_, segs_List, name_String, tol_, scale_ : 1] :=
  Module[{spec = $harmonicPatterns[name], labels, n, rules, g, subs, lookup, results = {}},
    labels = spec["Points"]; n = Length[labels]; rules = scaledRules[spec["Rules"], scale];
    g = fs["Graph"];
    If[Head[g] === Dataset, g = Normal[g]];
    lookup = Association[(({#["FromIndex"], #["ToIndex"]} -> #) & /@ segs)];
    subs = FindIsomorphicSubgraph[g, pathGraphN[n], All];
    Do[
      Module[{idx = Sort[VertexList[sub]], edges, segsOf, pr},
        edges = Partition[idx, 2, 1];
        segsOf = Lookup[lookup, edges, Missing[]];
        If[FreeQ[segsOf, _Missing],
          pr = Prepend[#["ToPrice"] & /@ segsOf, First[segsOf]["FromPrice"]];
          If[alternatesQ[pr] &&
              (* consecutive legs share their price at the joint (see pathSearch) *)
              And @@ Table[segsOf[[i]]["ToPrice"] == segsOf[[i + 1]]["FromPrice"], {i, Length[segsOf] - 1}] &&
              geometryOK[name, AssociationThread[labels, pr]],
            With[{viol = violation[rules, AssociationThread[labels, pr]]},
              If[viol <= tol, AppendTo[results, makeMatch[name, idx, pr, viol]]]]]]],
      {sub, subs}];
    results];

(* ---- public finder ---------------------------------------------------------------------------------------------------------------------- *)

Options[findHarmonicPatterns] = {"Tolerance" -> 0.05, "Method" -> "PathSearch", "RatioScale" -> 1};

findHarmonicPatterns[fs_, namesArg_, OptionsPattern[]] :=
  Module[{names, segs, tol = OptionValue["Tolerance"], method = OptionValue["Method"], res},
    names = Which[namesArg === All, Keys[$harmonicPatterns], StringQ[namesArg], {namesArg}, True, namesArg];
    (* one segment per {From, To}: the table can hold the same segment once per edge type *)
    segs = fs["Segments"];
    If[! ListQ[segs], segs = Normal[segs]];   (* a Tabular / Dataset -> list of Associations *)
    segs = DeleteDuplicatesBy[Select[segs, AssociationQ], {#["FromIndex"], #["ToIndex"]} &];
    res = Flatten[
      Map[
        Function[name,
          If[method === "FindIsomorphicSubgraph",
            isoSearch[fs, segs, name, tol, OptionValue["RatioScale"]],
            pathSearch[segs, name, tol, OptionValue["RatioScale"]]]],
        names], 1];
    SortBy[res, {#["CompletionIndex"], #["Pattern"]} &]
  ];

End[];
EndPackage[];
