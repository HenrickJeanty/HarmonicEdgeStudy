(* Tests of harmonicGraphDefinitions and completeHarmonicMatches (Kernel\HarmonicCompletions.wl). Made-up matches and segments: no data needed.
   Run: TestReport["<package>\\Tests\\HarmonicCompletions.wlt"]. The file loads the study itself if it is not loaded. *)
With[{root = If[StringQ[$TestFileName], ParentDirectory[DirectoryName[$TestFileName]], Directory[]]},
  (* the test file is read as a whole, so the symbols exist before this line runs: look for a definition, not a name *)
  If[DownValues[Evaluate[Symbol["StockAnalyzer`Studies`HarmonicCompletions`completeHarmonicMatches"]]] === {},
    Get[FileNameJoin[{root, "Kernel", "HarmonicCompletions.wl"}]]]];

seg[from_, to_, fromPrice_, toPrice_] := <|"FromIndex" -> from, "ToIndex" -> to, "FromPrice" -> fromPrice, "ToPrice" -> toPrice|>;

(* a bullish crab made up: X=1 (10), A=2 (20), B=3 (14), C=4 (18); the leg C -> D goes down and D can be candlestick 5, 6 or 7 (prices 8, 7, 6) *)
match[d_, dPrice_] := <|"Pattern" -> "Crab", "Direction" -> "Bullish", "Points" -> {"X", "A", "B", "C", "D"}, "Indices" -> {1, 2, 3, 4, d},
  "Prices" -> {10, 20, 14, 18, dPrice}, "Edges" -> Partition[{1, 2, 3, 4, d}, 2, 1], "Measures" -> <||>, "Violation" -> 0.|>;
matches3 = {match[5, 8], match[6, 7], match[7, 6]};
legs = {seg[1, 2, 10, 20], seg[2, 3, 20, 14], seg[3, 4, 14, 18], seg[4, 5, 18, 8], seg[4, 6, 18, 7], seg[4, 7, 18, 6]};
chords3 = {seg[2, 5, 20, 8], seg[2, 6, 20, 7], seg[2, 7, 20, 6]};
complete = StockAnalyzer`Studies`HarmonicCompletions`completeHarmonicMatches;

(* the graph definitions *)
VerificationTest[
  Sort[EdgeList[StockAnalyzer`Studies`HarmonicCompletions`harmonicGraphDefinitions[]["Crab"]]],
  Sort[{"X" \[DirectedEdge] "A", "A" \[DirectedEdge] "B", "B" \[DirectedEdge] "C", "C" \[DirectedEdge] "D", "A" \[DirectedEdge] "D", "D" \[DirectedEdge] "E"}], TestID -> "the crab has the chord A->D and the confirmation D->E"]

(* ABCD: D is below B, so the highest vertex A has the segment A -> D *)
VerificationTest[
  Sort[EdgeList[StockAnalyzer`Studies`HarmonicCompletions`harmonicGraphDefinitions[]["ABCD"]]],
  Sort[{"A" \[DirectedEdge] "B", "B" \[DirectedEdge] "C", "C" \[DirectedEdge] "D", "A" \[DirectedEdge] "D", "D" \[DirectedEdge] "E"}], TestID -> "ABCD has the chord A->D and the confirmation D->E"]

(* Cypher: C is above A, so the chord is X -> C and there is no A -> D *)
VerificationTest[
  Sort[EdgeList[StockAnalyzer`Studies`HarmonicCompletions`harmonicGraphDefinitions[]["Cypher"]]],
  Sort[{"X" \[DirectedEdge] "A", "A" \[DirectedEdge] "B", "B" \[DirectedEdge] "C", "C" \[DirectedEdge] "D", "X" \[DirectedEdge] "C", "D" \[DirectedEdge] "E"}], TestID -> "the Cypher has the chord X->C and the confirmation D->E"]

VerificationTest[
  Table[MemberQ[EdgeList[StockAnalyzer`Studies`HarmonicCompletions`harmonicGraphDefinitions[][name]], "A" \[DirectedEdge] "D"], {name, {"Gartley", "Bat", "Butterfly", "Crab", "DeepCrab", "Cypher"}}],
  {True, True, True, True, True, False}, TestID -> "A->D for all the five-point patterns except the Cypher"]

VerificationTest[
  EdgeCount[StockAnalyzer`Studies`HarmonicCompletions`harmonicGraphDefinitions["RequireChord" -> False]["Crab"]], 5, TestID -> "RequireChord False: no chord in the graph"]

VerificationTest[
  EdgeCount[StockAnalyzer`Studies`HarmonicCompletions`harmonicGraphDefinitions["Confirm" -> False]["Crab"]], 5, TestID -> "Confirm False: no confirmation edge, the chord stays"]

(* the graphs: the Gartley, Bat, Butterfly, Crab and DeepCrab are isomorphic, and so are the Cypher and the Shark; the two groups and ABCD differ *)
VerificationTest[
  With[{d = StockAnalyzer`Studies`HarmonicCompletions`harmonicGraphDefinitions[]},
    {AllTrue[{"Bat", "Butterfly", "Crab", "DeepCrab"}, IsomorphicGraphQ[d["Gartley"], d[#]] &], IsomorphicGraphQ[d["Cypher"], d["Shark"]],
     IsomorphicGraphQ[d["Gartley"], d["Cypher"]], IsomorphicGraphQ[d["Gartley"], d["ABCD"]], IsomorphicGraphQ[d["Cypher"], d["ABCD"]]}],
  {True, True, False, False, False}, TestID -> "the isomorphism classes of the pattern graphs"]

VerificationTest[
  Sort[Keys[StockAnalyzer`Studies`HarmonicCompletions`harmonicGraphDefinitions[]]],
  Sort[{"Gartley", "Bat", "Butterfly", "Crab", "DeepCrab", "Cypher", "ABCD", "Shark"}], TestID -> "the eight patterns"]

(* Shark: Carney's labels O, X, A, B, C, the chord O -> B *)
VerificationTest[
  Sort[EdgeList[StockAnalyzer`Studies`HarmonicCompletions`harmonicGraphDefinitions[]["Shark"]]],
  Sort[{"O" \[DirectedEdge] "X", "X" \[DirectedEdge] "A", "A" \[DirectedEdge] "B", "B" \[DirectedEdge] "C", "O" \[DirectedEdge] "B", "C" \[DirectedEdge] "E"}], TestID -> "the Shark has the chord O->B and the confirmation C->E"]

VerificationTest[
  AllTrue[Values[StockAnalyzer`Studies`HarmonicCompletions`harmonicGraphDefinitions[]], DirectedGraphQ], True, TestID -> "all the graphs are directed"]

(* the leg C -> D goes on to candlesticks 5, 6, 7 and only 7 has an edge D -> E (up, opposite to the leg): one crab, D = 7, completed at 9 *)
VerificationTest[
  With[{r = complete[matches3, Join[legs, chords3, {seg[7, 9, 6, 12]}]]},
    {Length[r], r[[1]]["DIndex"], r[[1]]["CompletionIndex"], r[[1]]["Candidates"], r[[1]]["CandidatesWithEdge"], r[[1]]["ReversalEdges"]}],
  {1, 7, 9, 3, 1, 1}, TestID -> "one crab for the chain of D, counted at the D that has an edge D->E"]

VerificationTest[
  With[{r = complete[matches3, Join[legs, chords3, {seg[7, 9, 6, 12]}]]}, r[[1]]["LongestEdge"]],
  <|"FromIndex" -> 7, "ToIndex" -> 9, "Span" -> 2, "PriceChange" -> 6, "ToPrice" -> 12|>, TestID -> "the longest edge from D is recorded"]

(* the chord A -> D is in the edges of the result *)
VerificationTest[
  With[{r = complete[matches3, Join[legs, chords3, {seg[7, 9, 6, 12]}]]}, MemberQ[r[[1]]["Edges"], {2, 7}]],
  True, TestID -> "the chord is in the edges"]

(* no edge D -> E at all: nothing is completed *)
VerificationTest[
  complete[matches3, Join[legs, chords3]], {}, TestID -> "no edge D->E: no pattern"]

(* an edge that leaves D in the same direction as C -> D does not complete it (down again from 7) *)
VerificationTest[
  complete[matches3, Join[legs, chords3, {seg[7, 9, 6, 3]}]], {}, TestID -> "an edge in the same direction does not complete"]

(* without the chord A -> D the candidate does not count, unless it is not required *)
VerificationTest[
  complete[matches3, Join[legs, {seg[2, 5, 20, 8], seg[2, 6, 20, 7]}, {seg[7, 9, 6, 12]}]], {}, TestID -> "without the chord: no pattern"]

VerificationTest[
  Length[complete[matches3, Join[legs, {seg[7, 9, 6, 12]}], "RequireChord" -> False]], 1, TestID -> "RequireChord False: the chord is not needed"]

(* two candidates with an edge D -> E: the one with the longest edge is counted (by span), or by price *)
VerificationTest[
  With[{segs = Join[legs, chords3, {seg[6, 7, 7, 9], seg[7, 15, 6, 7]}]},
    {complete[matches3, segs][[1]]["DIndex"], complete[matches3, segs, "LongestBy" -> "Price"][[1]]["DIndex"]}],
  {7, 6}, TestID -> "the longest edge, by span and by price"]

(* the candidates of the result *)
VerificationTest[
  With[{segs = Join[legs, chords3, {seg[6, 7, 7, 9], seg[7, 15, 6, 7]}]}, Lookup[complete[matches3, segs][[1]], {"Candidates", "CandidatesWithEdge", "ReversalEdges"}]],
  {3, 2, 1}, TestID -> "the numbers of candidates"]

(* the first candlestick reached by an edge D -> E marks the completion, the longest edge is another one *)
VerificationTest[
  With[{r = complete[matches3, Join[legs, chords3, {seg[7, 8, 6, 9], seg[7, 20, 6, 12]}]]}, {r[[1]]["CompletionIndex"], r[[1]]["LongestEdge"]["ToIndex"], r[[1]]["ReversalEdges"]}],
  {8, 20, 2}, TestID -> "E is the first candlestick reached, the longest edge may go further"]

(* two different X, A, B, C: two patterns, sorted by their completion *)
VerificationTest[
  With[{m2 = <|"Pattern" -> "Crab", "Direction" -> "Bullish", "Points" -> {"X", "A", "B", "C", "D"}, "Indices" -> {21, 22, 23, 24, 25}, "Prices" -> {10, 20, 14, 18, 8},
       "Edges" -> Partition[{21, 22, 23, 24, 25}, 2, 1], "Measures" -> <||>, "Violation" -> 0.|>,
      segs = Join[legs, chords3, {seg[7, 9, 6, 12]}, {seg[21, 22, 10, 20], seg[22, 23, 20, 14], seg[23, 24, 14, 18], seg[24, 25, 18, 8], seg[22, 25, 20, 8], seg[25, 26, 8, 12]}]},
    #["CompletionIndex"] & /@ complete[Append[matches3, m2], segs]],
  {9, 26}, TestID -> "two groups, two patterns"]

(* ABCD (A = the first point, D below B): the chord A -> D (1 -> 4) is needed *)
abcd = <|"Pattern" -> "ABCD", "Direction" -> "Bullish", "Points" -> {"A", "B", "C", "D"}, "Indices" -> {1, 2, 3, 4}, "Prices" -> {20, 14, 18, 12}, "Edges" -> Partition[{1, 2, 3, 4}, 2, 1],
  "Measures" -> <||>, "Violation" -> 0.|>;
abcdLegs = {seg[1, 2, 20, 14], seg[2, 3, 14, 18], seg[3, 4, 18, 12], seg[4, 6, 12, 17]};

VerificationTest[
  {Length[complete[{abcd}, Append[abcdLegs, seg[1, 4, 20, 12]]]], Length[complete[{abcd}, abcdLegs]], Length[complete[{abcd}, abcdLegs, "RequireChord" -> False]]},
  {1, 0, 1}, TestID -> "ABCD: the chord A->D is needed"]

VerificationTest[
  complete[{abcd}, Append[abcdLegs, seg[1, 4, 20, 12]]][[1]]["ChordEdge"], {1, 4}, TestID -> "ABCD: the chord edge"]

(* Cypher: C (24) is above A (20), the chord is X -> C (1 -> 4), not A -> D *)
cypher = <|"Pattern" -> "Cypher", "Direction" -> "Bullish", "Points" -> {"X", "A", "B", "C", "D"}, "Indices" -> {1, 2, 3, 4, 5}, "Prices" -> {10, 20, 14, 24, 13}, "Edges" -> Partition[{1, 2, 3, 4, 5}, 2, 1],
  "Measures" -> <||>, "Violation" -> 0.|>;
cypherLegs = {seg[1, 2, 10, 20], seg[2, 3, 20, 14], seg[3, 4, 14, 24], seg[4, 5, 24, 13], seg[5, 7, 13, 18]};

VerificationTest[
  {Length[complete[{cypher}, Append[cypherLegs, seg[1, 4, 10, 24]]]], Length[complete[{cypher}, Append[cypherLegs, seg[2, 5, 20, 13]]]], Length[complete[{cypher}, cypherLegs, "RequireChord" -> False]]},
  {1, 0, 1}, TestID -> "Cypher: the chord X->C is needed, A->D does not do"]

VerificationTest[
  With[{r = complete[{cypher}, Append[cypherLegs, seg[1, 4, 10, 24]]][[1]]}, {r["ChordEdge"], MemberQ[r["Edges"], {1, 4}], r["CompletionIndex"]}],
  {{1, 4}, True, 7}, TestID -> "Cypher: the chord edge and its completion"]

(* the segments may be a Dataset or a Tabular *)
VerificationTest[
  Length[complete[matches3, Dataset[Join[legs, chords3, {seg[7, 9, 6, 12]}]]]], 1, TestID -> "segments as a Dataset"]

(* nothing in, nothing out *)
VerificationTest[
  complete[{}, {seg[1, 2, 3, 4]}], {}, TestID -> "no matches"]

(* ---- the Shark: O=0 (candlestick 1), X=100 (2), A=60 (3: 0.4 of OX), B=140 (4: 1.4 of OX from O), C=-4 (5: BC = 144 = 1.8 of AB = 80; C is 1.04 of OX from X, on the side of O) ---- *)
sharkSegs = {seg[1, 2, 0, 100], seg[2, 3, 100, 60], seg[3, 4, 60, 140], seg[4, 5, 140, -4]};
findShark = StockAnalyzer`Studies`HarmonicCompletions`findSharkMatches;

VerificationTest[
  With[{r = findShark[sharkSegs]}, {Length[r], r[[1]]["Pattern"], r[[1]]["Indices"], r[[1]]["Direction"], r[[1]]["Points"]}],
  {1, "Shark", {1, 2, 3, 4, 5}, "Bullish", {"O", "X", "A", "B", "C"}}, TestID -> "the Shark is found"]

VerificationTest[
  Round[Lookup[findShark[sharkSegs][[1]]["Measures"], {"AofOX", "BofOX", "CofAB", "CofOX"}], 0.001], {0.4, 1.4, 1.8, 1.04}, TestID -> "the Shark ratios"]

(* A retraces too much (0.8 of OX) *)
VerificationTest[
  findShark[{seg[1, 2, 0, 100], seg[2, 3, 100, 20], seg[3, 4, 20, 140], seg[4, 5, 140, -4]}], {}, TestID -> "the Shark: A retraces too much"]

(* B does not go beyond X (B = 90) *)
VerificationTest[
  findShark[{seg[1, 2, 0, 100], seg[2, 3, 100, 60], seg[3, 4, 60, 90], seg[4, 5, 90, -4]}], {}, TestID -> "the Shark: B stays inside OX"]

(* C does not come back near O (C = 60) *)
VerificationTest[
  findShark[{seg[1, 2, 0, 100], seg[2, 3, 100, 60], seg[3, 4, 60, 140], seg[4, 5, 140, 60]}], {}, TestID -> "the Shark: C stops too soon"]

(* the bearish Shark is the mirror image *)
VerificationTest[
  With[{r = findShark[sharkSegs /. {a_Association :> <|a, "FromPrice" -> -a["FromPrice"], "ToPrice" -> -a["ToPrice"]|>}]}, {Length[r], r[[1]]["Direction"]}],
  {1, "Bearish"}, TestID -> "the bearish Shark"]

(* the range of a ratio can be widened by the tolerance or the scale *)
VerificationTest[
  {Length[findShark[sharkSegs, "Tolerance" -> 0.]], Length[findShark[Join[Most[sharkSegs], {seg[4, 5, 140, -20]}], "Tolerance" -> 0.]], Length[findShark[Join[Most[sharkSegs], {seg[4, 5, 140, -20]}], "Tolerance" -> 0.2]]},
  {1, 0, 1}, TestID -> "the Shark: tolerance"]

(* the confirmation: an edge C -> E, and the chord O -> B (1 -> 4) *)
VerificationTest[
  With[{m = findShark[sharkSegs], e = seg[5, 7, -4, 30], chord = seg[1, 4, 0, 140]},
    {Length[complete[m, Append[sharkSegs, e]]], Length[complete[m, Join[sharkSegs, {e, chord}]]], Length[complete[m, Append[sharkSegs, chord]]]}],
  {0, 1, 0}, TestID -> "the Shark needs the chord O->B and the edge C->E"]

VerificationTest[
  With[{r = complete[findShark[sharkSegs], Join[sharkSegs, {seg[5, 7, -4, 30], seg[1, 4, 0, 140]}]][[1]]}, {r["ChordEdge"], r["DIndex"], r["CompletionIndex"], MemberQ[r["Edges"], {1, 4}]}],
  {{1, 4}, 5, 7, True}, TestID -> "the completed Shark"]

(* findHarmonicCompletions with the name Shark needs no graph *)
VerificationTest[
  Length[StockAnalyzer`Studies`HarmonicCompletions`findHarmonicCompletions[<|"Segments" -> Join[sharkSegs, {seg[5, 7, -4, 30], seg[1, 4, 0, 140]}]|>, "Shark"]], 1, TestID -> "findHarmonicCompletions of the Shark alone"]

(* ---- the isomorphism method: the Shark of the fixture as a subgraph of a graph with the chord and the confirmation edge C -> E ---- *)
sharkAll = Join[sharkSegs, {seg[5, 7, -4, 30], seg[1, 4, 0, 140]}];
sharkGraph = Graph[Range[7], DirectedEdge[#["FromIndex"], #["ToIndex"]] & /@ sharkAll];
byGraph = StockAnalyzer`Studies`HarmonicCompletions`findHarmonicMatchesByGraph;

VerificationTest[
  With[{r = byGraph[<|"Graph" -> sharkGraph, "Segments" -> sharkAll|>, "Shark"]}, {Length[r], r[[1]]["Pattern"], r[[1]]["Indices"], r[[1]]["Direction"]}],
  {1, "Shark", {1, 2, 3, 4, 5}, "Bullish"}, TestID -> "the Shark as an isomorphic subgraph"]

(* the same record as the walk of findSharkMatches *)
VerificationTest[
  byGraph[<|"Graph" -> sharkGraph, "Segments" -> sharkAll|>, "Shark"] === findShark[sharkAll], True, TestID -> "the graph method and the walk give the same Shark"]

(* without the confirmation edge C -> E there is no subgraph; without the chord neither *)
VerificationTest[
  {byGraph[<|"Graph" -> Graph[Range[7], DirectedEdge[#["FromIndex"], #["ToIndex"]] & /@ Append[sharkSegs, seg[1, 4, 0, 140]]], "Segments" -> sharkAll|>, "Shark"],
   byGraph[<|"Graph" -> Graph[Range[7], DirectedEdge[#["FromIndex"], #["ToIndex"]] & /@ Append[sharkSegs, seg[5, 7, -4, 30]]], "Segments" -> sharkAll|>, "Shark"]},
  {{}, {}}, TestID -> "the Shark needs the edge C->E and the chord O->B in the graph"]

(* with RequireChord False the chord may be missing *)
VerificationTest[
  Length[byGraph[<|"Graph" -> Graph[Range[7], DirectedEdge[#["FromIndex"], #["ToIndex"]] & /@ Append[sharkSegs, seg[5, 7, -4, 30]]], "Segments" -> sharkAll|>, "Shark", "RequireChord" -> False]], 1,
  TestID -> "the graph method with RequireChord False"]
