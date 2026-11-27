# Do completed harmonic patterns predict a longer move than any other peak or valley? 5,203 patterns, 516 stocks, no robust effect

<!-- DRAFT 2026-11-25. Not posted yet. The repository link below is where the package will be once it is published. -->

**Code and notebook:** [https://github.com/HenrickJeanty/HarmonicEdgeStudy](https://github.com/HenrickJeanty/HarmonicEdgeStudy) (MIT licence). The price data are downloaded by the notebook from your own `FinancialData` access (see "Run it yourself").

## The question

Harmonic patterns (Gartley, Bat, Butterfly, Crab, DeepCrab, Cypher, ABCD, Shark) are said to mark a turning point at their last point D: the price is expected to reverse there and run. I asked a narrow, measurable version of that claim:

> After a completed pattern, is the longest move that starts at D longer or taller than the longest move that starts at **any other peak or valley**?

"Any other peak or valley" is the baseline. Without it a number such as "the price moved 14.7 % after D" means nothing, because every turning point is followed by a move.

## Conclusion

1. **Compared with the other peaks and valleys of the same stock, the patterns look slightly better.** Their edge ranks at the 0.551 percentile (span) and 0.565 (height) among its neighbours (0.5 would mean no difference; 95 % intervals 0.537 to 0.564 and 0.550 to 0.579). Butterfly, ABCD and DeepCrab stand out most (0.58 to 0.62).
2. **Most of that is the size of the swing that arrives at D, not the ratios.** A pattern's last leg C to D is big (median 22.6 % of the price), and a big swing is followed by a big move at any vertex. When I compare each pattern only with vertices whose arriving leg has a similar size, the effect shrinks to 0.513 (span, 0.501 to 0.525) and 0.489 (height, 0.475 to 0.503). The patterns are then indistinguishable from their neighbours.
3. **Choosing among candidates adds a small bias in the patterns' favour.** When several candidate D fit the same X, A, B, C, the study keeps the one with the longest edge, which favours the patterns. Patterns with a single candidate (4,401 of 5,203) have no such selection and sit lower (0.533 and 0.549 with the same-ticker match).
4. **Pattern by pattern, one of 16 intervals excludes 0.5 on the upper side after the leg control** (Butterfly's span, 0.518 to 0.579). With 8 patterns and 2 measures, one such interval is what chance gives.

What this does not show: that the patterns cannot be traded (this is a description of the edge after D, not a signal and not a backtest), or that a different matching would not find something. The answer depends on how the neighbours are chosen, and I show four ways. It is not investment advice.

## Figures

![What is compared](https://raw.githubusercontent.com/HenrickJeanty/HarmonicEdgeStudy/master/Documentation/Figures/Fig_HarmonicBaseline_Idea.png)

*Figure 1. Left: a completed bullish pattern. The edge that leaves D in the direction opposite to C to D is the one measured (the longest such edge). Right: the baseline, any valley (or peak) with a leg arriving and edges leaving in the opposite direction.*

![Overall](https://raw.githubusercontent.com/HenrickJeanty/HarmonicEdgeStudy/master/Documentation/Figures/Fig_HarmonicBaseline_Overall.png)

*Figure 2. Mean percentile of the patterns' longest edge among the matched baseline vertices, for four ways of matching, with 95 % intervals (bootstrap over tickers). 0.5 means no difference. Circles: length in candlesticks; diamonds: height in percent of the price at D.*

![By pattern](https://raw.githubusercontent.com/HenrickJeanty/HarmonicEdgeStudy/master/Documentation/Figures/Fig_HarmonicBaseline_ByPattern.png)

*Figure 3. The same by pattern. Left: matched on the ticker only. Right: also matched on the size of the largest arriving leg (within a factor 1.25 of the pattern's own C to D).*

## Method

**The data.** The 519 stocks that were constituents of the S&P 500 in November 2026, weekly candlesticks from 2024-12-01 to 2026-11-11 (from `FinancialData`, which I do not redistribute). The weekly candlesticks are merged in pairs repeatedly to give levels 1 to 5 (1, 2, 4, 8, 16 weeks per candlestick); every level is analysed separately, and all lengths are expressed in weeks.

**The stock graph.** Each stock is a directed graph: the vertices are candlestick indices with a price, an edge is a move from one extreme to a later extreme (a segment). A harmonic pattern is a small graph (the legs X to A, A to B, B to C, C to D plus a chord: A to D, or X to C for the Cypher, O to B for the Shark) found by `FindIsomorphicSubgraph` and then checked against the ratio ranges of each pattern (published ranges with a tolerance of 0.05). The graph route and a plain walk give the same matches, but the plain walk is faster.

**Completion.** A pattern counts only when it is completed: there must be an edge leaving D in the direction opposite to C to D. Among the candidate D of the same X, A, B, C, the one with the longest such edge is kept. This gives **5,203 completed patterns in 516 stocks** (ABCD 2,395; Shark 724; Butterfly 474; Gartley 453; Bat 437; Cypher 390; Crab 218; DeepCrab 112).

**The measurement.** For each pattern, the *length* of the longest edge from D (in candlesticks, ties broken by the price change) and its *height* (price change in percent of the price at D). The median pattern has a length of 4 weeks and a height of 14.8 %. 14 % of the patterns have their longest edge ending at the last candlestick of the window, so the move may still be running (this is 50 % at level 4 and in the single pattern of level 5); the results do not depend on that, but the lengths at the higher levels are truncated.

**The baseline.** Every peak or valley that has a leg arriving and at least one edge leaving in the opposite direction (the completion rule), 34,727 vertices in all. For each, the longest edge is recorded by the same rule. All the edges of all the graphs are recorded too (about 177,000), for the distribution of length and height of an edge in general. The baseline vertices include the patterns' own D; each pattern is compared with the others, never with itself (I checked on a 6-stock pilot that all 88 pattern rows are found among the vertices with the same length, height and direction).

**The comparison.** Each pattern's length and height are ranked among the baseline vertices of the same level and direction, as a mid-rank percentile (ties count half): 0.5 means the pattern's edge is typical of its neighbours, 1 means longer than all of them. The mean percentile over the patterns has a 95 % interval from a bootstrap over tickers (2,000 resamples), because patterns of one stock are not independent. Four ways of choosing the neighbours:

| Neighbours | Patterns used | Length | Height |
|---|---|---|---|
| Same ticker, level, direction | 5,141 | 0.551 (0.537 to 0.564) | 0.565 (0.550 to 0.579) |
| All tickers, similar nearest leg (within 1.25) | 5,165 | 0.518 (0.506 to 0.528) | 0.433 (0.421 to 0.447) |
| All tickers, similar largest leg (within 1.25) | 5,199 | 0.513 (0.501 to 0.525) | 0.489 (0.475 to 0.503) |
| Same ticker and similar nearest leg (within 1.5) | 3,447 | 0.543 (0.527 to 0.558) | 0.528 (0.512 to 0.543) |

The arriving leg is measured in percent of the price of the vertex. "Nearest" is the leg with the fewest candlesticks, "largest" the one with the largest price change. The pattern's own leg is C to D.

## Results in more detail

* **Raw medians (same ticker).** Patterns: length 4 weeks, height 14.7 %. Matched neighbours: 3 weeks and 11.8 %. By level and direction the bullish patterns of level 1 have the largest height percentile (0.60). This is the gap that disappears once the leg is controlled.
* **Why the nearest-leg match gives a height of 0.433.** The pattern's C to D leg is large (median 22.6 %), while the nearest arriving leg of a typical vertex is small (median 14.6 %). So matching on the nearest leg compares a big swing with smaller ones of similar *nearest* size. The largest-leg match (median 18.9 %) is closer to what a pattern's leg is, and it gives 0.489. I would read the true answer as lying between 0.43 and 0.53 for the height, and the closest matches sit at about 0.5.
* **Pattern by pattern.** Same ticker only: Butterfly 0.611 / 0.623 (length / height), ABCD 0.583 / 0.589, DeepCrab 0.584 / 0.612, Crab 0.564 / 0.573, Shark 0.516 / 0.538, Bat 0.512 / 0.527, Cypher 0.476 / 0.514, Gartley 0.469 / 0.485. With the largest leg matched: Butterfly 0.550 / 0.510, DeepCrab 0.539 / 0.527, Shark 0.521 / 0.477, ABCD 0.514 / 0.484, Cypher 0.510 / 0.502, Crab 0.503 / 0.490, Bat 0.501 / 0.482, Gartley 0.474 / 0.493. Of these 16 intervals one is entirely above 0.5 (Butterfly, length).
* **Levels 3 and above.** There are few patterns (225 at level 3, 34 at level 4) and the length percentiles are mostly below 0.5 (0.33 to 0.48 with the nearest leg), but the intervals are wide.

## Caveats

* **The sample.** Current members of the S&P 500 (survivorship), two years of weekly data, a mostly rising market; the higher levels have few patterns.
* **Dependence.** Patterns overlap (the same vertices appear in several patterns and levels), and stocks move together. The bootstrap over tickers handles the first partly and not the second; the intervals are probably too narrow.
* **Multiple comparisons.** 8 patterns, 2 measures, 4 matchings: 64 intervals. Do not read a single one.
* **Matching.** Matching on the arriving leg is a choice. It removes the size of the swing before D; it does not remove volatility regimes. A match on the volatility of the stock would be the next control.
* **Ratio ranges and tolerance** are those of the published definitions with a tolerance of 0.05; other definitions give other patterns.
* **This is not a trading test.** There is no entry, no stop and no cost, and the edge is measured with hindsight (it is the longest one).

## Run it yourself

Everything needed is in one folder, `HarmonicEdgeStudy`, on GitHub: [https://github.com/HenrickJeanty/HarmonicEdgeStudy](https://github.com/HenrickJeanty/HarmonicEdgeStudy) (use *Code > Download ZIP*, or `git clone https://github.com/HenrickJeanty/HarmonicEdgeStudy.git`). **The price data are not in it**: they come from `FinancialData`, whose terms apply, so I do not redistribute them. The package downloads weekly candlesticks through *your own* access and keeps them in `Data/`.

* `Kernel/`: the code. `StockStructure.wl` (download, and the graph of a stock), `HarmonicPatterns.wl` and `HarmonicCompletions.wl` (the patterns and their completion), `HarmonicStatistics.wl` (the edge after D), `HarmonicBaseline.wl` (the baseline and the comparison). Each function has a usage message.
* `Notebooks/HarmonicEdgeStudy.nb`: loads the code, downloads the data, and runs every step of this post with all options spelled out.
* `Tickers.txt`: the 519 tickers (the constituents of the S&P 500 in November 2026).
* `Tests/`: 85 tests on made-up candlesticks and segments (no data, no internet).
* `Documentation/`: this text, the figures, and the aggregated numbers behind them.

Open the notebook, evaluate section 1 (load), then section 2 (download: **about 6 seconds for each ticker, about 50 minutes for all 519, so try 10 first**), then sections 3 to 6. In a notebook of your own:

```wolfram
(* Load the package: change the path to the folder you downloaded *)
Get["path/to/HarmonicEdgeStudy/Kernel/init.m"]
```

```wolfram
(* Download the weekly candlesticks of 10 tickers; remove the Take for all 519 *)
downloadCandlesticks[
  "Tickers" -> Take[Import["path/to/HarmonicEdgeStudy/Tickers.txt", "List"], 10],
  "Period" -> "weekly",
  "StartDate" -> {2024, 11, 1},
  "EndDate" -> {2026, 11, 13},
  "Folder" -> Automatic,
  "Retries" -> 2,
  "Overwrite" -> False
]
```

```wolfram
(* The completed patterns and the baseline of every downloaded ticker *)
patternRows = harmonicStatisticsAll[
  "Tickers" -> Automatic, "Kernels" -> 1, "CacheFolder" -> Automatic, "Period" -> "weekly",
  "StartDate" -> DateObject[{2024, 12, 1}], "EndDate" -> DateObject[{2026, 11, 11}],
  "WindowSize" -> All, "MinCandlesticks" -> 20, "Levels" -> All, "Tolerance" -> 0.05,
  "Method" -> "PathSearch", "RequireChord" -> Automatic, "LongestBy" -> "Span"
];

baselineVertices = harmonicBaselineAll[
  "Tickers" -> Automatic, "Kernels" -> 1, "CacheFolder" -> Automatic, "Period" -> "weekly",
  "StartDate" -> DateObject[{2024, 12, 1}], "EndDate" -> DateObject[{2026, 11, 11}],
  "WindowSize" -> All, "MinCandlesticks" -> 20, "Levels" -> All
];
```

```wolfram
(* The comparison, pattern by pattern, matched on the size of the largest arriving leg *)
harmonicBaselineCompare[
  patternRows, baselineVertices, "By" -> {"Pattern"}, "MinBaseline" -> 20, "Resamples" -> 2000, "Seed" -> 1,
  "MatchOn" -> {"Leg"}, "LegBy" -> "Largest", "LegBand" -> 1.25
]
```

Each pattern step takes about 1.3 seconds per ticker and the baseline about half a second, on one kernel (the 519 tickers: about 11 and 4.5 minutes). Change `"Tolerance"`, `"Levels"`, `"WindowSize"` or the matching options to see how the answer moves. **The numbers in this post** come from the prices of November 2026; a new download gives weekly candlesticks that are the same except where the provider has revised a past price, so your numbers will be close, not identical. I checked that the package gives exactly the same patterns and baseline as my original code on the same candlesticks (all 519 tickers: 5,203 patterns and 34,727 baseline vertices, identical).

**About the code.** It was extracted from a larger project whose graph pipeline needed minutes for each stock. The package builds the same graph directly from the Highs and Lows (a stock takes a second or two), and the tests check it against hand-computed segments.

## Feedback welcome

If you see a flaw in the baseline or in the matching, or have a better control for the swing before D, please tell me here.
