# HarmonicEdgeStudy

Does a completed harmonic pattern (Gartley, Bat, Butterfly, Crab, DeepCrab, Cypher, ABCD, Shark) predict a longer move than any other peak or valley? A study of 5,203 completed patterns in 516 of 519 stocks, in the Wolfram Language.

A stock is a directed graph: the vertices are candlesticks, the edges (segments) are the moves between its peaks and valleys. A harmonic pattern is a path of segments with the right leg ratios, and it is **completed** when an edge leaves its last point D in the direction opposite to the leg that arrived. The study measures the longest such edge (its length in candlesticks and its height in percent of the price) and compares it with the longest edge at every other peak and valley of the same level and direction, with and without controlling for the size of the leg that arrives.

**Result in one line:** compared with the other peaks and valleys of the same stock the patterns look slightly better (mean percentile 0.55 for the length and 0.565 for the height, 0.5 being no difference), but most of that is the size of the swing that arrives at D; with a similar arriving leg the patterns are indistinguishable from their neighbours (0.51 and 0.49).

**Discussion:** the study is described, with figures and results, in the [Wolfram Community post](https://community.wolfram.com/t/do-completed-harmonic-patterns-predict-a-longer-move-than-any-other-peak-or-valley-5-203-patterns-516-stocks-no-robust-effect/28685). The text is in [`Documentation/CommunityPost_HarmonicEdgeStudy.md`](Documentation/CommunityPost_HarmonicEdgeStudy.md).

**The price data are not included.** They come from `FinancialData`, whose terms apply, so the package does not redistribute them. It contains `downloadCandlesticks`, which reads the prices through your own access to `FinancialData` and saves weekly candlesticks in `Data/Candlesticks` (ignored by git). `Tickers.txt` lists the 519 tickers of the study (the constituents of the S&P 500 in November 2026). The folder `Documentation/` holds only aggregated results (`HarmonicBaseline_numbers.wl`: mean percentiles and their intervals).

## Quick start

1. Download or clone this folder and keep the folders together (`Kernel/`, `Data/`, `Notebooks/`).
2. Open `Notebooks/HarmonicEdgeStudy.nb`. Evaluate section 1 (load the package), section 2 (download the candlesticks: about 6 seconds for each ticker, about 50 minutes for all 519; try 10 first), then sections 3 to 6.

Or from a script or a notebook of your own:

```wolfram
(* Load the package: change the path to the folder you downloaded *)
Get["path/to/HarmonicEdgeStudy/Kernel/init.m"]
```

```wolfram
(* Download the weekly candlesticks of 10 tickers (needs an internet connection and FinancialData) *)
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
(* The completed patterns of every downloaded ticker, then the baseline, then the comparison *)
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

harmonicBaselineCompare[
  patternRows, baselineVertices, "By" -> {"Pattern"}, "MinBaseline" -> 20, "Resamples" -> 2000, "Seed" -> 1,
  "MatchOn" -> {"Leg"}, "LegBy" -> "Largest", "LegBand" -> 1.25
]
```

## What is in the folder

| File | What it does |
|---|---|
| `Kernel/init.m` | loads everything |
| `Kernel/Candlesticks.wl` | `mergeCandlestickLevels[candles, 2]`: the weekly candlesticks merged in pairs, again and again, for the levels 1, 2, 4, 8, 16 weeks |
| `Kernel/StockStructure.wl` | `downloadCandlesticks`, `loadCandlesticks`, `availableTickers`; `strictSegments` (the edges of the graph from the Highs and Lows) and `buildLevelFeatureSet` (segments and graph, the input of the finders) |
| `Kernel/HarmonicPatterns.wl` | the table of the seven patterns (ratio ranges) and `findHarmonicPatterns` (a walk through the segments, or `FindIsomorphicSubgraph`) |
| `Kernel/HarmonicCompletions.wl` | the pattern graphs with a chord and a confirmation edge, the Shark, and `findHarmonicCompletions`: a pattern counts when completed by an edge D to E, at the D with the longest such edge |
| `Kernel/HarmonicStatistics.wl` | `harmonicStatisticsAll`: the length and height of the longest edge from D, for all tickers and levels (parallel, one file for each ticker, resumable) |
| `Kernel/HarmonicBaseline.wl` | `harmonicBaselineAll` (the same measurement at every other peak and valley, and all the edges), `harmonicBaselineCompare` (percentile of each pattern among its matched vertices, bootstrap intervals over tickers, matching on the ticker and/or the size of the arriving leg) |
| `Tests/*.wlt` | 85 tests on made-up candlesticks and segments (no data, no internet) |
| `Notebooks/HarmonicEdgeStudy.nb` | the whole study, every option spelled out |
| `Documentation/` | the post, the figures (`MakeFigures.wl` draws them from `HarmonicBaseline_numbers.wl`) |

Every function has a usage message (`?harmonicBaselineCompare`).

## How the graph is built

A candlestick whose High is above both neighbours is a peak, one whose Low is below both is a valley (each known one candlestick later). When candlestick m arrives, every confirmed valley v with a *strict up range* to m gives an edge v to m (from the Low of v to the High of m), and every confirmed peak with a strict down range gives an edge down. "Strict" depends only on the positions of the lowest, highest, second lowest and second highest candlestick of the span (`strictSegmentQ` in `StockStructure.wl`). The weight of an edge is the complex number (ToIndex - FromIndex) + i (ToPrice - FromPrice).

## Checks

* The 85 tests (`TestReport["Tests/StockStructure.wlt"]` and the others) run in a few seconds.
* The code was extracted from a larger project whose graph pipeline needed minutes for a stock. `strictSegments` gives exactly the same segments as that pipeline, and the whole study gives exactly the same result on the same candlesticks: 233 completed patterns and 1,416 baseline vertices in 21 tickers, and the full run of all 519 tickers (5,203 completed patterns and 34,727 baseline vertices, every ticker identical to the results of that larger project; 11 minutes for the patterns and 4.5 for the baseline on one kernel).
* A new download from `FinancialData` gives the same weekly candlesticks as the ones used in the post, except where the provider has revised a past price (1 week in 102 for one of the 2 tickers compared), so the numbers of a new run are close to, not identical with, those of the post.

## Caveats

Current members of the S&P 500 (survivorship), two years of weekly data, patterns that overlap, stocks that move together, 64 intervals in the post: see the post. The edge after D is measured with hindsight (it is the longest one); this is a description, not a trading test, and not investment advice.

## Licence

MIT. See `LICENSE`.
