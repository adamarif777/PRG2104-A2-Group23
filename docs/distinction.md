# Distinction Challenge D3 — Single-Pass Streaming

## How to Run

```bash
sbt "runMain a2.StreamingBenchmark data/dataset.csv"
```

To run with a 64 MB heap limit:

```bash
sbt "set Compile / run / fork := true; set Compile / run / javaOptions += \"-Xmx64m\"; runMain a2.StreamingBenchmark data/dataset.csv"
```

## Design Decisions

`StreamingAnalysis.runSinglePass` computes both Q1 and Q2 in a single pass over an `Iterator[Row]` using `foldLeft` and an immutable `StreamAcc` case class (`q1Stats`, `q2Sums`, `totalUsd`). `StreamingBenchmark.runStreaming` feeds rows lazily via `Csv.records`, `RowDecoder`, and `Using(Source.fromFile(...))`, so rows are discarded immediately after folding rather than stored in a `List` or `Vector`. Memory stays bounded at O(K) in the number of distinct commodities and categories rather than O(N) in row count, and Q1's ranking reuses `AnalysisHelpers.topN` and `round2`.

## Runtime Comparison and Trade-off

On the 19,519-row Sierra Leone dataset (`data/dataset.csv`), both versions produced identical Q1 and Q2 outputs (`Streaming`: 552.27 ms; `List`: 305.22 ms; exit code 0 under `-Xmx64m`). The key trade-off is per-row allocation and duplicate tracking: calling `Map.updated` on immutable maps for every row (alongside cold-JVM warmup) makes single-pass streaming slightly slower on medium datasets that already fit in RAM, and bounded memory omits `Loader`'s `O(N)` `seen: Set[String]` duplicate check—trading minor CPU overhead and global deduplication for constant memory scaling on very large files.