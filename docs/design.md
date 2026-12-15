# Design - Group 23

## What we're doing
We're using the WFP food prices data for Sierra Leone, and we use the usdprice column as the price. Our group numbers (G = 23) give N = 6, Q2 = share, P = 35 and Q4 = buckets. For the distinction challenge we picked D3, streaming the file in one pass.

The columns we need are date, market, category, commodity, price and usdprice. They're all listed in submission.json.

## How the code is split
- model: the case classes and types, nothing else
- io: reading the CSV and turning lines into rows
- analysis: Q1 to Q4 and the helper functions they share
- report: turns the results into the output text
- Main: only connects the others together

One rule: analysis never imports io or report. That way an analysis can't read a file or print anything by accident.

## Main types
- Row is one accepted line of the data: date, market, category, commodity, price, usdprice.
- Analysis[+R] is a trait with a name and a run method that takes rows and returns a result. Each question (Q1 to Q4) implements it, and Main runs them all from one list. If we add a fifth question it's one new file and one new entry in the list.
- We'll write a couple of generic helpers (like topN) and use them in more than one analysis.

## Handling bad data
A sealed trait ParseError covers the four ways a record can be rejected from the brief: wrong number of columns, missing field, bad number, and duplicate. A bad record is counted and skipped, it never crashes the program. We avoid null and .get.

Problems with the whole file (can't open it, no header, a missing column) are a different type, LoadError. Those get printed as an error and the program stops.

## Reading the file
The loader reads whole records, not just lines, because a quoted field can have commas or even a line break in it. It checks each record in the order the brief gives, and keeps the counts for read, accepted and rejected.
