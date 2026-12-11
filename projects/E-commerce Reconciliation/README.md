# E-commerce Reconciliation

[Open the notebook](E-commerce%20Reconciliation.ipynb)

**Shiyu Guo · SQL · Internship Project · Reconstructed with Synthetic Data**

During my e-commerce internship, I used MySQL to reconcile sales and summarize expenses for finance. For this portfolio, I recreated two month-end closes in SQLite and added a test for a second posting on an order that had already matched. Would a review limited to the original exceptions catch it?

## Reproduce it

From this folder, run the following commands in order. Python 3.10+ with SQLite 3.25+ is enough. The scripts use the standard library and an in-memory database.

```sh
python src/run.py
python src/test_reconcile.py
```

The first command refreshes the four report CSVs. The second runs 12 checks, including an independent comparison of every key at every cutoff. The notebook in this folder adds commentary and a chart using Matplotlib. Run it with this folder as the working directory.

For SQL alone, run [demo.sql](demo.sql) once in a fresh, empty database. It creates tables and views with the prefix rc_, inserts the synthetic data and ends with four queries. It contains no destructive statements. The script uses syntax intended for MySQL 8 and SQLite. The verified runtime is SQLite. To rebuild this file from the supplied CSVs, run `python src/run.py --mysql > demo.sql`. To regenerate the original inputs in a disposable copy, run `python src/generate.py` with Python 3.12 and then rebuild the reports and script.

## Four source files

| Export | Grain and key | Rule |
| --- | --- | --- |
| [Orders](data/orders.csv) | One checkout per order_id | Paid orders contribute the final amount due, including discounts, tax and shipping. Void checkouts contribute zero. |
| [Refunds](data/refunds.csv) | One credit per refund_id linked to an order | Only completed credits count. Use their own effective dates. Multiple credits may refer to the same sale. Pending and failed requests are excluded. |
| [Processor](data/processor.csv) | One exported line per line_no, one posting per entry_id | An entry can recur in overlapping downloads. Retain one exact copy. Stop on conflicting payloads. Gross is signed, the fee is a positive deduction, and net equals gross less fee. |
| [Expenses](data/expenses.csv) | One bill per expense_id | Only posted bills count. Ten operating categories exclude processor fees. Bills have no allocation key for individual orders. |

Amounts are integer US cents. Dates are ISO calendar dates in UTC. Exports are assumed complete for their visible dates. The example has one currency, no disputes or conversions, and no changes to a completed store event. A row’s activity or posting date is also its first visibility date. The example uses a stable reference for each refund and a shared order reference for split captures. If IDs are missing, timestamps disagree or the sources span multiple currencies, those inputs require separate validation before matching.

## Query logic

1. Validate the four files in [run.py](src/run.py). Reject conflicting entry IDs, invalid fee arithmetic, excessive credits, missing keys and a processor date earlier than a known store event.
2. In [reconcile.sql](src/reconcile.sql), map sales to positive amounts and completed refunds to negatives. Keep only the first exact copy of each processor entry. Distinct IDs remain even if two amounts are identical.
3. Link statement entries to store events by type, reference and order. Put a known entry in the event’s original month. Unlinked entries use their posting month. Keep the opening March sale for April carry-in. Stack expected and observed rows with UNION ALL and aggregate by key.
4. Freeze each month of store events and extend only the posting cutoff. For April, day three includes postings through May 3 UTC. The query uses an exclusive May 4 cutoff. Repeat for day one and day seven. Each scenario reruns all keys.
5. Compare the signed processor gross with the signed store amount. A negative difference on a sale means less was posted than expected. A positive difference on a refund can mean too little was credited. Keep both directions visible.
6. Independently check monthly posted net against the store cohort, its signed gap, prior activity posted this month and processor fees. Only the day-zero cohort enters this calculation. Report operating bills separately.

## Outputs

| File | Use |
| --- | --- |
| [Cutoff summary](results/cutoff_summary.csv) | Compare day 0, 1, 3 and 7 within each close. These are repeated snapshots, so never sum across lags. |
| [Review queue](results/review_queue.csv) | Day-three exceptions with order and event IDs, last visible activity, amounts, reason and next check. Sort within each month by absolute difference. A missing posting can be a timing issue. |
| [Posting bridge](results/posting_bridge.csv) | Confirm that the selected calendar-month processor activity ties to the reported net. This internal control cannot establish whether a deposit arrived or a source omitted a transaction. |
| [Expense summary](results/expense_summary.csv) | Track posted bills and costs per month and category. No product margin is inferred. |

Two monthly cohorts contain 2,250 comparisons. Of 44 initial exceptions, 16 clear within three days and one new discrepancy appears. The resulting 29 review items have a combined signed difference of −$649.15. The sum of absolute differences is $1,189.11. Neither total measures realized loss.

## Checks worth inspecting

- S1002 has a short capture in April and a short refund in May. Their signed differences cancel when pooled.
- S1003 has two captures and two equal refunds. A raw many-to-many join doubles both sides. Deduplicating on the refund amount also produces the wrong answer.
- S1004 posts in May against April activity. It belongs in April’s follow-up and May’s calendar posting bridge.
- S1005 matches at the May cutoff. A new entry ID with the same amount arrives on June 2. Check both receipts before treating it as a duplicate charge.

## Method references

[Shopify’s reporting discrepancies](https://help.shopify.com/en/manual/reports-and-analytics/discrepancies/sales-discrepancies) illustrate why report timing and status can disagree. [Stripe’s refund documentation](https://docs.stripe.com/refunds) describes partial and multiple refunds. Its [balance transaction fields](https://docs.stripe.com/api/balance_transactions/object) distinguish gross, fees and net. These public examples informed the scenario. No specific merchant platform is assumed.
