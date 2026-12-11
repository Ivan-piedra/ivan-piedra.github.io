-- One store, one currency, integer cents. rc_windows holds exclusive boundaries.
-- Key policy: one sale per order, one refund per refund ID and order ID.
-- A duplicate with conflicting payload stops the loader before this script runs.
CREATE VIEW rc_store AS
SELECT 'sale' AS kind, order_id AS ref_id, order_id, activity_on,
       due_cents AS expected_cents
FROM rc_orders WHERE order_state = 'paid'
UNION ALL
SELECT 'refund', refund_id, order_id, activity_on, -amount_cents
FROM rc_refunds WHERE refund_state = 'completed';

CREATE VIEW rc_ledger AS
WITH ranked AS (
  SELECT p.*,
         ROW_NUMBER() OVER (
           PARTITION BY entry_id ORDER BY line_no
         ) AS rn
  FROM rc_processor p
)
SELECT entry_id, kind, ref_id, order_id, posted_on,
       gross_cents, fee_cents, net_cents
FROM ranked WHERE rn = 1;

-- If a reference is missing on the store side, keep the statement line.
-- Match only to activity that already exists on the posting date.
CREATE VIEW rc_attached AS
SELECT p.*, s.activity_on,
       COALESCE(s.activity_on, p.posted_on) AS cohort_on
FROM rc_ledger p
LEFT JOIN rc_store s
  ON p.kind = s.kind AND p.ref_id = s.ref_id
 AND p.order_id = s.order_id AND s.activity_on <= p.posted_on;

-- Stack the two sides. This avoids joining multiple captures to multiple refunds.
CREATE VIEW rc_flows AS
SELECT kind, ref_id, order_id, activity_on AS cohort_on,
       activity_on AS visible_on, expected_cents, 0 AS observed_cents,
       1 AS store_rows, 0 AS ledger_rows
FROM rc_store
UNION ALL
SELECT kind, ref_id, order_id, cohort_on, posted_on,
       0, gross_cents, 0, 1
FROM rc_attached;

CREATE VIEW rc_compared AS
SELECT w.period_id, w.lag_days, f.kind, f.ref_id, f.order_id,
       MIN(f.cohort_on) AS activity_on, MAX(f.visible_on) AS last_seen,
       SUM(f.store_rows) AS store_rows, SUM(f.ledger_rows) AS ledger_rows,
       SUM(f.expected_cents) AS expected_cents,
       SUM(f.observed_cents) AS observed_cents,
       SUM(f.observed_cents) - SUM(f.expected_cents) AS gap_cents
FROM rc_windows w JOIN rc_flows f
  ON f.cohort_on >= w.period_start AND f.cohort_on < w.period_end
 AND f.visible_on < w.cutoff
GROUP BY w.period_id, w.lag_days, f.kind, f.ref_id, f.order_id;

CREATE VIEW rc_checks AS
SELECT c.*,
       CASE WHEN store_rows = 0 THEN 'unlinked'
            WHEN ledger_rows = 0 THEN 'no posting'
            WHEN gap_cents <> 0 THEN 'amount mismatch'
            ELSE 'matched' END AS reason
FROM rc_compared c;

-- Full close cohort at each cutoff: include both newly flagged and cleared items.
CREATE VIEW rc_movement AS
SELECT r.*, c.reason AS close_reason, c.gap_cents AS close_gap_cents,
       CASE WHEN c.reason <> 'matched' AND r.reason = 'matched' THEN 'cleared'
            WHEN c.reason <> 'matched' THEN 'still open'
            WHEN r.reason <> 'matched' THEN 'new'
            ELSE 'unchanged' END AS movement
FROM rc_checks r
JOIN rc_checks c ON c.period_id = r.period_id AND c.lag_days = 0
 AND c.kind = r.kind AND c.ref_id = r.ref_id AND c.order_id = r.order_id;

CREATE VIEW rc_review AS
SELECT period_id, lag_days, kind, ref_id, order_id,
       activity_on, last_seen, ledger_rows, expected_cents,
       observed_cents, gap_cents, reason, movement,
       CASE WHEN reason = 'unlinked' THEN 'Trace original order and external reference'
            WHEN reason = 'no posting' THEN 'Check next statement and transaction status'
            WHEN kind = 'refund' THEN 'Compare refund receipt with posted credit'
            WHEN ledger_rows > 1 THEN 'Verify separate captures against the order'
            ELSE 'Compare order total with capture receipt' END AS next_check
FROM rc_movement WHERE reason <> 'matched';

CREATE VIEW rc_summary AS
SELECT period_id, lag_days, COUNT(*) AS checks,
       SUM(CASE WHEN close_reason <> 'matched' THEN 1 ELSE 0 END) AS initial_flags,
       SUM(CASE WHEN movement = 'cleared' THEN 1 ELSE 0 END) AS cleared,
       SUM(CASE WHEN movement = 'still open' THEN 1 ELSE 0 END) AS still_open,
       SUM(CASE WHEN movement = 'new' THEN 1 ELSE 0 END) AS newly_flagged,
       SUM(CASE WHEN reason <> 'matched' THEN 1 ELSE 0 END) AS review_count,
       SUM(gap_cents) AS signed_gap_cents,
       SUM(ABS(gap_cents)) AS absolute_gap_cents
FROM rc_movement GROUP BY period_id, lag_days;

-- Monthly tie-out in processor posting time, isolated from the follow-up window.
-- The signed gap includes unlinked statement rows. Carry-in is counted separately.
CREATE VIEW rc_bridge AS
WITH book AS (
  SELECT period_id, SUM(expected_cents) AS store_cents,
         SUM(gap_cents) AS signed_gap_cents
  FROM rc_checks WHERE lag_days = 0 GROUP BY period_id
), statement AS (
  SELECT w.period_id,
         SUM(CASE WHEN a.cohort_on < w.period_start
                  THEN a.gross_cents ELSE 0 END) AS carry_in_cents,
         SUM(a.fee_cents) AS fees_cents, SUM(a.net_cents) AS stated_net_cents
  FROM rc_windows w JOIN rc_attached a
    ON a.posted_on >= w.period_start AND a.posted_on < w.period_end
  WHERE w.lag_days = 0 GROUP BY w.period_id
)
SELECT b.period_id, b.store_cents, b.signed_gap_cents, s.carry_in_cents,
       s.fees_cents, s.stated_net_cents,
       b.store_cents + b.signed_gap_cents + s.carry_in_cents
         - s.fees_cents - s.stated_net_cents AS residual_cents
FROM book b JOIN statement s ON s.period_id = b.period_id;

-- Operating bills have no order key. Do not repeat a monthly bill on every order.
CREATE VIEW rc_costs AS
SELECT w.period_id, e.category, COUNT(*) AS bills, SUM(e.amount_cents) AS cost_cents
FROM rc_windows w JOIN rc_expenses e
  ON e.posted_on >= w.period_start AND e.posted_on < w.period_end
WHERE w.lag_days = 0 AND e.expense_state = 'posted'
GROUP BY w.period_id, e.category;
