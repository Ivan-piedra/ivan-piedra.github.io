-- The imported table is ratings(form_id TEXT, item TEXT, stars INTEGER).
-- Import an empty rating as NULL. Keep one row per returned form and item.
-- This check must return no rows before the summary is used.
SELECT form_id, item, COUNT(*) AS copies
FROM ratings
GROUP BY form_id, item
HAVING COUNT(*) <> 1 OR MIN(stars) < 1 OR MAX(stars) > 5;

-- Expect 112 forms, 8 items and 896 rows in the supplied example.
SELECT COUNT(DISTINCT form_id) AS forms,
       COUNT(DISTINCT item) AS items, COUNT(*) AS rows_loaded
FROM ratings;

WITH item_counts AS (
    SELECT item, COUNT(DISTINCT form_id) AS forms,
           COUNT(stars) AS answered,
           SUM(CASE WHEN stars >= 4 THEN 1 ELSE 0 END) AS positive
    FROM ratings
    GROUP BY item
)
SELECT item, forms, answered, positive, forms - answered AS blank,
       ROUND(100.0 * answered / forms, 1) AS coverage_pct,
       ROUND(100.0 * positive / NULLIF(answered, 0), 1) AS positive_pct
FROM item_counts
ORDER BY coverage_pct, item;
