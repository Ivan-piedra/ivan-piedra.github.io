-- Self-contained SQLite check. Times are hours from each admission.
-- A and B share admission 1. C has no lab result available at entry.
WITH stays(stay, adm, arrival, departure) AS (
  VALUES ('A', 1, 4, 12), ('B', 1, 20, 30), ('C', 2, 6, 18)
), labs(adm, hr, sodium) AS (
  VALUES (1, 1, 141), (1, 3, 138), (1, 14, 136), (2, 7, 143)
), vitals(stay, hr, pulse) AS (
  VALUES ('A', 4, 80), ('A', 4, 84), ('A', 7, 75),
         ('B', 21, 74), ('C', 6, 90), ('C', 19, 111)
), lab_rank AS (
  SELECT s.stay, l.sodium,
         ROW_NUMBER() OVER (PARTITION BY s.stay ORDER BY l.hr DESC) AS rn
  FROM stays s JOIN labs l ON l.adm = s.adm
  WHERE l.hr <= s.arrival
), pulse_avg AS (
  SELECT s.stay, v.hr, AVG(v.pulse) AS pulse
  FROM stays s JOIN vitals v ON v.stay = s.stay
  WHERE v.hr BETWEEN s.arrival AND s.departure
  GROUP BY s.stay, v.hr
), pulse_rank AS (
  SELECT stay, pulse,
         ROW_NUMBER() OVER (PARTITION BY stay ORDER BY hr) AS rn
  FROM pulse_avg
)
SELECT s.stay, l.sodium, v.pulse
FROM stays s
LEFT JOIN lab_rank l ON s.stay = l.stay AND l.rn = 1
LEFT JOIN pulse_rank v ON s.stay = v.stay AND v.rn = 1
ORDER BY s.stay;
