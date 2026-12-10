-- queries.sql  |  Member B  |  Team 22: Netflix + IMDb viewership
-- Run against netflix.db (SQLite)

-- Q1. [N] number of titles
SELECT COUNT(*) AS n_titles FROM titles;

-- Q2. [X]% share of titles without a unique IMDb match
SELECT imdb_match, COUNT(*) AS n,
       ROUND(100.0 * COUNT(*) / (SELECT COUNT(*) FROM titles), 1) AS pct
FROM titles GROUP BY imdb_match ORDER BY n DESC;

SELECT ROUND(100.0 * SUM(imdb_match <> 'unique') / COUNT(*), 1) AS pct_not_unique
FROM titles;

-- Q3. Anti-join: titles with no genre rows
SELECT t.title_key, t.content_type, t.is_non_english, t.imdb_match
FROM titles t
LEFT JOIN title_genres g ON t.title_key = g.title_key
WHERE g.title_key IS NULL;

-- Q3b. Summary of the anti-join, by IMDb match status
SELECT t.imdb_match, COUNT(*) AS n_titles_without_genre
FROM titles t
LEFT JOIN title_genres g ON t.title_key = g.title_key
WHERE g.title_key IS NULL
GROUP BY t.imdb_match;

-- Q4. Missing views by period (2023 H1 should be 100% missing)
SELECT period, COUNT(*) AS n_rows,
       SUM(views IS NULL) AS n_missing_views,
       ROUND(100.0 * SUM(views IS NULL) / COUNT(*), 1) AS pct_missing_views
FROM engagement GROUP BY period ORDER BY period;

-- Q5a. Titles per period
SELECT period, COUNT(*) AS n_titles FROM engagement GROUP BY period ORDER BY period;

-- Q5b. How many titles appear in 1, 2, ..., 7 periods
SELECT n_periods, COUNT(*) AS n_titles
FROM (SELECT title_key, COUNT(*) AS n_periods FROM engagement GROUP BY title_key)
GROUP BY n_periods ORDER BY n_periods;

-- Q6. Matched vs. unmatched: composition
-- matched = unique IMDb match, unmatched = ambiguous or no match
SELECT CASE WHEN imdb_match = 'unique' THEN 'matched' ELSE 'unmatched' END AS grp,
       COUNT(*) AS n_titles,
       ROUND(100.0 * AVG(is_non_english), 1) AS pct_non_english,
       ROUND(100.0 * AVG(content_type = 'TV'), 1) AS pct_tv,
       ROUND(100.0 * AVG(content_type = 'Film'), 1) AS pct_film,
       ROUND(100.0 * AVG(content_type = 'Unknown'), 1) AS pct_unknown_type,
       ROUND(100.0 * AVG(is_original), 1) AS pct_original
FROM titles GROUP BY grp;

-- Q6b. Title-level views for the median (SQLite has no MEDIAN: pull values, take median in R).
-- Each title's views, averaged over the periods in which it was reported (2023 H2 onward).
SELECT t.title_key,
       CASE WHEN t.imdb_match = 'unique' THEN 'matched' ELSE 'unmatched' END AS grp,
       t.content_type, t.is_non_english,
       AVG(e.views) AS mean_views, MAX(e.views) AS max_views
FROM titles t JOIN engagement e ON e.title_key = t.title_key
WHERE e.views IS NOT NULL
GROUP BY t.title_key;

-- Q7. RQ3 self-join: each later season paired with Season 1 of the same show, same period
SELECT t2.show_name, e2.period, t2.season_number AS later_season,
       e1.views AS s1_views, e2.views AS later_views,
       t1.title_key AS s1_key, t2.title_key AS later_key,
       t2.is_original, t2.is_non_english
FROM titles t1
JOIN titles t2     ON t1.show_name = t2.show_name
                  AND t1.season_number = 1
                  AND t2.season_number > 1
JOIN engagement e1 ON e1.title_key = t1.title_key
JOIN engagement e2 ON e2.title_key = t2.title_key
                  AND e2.period = e1.period
WHERE t1.content_type = 'TV' AND t2.content_type = 'TV'
  AND e1.views IS NOT NULL AND e2.views IS NOT NULL;
