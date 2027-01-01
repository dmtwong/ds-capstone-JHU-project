-- clean up and update table stat, comment as block to run in script
/*
VACUUM ANALYZE bigrams;
VACUUM ANALYZE trigrams;
VACUUM ANALYZE quadgrams;
VACUUM ANALYZE bigrams_singletons;
VACUUM ANALYZE trigrams_singletons;
VACUUM ANALYZE quadgrams_singletons;
*/

-- nrow + disk footprints
SELECT
    relname AS tbl,
    n_live_tup AS nrow,
    pg_size_pretty(pg_total_relation_size(relid)) AS tot_size,
    pg_size_pretty(pg_relation_size(relid)) AS heap_size,
    pg_size_pretty(pg_indexes_size(relid)) AS ix_size
FROM pg_catalog.pg_stat_user_tables
WHERE relname IN (
    'bigrams', 'trigrams', 'quadgrams',
    'bigrams_singletons', 'trigrams_singletons', 'quadgrams_singletons'
)
ORDER BY tot_size DESC;


-- Sanity checks for primary  tables (freq >= 2, max freq, and no NULLs check)
SELECT 'bigrams' AS tbl, MIN(freq) AS min_freq, MAX(freq) AS max_freq, BOOL_OR(num_nulls(word_1, word_2, freq) > 0) AS has_null
FROM bigrams
UNION ALL
SELECT 'trigrams', MIN(freq), MAX(freq), BOOL_OR(num_nulls(word_1, word_2, word_3, freq) > 0) AS has_null FROM trigrams
UNION ALL
SELECT 'quadgrams', MIN(freq), MAX(freq), BOOL_OR(num_nulls(word_1, word_2, word_3, word_4, freq) > 0) AS has_null FROM quadgrams;

-- Sanity checks for singletons tables (a. not null check)
SELECT 'bi_sing_null_check' AS check_name, COUNT(*) AS bad_rows
FROM bigrams_singletons
WHERE num_nulls(word_1, word_2) > 0;

SELECT 'tri_sing_null_check' AS check_name, COUNT(*) AS bad_rows
FROM trigrams_singletons
WHERE num_nulls(word_1, word_2, word_3) > 0;

SELECT 'quad_sing_null_check' AS check_name, COUNT(*) AS bad_rows
FROM quadgrams_singletons
WHERE num_nulls(word_1, word_2, word_3, word_4) > 0;

-- Sanity checks for column length (0< len <=50)
SELECT 'bigrams' AS tbl, MIN(LENGTH(word_1)) As min_1, MAX(LENGTH(word_1)) AS max_1, 
	MIN(LENGTH(word_2)) As min_2, MAX(LENGTH(word_2)) AS max_2
FROM bigrams
UNION ALL
SELECT 'bigrams_singletons', MIN(LENGTH(word_1)), MAX(LENGTH(word_1)),
	MIN(LENGTH(word_2)), MAX(LENGTH(word_2))
FROM bigrams_singletons;

SELECT 'trigrams' AS tbl, MIN(LENGTH(word_1)) As min_1, MAX(LENGTH(word_1)) AS max_1, 
	MIN(LENGTH(word_2)) As min_2, MAX(LENGTH(word_2)) AS max_2,
	MIN(LENGTH(word_3)) As min_3, MAX(LENGTH(word_3)) AS max_3
FROM trigrams
UNION ALL
SELECT 'trigrams_singletons', MIN(LENGTH(word_1)), MAX(LENGTH(word_1)),
	MIN(LENGTH(word_2)), MAX(LENGTH(word_2)),
	MIN(LENGTH(word_3)), MAX(LENGTH(word_3))
FROM trigrams_singletons;

SELECT 'quadgrams' AS tbl, MIN(LENGTH(word_1)) As min_1, MAX(LENGTH(word_1)) AS max_1, 
	MIN(LENGTH(word_2)) As min_2, MAX(LENGTH(word_2)) AS max_2,
	MIN(LENGTH(word_3)) As min_3, MAX(LENGTH(word_3)) AS max_3,
	MIN(LENGTH(word_4)) As min_4, MAX(LENGTH(word_4)) AS max_4
FROM quadgrams
UNION ALL
SELECT 'quadgrams_singletons', MIN(LENGTH(word_1)), MAX(LENGTH(word_1)),
	MIN(LENGTH(word_2)), MAX(LENGTH(word_2)),
	MIN(LENGTH(word_3)), MAX(LENGTH(word_3)),
	MIN(LENGTH(word_4)), MAX(LENGTH(word_4))
FROM quadgrams_singletons;

-- 4. overlap check between primary and singleton tables (should be 0 if disjoint)
SELECT COUNT(*) AS bigram_overlap
FROM bigrams a
JOIN bigrams_singletons b
  ON a.word_1 = b.word_1 AND a.word_2 = b.word_2;

SELECT COUNT(*) AS trigram_overlap
FROM trigrams a
JOIN trigrams_singletons b
  ON a.word_1 = b.word_1 AND a.word_2 = b.word_2 AND a.word_3 = b.word_3;

SELECT COUNT(*) AS quadgrams_overlap
FROM quadgrams a
JOIN quadgrams_singletons b
  ON a.word_1 = b.word_1 AND a.word_2 = b.word_2 AND a.word_3 = b.word_3 AND a.word_4 = b.word_4;

-- 5. go through lookup plans
EXPLAIN (ANALYZE, BUFFERS)
SELECT word_4 AS prediction, freq
FROM quadgrams
WHERE word_1 = 'Thank' AND word_2 = 'you' AND word_3 = 'so'
ORDER BY freq DESC
LIMIT 20;

EXPLAIN (ANALYZE, BUFFERS)
SELECT word_4 AS prediction, freq
FROM quadgrams
WHERE word_1 = 'thank' AND word_2 = 'you' AND word_3 = 'so'
ORDER BY freq DESC
LIMIT 20;

EXPLAIN (ANALYZE, BUFFERS)
SELECT word_3 AS prediction, freq
FROM trigrams
WHERE word_1 = 'you' AND word_2 = 'so'
ORDER BY freq DESC
LIMIT 20;

EXPLAIN (ANALYZE, BUFFERS)
SELECT word_2 AS prediction, freq
FROM bigrams
WHERE word_1 = 'so'
ORDER BY freq DESC
LIMIT 20;