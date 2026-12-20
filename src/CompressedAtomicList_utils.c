/****************************************************************************
 *             Utilities for CompressedAtomicList objects                   *
 ****************************************************************************/

#include "IRanges.h"

#define R_INT_MIN	(1+INT_MIN)

#define PARTITIONED_AGG(C_TYPE, ACCESSOR, ANS_TYPE, ANS_ACCESSOR,           \
			NA_CHECK, INIT, UPDATE, EXTRA_INIT)                 \
{                                                                           \
	SEXP unlistData = _get_CompressedList_unlistData(x);                \
	SEXP partitioning = _get_CompressedList_partitioning(x);            \
	SEXP ends = _get_PartitioningByEnd_end(partitioning);               \
	Rboolean _na_rm = asLogical(na_rm);                                 \
	int prev_end = 0;                                                   \
	SEXP ans = allocVector(ANS_TYPE, length(ends));                     \
	for (int i = 0; i < length(ends); i++) {                            \
		int end = INTEGER(ends)[i];                                 \
		C_TYPE summary = INIT;                                      \
		EXTRA_INIT;                                                 \
		for (int j = prev_end; j < end; j++) {                      \
			C_TYPE val = ACCESSOR(unlistData)[j];               \
			if (NA_CHECK) {                                     \
				if (_na_rm) {                               \
					continue;                           \
				} else {                                    \
					summary = NA_ ## ANS_ACCESSOR;      \
					break;                              \
				}                                           \
			}                                                   \
			UPDATE;                                             \
		}                                                           \
		ANS_ACCESSOR(ans)[i] = summary;                             \
		prev_end = end;                                             \
	}                                                                   \
	SET_NAMES(ans, _get_CompressedList_names(x));                       \
	return ans;                                                         \
}

#define PARTITIONED_SUM(C_TYPE, ACCESSOR, ANS_TYPE, ANS_ACCESSOR, NA_CHECK) \
{                                                                           \
	PARTITIONED_AGG(C_TYPE, ACCESSOR, ANS_TYPE, ANS_ACCESSOR,           \
		NA_CHECK, 0, summary += val, );                             \
}

#define PARTITIONED_PROD(ACCESSOR, NA_CHECK)                                \
{                                                                           \
	PARTITIONED_AGG(double, ACCESSOR, REALSXP, REAL,                    \
		NA_CHECK, 1, summary *= val, );                             \
}

/* --- .Call ENTRY POINT --- */
SEXP C_sum_CompressedLogicalList(SEXP x, SEXP na_rm)
{
	PARTITIONED_SUM(Rboolean, LOGICAL, INTSXP, INTEGER, val == NA_LOGICAL);
}

/* --- .Call ENTRY POINT ---
 * Like base R's sum() on an integer vector, the per-group sum can overflow
 * the range of a 32-bit int (e.g. 2 values close to .Machine$integer.max
 * already do it). We accumulate in a double and only fall back to a
 * double result (for *all* groups, to keep a single, non-mixed answer
 * type) if at least one group's sum doesn't fit in an int.
 */
SEXP C_sum_CompressedIntegerList(SEXP x, SEXP na_rm)
{
	SEXP unlistData = _get_CompressedList_unlistData(x);
	SEXP partitioning = _get_CompressedList_partitioning(x);
	SEXP ends = _get_PartitioningByEnd_end(partitioning);
	Rboolean _na_rm = asLogical(na_rm);
	int ans_len = length(ends);
	double *sums = (double *) R_alloc(ans_len, sizeof(double));
	int *is_na = (int *) R_alloc(ans_len, sizeof(int));
	Rboolean overflow = FALSE;
	int prev_end = 0;
	for (int i = 0; i < ans_len; i++) {
		int end = INTEGER(ends)[i];
		double summary = 0.0;
		is_na[i] = 0;
		for (int j = prev_end; j < end; j++) {
			int val = INTEGER(unlistData)[j];
			if (val == NA_INTEGER) {
				if (_na_rm) {
					continue;
				} else {
					is_na[i] = 1;
					break;
				}
			}
			summary += (double) val;
		}
		sums[i] = summary;
		if (!is_na[i] && (summary > INT_MAX || summary < R_INT_MIN))
			overflow = TRUE;
		prev_end = end;
	}
	SEXP ans;
	if (overflow) {
		ans = allocVector(REALSXP, ans_len);
		for (int i = 0; i < ans_len; i++)
			REAL(ans)[i] = is_na[i] ? NA_REAL : sums[i];
	} else {
		ans = allocVector(INTSXP, ans_len);
		for (int i = 0; i < ans_len; i++)
			INTEGER(ans)[i] = is_na[i] ? NA_INTEGER : (int) sums[i];
	}
	SET_NAMES(ans, _get_CompressedList_names(x));
	return ans;
}

/* --- .Call ENTRY POINT --- */
SEXP C_sum_CompressedNumericList(SEXP x, SEXP na_rm)
{
	PARTITIONED_SUM(double, REAL, REALSXP, REAL, ISNA(val));
}

/* --- .Call ENTRY POINT --- */
SEXP C_prod_CompressedLogicalList(SEXP x, SEXP na_rm)
{
	PARTITIONED_PROD(LOGICAL, val == NA_LOGICAL);
}

/* --- .Call ENTRY POINT --- */
SEXP C_prod_CompressedIntegerList(SEXP x, SEXP na_rm)
{
	PARTITIONED_PROD(INTEGER, val == NA_INTEGER);
}

/* --- .Call ENTRY POINT --- */
SEXP C_prod_CompressedNumericList(SEXP x, SEXP na_rm)
{
	PARTITIONED_PROD(REAL, ISNA(val));
}


#define PARTITIONED_EX(C_TYPE, ACCESSOR, ANS_TYPE, NA_CHECK, INIT, RELOP)   \
{                                                                           \
	PARTITIONED_AGG(C_TYPE, ACCESSOR, ANS_TYPE, ACCESSOR,               \
		NA_CHECK, INIT,                                             \
		if (val RELOP summary) summary = val, );                    \
}

#define PARTITIONED_MIN(C_TYPE, ACCESSOR, ANS_TYPE, NA_CHECK, INIT)         \
{                                                                           \
	PARTITIONED_EX(C_TYPE, ACCESSOR, ANS_TYPE, NA_CHECK, INIT, <);      \
}

#define PARTITIONED_MAX(C_TYPE, ACCESSOR, ANS_TYPE, NA_CHECK, INIT)         \
{                                                                           \
	PARTITIONED_EX(C_TYPE, ACCESSOR, ANS_TYPE, NA_CHECK, INIT, >);      \
}

/* --- .Call ENTRY POINT --- */
SEXP C_min_CompressedLogicalList(SEXP x, SEXP na_rm)
{
	PARTITIONED_MIN(Rboolean, LOGICAL, LGLSXP, val == NA_LOGICAL, TRUE);
}

/* --- .Call ENTRY POINT --- */
SEXP C_min_CompressedIntegerList(SEXP x, SEXP na_rm)
{
	PARTITIONED_MIN(int, INTEGER, INTSXP, val == NA_INTEGER, INT_MAX);
}

/* --- .Call ENTRY POINT --- */
SEXP C_min_CompressedNumericList(SEXP x, SEXP na_rm)
{
	PARTITIONED_MIN(double, REAL, REALSXP, ISNA(val), R_PosInf);
}

/* --- .Call ENTRY POINT --- */
SEXP C_max_CompressedLogicalList(SEXP x, SEXP na_rm)
{
	PARTITIONED_MAX(Rboolean, LOGICAL, LGLSXP, val == NA_LOGICAL, TRUE);
}

/* --- .Call ENTRY POINT --- */
SEXP C_max_CompressedIntegerList(SEXP x, SEXP na_rm)
{
	PARTITIONED_MAX(int, INTEGER, INTSXP, val == NA_INTEGER, R_INT_MIN);
}

/* --- .Call ENTRY POINT --- */
SEXP C_max_CompressedNumericList(SEXP x, SEXP na_rm)
{
	PARTITIONED_MAX(double, REAL, REALSXP, ISNA(val), R_NegInf);
}


#define PARTITIONED_WHICH_AGG(C_TYPE, ACCESSOR, NA_CHECK, INIT, RELOP)      \
{                                                                           \
	SEXP na_rm = ScalarLogical(TRUE);                                   \
	PARTITIONED_AGG(C_TYPE, ACCESSOR, INTSXP, INTEGER,                  \
		NA_CHECK, NA_INTEGER,                                       \
		if (val RELOP summary_val)                                  \
			(summary_val = val, summary = j - prev_end + 1),    \
		C_TYPE summary_val = INIT)                                  \
}

#define PARTITIONED_WHICH_MIN(C_TYPE, ACCESSOR, NA_CHECK, INIT)             \
{                                                                           \
	PARTITIONED_WHICH_AGG(C_TYPE, ACCESSOR, NA_CHECK, INIT, <)          \
}

#define PARTITIONED_WHICH_MAX(C_TYPE, ACCESSOR, NA_CHECK, INIT)             \
{                                                                           \
	PARTITIONED_WHICH_AGG(C_TYPE, ACCESSOR, NA_CHECK, INIT, >)          \
}

/* --- .Call ENTRY POINT --- */
SEXP C_which_min_CompressedLogicalList(SEXP x)
{
	PARTITIONED_WHICH_MIN(Rboolean, LOGICAL, val == NA_LOGICAL, TRUE);
}

/* --- .Call ENTRY POINT --- */
SEXP C_which_min_CompressedIntegerList(SEXP x)
{
	PARTITIONED_WHICH_MIN(int, INTEGER, val == NA_INTEGER, INT_MAX);
}

/* --- .Call ENTRY POINT --- */
SEXP C_which_min_CompressedNumericList(SEXP x)
{
	PARTITIONED_WHICH_MIN(double, REAL, ISNA(val), R_PosInf);
}

/* --- .Call ENTRY POINT --- */
SEXP C_which_max_CompressedLogicalList(SEXP x)
{
	PARTITIONED_WHICH_MAX(Rboolean, LOGICAL, val == NA_LOGICAL, TRUE);
}

/* --- .Call ENTRY POINT --- */
SEXP C_which_max_CompressedIntegerList(SEXP x)
{
	PARTITIONED_WHICH_MAX(int, INTEGER, val == NA_INTEGER, R_INT_MIN);
}

/* --- .Call ENTRY POINT --- */
SEXP C_which_max_CompressedNumericList(SEXP x)
{
	PARTITIONED_WHICH_MAX(double, REAL, ISNA(val), R_NegInf);
}


#define PARTITIONED_BREAK(C_TYPE, ACCESSOR, NA_CHECK, BREAK_CHECK, OFFSET)  \
{                                                                           \
	SEXP unlistData = _get_CompressedList_unlistData(x);                \
	SEXP partition = _get_CompressedList_partitioning(x);               \
	SEXP ends = _get_PartitioningByEnd_end(partition);                  \
	Rboolean _na_rm = asLogical(na_rm);                                 \
	int prev_end = 0;                                                   \
	SEXP ans = allocVector(LGLSXP, length(ends));                       \
	for (int i = 0; i < length(ends); i++) {                            \
		int end = INTEGER(ends)[i];                                 \
		Rboolean summary = FALSE;                                   \
		for (int j = prev_end + OFFSET; j < end; j++) {             \
			C_TYPE val = ACCESSOR(unlistData)[j];               \
			if (NA_CHECK) {                                     \
				if (_na_rm) {                               \
					continue;                           \
				} else {                                    \
					summary = NA_LOGICAL;               \
					break;                              \
				}                                           \
			}                                                   \
			if (BREAK_CHECK) {                                  \
				summary = TRUE;                             \
				break;                                      \
			}                                                   \
		}                                                           \
		LOGICAL(ans)[i] = summary;                                  \
		prev_end = end;                                             \
	}                                                                   \
	SET_NAMES(ans, _get_CompressedList_names(x));                       \
	return ans;                                                         \
}

#define PARTITIONED_IS_UNSORTED(C_TYPE, ACCESSOR, NA_CHECK)                 \
{                                                                           \
	if (asLogical(strictly)) {                                          \
		PARTITIONED_BREAK(C_TYPE, ACCESSOR, NA_CHECK,               \
				  val <= ACCESSOR(unlistData)[j-1], 1);     \
	} else {                                                            \
		PARTITIONED_BREAK(C_TYPE, ACCESSOR, NA_CHECK,               \
				  val < ACCESSOR(unlistData)[j-1], 1);      \
	}                                                                   \
}

/* --- .Call ENTRY POINT --- */
SEXP C_is_unsorted_CompressedLogicalList(SEXP x, SEXP na_rm, SEXP strictly)
{
	PARTITIONED_IS_UNSORTED(Rboolean, LOGICAL, val == NA_LOGICAL);
}

/* --- .Call ENTRY POINT --- */
SEXP C_is_unsorted_CompressedIntegerList(SEXP x, SEXP na_rm, SEXP strictly)
{
	PARTITIONED_IS_UNSORTED(int, INTEGER, val == NA_INTEGER);
}

/* --- .Call ENTRY POINT --- */
SEXP C_is_unsorted_CompressedNumericList(SEXP x, SEXP na_rm, SEXP strictly)
{
	PARTITIONED_IS_UNSORTED(double, REAL, ISNA(val));
}

