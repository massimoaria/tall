/******************************************************************************/

#include <Rcpp.h>
#include <algorithm>
using namespace Rcpp;

/******************************************************************************/

// [[Rcpp::export]]
double cpp_chisq(const IntegerVector& T1,
                   const IntegerVector& T2,
                   const IntegerVector& Tsum) {

  double sum_T1 = Rcpp::sum(T1);
  double sum_T2 = Rcpp::sum(T2);
  double n = sum_T1 + sum_T2;
  double p1 = sum_T1 / n;
  double p2 = sum_T2 / n;

  int vecLen = T1.size();
  double res = 0;
  for (int i = 0; i < vecLen; i++) {
    double e1 = Tsum[i] * p1;
    double e2 = Tsum[i] * p2;
    double diff1 = T1[i] - e1;
    double diff2 = T2[i] - e2;
    res += diff1 * diff1 / e1 + diff2 * diff2 / e2;
  }

  return res;
}

/******************************************************************************/

// Split a Matrix at max chi-squared.
// min_group: only cuts leaving at least that many rows on each side are scored
// (1 = every cut, the original behaviour). Used by reinert() only where the
// unconstrained cut would end the run with no cluster at all: on short
// documents the chi2 is largest when one side is a single segment of rare terms.
// [[Rcpp::export]]
List cpp_split_tab(const IntegerMatrix& tab,
                   const IntegerVector& indices,
                   int min_group = 1) {

  IntegerVector colSum = Rcpp::colSums(tab);
  int n = indices.size();
  int p = tab.ncol();

  // admissible cuts: group1 = indices[0..i], with lo <= i+1 <= n - lo
  int lo = std::max(min_group, 1);
  int hi = n - lo;
  if (lo > hi) {        // no admissible cut: fall back to scoring every cut
    lo = 1;
    hi = n;
  }

  // Initialisation: group1 = the first lo rows
  IntegerVector tab1(p);
  for (int k = 0; k < lo; k++) {
    int index = indices(k) - 1;
    for (int j = 0; j < p; j++) tab1[j] += tab(index, j);
  }
  IntegerVector tab2 = colSum - tab1;
  double chisq = cpp_chisq(tab1, tab2, colSum);

  int max_index = indices(lo - 1);
  double max_chisq = chisq;

  // Compute chi-squared values for each admissible cut and keep the maximum
  for (int i = lo; i < hi; i++) {
    int index = indices(i) - 1;
    for (int j = 0; j < p; j++) {
      tab1[j] += tab(index, j);
      tab2[j] -= tab(index, j);
    }
    chisq = cpp_chisq(tab1, tab2, colSum);

    if (chisq > max_chisq) {
      max_chisq = chisq;
      max_index = index + 1;
    }
  }

  return List::create(Named("max_index") = max_index,
                      Named("max_chisq") = max_chisq);
}

/******************************************************************************/

// Switch rows to maximize chi-square
// [[Rcpp::export]]
NumericVector cpp_switch_docs(const IntegerMatrix& tab1,
                                const IntegerMatrix& tab2) {

  int n1 = tab1.nrow();
  int n2 = tab2.nrow();
  IntegerVector tab1Sum = Rcpp::colSums(tab1);
  IntegerVector tab2Sum = Rcpp::colSums(tab2);
  IntegerVector colSum = tab1Sum + tab2Sum;

  NumericVector chisq_values(n1 + n2);
  int p = tab1Sum.size();
  IntegerVector tab1Sum_new(p), tab2Sum_new(p);

  for (int i1 = 0; i1 < n1; i1++) {
    for (int j = 0; j < p; j++) {
      tab1Sum_new[j] = tab1Sum[j] - tab1(i1, j);
      tab2Sum_new[j] = tab2Sum[j] + tab1(i1, j);
    }
    chisq_values[i1] = cpp_chisq(tab1Sum_new, tab2Sum_new, colSum);
  }
  for (int i2 = 0; i2 < n2; i2++) {
    for (int j = 0; j < p; j++) {
      tab1Sum_new[j] = tab1Sum[j] + tab2(i2, j);
      tab2Sum_new[j] = tab2Sum[j] - tab2(i2, j);
    }
    chisq_values[n1 + i2] = cpp_chisq(tab1Sum_new, tab2Sum_new, colSum);
  }

  return chisq_values;
}

/******************************************************************************/
