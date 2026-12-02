#include <Rcpp.h>
#include <stdexcept>

// [[Rcpp::export]]
int num_rows_from_lower(int x) {
  int b = 0;
  int i = 1;

  while (x != b) {
    b += i;
    ++i;
    if (b > x)
      throw std::domain_error("Not a possible value for the number of "
                              "cells in the subdiagonal");
  }
  return i;
}
