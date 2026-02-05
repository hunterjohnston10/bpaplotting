#' Create a random example BPA
#' 
#' This function creates a random BPA of size n using a uniform distribution between
#' min and max and adding Gaussian noise with a variance of var
#' 
#' @importFrom extraDistr rhnorm
#' @importFrom ipptoolbox dsstruct
#' @param n The number of samples to generate
#' @param min The minimum bound of the uniform distribution (DEFAULT: `0`)
#' @param max The maximum bound of the uniform distribution (DEFAULT: `1`)
#' @param var The variance of the normal distribution (DEFAULT: `0.25`)
#' @return A BPA of the data
#' @export
create_example_bpa <- function(n, min= 0, max = 1, var = 0.25 ) {
  # generate 15 random samples
  data <- runif(n, min = min, max = max);
  
  # generate data noise
  std_variance <- var;
  upper_var <- extraDistr::rhnorm(n, sigma=sqrt(std_variance));
  lower_var <- extraDistr::rhnorm(n, sigma=sqrt(std_variance));
  
  # generate pba matrix
  data_lower = data - lower_var;
  data_upper <- data + upper_var;
  mass <- rep(1, n);
  bpa_matrix <- cbind(data_lower, data_upper, mass);
  
  # generate the bpa
  create_example_bpa <- ipptoolbox::dsstruct(bpa_matrix);
}