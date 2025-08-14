# DP-SPRT: Differentially Private Sequential Probability Ratio Tests (R Package)

A comprehensive R package for **Differentially Private Sequential Probability Ratio Tests**. This package provides clean, well-documented implementations of various DP-SPRT algorithms with rigorous privacy guarantees and comprehensive parameter validation.

## Paper Reference
For a detailed explanation of the algorithms and their theoretical foundations, please refer to the paper: [DP-SPRT: Differentially Private Sequential Probability Ratio Tests](https://arxiv.org/abs/2508.06377)

Cite the paper as:
```
@article{michel2025dpsprt,
  title={DP-SPRT: Differentially Private Sequential Probability Ratio Tests},
  author={Michel, Thomas and Basu, Debabrota and Kaufmann, Emilie},
  journal={arXiv preprint arXiv:2508.06377},
  year={2025}
}
```


## 🚀 Quick Start

```r
library(dpsprt)

# Create a DP-SPRT test instance
test <- DPSPRT$new(
  mu0 = 0.3,      # Null hypothesis: success rate = 30%
  mu1 = 0.7,      # Alternative: success rate = 70%  
  alpha = 0.05,   # Type I error rate = 5%
  beta = 0.05,    # Type II error rate = 5%
  epsilon = 1.0,  # Privacy parameter
  random_seed = 42
)

# Generate some test data (true success rate = 60%)
set.seed(123)
data <- rbinom(100, 1, 0.6)

# Process data points one by one
for (i in seq_along(data)) {
  result <- test$add_sample(data[i])
  if (result$can_stop) {
    decision_text <- ifelse(result$decision == 1, "Accept H₁ (μ=0.7)", "Accept H₀ (μ=0.3)")
    cat("Result:", decision_text, "after", i, "samples\n")
    break
  }
}
```

## 🔧 Installation

### From GitHub (Development Version)

```r
# Install devtools if you haven't already
install.packages("devtools")

# Install dpsprt from GitHub
devtools::install_github("username/dpsprt-r")
```

### Local Installation

```r
# Install from local source
install.packages("path/to/dpsprt", repos = NULL, type = "source")
```

### Dependencies

The package requires:
- R (>= 3.6.0)
- R6 (for object-oriented programming)
- stats (for statistical functions)

## 📊 Algorithm Variants

### 1. Classical SPRT
Non-private baseline implementation of Wald's Sequential Probability Ratio Test.

```r
test <- ClassicalSPRT$new(mu0 = 0.4, mu1 = 0.6, alpha = 0.05, beta = 0.05)
```

### 2. DP-SPRT (Laplace)
Differentially private SPRT with Laplace noise mechanism providing pure ε-differential privacy.

```r
test <- DPSPRT$new(mu0 = 0.4, mu1 = 0.6, alpha = 0.05, beta = 0.05, epsilon = 1.0)
```

### 3. DP-SPRT (Subsampled)  
DP-SPRT with subsampling for privacy amplification - can achieve better utility-privacy tradeoffs.

```r
test <- DPSPRTSubsampled$new(mu0 = 0.4, mu1 = 0.6, alpha = 0.05, beta = 0.05, epsilon = 2.0)
```

### 4. DP-SPRT (Tuned)
DP-SPRT with tunable parameters c₁ and c₂ for optimizing performance on specific problems.

```r
test <- DPSPRTTuned$new(
  mu0 = 0.4, mu1 = 0.6, alpha = 0.05, beta = 0.05, epsilon = 1.0,
  c1 = 1.2,  # More conservative thresholds
  c2 = 0.8   # Reduced privacy terms
)
```

### 5. DP-SPRT (Gaussian)
DP-SPRT with Gaussian noise for (ε,δ)-differential privacy - often provides better utility.

```r
test <- DPSPRTGaussian$new(
  mu0 = 0.4, mu1 = 0.6, alpha = 0.05, beta = 0.05, 
  epsilon = 1.0, delta = 1e-5
)
```

## 🤝 Contributing

Contributions are welcome! Please see our [Contributing Guide](CONTRIBUTING.md) for details.

## 📜 License

This project is licensed under the MIT License - see the [LICENSE](LICENSE) file for details.

---

**DP-SPRT R Package** - Making privacy-preserving hypothesis testing accessible and reliable in R.