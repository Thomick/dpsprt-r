# DP-SPRT: Differentially Private Sequential Probability Ratio Tests (R Package)

[![R-CMD-check](https://github.com/username/dpsprt-r/workflows/R-CMD-check/badge.svg)](https://github.com/username/dpsprt-r/actions)
[![License: MIT](https://img.shields.io/badge/License-MIT-yellow.svg)](https://opensource.org/licenses/MIT)
[![R 3.6+](https://img.shields.io/badge/R-3.6+-blue.svg)](https://www.r-project.org/)

A comprehensive R package for **Differentially Private Sequential Probability Ratio Tests**. This package provides clean, well-documented implementations of various DP-SPRT algorithms with rigorous privacy guarantees and comprehensive parameter validation.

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

## 🔐 Privacy Guarantees

All DP-SPRT variants provide rigorous differential privacy guarantees:

- **Pure ε-DP**: For any two neighboring datasets, probability ratios are bounded by e^ε
- **(ε,δ)-DP**: Pure ε-DP holds with probability ≥ (1-δ), small δ allows privacy failure

## 📈 Key Features

### Comprehensive Algorithm Coverage
- **5 SPRT variants**: Classical, DP-Laplace, DP-Subsampled, DP-Tuned, DP-Gaussian
- **Rigorous privacy**: All DP variants provide formal differential privacy guarantees
- **Performance optimized**: Efficient R implementations with early stopping

### User-Friendly API  
- **Clean interfaces**: Consistent R6 class-based API across all algorithm variants
- **Parameter validation**: Comprehensive input validation with helpful error messages
- **Batch processing**: Built-in support for testing entire datasets

### Privacy Protection
- **State restrictions**: DP algorithms only expose stopping status and decisions
- **Sample count protection**: No access to intermediate sample counts for DP variants
- **Reproducible results**: All DP algorithms support random seeds

### Documentation & Examples
- **Comprehensive docs**: Detailed mathematical descriptions and usage guides
- **Practical examples**: Basic and advanced usage patterns with real-world scenarios
- **Algorithm insights**: Clear explanations of differences between variants

## 📚 Examples & Usage

### Basic Usage
```r
# Run basic examples
source(system.file("examples", "basic_usage.R", package = "dpsprt"))
```

### Interactive Demos
```r
# Quick demonstration
quick_demo()

# List all algorithms
list_algorithms()
```

### Batch Processing
```r
# Process entire dataset at once
test <- ClassicalSPRT$new(mu0 = 0.3, mu1 = 0.7, alpha = 0.05, beta = 0.05)
data <- rbinom(100, 1, 0.6)
result <- run_sprt_on_batch(test, data)

cat("Decision:", result$decision, "after", result$stopping_time, "samples\n")
```

## 🧪 Testing & Development

### Run Tests
```r
# Run all tests
devtools::test()

# Run tests with coverage
covr::package_coverage()
```

### Check Package
```r
# Standard R CMD check
devtools::check()
```

### Build Documentation
```r
# Generate documentation
devtools::document()
```

## 📄 Algorithm Details

### Mathematical Foundation

Sequential Probability Ratio Tests make decisions by computing cumulative log-likelihood ratios:

```
Λₜ = Σᵢ₌₁ᵗ log(P(Xᵢ|H₁)/P(Xᵢ|H₀))
```

**Decision Rule:**
- If Λₜ ≥ log(1/α): Accept H₁
- If Λₜ ≤ log(β): Accept H₀  
- Otherwise: Continue sampling

### Privacy-Preserving Modifications

DP-SPRT variants add carefully calibrated noise while maintaining the sequential structure:

**DP-SPRT (Laplace)**: Adds Laplace noise to empirical means
```
X̃ₜ = X̄ₜ + Lap(4/(t·ε))
```

**DP-SPRT (Gaussian)**: Uses Gaussian mechanism for (ε,δ)-DP
```  
X̃ₜ = X̄ₜ + N(0, σ²) where σ = √(8ln(1.25/δ))/(2ε·t)
```

### Performance Characteristics

| Algorithm | Privacy Type | Typical Sample Size | Best Use Case |
|-----------|-------------|-------------------|---------------|
| Classical | None | Baseline (optimal) | No privacy needed |
| DP-Laplace | Pure ε-DP | 1.1-2x baseline | General purpose DP |
| DP-Subsampled | Pure ε-DP | 1.0-1.5x baseline | Large datasets |
| DP-Tuned | Pure ε-DP | 0.9-1.8x baseline | Optimizable problems |
| DP-Gaussian | (ε,δ)-DP | 1.0-1.4x baseline | When δ > 0 acceptable |

## 🤝 Contributing

Contributions are welcome! Please see our [Contributing Guide](CONTRIBUTING.md) for details.

## 📜 License

This project is licensed under the MIT License - see the [LICENSE](LICENSE) file for details.

## 🔗 Related Work

- **Python Implementation**: [dpsprt-python](https://github.com/username/dpsprt)
- **Classical SPRT**: Wald, A. (1947). Sequential Analysis
- **Differential Privacy**: Dwork, C. (2006). Calibrating Noise to Sensitivity  
- **Privacy Amplification**: Balle, B. et al. (2018). Privacy Amplification by Subsampling

## 📞 Support

- **Issues**: [GitHub Issues](https://github.com/username/dpsprt-r/issues)
- **Documentation**: Package documentation via `help(package="dpsprt")`
- **Examples**: `system.file("examples", package = "dpsprt")`

---

**DP-SPRT R Package** - Making privacy-preserving hypothesis testing accessible and reliable in R.