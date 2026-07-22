# Network Automation - Coding Project Context

**Last Updated**: 2026-08-09
**Project Status**: Active - Active Development
**Primary Developer**: [Your Name]
**Language/Tech Stack**: R Shiny
**Purpose**: Automated network analysis pipeline for psychological symptom networks

## �������� ������ ������ ���� ������ ���� ���� �� ������ ���� ���� �� ���� �� �� 🎯 Project Overview
**Problem Solved**: 
Need for streamlined, reproducible network analysis workflow that reduces manual coding errors and allows researchers to focus on interpretation rather than technical implementation.

**Target Users**: 
Researchers conducting network analysis who want a user-friendly interface for common network estimation, validation, and interpretation tasks.

**Core Functionality**: 
- Automated network estimation with multiple algorithms (EBICglasso, TMFG, etc.)
- Comprehensive stability and accuracy assessment (bootstrapping, case-drop)
- Centrality analysis with multiple indices and stability coefficients
- Bridge analysis and network comparison tools
- Interactive visualization and report generation
- Batch processing for multiple groups or timepoints

## �������� ������ ������ ���� ������ ���� ���� �� ������ ���� ���� �� ���� �� �� 📊 Current Status
**Development Phase**: Active Development
**Progress Percentage**: 70% complete (core estimation and visualization implemented)
**Timeline**: 
- Started: February 2026
- Last Major Update: June 2026 (added bridge analysis and comparison features)
- Next Milestone: September 2026 - Complete automation pipeline with one-click report generation

## �������� ������ ������ �� ������ ���� ���� �� ������ ���� ���� �� ���� �� �� 🔧 Technical Specifications
### Dependencies
**Primary Language**: R 4.3+
**Key Packages/Libraries**: 
- `shiny`: Web application framework
- `shinyjs`: Enhanced JavaScript interactions
- `bootnet`: Network estimation and bootstrap procedures
- `qgraph`: Network visualization
- `networktools`: Bridge centrality and network comparison
- `NetCoMi`: Network comparison and mutual information
- `ggplot2`: Visualization
- `plotly`: Interactive plots
- `dplyr`: Data manipulation
- `DT`: Interactive tables
- `psych`: Descriptive statistics
- `lavaan`: For comparison with latent variable models

**System Requirements**: 
- R 4.0+ with above packages
- Moderate to high RAM (network analysis can be memory intensive)
- Works on Windows, macOS, Linux

### Architecture
**File Structure**: 
```
/ (root)
- app.R: Main Shiny application
- /R: Helper functions
  - network_functions.R: Core network estimation and analysis
  - visualization_functions.R: Custom plots and layouts
  - validation_functions.R: Bootstrapping and stability checks
  - report_functions.R: Automatic report generation
  - utils.R: Utility functions
- /v2: Previous version (backup)
- /v3: Current development version
- /www: Static assets (CSS, JS, images)
- /tests: Test scripts
- DESCRIPTION: Package metadata
- centrality_2026-06-21.png: Example output
- edge_accuracy_2021-06-21.png: Example output
- plan.txt: Development roadmap
- sample image.png: Example input/output

**Key Components**: 
- **Data Input & Preprocessing**: Upload, validation, scoring, missing data handling
- **Network Estimation**: Multiple algorithms with automatic selection guidance
- **Stability Assessment**: Bootstrapping for edge weights, case-drop for centrality
- **Centrality Analysis**: Strength, closeness, betweenness, expected influence
- **Bridge Analysis**: Between specified clusters or communities
- **Network Comparison**: NCT, invariance testing, effect sizes
- **Visualization Engine**: Customizable plots with publication quality
- **Report Generator**: APA-style results with tables and figures
- **Results Manager**: Save/load sessions, export options

### Data Handling
**Input Data**: 
- Accepts CSV, Excel, RData, SPSS, SAS formats
- Expected format: rows = respondents, columns = variables/items
- Variables should be scored appropriately (continuous, binary, ordinal)
- Missing data handled according to user selection

**Output Data**: 
- Network objects (edge weights, node labels)
- Centrality indices (matrices and data frames)
- Stability metrics (CS-coefficients, bootstrapped CIs)
- Comparison results (NCT p-values, effect sizes)
- Visualizations (downloadable PNG, PDF, SVG)
- Reports (HTML, Word, or PDF formats)

**Storage**: 
- Session-based temporary storage for active analysis
- Export options for saving results
- Project files store code and configuration only

## �������� ������ ������ ���� ������ ���� ���� �� ������ ���� ���� �� ���� �� �� 🚀 Installation & Setup
### Prerequisites
- R 4.0+ installed
- Basic familiarity with R and package installation

### Installation Steps
1. Copy project directory to desired location
2. Open in RStudio
3. Run `install_packages.R` to install dependencies
4. Launch with `shiny::runApp("app.R")`

### Configuration
- Modify `app.R` to change default estimation parameters
- Adjust upload limits in Shiny if needed
- Customize default visualization themes via www/custom.css
- Set default bootstrapping parameters in network_functions.R

## �������� ������ ���� ���� ������ ���� ���� �� ������ ���� ���� �� ���� �� �� 💻 Usage Guide
### How to Run
```
# In RStudio:
1. Open project folder
2. Open app.R
3. Click "Run App" button

# Or from command line:
R -e "shiny::runApp('D:/1 Work/1 Coding Project/Network Automation/app.R')"
```

### Interface Overview
1. **Data Upload**: Load dataset and configure variables
2. **Preprocessing**: Handle missing data, score items, assess distributions
3. **Network Estimation**: Choose algorithm, run estimation
4. **Stability Check**: Bootstrapping and case-drop bootstrap
5. **Centrality Analysis**: Calculate and visualize centrality indices
6. **Bridge Analysis**: Define clusters and compute bridge metrics
7. **Network Comparison**: Compare groups or timepoints
8. **Visualization**: Customize and export networks
9. **Report Generation**: Create APA-style results document

### Common Workflows
**Workflow 1**: Basic Network Analysis
1. Upload dataset
2. Preprocess (handle missing, check distributions)
3. Select EBICglasso with automatic lambda selection
4. Run network estimation
5. Assess stability with bootstrapping (default 1000 samples)
6. Calculate centrality indices
7. Visualize network with significance-based edge coloring
8. Export results

**Workflow 2**: Group Comparison Study
1. Upload dataset with grouping variable
2. Preprocess separately or together (depending on approach)
3. Estimate network for each group
4. Run stability checks for each network
5. Compare centrality indices between groups
6. Test for significant differences in network structure (NCT)
7. Identify bridge characteristics differences
8. Prepare comparison report

**Workflow 3**: Longitudinal Network Analysis
1. Upload timepoint 1 and timepoint 2 datasets
2. Preprocess both datasets identically
3. Estimate networks for each timepoint
4. Assess stability for each
5. Compare network structure over time
6. Examine changes in centrality and bridge connections
7. Interpret developmental or intervention effects

### Parameters & Options
- **Estimation Algorithm**: EBICglasso, TMFG, GLASSO, etc.
- **Correlation Type**: Pearson, polychoric, tetrachoric, Spearman
- **EBIC Gamma**: Typically 0 to 0.5 (0.5 default)
- **Bootstrapping Samples**: Number for edge weight and centrality CIs
- **Case-Drop Percentage**: Proportion for centrality stability
- **Centrality Indices**: Which to calculate (strength, closeness, etc.)
- **Bridge Analysis**: Cluster definitions and metrics to compute
- **Comparison Test**: Type of NCT and null hypothesis
- **Visualization**: Layout, node sizing, edge scaling, color schemes

## �������� ������ ������ ���� ������ ���� ���� �� ������ ���� ���� �� ���� �� �� 📈 Current Features & Limitations
### Implemented Features
- Multiple network estimation algorithms (EBICglasso primary)
- Automatic and manual lambda/sparsity selection
- Bootstrapping for edge weight confidence intervals
- Case-dropping bootstrap for centrality stability (CS-coefficient)
- Centrality analysis: strength, closeness, betweenness, expected influence
- Bridge analysis: bridge strength, bridge expected influence, bridge closeness
- Network comparison: NCT, invariance testing, effect size estimation
- Interactive network visualization with qgraph
- Customizable plots (layout, node/edge aesthetics)
- Data preprocessing tools (missing data handling, scoring)
- Results saving and loading (session-based)
- Basic report generation capabilities

### Known Limitations
- **Memory Usage**: Large networks (>50 nodes) or bootstrapping (>1000 samples) can be memory intensive
- **Speed**: Extensive bootstrapping on large networks can be slow
- **Algorithm Variety**: Limited to most common methods; newer/experimental methods not included
- **Custom Statistics**: Cannot easily add custom network metrics beyond built-ins
- **Report Flexibility**: Report generation somewhat template-based
- **Advanced Modeling**: No temporal network or dynamic network capabilities
- **Multilayer Networks**: Limited support for multilayer or multimodal networks

### Planned Enhancements
- **Enhanced Automation**: One-click analysis pipeline from raw data to report - Target: Sept 2026
- **Temporal Networks**: Support for longitudinal/network autocovariance models - Target: Oct 2026
- **Multilayer Networks**: Multiple network layers integration - Target: Nov 2026
- **Bayesian Network Estimation**: MCMC-based uncertainty quantification - Target: Dec 2026
- **Pipeline Integration**: Ability to call from R scripts for batch processing - Target: Q1 2027
- **Cloud Export**: Direct export to common cloud storage services - Target: Q1 2027
- **Plugin Architecture**: Allow user-contributed analysis modules - Target: Q2 2027

## �������� ������ ������ ���� ������ ���� ���� �� ������ ���� ���� �� ���� �� �� 🐞 Troubleshooting
### Common Issues
**Issue 1**: "Estimation fails or produces NaN/infinity values"
- **Cause**: Data issues (constant variables, extreme missingness) or numerical problems
- **Solution**: Check data preprocessing, remove problematic variables, assess distributions

**Issue 2**: "Bootstrapping takes excessively long or fails"
- **Cause**: Too many bootstrap samples, large network, or insufficient memory
- **Solution**: Reduce bootstrap samples, increase available memory, check for convergence issues

**Issue 3**: "Centrality stability (CS-coefficient) is very low (<0.25)"
- **Cause**: Unstable centrality estimates, often due to small sample size or network issues
- **Solution**: Increase sample size if possible, check network density, consider simpler network

**Issue 4**: "Visualization looks cluttered or uninterpretable"
- **Cause**: Too many edges, poor layout algorithm, or scaling issues
- **Solution**: Try different layouts, adjust edge visibility thresholds, use grouping/coloring

### Error Messages
- "Cannot allocate vector of size xxx": Increase available memory or reduce analysis complexity
- "Bootstrap sample xxx failed to converge": Reduce complexity or increase samples with caution
- "Group variable not found": Check column name spelling and data type

### Debugging Tips
- Start with small test dataset to verify basic functionality
- Check R console for detailed error messages from backend functions
- Use browser developer tools for frontend/UI issues
- Test individual R functions in isolation before using in Shiny
- Monitor memory usage during intensive operations

## �������� ������ ������ ���� ������ ���� ���� �� ������ ���� ���� �� ���� �� �� 📚 Integration with Research
### Supported Research Projects
- **Risk Taking Parental Variables Model**: Network analysis of risk-taking and related constructs
- **DAST Scale Validation**: Assess unidimensionality and local independence assumptions
- **Substance Use Network Analysis**: Primary tool for substance use network estimation
- **Appearance Concern, GAD, PHQ Survey**: Integrated analysis of three symptom domains
- **DERS Network Analysis**: Core platform for emotion regulation network studies
- **Personal Thesis Work**: General network analysis capabilities for thesis chapters

### Typical Use Cases in Research
**Use Case 1**: Exploratory Network Analysis
- **Input data needed**: Questionnaire or symptom data
- **Processing performed**: Preprocessing, network estimation, stability assessment
- **Output generated**: Network visualization, centrality indices, stability metrics
- **How used**: Initial exploration of symptom interrelationships, hypothesis generation

**Use Case 2**: Confirmatory Network Analysis
- **Input data needed**: Hypothesis-driven variable selection
- **Processing performed**: Constrained estimation, model fit assessment, comparison to alternatives
- **Output generated**: Tested network structure with confidence intervals
- **How used**: Testing specific theoretical network hypotheses

**Use Case 3**: Group Differences in Network Structure
- **Input data needed**: Data from two or more groups (e.g., clinical vs. control)
- **Processing performed**: Separate network estimation, stability checks, network comparison
- **Output generated**: Statistical tests for differences in connectivity and centrality
- **How used**: Identifying disorder-specific network alterations

**Use Case 4**: Network-Based Intervention Targeting
- **Input data needed**: Pre/post intervention data or high-risk sample
- **Processing performed**: Network estimation, centrality/bridge analysis, perturbation simulation
- **Output generated**: Identification of potentially influential nodes for intervention
- **How used**: Informing target selection for prevention or treatment programs

### Data Flow Example
1. Researcher collects responses to 30-item depression and anxiety scale from 200 participants
2. CSV file uploaded to Network Automation tool
3. Preprocessing: check for missing data (<5% pairwise available), score reverse-coded items
4. Distribution assessment: most items approximately normal, use Pearson correlations
5. Network estimation: EBICglasso with gamma=0.5, automatic lambda selection via EBIC
6. Stability assessment: 1000 bootstrap samples for edge weights, case-drop bootstrap (75%) for centrality
7. Centrality analysis: calculate strength, closeness, betweenness, expected influence with CIs
8. Bridge analysis: define depression vs. anxiety clusters, compute bridge centrality
9. Visualization: Fruchterman-Reingold layout, edges colored by significance/width by weight
10. Results: export network object, centrality table, and publication-ready figure
11. Interpretation: identify central symptoms, examine bridge connections, discuss clinical implications
12. Incorporate into manuscript: methods (tool used, parameters), results (figures/tables), discussion

## �������� ������ ������ ���� ������ ���� ���� �� ������ ���� ���� �� ������ �� �� 🔄 Maintenance & Updates
### Update Procedure
1. Copy project directory to backup location with date
2. Pull latest changes (if using version control)
3. Run install_packages.R to update dependencies
4. Test with example datasets from previous projects
5. Validate key functions produce expected outputs
6. Deploy updated version

### Backup Strategy
- Manual copy of project folder to external drive weekly
- Important versions archived with date and feature description
- Consider setting up automatic cloud backup for active work

### Version Control
- Currently using manual backup system
- Presence of .github folder suggests potential for git but not actively used
- Plan to initialize git repo with appropriate .gitignore for better change tracking and collaboration

## �������� ������ ������ ���� ������ ���� ���� �� ������ ���� ���� �� ���� �� �� 📖 Quick Reference
### Frequently Used Commands
- `R -e "shiny::runApp('app.R')" `: Launch from command line
- `source("install_packages.R")`: Install/update dependencies
- `Rscript test_network.R`: Run validation tests (if available in /tests)

### Key File Locations
- **Main Application**: `D:\1 Work\1 Coding Project\Network Automation\app.R`
- **Helper Functions**: `D:\1 Work\1 Coding Project\Network Automation\R\`
- **Installation Script**: `D:\1 Work\1 Coding Project\Network Automation\install_packages.R`
- **Version Folders**: `D:\1 Work\1 Coding Project\Network Automation\v2\` and `v3\`
- **Example Outputs**: `centrality_2026-06-21.png`, `edge_accuracy_2026-06-21.png`
- **Development Plan**: `plan.txt` - Roadmap and completed features
- **Sample Data**: Check for example datasets or use upload feature

### Helpful Resources
- **Internal doc**: `plan.txt` - Development roadmap and completed features
- **External resource**: `bootnet` and `networktools` package vignettes for methodology
- **Example networks**: Built-in examples or create from pilot data
- **Methodology guide**: Consider creating quick reference for parameter interpretation