```text
This repository is part of a simulation project I do for my master's thesis at the Institute of Psychology at the University of Kassel.

Abstract
Machine learning methods have the potential to improve predictive performance in psychological research. However, the performance of individual algorithms depends on the
 underlying data-generating processes (DGPs), making it difficult to choose among available algorithms. The Super Learner (SL) addresses this challenge by combining
predictions from multiple algorithms, potentially benefitting from their complementary strengths and thereby improving predictive performance. The present simulation
study investigated the predictive performance of SLs across different DGPs and data conditions aiming to represent characteristics of psychological data. Specifically,
 sample size, variance explained by the predictors, predictor reliability, and the composition of linear and interaction or nonlinear effects were manipulated. We
considered three DGPs representing interaction and different nonlinear effects. Five algorithms (elastic net regression, classification and regression trees, random
forests, gradient boosting machines, and single-layer neural networks) served as baselearners. Their predictions were combined using three different metalearners: the
arithmetic mean, non-negative least squares (NNLS), and gradient boosting machines. Predictive performance was evaluated using an independent test set. The results
indicated that the SL with NNLS as metalearner provided the best predictive performance. It performed asymptotically as well as the best-performing algorithm and
outperformed it under certain investigated conditions. The findings highlight the potential of SLs as a flexible prediction strategy in psychological research while
emphasizing that their performance depends on the choice of baselearners, metalearner, and the characteristics of the available data.



SLsim/
├── MLsim-main/ (Scripts taken and partially edited from Speck et al., 2026)
├── NNET_tuneGridDevelopment/ 
├── logs/ (SessionScript from Linux-Cluster for R and package versions)
├── plots/
├── results/ (from model fits for each sample in each conditions and anova results)
│
├── README.md (this file)
├── SLsim.Rproj 
│
├── SLsim_master_interRel0.7.R (job files in R)
├── SLsim_master_interRel1.R
├── SLsim_master_nonlinear3Rel0.7.R
├── SLsim_master_nonlinear3Rel1.R
├── SLsim_master_pwlinearRel0.7.R
├── SLsim_master_pwlinearRel1.R
│
├── SLsim_batch_interRel0.7first50.sh (job distribution files for Linux-Cluster)
├── SLsim_batch_interRel0.7last50.sh
├── SLsim_batch_interRel1first50.sh
├── SLsim_batch_interRel1last50.sh
├── SLsim_batch_nonlinear3Rel0.7first50.sh
├── SLsim_batch_nonlinear3Rel0.7last50.sh
├── SLsim_batch_nonlinear3Rel1first50.sh
├── SLsim_batch_nonlinear3Rel1last50.sh
├── SLsim_batch_pwlinearRel0.7first50.sh
├── SLsim_batch_pwlinearRel0.7last50.sh
├── SLsim_batch_pwlinearRel1first50.sh
│
├── SLsim_joinData.R (data preparation)
│
├── SLsim_Correlations.R (scripts to investigate model fits)
├── SLsim_NNETinvestigation.R
├── SLsim_SLweightAnalysis.R
├── SLsim_aovModelspecific.R
├── SLsim_compareSLmetalearners.R
├── SLsim_plotR2.R
├── SLsim_resultsAnalysis.R
│
├── SLsim_testList_development.R (additional scripts with functions etc.)
├── SLsim_testrun_batch.sh
├── SLtools.R
├── fitSuperLearner.R
├── old_joinData_loops.R
└── testList.rda (test data)
```
