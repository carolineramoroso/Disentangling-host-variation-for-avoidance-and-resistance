# Disentangling-host-variation-for-avoidance-and-resistance
Code and simulated data outputs to reproduce results in "Disentangling host genetic variation for avoidance and resistance to pathogens" by Caroline Amoroso and Janis Antonovics
BMC Biology 2026

Files contained within: 

"Amoroso & Antonovics model code.R"
A script that contains the main functions to run and visualize the model. Standalone code can demo the main model (does not rely on any simulated data).

"Plot figures.R"
A script that uses R object (RDS) files output by simulating by the model across the full set of parameters plotted in the figures. Relies on the files inside the folder ‘RDS_Runs to EQ.’

"RDS_Runs to EQ" folder 
Contains the R object (RDS) files containing data simulated by the model run to equilibrium. These files are called by the "Plot figures.R" script. The files contained directly in this parent folder produce the figures in the main text. 
	- Also contains "RDS for figures in additional files" - folder which contains the R object files for making the figured in the additional files/supplementary materials.
