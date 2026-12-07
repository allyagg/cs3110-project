# Physiologically Based Pharmacokinetic (PBPK) Modeling in OCaml
## Team 58: Ally Aggarwal (aa2936), Amanda Harmon (ach284), Elaine Dong (efd53), Julia Vizza (jev74), Shannon Aileen Jackman (saj95)

### Project Description
We have built a user-friendly physiologically based pharmacokinetic (PBPK) simulator in OCaml. The program will let users explore how a drug moves between blood and organ compartments and how changes to an experiment affect drug exposure over time. Our program tracks organ-level distribution and elimination (for kidney, blood, liver, and leaving the rest as "remaining organs"), using a small collection of documented parameters and a simplified circulation model. 

A user will begin through a form available in their web browser to configure the experiment. They will choose from supported organ configurations, enter body mass, select a supplied drug preset, and specify initial drug amounts, simulation duration, and time-step size. Our scope goal was to have at least have a configuration that will include blood, liver, kidneys, and a remaining-tissues compartment, which we have achieved here. These organs are the most dominant factors on clearance. 

After running an experiment, the user will be able to visually inspect concentration changes in each compartment, peak concentrations, and cumulative exposure via the graphing unit. Saved configurations will make experiments reproducible, while CSV exports will allow users to plot and inspect the full time series. The engine might accept a previously saved state, allowing users to continue a simulation instead of always starting with a new dose.

To keep the project feasible, data files are local, parameters are fixed during each run, and there is a single drug preset. Receptor binding, cell signaling, live database integration, and a graphical interface are possible future extensions.


###  Architecture
| Module | Role |
|---|---|
| `Drug` | Drug properties: logP, and the fraction of drug unbound in plasma. |
| `Rdkit` | Calls `python3` with RDKit to compute logP from a SMILES string. |
| `Organ` | Compartments (blood, liver, kidneys, remaining tissues), tissue composition, and tissue-to-plasma partition coefficients (Kp). Loads `data/tissue_data.csv`. |
| `Patient` | Blood volume (Nadler formula), cardiac output, and which organs are included. |
| `Dynamics` | The rate matrix: perfusion exchange between blood and each organ, and clearance from the liver and kidneys. |
| `Engine` | Advances the amounts one explicit Euler step at a time, and produces the snapshots for a run. |
| `State` | Immutable snapshot of drug amounts in each compartment at one time. |
| `Data` | The time series, with queries (`peak`, `concentrations_of`) and CSV export. |
| `Plot` | Builds the chart as a standalone SVG document. |
| `Gui_to_backend` | Validated input record and its human-readable summary. |
| `Gui_server` | Minimal HTTP server on 127.0.0.1 that serves the page and handles runs. |


## Glossary

**Amount (mg)**: The mass of drug in a compartment at a given time. The results table lists amounts in mg.

**Blood flow (cardiac output)**: The volume of blood the heart pumps per hour (L/h). The model splits it among the organs, with fixed fractions for the liver (25%) and kidneys (22%) and the rest going to remaining tissues.

**Clearance:** The volume of blood cleared of drug per hour (L/h). The model has two kinds:
- **Hepatic clearance**: removal by the liver.
- **Renal clearance**: removal by the kidneys, excreted in urine.

**Compartment**:A group of tissues treated as one unit in the model. This model has four: blood, liver, kidneys, and remaining tissues.

**Concentration (mg/L)**:The amount of drug per liter of an organ or blood. The results chart and table show concentrations.

**Dose**: The amount of drug (mg) given at time zero, placed entirely in the blood.

**Duration**: How long the simulation runs, in hours.

**Eliminated drug**:The total drug removed from the body by the liver and kidneys so far, in mg.

**Euler step (time step)**: The simulation advances in small, fixed steps of this many hours. Smaller steps are more accurate but take longer. The app rejects steps too large for the patient's settings.

**LogP**: A measure of how well a drug dissolves in fat compared with water. The app computes it from the SMILES string with RDKit's Crippen method. It is used to estimate how much drug moves into each tissue.

**Partition coefficient (Kp)**: The ratio of drug concentration in a tissue to its concentration in plasma, at equilibrium. A higher Kp means the drug concentrates more in that tissue.

**Perfusion-limited**: The model assumes drug moves into each organ as fast as blood flows through it, so blood flow sets the rate of exchange.

**PBPK (physiologically based pharmacokinetic) model**: A model that predicts how a drug moves through the body over time, using the body's organs, blood flows, and volumes.

**SMILES**: A text string that describes the drug's molecular structure. It's used to calculate logP.
Accepts any valid SMILES string. Invalid strings produce an error.
- Examples:
  - Aspirin: `CC(=O)OC1=CC=CC=C1C(=O)O` (logP 1.31)
  - Caffeine: `CN1C=NC2=C1C(=O)N(C)C(=O)N2C` (logP -1.03)
  - Ibuprofen: `CC(C)CC1=CC=C(C=C1)C(C)C(=O)O` (logP 3.07)
  - Ethanol: `CCO` (logP 0.00)
- Invalid example: `CC(` (unclosed bracket)

**Peak concentration (Cmax)**: The highest concentration an organ reaches during the simulation, and the time it occurs.

**Time series**: The full set of results over time: one row per time step, with amounts and concentrations for each compartment.
