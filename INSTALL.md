# Instructions
This file contains instructions for program installation and use. 

## Requirements 
This program runs on OCaml, with Python dependencies. Both of these languages must be installed. 
Next, RDKit must be installed in order for each drug's logP to be computed. 
``` sh
pip install rdkit
```

### Tested setup
| | |
|---|---|
| Operating system | macOS 15 (Apple silicon), Darwin 25.6.0 |
| OCaml | 5.x (fill in exact version, e.g. 5.2.0) |
| Python | 3.12 with RDKit 2026.09.3 |
| opam | 2.5.2 |

##  Create a fresh OPAM switch
```sh
opam switch create pbpk ocaml-base-compiler.5.2.0
eval $(opam env)
```

## Install OCaml dependencies

```sh
opam install . --deps-only
```
This installs the packages in `PBPK.opam`: `csv`, `lwt`, `lwt_ppx`, `batteries`, `js_of_ocaml` 6.2.0, `js_of_ocaml-lwt`, `js_of_ocaml-ppx`, and `ounit2` for the tests.

## Setup and run
First, we need to run the following command in the terminal/shell
``` sh
dune build
```
To test the setup, run the following command.
``` sh
dune test
```
Next, run the program with the following command.
``` sh
dune exec ./bin/main.exe 
```
The console should print `PBPK interface: http://127.0.0.1:55063/` (or something similar). 

## Example input
After running the above commands, the program should open up in your default web browser. You will see a form with fields to input values into the PBPK modeling simulator. Below is a sample input you can use to test out the program. 
| Field | Value |
|---|---|
| Initial dose (mg) | 100 |
| Drug SMILES | `CC(=O)OC1=CC=CC=C1C(=O)O` (aspirin) |
| Patient sex (M/F/X) | M |
| Patient weight (kg) | 70 |
| Patient height (m) | 1.75 |
| Patient heart rate (bpm) | 70 |
| Hepatic clearance (L/h) | 0 |
| Renal clearance (L/h) | 7.5 |
| Duration (hr) | 24 |
| Time step (hr) | 0.002 |

Once you're done, hit the button that says **Run**.
After a few seconds, the status line should say "Simulation finished." The page shows:
- the submitted configuration,
- a chart with one line per organ (blood, liver, kidneys, remaining tissues) on a shared mg/L scale,
- a results table, with a button to show all rows.

The console prints where the files were saved, along with the final results of the simulation (specific values for each parameter). Each run produces:
- `data/time_series_data.csv`: the full time series,
- `data/concentration_plot.svg`: the plot as an image.


**Tested by:** ___TO COMPLETE___

