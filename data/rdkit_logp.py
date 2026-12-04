import sys
from rdkit import Chem
from rdkit.Chem import Crippen

# ASK JULIA ABOUT THIS! Used AI to explain what RDKIT actually is and how it would look to
# have a crossover from a Python module to OCAML, but need to confirm this is entirely correct
def main():
    if len(sys.argv) != 2:
        print("Need at least one SMILES argument", file=sys.stderr)
        return 1

    smiles = sys.argv[1].strip()
    molecule = Chem.MolFromSmiles(smiles) if smiles else None
    if molecule is None:
        print("Invalid SMILES attempt", file = sys.stderr)
        return 10

    print(Crippen.MolLogP(molecule))
    return 0

if __name__ == "__main__":
    sys.exit(main())