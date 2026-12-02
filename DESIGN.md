# SPIDER Package Design

## 1. Algorithm

### Input Validation

- What inputs does SPIDER accept?
- What restrictions do we impose on those inputs?

### Singleton Evaluation and Screening

- How are the initial singleton models evaluated?
- How is the screening pool established?
- What role does `q` play?

### Candidate Generation and Sampling

- How are retained parent models expanded?
- Why are predictor subsets sorted and deduplicated?
- When and how is the candidate cap `m` applied?
- How is reproducible sampling established?

### Model Evaluation and Retention

- How are candidate models fitted and evaluated?
- How are models retained at each dimension?
- How are tied scores, warnings, and failed evaluations handled?

## 2. Data Structures

Explain the purpose, structure, and relationships between the following returned components:

| Component | Data Structure | Purpose |
|---|---|---|
| `group` | | |
| `criteria` | | |
| `selected_group` | | |
| `id_screening` | | |
| `thresholds` | | |
| `meta` | | |

Explain why the returned object is assigned the S3 class `spider` and why predictor positions are used to represent model subsets.

## 3. Invariants

Explain the properties that must remain true throughout the algorithm.

### Structural Invariants

- Matrix dimensions
- Alignment of criterion values and candidate rows
- Canonical predictor ordering
- Candidate uniqueness

### Selection Invariants

- Valid retained model indices
- Satisfaction of retention thresholds
- Retained parent relationships

### Reproducibility and Robustness

- Identical random seeds
- Preservation of external RNG state
- Single-row matrices
- Failed or nonfinite model evaluations

## 4. Stopping Behavior

### Normal Completion

- When has the algorithm successfully completed its search?

### Early Termination

- What conditions prevent the search from continuing?
- How are these conditions handled?

### Preservation of Results

- What happens to previously evaluated models?
- How are unvisited dimensions represented?
- How are completed depth and stopping reason recorded?
