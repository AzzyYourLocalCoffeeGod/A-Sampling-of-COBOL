**Copilot helped me order the files properly so they appear in order from 1 to 12 and helped me fix typos when I recopied my code from its source because I had to make changes and I missed some thins **

### Part 1 — Frequency and ranking

- **Part 1:** Parses numeric IDs from each input line, counts their
  frequencies, then multiplies the three IDs that occur most often.
- **Part 2:** Uses the same frequency table, but selects and multiplies the
  three IDs with the lowest nonzero frequencies.

### Part 2 — Circular movement

- **Part 1:** Maps six symbols to positions on a fixed route and totals the
  forward distance traveled between symbols in input order.
- **Part 2:** Counts the symbols, then repeatedly chooses the remaining
  symbol requiring the farthest forward movement and totals those moves.

### Part 3 — Grid and square detection

- **Part 1:** Loads a grid of marked and empty cells and counts squares whose
  four corners are marked, including multiple square sizes.
- **Part 2:** Extends the check to rotated squares by testing integer side
  vectors and their 90-degree perpendiculars.

### Part 4 — Periodic patterns

- **Part 1:** Processes barcode-like lines and finds the smallest period for
  which all known characters agree within that period. It adds each line's
  smallest period to a total.
- **Part 2:** Combines all lines into one sequence and finds the smallest
  period that satisfies every known character.

### Part 5 — State and reachability

- **Part 1:** Parses several button/operation types and explores three rounds
  of reachable values, removing duplicates and summing distinct results.
- **Part 2:** Uses breadth-first search from zero to find distinct values
  reachable without exceeding the four-digit range.

### Part 6 — Graph and geometric location

- **Part 1:** Builds an undirected graph from numbered lights and wires,
  verifies that it describes a square grid, and uses breadth-first search to
  locate a degree-two middle light.
- **Part 2:** Reuses the graph but applies command-line target coordinates
  and tests all eight square orientations to locate a fourth light.

### Part 7 — Constraint propagation and linear systems

- **Part 1:** Parses named coordinate constraints, repeatedly propagates
  absolute positions, offsets, and midpoint relationships until values
  stabilize.
- **Part 2:** Converts the constraints into linear equations and solves for
  both coordinate components using Gaussian elimination.

### Part 8 — Sequence expansion and indexing

- **Part 1:** Builds a password sequence from a seed and a replacement-growth
  rule, then extracts a requested interval.
- **Part 2:** Maps very large target indexes back through the sequence growth
  structure and reads the corresponding seed characters without expanding
  the full sequence.

### Part 9 — Tile constraints

- **Part 1:** Repeatedly narrows each board cell to compatible pipe-shaped
  tiles and sums the uniquely determined tile weights.
- **Part 2:** Uses propagation plus backtracking with trail storage to find
  a complete, single-circuit tile assignment.

### Part 10 — Robot-to-shelter assignment

- **Part 1:** For each grid region, computes robot-to-shelter distances with
  breadth-first search and uses dynamic programming to find a minimum-cost
  one-to-one assignment.
- **Part 2:** Uses a search-based, simultaneous-movement solver to find safe
  robot positions and minimum shelter-movement cost.

### Part 11 — Instruction ranges

- **Part 1:** Parses conditional add/subtract instructions and processes them
  from a starting location ID.
- **Part 2:** Processes instructions backward while maintaining ranges of
  possible starting IDs, merges adjacent ranges, and counts the valid IDs.

### Part 12 — Recursive room networks
**part 12 has two versions of what is supposed to be the same file, 
it took me 2 different files to end up doing what I needed; each of the two parts of 12
are effectivley half of one whole solution (even though one of them is the outright solution)**

- **Part 1:** Reads a schematic of named room types, computes shortest paths
  inside each room, then repeatedly stitches room grids into larger recursive
  interfaces.
- **Part 2:** Builds the same recursive interfaces for several expansion
  levels and reports the shortest west-to-east path at each level.
