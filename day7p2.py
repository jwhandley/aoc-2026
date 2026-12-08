# /// script
# requires-python = ">=3.13"
# dependencies = [
#     "z3-solver",
# ]
# ///
from z3 import *

with open("./inputs/07.txt", "r") as f:
    text = f.read()

variables: set[str] = set()
rules = []

for line in text.splitlines():
    name, rest = line.split(" is ")
    variables.add(name)

    if rest.startswith("between"):
        [_, a, _, b] = rest.split(" ")
        variables.add(a)
        variables.add(b)
        rules.append({"type": "between", "node": name, "a": a, "b": b})
    elif rest.startswith("at"):
        x, y = rest.split(",")
        rules.append({"type": "at", "node": name, "x": int(x[3:]), "y": int(y)})
    else:
        coords, target = rest.split(" from ")
        x, y = coords.split(",")
        variables.add(target)
        rules.append({"type": "from", "node": name, "dx": int(x), "dy": int(y), "target": target})

# ---- z3 setup ----------------------------------------------------------

# Change this to alter how "between" is interpreted:
#   "segment"  -> collinear with A and B and inside their bounding box
#   "box"      -> only inside the bounding box of A and B
#   "midpoint" -> exactly halfway between A and B
BETWEEN_MODE = "midpoint"

X = {v: Real(f"{v}_x") for v in variables}
Y = {v: Real(f"{v}_y") for v in variables}

s = Solver()

for r in rules:
    n = r["node"]

    if r["type"] == "at":
        s.add(X[n] == r["x"], Y[n] == r["y"])

    elif r["type"] == "from":
        t = r["target"]
        s.add(X[n] == X[t] + r["dx"], Y[n] == Y[t] + r["dy"])

    elif r["type"] == "between":
        a, b = r["a"], r["b"]
        in_box = And(
            X[n] >= If(X[a] < X[b], X[a], X[b]),
            X[n] <= If(X[a] > X[b], X[a], X[b]),
            Y[n] >= If(Y[a] < Y[b], Y[a], Y[b]),
            Y[n] <= If(Y[a] > Y[b], Y[a], Y[b]),
        )
        if BETWEEN_MODE == "box":
            s.add(in_box)
        elif BETWEEN_MODE == "segment":
            # cross product of (B-A) and (N-A) is zero => collinear
            cross = (X[b] - X[a]) * (Y[n] - Y[a]) - (Y[b] - Y[a]) * (X[n] - X[a])
            s.add(cross == 0, in_box)
        elif BETWEEN_MODE == "midpoint":
            s.add(2 * X[n] == X[a] + X[b], 2 * Y[n] == Y[a] + Y[b])

# ---- solve -------------------------------------------------------------

if s.check() == sat:
    m = s.model()
    for v in sorted(variables):
        print(v, (m.eval(X[v], model_completion=True), m.eval(Y[v], model_completion=True)))

    # Optional: check whether the solution is unique
    s.add(Or(*[
        Or(X[v] != m.eval(X[v], model_completion=True),
           Y[v] != m.eval(Y[v], model_completion=True))
        for v in variables
    ]))
    print("unique" if s.check() == unsat else "multiple solutions exist")
else:
    print("unsatisfiable")
