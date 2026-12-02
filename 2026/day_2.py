"""
AoC 2026 Day 2
Sean Browning
"""
from copy import copy
from pathlib import Path

DATA_DIR = Path("data")
DATA_FILE = DATA_DIR / "2026_02"

try:
    with DATA_FILE.open("r") as fp:
        input_data = list(fp.readline().strip())
except FileNotFoundError as exc:
    raise FileNotFoundError("Download the day 2 data file!") from exc

waypoint_names = ["r", "o", "y", "g", "b", "v"]
costs = (6, 1, 2, 3, 4, 5)
waypoints : dict[str, int] = {
    k: i
    for i, k in enumerate(waypoint_names)
}


# === Part 1 ====================================================================================
def move_costs(waypoint):
    return {
        k: i 
        for k,i in
        zip(
            waypoint_names[waypoints[waypoint]: ] + waypoint_names[:waypoints[waypoint]],
            costs
        )
    }

# --- Sample Test -------------------------------------
sample1 = ("o", "b", "b", "v", "b")

sample1_dbg = [
    f"{i} -> {j} ({move_costs(i)[j]}) moves"
    for i, j in zip(("r", *sample1), sample1)
]

print("\n".join(sample1_dbg))

print(
    sum(
        move_costs(i)[j]
        for i, j in zip(("r", *sample1), sample1) 
    )
)

# --- Answer -----------------------------------------
ans1 = sum(
    move_costs(i)[j]
    for i, j in zip(("r", *input_data), input_data) 
)

print(ans1)

# === Part 2 =======================================================

sample1_part2 = ["r", "y", "b", "r", "y", "b"]

def max_move(prog):
    new_prog = copy(prog)
    moves = []
    current_pos = "r"
    while(new_prog):
        costs = move_costs(current_pos)
        new_prog.sort(key=lambda x: costs[x])
        next_move = new_prog.pop() # pop off the end, which will always have the largest value
        # print(f"{current_pos} -> {next_move} ({costs[next_move]} moves)")
        moves.append(costs[next_move])
        current_pos = next_move

    return(sum(moves))

print(max_move(sample1_part2))

# --- Answer -----------------------------------------------
ans2 = max_move(input_data)

print(ans2)