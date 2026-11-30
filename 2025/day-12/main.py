#!/usr/bin/env python3

import sys
import numpy as np


def read_input(file):
    presents = []
    grids = []
    with open(file, "r") as f:
        lines = f.read().strip().split("\n")
        i = 0
        while i < len(lines):
            line = lines[i]
            if line == "":
                i += 1
                continue
            if 'x' in line and ':' in line:
                break
            if line.endswith(":"):
                present_index = int(line[:-1])
                i += 1
                grid_lines = []
                while i < len(lines) and lines[i] != "":
                    grid_lines.append(lines[i])
                    i += 1
                grid_array = np.array(
                    [[1 if char == '#' else 0 for char in row] for row in grid_lines])
                presents.append((present_index, grid_array))
            else:
                i += 1

        while i < len(lines):
            line = lines[i]
            if line == "":
                i += 1
                continue
            if 'x' in line and ':' in line:
                dim_part, presents_part = line.split(':')
                rows, cols = map(int, dim_part.split('x'))
                counts = list(map(int, presents_part.strip().split()))
                present_indices = []
                for pid, count in enumerate(counts):
                    present_indices.extend([pid] * count)
                grid_array = np.zeros((rows, cols), dtype=int)
                grids.append((grid_array, present_indices))
            i += 1

    return presents, grids


def generate_unique_variations(present):
    variations = []
    seen = set()

    candidates = [present, np.flip(present, axis=0)]

    for shape in candidates:
        for k in range(4):
            rotated = np.rot90(shape, k=k)
            shape_bytes = rotated.tobytes()
            if shape_bytes not in seen:
                seen.add(shape_bytes)
                variations.append(rotated)

    return variations


def can_place(grid, present, row, col):
    p_height, p_width = present.shape
    g_height, g_width = grid.shape

    if (row < 0
            or col < 0
            or row + p_height > g_height
            or col + p_width > g_width):
        return False

    region = grid[row:row + p_height, col:col + p_width]
    return not np.any(region * present)


def place_present(grid, present, row, col, val):
    p_height, p_width = present.shape
    mask = (present == 1)
    grid[row:row + p_height, col:col + p_width][mask] = val


def solve(grid, present_counts, present_map, sorted_pids):

    if all(present_counts[pid] == 0 for pid in sorted_pids if pid != -1):
        return True

    flattened_grid = grid.ravel()
    if flattened_grid.all():
        return True

    first_empty = np.argmin(flattened_grid != 0)
    next_row, next_col = divmod(first_empty, grid.shape[1])

    for pid in sorted_pids:
        if present_counts[pid] > 0:
            variations = present_map[pid]
            for present, p_row, p_col in variations:
                row, col = next_row - p_row, next_col - p_col
                if can_place(grid, present, row, col):
                    val = 2 if pid == -1 else 1
                    place_present(grid, present, row, col, val)

                    present_counts[pid] -= 1
                    if solve(grid, present_counts, present_map, sorted_pids):
                        return True
                    present_counts[pid] += 1

                    place_present(grid, present, row, col, 0)
    return False


def main(input_file):
    from collections import Counter
    presents, grids = read_input(input_file)

    present_map = {}
    present_areas = {}

    for pid, p_grid in presents:
        variations = generate_unique_variations(p_grid)
        processed_variations = []
        for variation in variations:
            rows, cols = np.where(variation == 1)
            processed_variations.append(
                (variation, rows[0], cols[0])
            )
        present_map[pid] = processed_variations
        present_areas[pid] = np.sum(p_grid)

    present_map[-1] = [(np.array([[1]]), 0, 0)]
    present_areas[-1] = 1

    will_fit = 0
    for i, (grid, p_ids) in enumerate(grids):

        covered_area = sum(present_areas[pid] for pid in p_ids)
        grid_area = grid.size
        leftover = grid_area - covered_area

        if leftover < 0:
            continue

        counts = Counter(p_ids)
        if leftover > 0:
            counts[-1] += leftover

        sorted_pids = sorted(counts.keys(), key=lambda x: (
            x == -1, -present_areas[x]))

        if solve(grid, counts, present_map, sorted_pids):
            will_fit += 1
    print(f"Number of grids that can fit all presents: {will_fit}")


if __name__ == "__main__":
    input_file = sys.argv[1]
    main(input_file)
