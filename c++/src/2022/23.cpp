#include <string>
#include <tuple>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <vector>

#include <fmt/format.h>

#include "utils.h"

namespace aoc2022::day23 {

using point_t = std::pair<int, int>;
std::vector<point_t> DIRS{
    {-1, -1},
    { 0, -1},
    { 1, -1}, // NW, N, NE
    {-1,  1},
    { 0,  1},
    { 1,  1}, // SW, S, SE
    {-1, -1},
    {-1,  0},
    {-1,  1}, // NW, W, SW
    { 1, -1},
    { 1,  0},
    { 1,  1}  // NE, E, SE
};

std::vector<point_t> NEIGHBORS{
    {-1, -1},
    { 0, -1},
    { 1, -1}, // NW, N, NE
    {-1,  0},
    { 1,  0}, //  W,  ,  E
    {-1,  1},
    { 0,  1},
    { 1,  1}  // SW, S, SE
};

void print_grid(std::unordered_set<point_t> const& grid, int round) {
    fmt::print("Round {}:\n", round);
    for(int y = -2; y < 10; y++) {
        for(int x = -2; x < 10; x++) {
            if(grid.contains(std::pair(x, y))) {
                fmt::print("{}", '#');
            } else {
                fmt::print("{}", '.');
            }
        }
        fmt::print("\n");
    }
    fmt::print("\n");
}

std::string part1(std::string const& in) {
    std::unordered_set<point_t> grid;

    auto input = aoc::split(in, "\n");
    for(int y = 0; y < (int)input.size(); y++) {
        for(int x = 0; x < (int)input[y].size(); x++) {
            if(input[y][x] == '#') grid.emplace(x, y);
        }
    }

    // print_grid(grid, 0);
    for(int i = 0, start_dir = 0; i < 10;
        i++, start_dir = (start_dir + 3) % 12) {
        std::unordered_map<point_t, std::vector<point_t>> proposals;
        for(auto const& [x, y] : grid) {
            bool neighbor_exists = false;
            for(auto [dx, dy] : NEIGHBORS) {
                if(grid.contains(std::pair(x + dx, y + dy))) {
                    neighbor_exists = true;
                    break;
                }
            }
            if(!neighbor_exists) {
                proposals[std::pair(x, y)].emplace_back(x, y);
                continue;
            }

            bool proposed = false;
            for(int j = 0; j < 4; j++) {
                int k = 0;
                for(; k < 3; k++) {
                    auto [dx, dy] = DIRS[(start_dir + 3 * j + k) % 12];
                    if(grid.contains(std::pair(x + dx, y + dy))) {
                        break;
                    }
                }
                if(k == 3) {
                    auto [dx, dy] = DIRS[(start_dir + 3 * j + 1) % 12];
                    proposals[std::pair(x + dx, y + dy)].emplace_back(x, y);
                    proposed = true;
                    // fmt::print("{} {} -> {} {}\n", x, y, x + dx, y + dy);
                    break;
                }
            }

            if(!proposed) proposals[std::pair(x, y)].emplace_back(x, y);
        }

        std::unordered_set<point_t> grid2;
        for(auto const& [a, bs] : proposals) {
            if(bs.size() == 1) grid2.insert(a);
            else
                for(auto const& b : bs) {
                    grid2.insert(b);
                }
        }
        std::swap(grid, grid2);
        // print_grid(grid, i + 1);
    }

    int x, y, X, Y;
    x = y = std::numeric_limits<int>::max();
    X = Y = std::numeric_limits<int>::min();
    for(auto [a, b] : grid) {
        x = std::min(x, a);
        y = std::min(y, b);
        X = std::max(X, a);
        Y = std::max(Y, b);
    }
    // fmt::print("{} {}; {} {}\n", x, y, X, Y);
    return fmt::format("{}", (X - x + 1) * (Y - y + 1) - grid.size());
}

std::string part2(std::string const& in) {
    std::unordered_set<point_t> grid;

    auto input = aoc::split(in, "\n");
    for(int y = 0; y < (int)input.size(); y++) {
        for(int x = 0; x < (int)input[y].size(); x++) {
            if(input[y][x] == '#') grid.emplace(x, y);
        }
    }

    // print_grid(grid, 0);
    for(int i = 0, start_dir = 0; true; i++, start_dir = (start_dir + 3) % 12) {
        bool any_proposed = false;
        std::unordered_map<point_t, std::vector<point_t>> proposals;
        for(auto const& [x, y] : grid) {
            bool neighbor_exists = false;
            for(auto [dx, dy] : NEIGHBORS) {
                if(grid.contains(std::pair(x + dx, y + dy))) {
                    neighbor_exists = true;
                    break;
                }
            }
            if(!neighbor_exists) {
                proposals[std::pair(x, y)].emplace_back(x, y);
                continue;
            }

            bool proposed = false;
            for(int j = 0; j < 4; j++) {
                int k = 0;
                for(; k < 3; k++) {
                    auto [dx, dy] = DIRS[(start_dir + 3 * j + k) % 12];
                    if(grid.contains(std::pair(x + dx, y + dy))) {
                        break;
                    }
                }
                if(k == 3) {
                    auto [dx, dy] = DIRS[(start_dir + 3 * j + 1) % 12];
                    proposals[std::pair(x + dx, y + dy)].emplace_back(x, y);
                    proposed = true;
                    any_proposed = true;
                    // fmt::print("{} {} -> {} {}\n", x, y, x + dx, y + dy);
                    break;
                }
            }

            if(!proposed) proposals[std::pair(x, y)].emplace_back(x, y);
        }

        std::unordered_set<point_t> grid2;
        for(auto const& [a, bs] : proposals) {
            if(bs.size() == 1) grid2.insert(a);
            else
                for(auto const& b : bs) {
                    grid2.insert(b);
                }
        }
        std::swap(grid, grid2);
        // print_grid(grid, i + 1);

        // if(i % 100 == 0) fmt::print("{}\n", i);

        if(!any_proposed) return fmt::format("{}", i + 1);
    }
    return fmt::format("{}", "");
}

} // namespace aoc2022::day23
