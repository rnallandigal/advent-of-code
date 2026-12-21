#include <queue>
#include <string>
#include <tuple>
#include <unordered_map>
#include <unordered_set>
#include <utility>

#include <fmt/format.h>

#include "utils.h"

namespace aoc2022::day24 {

using point_t = std::pair<int, int>;
using grid_t = std::unordered_map<point_t, std::vector<point_t>>;

std::vector<point_t> DIRS{
    {-1,  0},
    { 1,  0},
    { 0, -1},
    { 0,  1},
    { 0,  0}
};

std::tuple<grid_t, int, int> input(std::string const& in) {
    grid_t grid;
    auto lines = aoc::split(in, "\n");
    for(int y = 0; y < (int)lines.size(); y++) {
        for(int x = 0; x < (int)lines[y].size(); x++) {
            if(lines[y][x] == '#') {
                grid[point_t(y, x)].emplace_back(0, 0);
            } else if(lines[y][x] == '^') {
                grid[point_t(y, x)].emplace_back(-1, 0);
            } else if(lines[y][x] == 'v') {
                grid[point_t(y, x)].emplace_back(1, 0);
            } else if(lines[y][x] == '<') {
                grid[point_t(y, x)].emplace_back(0, -1);
            } else if(lines[y][x] == '>') {
                grid[point_t(y, x)].emplace_back(0, 1);
            }
        }
    }
    int H = lines.size() - 1, W = lines[0].size() - 1;
    grid[point_t(-1, 1)].emplace_back(0, 0);
    grid[point_t(H + 1, W - 1)].emplace_back(0, 0);
    return {grid, H, W};
}

void advance(grid_t& grid, int H, int W) {
    grid_t next;
    for(auto [k, vs] : grid) {
        auto [y, x] = k;
        for(auto [dy, dx] : vs) {
            if(dy == 0 && dx == 0) {
                next[point_t(y, x)].emplace_back(dy, dx);
            } else if(y + dy == 0) {
                next[point_t(H - 1, x)].emplace_back(dy, dx);
            } else if(y + dy == H) {
                next[point_t(1, x)].emplace_back(dy, dx);
            } else if(x + dx == 0) {
                next[point_t(y, W - 1)].emplace_back(dy, dx);
            } else if(x + dx == W) {
                next[point_t(y, 1)].emplace_back(dy, dx);
            } else {
                next[point_t(y + dy, x + dx)].emplace_back(dy, dx);
            }
        }
    }
    std::swap(grid, next);
}

int bfs(grid_t& grid, int H, int W, point_t start, point_t end) {
    int current_time = 0;
    std::unordered_set<std::tuple<int, int, int>> seen;
    std::queue<std::tuple<int, int, int>> q;

    seen.emplace(0, start.first, start.second);
    q.emplace(0, start.first, start.second);
    while(!q.empty()) {
        auto [time, y, x] = q.front();
        q.pop();

        if(time > current_time) {
            advance(grid, H, W);
            current_time = time;
        }

        for(auto [dy, dx] : DIRS) {
            bool moveable = grid.find(point_t(y + dy, x + dx)) == grid.end();
            bool dup = seen.contains(std::tuple(time + 1, y + dy, x + dx));
            if(moveable && !dup) {
                if(y + dy == end.first && x + dx == end.second) {
                    return time;
                }
                seen.emplace(time + 1, y + dy, x + dx);
                q.emplace(time + 1, y + dy, x + dx);
            }
        }
    }
    return -1;
}

std::string part1(std::string const& in) {
    auto [grid, H, W] = input(in);
    return fmt::format("{}", bfs(grid, H, W, point_t(0, 1), point_t(H, W - 1)));
}

std::string part2(std::string const& in) {
    auto [grid, H, W] = input(in);
    point_t start = point_t(0, 1), end = point_t(H, W - 1);
    return fmt::format(
        "{}",
        bfs(grid, H, W, start, end) + bfs(grid, H, W, end, start)
            + bfs(grid, H, W, start, end)
    );
}

} // namespace aoc2022::day24
