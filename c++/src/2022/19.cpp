#include <algorithm>
#include <queue>
#include <regex>
#include <string>
#include <tuple>
#include <unordered_map>
#include <unordered_set>
#include <utility>

#include <fmt/format.h>
#include <fmt/ranges.h>

#include "utils.h"

namespace aoc2022::day19 {

using recipe_t = std::vector<int>;
using blueprint_t = std::vector<recipe_t>;
using input_t = std::vector<blueprint_t>;

input_t input(std::string const& in) {
    std::regex line_regex(
        "Blueprint (\\d+): Each ore robot costs (\\d+) ore. Each clay robot "
        "costs (\\d+) ore. Each obsidian robot costs (\\d+) ore and (\\d+) "
        "clay. Each geode robot costs (\\d+) ore and (\\d+) obsidian."
    );

    input_t blueprints;
    std::smatch matches;
    for(auto line : aoc::split(in, "\n")) {
        if(std::regex_match(line, matches, line_regex)) {
            blueprints.push_back({
                {std::stoi(matches[2]),                     0,                     0, 0},
                {std::stoi(matches[3]),                     0,                     0, 0},
                {std::stoi(matches[4]), std::stoi(matches[5]),                     0, 0},
                {std::stoi(matches[6]),                     0, std::stoi(matches[7]), 0},
            });
        }
    }
    return blueprints;
}

std::vector<int> max_state(8, 0);
std::unordered_map<std::vector<int>, int> big_cache;
int big_cache_saved = 0;
blueprint_t current_blueprint;
int n = 4;
int max_geodes(std::vector<int> const& state) {
    if(state[8] == 0) return state[7];
    if(auto it = big_cache.find(state); it != big_cache.end()) {
        big_cache_saved++;
        return it->second;
    }

    // wait
    std::vector<int> wait_state(state.begin(), state.end());
    wait_state[8]--;
    for(int i = 0; i < n; i++)
        wait_state[n + i] += state[i];
    int res = max_geodes(wait_state);

    // buy each type of robot
    for(int i = 0; i < n; i++) {
        bool have_all = true;
        for(int j = 0; have_all && j < n; j++) {
            if(state[n + j] < current_blueprint[i][j]) have_all = false;
        }

        if(!have_all) continue;

        std::vector<int> buy_state(wait_state.begin(), wait_state.end());
        buy_state[i]++;
        for(int j = 0; j < n; j++)
            buy_state[n + j] -= current_blueprint[i][j];

        res = std::max(res, max_geodes(buy_state));
    }

    big_cache[state] = res;
    if(big_cache.size() % 1'000'000 == 0) {
        fmt::print("{:10}\n", big_cache.size());
    }
    for(int i = 0; i < 8; i++) {
        max_state[i] = std::max(max_state[i], state[i]);
    }
    return res;
}

std::string _2part1(std::string const& in) {
    auto blueprints = input(in);
    int res = 0;
    for(int b = 1; b <= std::min(3, (int)blueprints.size()); b++) {
        big_cache.clear();
        big_cache_saved = 0;
        current_blueprint = blueprints[b - 1];
        std::vector<int> state{1, 0, 0, 0, 0, 0, 0, 0, 32};
        int soln = max_geodes(state);
        fmt::print(
            "big cache: {:10}; saved: {:10}; total: {:10}; saved%: {:2.4f}%\n",
            big_cache.size(),
            big_cache_saved,
            big_cache.size() + big_cache_saved,
            (double)big_cache_saved / (big_cache.size() + big_cache_saved)
        );
        fmt::print("{:2}: {}; {}\n", b, soln, b * soln);
        res += b * soln;
        fmt::print("max_state: {}\n", fmt::join(max_state, ", "));
    }
    return fmt::format("{}", res);
}

/**
 * Each robot costs 4 ore to create. Each robot produces 1 ore per minute. You
 * start with 1 robot and 0 ore. Write a function to determine the maximum ore
 * that can be produced by a given minute.
 */
std::unordered_map<std::tuple<int, int, int>, int> cache;
int cache_saved = 0;
int max_ores(int t, int r, int o) {
    if(r <= 0 || t < 0 || o < 0) return -1;
    if(t == 0) return o;

    if(cache.contains(std::tuple(t, r, o))) {
        cache_saved++;
        return cache[std::tuple(t, r, o)];
    }

    int res = max_ores(t - 1, r, o + r);
    if(o >= 4) res = std::max(res, max_ores(t - 1, r + 1, o + r - 4));

    /*
    int a = t * r + o;
    int b = o >= 4 ? max_ores(t, r + 1, o - 4) : -1;
    int t0 = (4 - o + r - 1) / r;
    int c = max_ores(t - t0, r + 1, t0 * r + o - 4);
    int res = std::max(a, std::max(b, c));
    */
    cache[std::tuple(t, r, o)] = res;
    return res;
}

std::vector<int> solve_ores(int cost, int total_time) {
    int current_time = 1, saved = 0;

    std::vector<int> max_ores(total_time + 1, 0);
    std::unordered_set<std::tuple<int, int, int>> seen;
    std::queue<std::tuple<int, int, int>> q;

    seen.emplace(1, 1, 0);
    q.emplace(1, 1, 0);
    while(!q.empty()) {
        auto [t, r, o] = q.front();
        q.pop();
        if(current_time < t) {
            current_time = t;
            if(t > total_time) break;
        }
        max_ores[t] = std::max(max_ores[t], o + r);

        // wait
        if(!seen.contains(std::tuple(t + 1, r, o + r))) {
            seen.emplace(t + 1, r, o + r);
            q.emplace(t + 1, r, o + r);
        } else {
            saved++;
        }

        // buy
        if(o >= cost) {
            if(!seen.contains(std::tuple(t + 1, r + 1, o + r - cost))) {
                seen.emplace(t + 1, r + 1, o + r - cost);
                q.emplace(t + 1, r + 1, o + r - cost);
            } else {
                saved++;
            }
        }
    }
    fmt::print(
        "seen: {:5}; saved: {:5}; total: {:5}\n",
        seen.size(),
        saved,
        seen.size() + saved
    );
    return max_ores;
}

std::vector<int> solve_ores2(int cost, int total_time) {
    std::vector<int> max_ores(total_time + 1, 0);

    int last_buy = 0, rem_ores = 0;
    int earliest_can_buy = cost + 1, r = 1;

    for(int t = 1; t <= total_time; t++) {
        max_ores[t] = (t - last_buy) * r + rem_ores;
        if(t == earliest_can_buy + cost) {
            rem_ores = (earliest_can_buy - last_buy) * r + rem_ores - cost;
            last_buy = earliest_can_buy;
            r++;
            earliest_can_buy += (cost - rem_ores + r - 1) / r + 1;
        }
    }
    return max_ores;
}

std::string part1(std::string const& in) {
    auto blueprints = input(in);

    int total_time = 14;
    for(int cost = 1; cost < 10; cost++) {
        auto soln = solve_ores(cost, total_time);
        auto soln2 = solve_ores2(cost, total_time);

        for(int t = 1; t <= total_time; t++) {
            // if(
        }

        for(int t = 1; t <= 24; t++) {
            fmt::print("{:2}: {:3} {:3}\n", t, soln[t], soln2[t]);
        }
    }

    return "";
}

// std::string _part1(std::string const& in) {
//     auto blueprints = input(in);
//     auto soln = solve_ores(blueprints[0], 24);
//     for(int t = 1; t <= 24; t++) {
//         fmt::print("{:2}: {:3} {:3}\n", t, max_ores(t, 1, 0), soln[t]);
//     }
//     fmt::print(
//         "cache: {:5}; saved: {:5}; total: {:5}\n",
//         cache.size(),
//         cache_saved,
//         cache.size() + cache_saved
//     );
//     return "";
// }

std::string part2(std::string const& in) { return fmt::format("{}", ""); }

} // namespace aoc2022::day19
