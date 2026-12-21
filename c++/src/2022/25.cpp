#include <string>
#include <tuple>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <vector>

#include <fmt/format.h>

#include "utils.h"

namespace aoc2022::day25 {

std::unordered_map<char, int> digits{
    {'2',  2},
    {'1',  1},
    {'0',  0},
    {'-', -1},
    {'=', -2}
};

int64_t snafu_to_int(std::string const& snafu) {
    int64_t unit = 1, num = 0;
    for(int i = 0; i < (int)snafu.size(); i++) {
        num += unit * digits[snafu[snafu.size() - 1 - i]];
        unit *= 5;
    }
    return num;
}

/*
std::string int_to_snafu(int64_t num) {
    std::string snafu;
    fmt::print("{:10}; {:20}\n", num, snafu);
    while(num != 0) {
        if(aoc::between(-2, 2, num)) {
            if(num == -2) snafu[0] = '=';
            if(num == -1) snafu[0] = '-';
            if(num ==  1) snafu[0] = '1';
            if(num ==  2) snafu[0] = '2';
            std::reverse(snafu.begin(), snafu.end());
            return snafu;
        }

        int64_t unit = 1, place = 1, target = std::abs(num), neg = num < 0;
        while(2 * unit < target) unit *= 5, place++;

        // what is the closest digit?
        int64_t diff = target, new_place;
        char new_digit;

        if(std::abs(target - 2 * unit) < diff) {
            diff = std::abs(target - 2 * unit);
            new_place = place;
            if((target - 2 * unit) < 0 != neg) {

            }
        }

        if(std::abs(target - 2 * unit / 5) < diff) {
            diff = std::abs(target - 2 * unit / 5);
            new_unit = unit / 5;
            new_place = place;
        }

        if(!neg) {
            while(2 * unit < target) unit *= 5, place++;
            while((int)snafu.size() < place) {
                snafu.push_back('0');
            }
            if(unit >= target) {
                num -= unit;
                snafu[place - 1] = '1';
            } else {
                num -= 2 * unit;
                snafu[place - 1] = '2';
            }
        } else {
            while(2 * unit < target) unit *= 5, place++;
            unit /= 5, place--;

            while((int)snafu.size() < place) {
                snafu.push_back('0');
            }
            if(2 * unit <= target) {
                num += 2 * unit;
                snafu[place - 1] = '=';
            } else {
                num += unit;
                snafu[place - 1] = '-';
            }
        }
        fmt::print("{:10}; {:20}\n", num, snafu);
    }
    return snafu;
}*/
// 2=-1=0
// 401302 =
//
// 20-1-0=-2=-2220=0011
// 37503495108131 - 2 * 5^19 = -643477548119
//  -643477548119 + 1 * 5^17 =  119461905006
//   119461905006 - 1 * 5^16 =  -33125985619
//   -33125985619 + 1 * 5^15 =   -2608407494
//    -2608407494 + 2 * 5^13 =    -167001244
//     -167001244 + 1 * 5^12 =      77139381
//       77139381 - 2 * 5^11 =     -20516869
//      -20516869 + 2 * 5^10 =       -985619
//        -985619 + 1 * 5^9  =        967506
//         967506 - 2 * 5^8  =        186256
//         186256 - 2 * 5^7  =         30006
//          30006 - 2 * 5^6  =         -1244
//          -1244 + 2 * 5^4  =             6
//              6 - 1 * 5^1  =             1
//              1 - 1 * 5^0  =             0

std::string part1(std::string const& in) {
    int64_t sum = 0;
    for(auto snafu : aoc::split(in, "\n")) {
        int64_t num = snafu_to_int(snafu);
        sum += num;
    }
    // fmt::print("{}\n", snafu_to_int("20-1-0=-2=-2220=0011"));
    // return fmt::format("{}", int_to_snafu(sum));
    return fmt::format("{}", sum);
}

std::string part2(std::string const& in) { return fmt::format("{}", ""); }

} // namespace aoc2022::day25
