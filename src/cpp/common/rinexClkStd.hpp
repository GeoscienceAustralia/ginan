#pragma once

#include <cmath>
#include <iterator>
#include <map>
#include "common/ephemeris.hpp"

// Some CLK products report a standard deviation less often than a bias.
// Both endpoints are reported values for the same clock in the same file.
inline void interpolateRinexClockStd(
    std::map<GTime, Pclk>::iterator first,
    std::map<GTime, Pclk>::iterator last,
    double                          interval
)
{
    const auto& [time0, clock0] = *first;
    const auto& [time1, clock1] = *last;
    if (time0 >= time1 || std::next(first) == last)
    {
        return;
    }

    const double a = clock0.clkStd;
    const double b = clock1.clkStd;
    if (a <= 0 || b <= 0 || !std::isfinite(a) || !std::isfinite(b))
    {
        return;
    }

    // Check the whole span first so an outage or overlapping file cannot
    // leave the leading part of the gap filled.
    for (auto it = first; it != last;)
    {
        auto prev = it++;
        if (it->second.clkIndex != clock0.clkIndex ||
            (it->first - prev->first).to_double() > interval ||
            (it != last && it->second.clkStd != 0))
        {
            return;
        }
    }

    const double span = (time1 - time0).to_double();
    for (auto it = std::next(first); it != last; ++it)
    {
        double fraction   = (it->first - time0).to_double() / span;
        it->second.clkStd = std::lerp(a, b, fraction);
    }
}
