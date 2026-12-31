#define BOOST_TEST_MODULE rinex_epoch_tests
#include <boost/test/unit_test.hpp>

#include "common/acsConfig.hpp"
#include "common/gTime.hpp"
#include "common/navigation.hpp"
#include "common/rinexClkStd.hpp"

ACSConfig  acsConfig = {};
Navigation nav       = {};
GTime      tsync     = {};

BOOST_AUTO_TEST_CASE(rinex3_epoch_time_uses_columns_3_through_29)
{
    const char epoch[] = "> 2024 01 02 03 04  5.1234567  0 12";

    GTime time;
    BOOST_REQUIRE_EQUAL(str2time(epoch, 2, 27, time, E_TimeSys::GPST), 0);

    const GEpoch parsed = time;
    BOOST_CHECK_EQUAL(parsed.year, 2024);
    BOOST_CHECK_EQUAL(parsed.month, 1);
    BOOST_CHECK_EQUAL(parsed.day, 2);
    BOOST_CHECK_EQUAL(parsed.hour, 3);
    BOOST_CHECK_EQUAL(parsed.min, 4);
    BOOST_CHECK_SMALL(parsed.sec - 5.1234567, 1e-7);
}

BOOST_AUTO_TEST_CASE(rinex_clock_std_is_interpolated_at_the_bias_epochs)
{
    GTime                 start;
    std::map<GTime, Pclk> clocks;
    for (int i = 0; i <= 10; i++)
    {
        clocks[start + 30 * i] = {i * 1e-9, 0, 1};
    }
    clocks.begin()->second.clkStd  = 12e-12;
    clocks.rbegin()->second.clkStd = 14e-12;

    interpolateRinexClockStd(clocks.begin(), std::prev(clocks.end()), 30);

    for (int i = 0; i <= 10; i++)
    {
        const auto& clock = clocks.at(start + 30 * i);
        BOOST_CHECK_SMALL(clock.clkStd - (12 + 0.2 * i) * 1e-12, 1e-24);
        BOOST_CHECK_EQUAL(clock.clk, i * 1e-9);
        BOOST_CHECK_EQUAL(clock.clkIndex, 1);
    }
}

BOOST_AUTO_TEST_CASE(rinex_clock_std_does_not_bridge_an_outage_or_another_file)
{
    GTime                 start;
    std::map<GTime, Pclk> clocks;
    clocks[start]      = {1e-9, 12e-12, 1};
    clocks[start + 30] = {2e-9, 0, 1};
    clocks[start + 90] = {4e-9, 14e-12, 1};

    interpolateRinexClockStd(clocks.begin(), std::prev(clocks.end()), 30);
    BOOST_CHECK_EQUAL(clocks.at(start + 30).clkStd, 0);

    clocks[start + 60] = {3e-9, 0, 2};
    interpolateRinexClockStd(clocks.begin(), std::prev(clocks.end()), 30);
    BOOST_CHECK_EQUAL(clocks.at(start + 30).clkStd, 0);
    BOOST_CHECK_EQUAL(clocks.at(start + 60).clkStd, 0);
}
