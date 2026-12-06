# this file defines stuff used across JET's test suite
using Test

using Core.IR

# test utilities are extracted into a separate file for easier interactive testing from REPL
# i.e. julia -i test/interactive_utils.jl
include("interactive_utils.jl")

function get_reports_with_test(res::JET.AnyJETResult)
    reports = get_reports(res)
    buf = IOBuffer()
    # Use `@invokelatest` to avoid stale world age binding access warnings on Julia >= 1.12
    # when processing results from `Core.eval`-defined anonymous modules
    @invokelatest print_reports(IOContext(buf, :color=>true), reports; res.jetconfigs...)
    @test !isempty(String(take!(buf)))
    return reports
end

const FIXTURES_DIR = normpath(pkgdir(JET), "test", "fixtures")

const BYTE_PRECISE_LOCATIONS = isdefined(JET.CC, :source_location) &&
    isdefinedglobal(Base, :JuliaLowering) && Core._lower === Base.JuliaLowering.core_lowering_hook

# Some tests intentionally redefine methods, for which the runtime prints
# "WARNING: Method definition ... overwritten ..." directly to stderr when
# `--warn-overwrite=yes` (enabled by `Pkg.test`). Since the warning bypasses the logging
# system, the stream itself needs to be redirected to keep the test output clean.
suppress_stderr(f::Function) = redirect_stderr(f, devnull)

const ERROR_REPORTS_FROM_SUM_OVER_STRING = let
    result = report_call(sum, (String,))
    @test !isempty(get_reports_with_test(result))
    get_reports_with_test(result)
end

get_msg(report::JET.InferenceErrorReport) = @invokelatest sprint(JET.print_report, report)

function test_sum_over_string(ers; broken::Bool=false)
    @test !isempty(ers) broken=broken
    for target in ERROR_REPORTS_FROM_SUM_OVER_STRING
        @test any(ers) do er
            return get_msg(er) == get_msg(target) && er.sig == target.sig
        end broken=broken
    end
end
test_sum_over_string(res::JET.JETCallResult; kwargs...) = test_sum_over_string(get_reports_with_test(res); kwargs...)
test_sum_over_string(res::JET.JETToplevelResult; kwargs...) = test_sum_over_string(get_reports_with_test(res); kwargs...)
