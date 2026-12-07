# TODO set up a dedicated module context for this testset
# NOTE currently this testset relies on the fact that it is run in the `Main` module
# module test_inferenceerrorreport

include("../setup.jl")

# similar to ⊆, but respect the sequence, ignore char vs. string difference
function ⫇(a, b)
    normalize(@nospecialize(x)) = x
    normalize(c::AbstractChar)  = string(c)
    a = normalize.(a)
    b = normalize.(b)

    n = length(a)
    i = 1
    for bi in b
        if a[i] == bi
            i += 1
        else
            i = 1
        end
        i == n && return true
    end
    return false
end

onlystr(s::String) = length(s)

@testset "signature" begin
    let result = report_call((String,String)) do a, b
            sin(a, b)
        end
        r = only(get_reports_with_test(result))
        @test isa(r, MethodErrorReport)
        @test Any['(', 'a', String, ", ", 'b', String, ')'] ⫇ r.sig._sig
    end

    # nested
    let result = report_call((String,)) do s
            onlystr(onlystr(s))
        end
        buf = IOBuffer()
        print_reports(buf, get_reports_with_test(result))
        s = String(take!(buf))
        @test occursin("onlystr(onlystr(s::String)::$Int)", s)
    end
end

@testset "binary signature" begin
    let result = report_call((String,String)) do a, b
            a + b
        end
        buf = IOBuffer()
        print_reports(buf, get_reports_with_test(result))
        s = String(take!(buf))
        @test occursin("a::String + b::String", s)
    end

    # nested
    let result = report_call((Int, Int)) do a, b
            onlystr(a + b)
        end
        buf = IOBuffer()
        print_reports(buf, get_reports_with_test(result))
        s = String(take!(buf))
        @test occursin("onlystr((a::$Int + b::$Int)::$Int)", s)
    end
end

invoke_error(s::AbstractString) = throw(ArgumentError(s))

@testset ":invoke signature" begin
    result = report_call(invoke_error, (String,))
    r = only(get_reports_with_test(result))
    @test isa(r, UncaughtExceptionReport)
    @test Any['(', 's', String, ')', ArgumentError] ⫇ r.sig._sig
end

sparams1(::Type{T}) where T = zero(T)
sparams21(::Type{A}, ::Type{B}) where A where B = zero(A), zero(B)
sparams22(::Type{A}, ::Type{B}) where B where A = zero(A), zero(B)

@testset "static parameter name" begin
    let result = report_call() do
            sparams1(Char)
        end
        report = only(get_reports_with_test(result))
        @test "T" in report.sig
    end

    let result = report_call() do
            sparams21(Int, Char)
        end
        report = only(get_reports_with_test(result))
        @test "B" in report.sig
    end

    let result = report_call() do
            sparams22(Int, Char)
        end
        report = only(get_reports_with_test(result))
        @test "B" in report.sig
    end
end

@testset "location in macro expansion" begin
    # code passed to a macro is reported at its own line rather than at the macro call,
    # including when JuliaLowering nests it in a "macro expansion" scope
    mod = Module()
    Base.include_string(mod, """
        macro wrap(ex)
            quote
                nothing
                \$(esc(ex))
            end
        end
        function f()
            @wrap begin
                nothing
                sin("julia")
            end
        end
        """, "location-in-macro-expansion.jl")
    result = report_call(mod.f, ())
    report = only(get_reports_with_test(result))
    @test report.vst[1].file === Symbol("location-in-macro-expansion.jl")
    @test report.vst[1].line == 10

    # also when the macro is defined in another file
    mod = Module()
    Base.include_string(mod, """
        function g()
            @time begin
                nothing
                sin("julia")
            end
        end
        """, "location-in-cross-file-macro-expansion.jl")
    result = report_call(mod.g, ())
    report = only(get_reports_with_test(result))
    @test report.vst[1].file === Symbol("location-in-cross-file-macro-expansion.jl")
    @test report.vst[1].line == 4
end

@testset "byte-precise location" begin
    mod = Module()
    Base.include_string(mod, """
        f(x) = sin(x) + undefined_global(x)
        g(x) = @inbounds undefined_global(x)
        h(b) = b ? undefined_global(1) : undefined_global(2)
        k(x) = @time undefined_global(x)
        function l(x)
            @time undefined_global(x,
                                   1)
        end
        function m(x)
            sin(x,
                "julia")
        end
        """, "byte-precise-location.jl")

    let result = report_call(mod.f, (Int,))
        frame = only(only(get_reports_with_test(result)).vst)
        @test frame.line == 1
        if BYTE_PRECISE_LOCATIONS
            @test frame.span.column == 17
            @test JET.byte_range(frame.span) == 17:32
        else
            @test frame.span === nothing
        end
    end

    # the expansion of a macro that takes `Expr`s records only the lines of the code
    let result = report_call(mod.g, (Int,))
        frame = only(only(get_reports_with_test(result)).vst)
        @test frame.line == 2
        @test frame.span === nothing
    end

    # the reports at different code on the same line are not merged
    let result = report_call(mod.h, (Bool,))
        reports = get_reports_with_test(result)
        if BYTE_PRECISE_LOCATIONS
            @test length(reports) == 2
            @test Set(JET.byte_range(only(report.vst).span) for report in reports) == Set((85:100, 107:122))
        else
            @test length(reports) == 1
        end
    end

    # the location of the call to a macro defined in another file covers the whole call,
    # which is kept only when the call is on a single line
    let result = report_call(mod.k, (Int,))
        frame = only(only(get_reports_with_test(result)).vst)
        @test frame.line == 4
        if BYTE_PRECISE_LOCATIONS
            @test JET.byte_range(frame.span) == 134:158
        else
            @test frame.span === nothing
        end
    end
    let result = report_call(mod.l, (Int,))
        frame = only(only(get_reports_with_test(result)).vst)
        @test frame.line == 6
        @test frame.span === nothing
    end

    # unlike the location of other code over multiple lines
    let result = report_call(mod.m, (Int,))
        frame = only(only(get_reports_with_test(result)).vst)
        @test frame.line == 10
        if BYTE_PRECISE_LOCATIONS
            @test JET.byte_range(frame.span) == 256:278
        else
            @test frame.span === nothing
        end
    end
end

# TODO set up a dedicated module context for this testset
# end # module test_inferenceerrorreport
