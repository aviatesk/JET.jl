module test_jetanalyzer

include("../setup.jl")

@testset "configurations" begin
    @test_throws JET.JETConfigError report_call(function () end; mode=:badmode)

    # cache key should be same for the same configurations
    let cache1 = JET.AnalysisToken(JETAnalyzer()),
        cache2 = JET.AnalysisToken(JETAnalyzer())
        @test cache1 === cache2
    end

    # cache key should be different for analyzer-specific configurations
    let analyzer1 = JETAnalyzer(; ignore_throws=false),
        analyzer2 = JETAnalyzer(; ignore_throws=true)
        cache1 = JET.AnalysisToken(analyzer1)
        cache2 = JET.AnalysisToken(analyzer2)
        @test cache1 !== cache2
    end

    # configurations other than analyzer-specific configurations
    # shouldn't affect the cache key identity
    let analyzer1 = JETAnalyzer(; toplevel_logger=nothing),
        analyzer2 = JETAnalyzer(; toplevel_logger=IOBuffer())
        cache1 = JET.AnalysisToken(analyzer1)
        cache2 = JET.AnalysisToken(analyzer2)
        @test cache1 === cache2
    end

    # cache key should be different for different analyzer modes
    let analyzer1 = JETAnalyzer(; mode=:basic),
        analyzer2 = JETAnalyzer(; mode=:sound)
        cache1 = JET.AnalysisToken(analyzer1)
        cache2 = JET.AnalysisToken(analyzer2)
        @test cache1 !== cache2
    end

    # end to end test
    let result = report_call(()->throw("foo"); ignore_throws=false)
        @test !isempty(get_reports_with_test(result))
        @test first(get_reports_with_test(result)) isa UncaughtExceptionReport
    end
    let result = report_call(()->throw("foo"); ignore_throws=true)
        @test isempty(get_reports(result))
    end
end

func_method_error1(a::Integer) = :Integer
func_method_error2(a::Integer) = :Integer
func_method_error2(a::AbstractString) = "AbstractString"
func_onlyint(::Int) = :ok
func_integer_or_nothing(::Integer) = :ok1
func_integer_or_nothing(::Nothing) = :ok2
func_ambiguous(::Int, ::Any) = :int_any
func_ambiguous(::Any, ::Int) = :any_int
func_ambiguous_abstract(::Integer, ::Any) = :integer_any
func_ambiguous_abstract(::Any, ::Integer) = :any_integer
func_ambiguous_vararg(::Int, ::Any) = :int_any
func_ambiguous_vararg(::Any, ::Int) = :any_int
func_ambiguous_vararg(::Int, ::Any, ::Any, ::Vararg{Any}) = :int_any_vararg
func_ambiguous_vararg(::Any, ::Int, ::Any, ::Vararg{Any}) = :any_int_vararg

@testset "MethodErrorReport" begin
    # report no match case
    # --------------------

    # if there is no method matching case, it should be reported
    let result = report_call((AbstractString,)) do a
            func_method_error1(a)
        end
        report = only(get_reports_with_test(result))
        @test report isa MethodErrorReport
        @test report.t === Tuple{typeof(func_method_error1), AbstractString}
    end

    let result = report_call(()->sum([]))
        report = only(get_reports_with_test(result))
        @test report isa SeriousExceptionReport
        @test report.err isa MethodError
        @test report.err.f === zero
    end

    # if there is no method matching case in union-split, it should be reported
    let result = report_call(a->func_method_error2(a), (Union{Nothing,Int},))
        report = only(get_reports_with_test(result))
        @test report isa MethodErrorReport
        @test report.t == Any[Tuple{typeof(func_method_error2), Nothing}]
    end

    # ambiguous matches should be reported separately from the no match case
    let result = report_call((Int,)) do a
            func_ambiguous(a, a)
        end
        report = only(get_reports_with_test(result))
        @test report isa AmbiguousMethodErrorReport
        @test report.t === Tuple{typeof(func_ambiguous), Int, Int}
    end
    let result = report_call((Union{Int,String},)) do a
            func_ambiguous(a, a)
        end
        reports = get_reports_with_test(result)
        # JuliaLang/julia#61041 splits identical arguments together
        nsplits = VERSION ≥ v"1.14.0-DEV.1799" ? 2 : 4
        @test length(reports) == 2
        @test any(reports) do report
            report isa AmbiguousMethodErrorReport &&
            report.t == Any[Tuple{typeof(func_ambiguous), Int, Int}] &&
            report.union_split == nsplits
        end
        @test any(reports) do report
            report isa MethodErrorReport &&
            report.t == Any[Tuple{typeof(func_ambiguous), String, String}] &&
            report.union_split == nsplits
        end
    end
    let result = report_call((Integer,)) do a
            func_ambiguous_abstract(a, a)
        end
        report = only(get_reports_with_test(result))
        @test report isa AmbiguousMethodErrorReport
        @test report.t === Tuple{typeof(func_ambiguous_abstract), Integer, Integer}
    end
    # the ambiguous matches may cover a `Vararg` signature only when split by length
    let result = report_call(Tuple{Vararg{Any}}) do args...
            func_ambiguous_vararg(1, 1, args...)
        end
        report = only(get_reports_with_test(result))
        @test report isa AmbiguousMethodErrorReport
        @test report.t === Tuple{typeof(func_ambiguous_vararg), Int, Int, Vararg{Any}}
    end
    let result = report_call(Tuple{Vararg{Any}}) do args...
            func_ambiguous(1, 1, args...)
        end
        report = only(get_reports_with_test(result))
        @test report isa MethodErrorReport
        @test report.t === Tuple{typeof(func_ambiguous), Int, Int, Vararg{Any}}
    end

    # report uncovered match
    # ----------------------

    # only in :sound mode
    let basic = report_call((Any,)) do x
            func_onlyint(x)
        end,
        sound = report_call((Any,); mode=:sound) do x
            func_onlyint(x)
        end
        @test isempty(get_reports_with_test(basic))
        report = only(get_reports_with_test(sound))
        @test report isa MethodErrorReport
        @test report.uncovered
        @test report.sig[end] === Symbol
    end

    let basic = report_call((Union{Number,Nothing},)) do x
            func_integer_or_nothing(x)
        end,
        sound = report_call((Union{Number,Nothing},); mode=:sound) do x
            func_integer_or_nothing(x)
        end
        @test isempty(get_reports_with_test(basic))
        report = only(get_reports_with_test(sound))
        @test report isa MethodErrorReport
        @test report.uncovered
        @test report.sig[end] === Symbol
    end

    # report both no match error and uncovered match error
    let result = report_call((Union{Integer,Nothing},); mode=:sound) do x
            func_onlyint(x)
        end
        @test length(get_reports_with_test(result)) == 2
        @test any(get_reports_with_test(result)) do report
            # no match for `func_onlyint(::Nothing)`
            report isa MethodErrorReport &&
            !report.uncovered &&
            report.sig[end] === Union{}
        end
        @test any(get_reports_with_test(result)) do report
            # uncovered match for `func_onlyint(::Integer)`
            report isa MethodErrorReport &&
            report.uncovered &&
            report.sig[end] === Symbol
        end
    end

    # unanalyzed calls
    # only in :sound mode
    test_call((Any,Any)) do x, y
        x + y
    end
    let result = report_call((Any,Any); mode=:sound) do x, y
             x + y
        end
        report = only(get_reports_with_test(result))
        @test report isa UnanalyzedCallReport
        @test report.type === Tuple{typeof(+),Any,Any}
    end
end

issue285(x, y::Vararg{T}) where {T} = T
issue586(t::Vararg{Type{<:T}}) where {T} = T
_func_undefvar(bar) = bar + baz
func_undefvar(a) = _func_undefvar(a)

@noinline callfunc_localundef(f) = f()

@testset "UndefVarErrorReport" begin
    @testset "global" begin
        let result = report_call(()->foo)
            r = only(get_reports_with_test(result))
            @test is_global_undef_var(r, :foo)
        end

        # deeper level
        let result = report_call(func_undefvar, (Int,))
            r = only(get_reports_with_test(result))
            @test is_global_undef_var(r, :baz)

            # works when cached
            result = report_call(func_undefvar, (Int,))
            r = only(get_reports_with_test(result))
            @test is_global_undef_var(r, :baz)
        end

        let sym = gensym()
            result = @eval report_call() do
                getfield(@__MODULE__, $(QuoteNode(sym)))
            end
            r = only(get_reports_with_test(result))
            @test is_global_undef_var(r, sym)
        end
        let sym = gensym()
            result = @eval report_call() do
                getglobal(@__MODULE__, $(QuoteNode(sym)))
            end
            r = only(get_reports_with_test(result))
            @test is_global_undef_var(r, sym)
        end

        # if a global variable is type-declared, it will likely get assigned somewhere
        let res = @analyze_toplevel analyze_from_definitions=true begin
                global var::String
                function __init__()
                    global var
                    var = "init"
                end
                getvar() = (global var; var)
            end
            @test_broken isempty(res.res.inference_error_reports)
        end
        # but the sound mode should still be sound
        let res = @analyze_toplevel mode=:sound analyze_from_definitions=true begin
                global var::String
                function __init__()
                    global var
                    var = "init"
                end
                getvar() = (global var; var)
            end
            r = only(get_reports_with_test(res))
            @test is_global_undef_var(r, :var)
        end
    end

    @testset "local undef var" begin
        let result = report_call((Bool,)) do b
                if b
                    bar = rand(Int)
                    return bar
                end
                return bar # undefined in this pass
            end
            r = only(get_reports_with_test(result))
            @test is_local_undef_var(r; name=:bar, maybeundef=false)
            @test last(r.vst).line == (@__LINE__)-4
        end

        let result = report_call((Bool,)) do b
                if b
                    bar = 42
                end
                return bar # may be undefined
            end
            r = only(get_reports_with_test(result))
            @test is_local_undef_var(r; name=:bar, maybeundef=true)
            @test last(r.vst).line == (@__LINE__)-4
        end

        # deeper level
        let m = @fixturedef begin
                function foo(b)
                    if b
                        bar = rand(Int)
                        return bar
                    end
                    return bar # undefined in this pass
                end
                baz(a) = foo(a)
            end

            result = Core.eval(m, :($report_call(baz, (Bool,))))
            r = only(get_reports_with_test(result))
            @test is_local_undef_var(r; name=:bar)
            @test last(r.vst).line == (@__LINE__)-8

            # works when cached
            result = Core.eval(m, :($report_call(baz, (Bool,))))
            r = only(get_reports_with_test(result))
            @test is_local_undef_var(r; name=:bar)
            @test last(r.vst).line == (@__LINE__)-14
        end

        # @isdefined integration
        let result = report_call((Bool,)) do b
                if b
                    bar = rand()
                end

                if @isdefined bar
                    return bar # this shouldn't be reported
                else
                    return nothing
                end
            end
            @test isempty(get_reports_with_test(result))
        end

        # should not report false positives for closure patterns
        let result = report_call() do
                local res = nothing
                callfunc_localundef() do
                    println(res)
                end
            end
            @test isempty(get_reports_with_test(result))
        end
        let result = report_call() do
                local res
                callfunc_localundef() do
                    println(res)
                end
            end
            @test_broken is_local_undef_var(only(get_reports(result)); name=:res)
        end
        let result = report_call() do
                local a
                @noinline function inner(n)
                    if n > 0
                       a = n
                    end
                end
                inner(rand(Int))
                return a
            end
            @test_broken is_local_undef_var(only(get_reports(result)); name=:res)
        end

        let # should work for top-level analysis
            res = @analyze_toplevel begin
                foo = let
                    if rand(Bool)
                        bar = rand(Int)
                    else
                        bar # undefined in this pass
                    end
                end
            end
            r = only(res.res.inference_error_reports)
            @test is_local_undef_var(r; name=:bar)
        end
    end

    @testset "static parameter" begin
        @test_call issue285(1, 2)
        let result = @report_call issue285(1)
            r = only(get_reports_with_test(result))
            @test r isa UndefVarErrorReport && r.var isa TypeVar && r.var.name == :T
        end
        test_call((Vector{Any},)) do xs
            issue285(xs...)
        end
        let result = report_call((Vector{Any},); mode=:sound) do xs
                issue285(xs...)
            end
            @test any(get_reports_with_test(result)) do r
                r isa UndefVarErrorReport && r.var isa TypeVar && r.var.name == :T
            end
        end
        @test_call issue586(Int, Int)
        # Julia 1.14 determines `T` as `Union{Int,String}` for this call
        if (try; issue586(Int, String); true; catch; false; end)
            @test_call issue586(Int, String)
        else
            let result = @report_call issue586(Int, String)
                r = only(get_reports_with_test(result))
                @test r isa UndefVarErrorReport && r.var isa TypeVar && r.var.name == :T
            end
        end
        test_call((Vector{Type},)) do ts
            issue586(ts...)
        end
        let result = report_call((Vector{Type},); mode=:sound) do ts
                issue586(ts...)
            end
            @test any(get_reports_with_test(result)) do r
                r isa UndefVarErrorReport && r.var isa TypeVar && r.var.name == :T
            end
        end
    end
end

global __int_globalvar__::Int
@testset "global assignment" begin
    for mode in (:basic, :sound, :typo)
        result = report_call((Nothing,); mode) do x
            setglobal!(@__MODULE__, :__int_globalvar__, x)
        end
        reports = get_reports_with_test(result)
        if mode === :typo
            @test isempty(reports)
        else
            report = only(reports)
            @test report isa IncompatibleGlobalAssignmentError
            @test report.mod === @__MODULE__
            @test report.name === :__int_globalvar__
        end
    end
end

@testset "report non-boolean condition error" begin
    # simple case
    let result = report_call((Int,)) do a
            a ? a : nothing
        end
        @test length(get_reports_with_test(result)) === 1
        er = first(get_reports_with_test(result))
        @test er isa NonBooleanCondErrorReport
        @test er.t === Int
    end

    # don't report when a type can be `Bool` (Bool ⊑ type)
    let result = report_call((Integer,)) do a
            a ? a : nothing
        end
        @test isempty(get_reports_with_test(result))
    end

    # report union split case
    let result = report_call((Union{Nothing,Bool},)) do a
            a ? a : false
        end
        @test length(get_reports_with_test(result)) === 1
        let r = first(get_reports_with_test(result))
            @test r isa NonBooleanCondErrorReport
            @test r.t == [Nothing]
            @test occursin("(1/2 union split)", get_msg(r))
        end
    end

    # sound mode
    let result = report_call() do
            anyary = Any[1,2,3]
            first(anyary) ? first(anyary) : nothing
        end
        @test isempty(get_reports_with_test(result)) # very untyped, we don't report this by default
    end
    let result = report_call(; mode=:sound) do
            anyary = Any[1,2,3]
            first(anyary) ? first(anyary) : nothing
        end
        @test any(get_reports_with_test(result)) do @nospecialize report # very untyped, the sound mode should report this
            report isa NonBooleanCondErrorReport &&
            report.uncovered &&
            report.t === Any
        end
    end
end

func_undef_keyword(a; kw) =  a, kw # `kw` can be undefined
@testset "UndefKeywordError" begin
    result = report_call(func_undef_keyword, (Any,))
    @test !isempty(get_reports_with_test(result))
    @test any(get_reports_with_test(result)) do r
        r isa SeriousExceptionReport || return false
        err = r.err
        err isa UndefKeywordError && err.var === :kw
    end
    # there shouldn't be duplicated report for the `throw` call
    @test !any(r->isa(r,UncaughtExceptionReport), get_reports_with_test(result))
end

func_invalid_index(xs, i) = xs[i]
func_invalid_index(xs::Vector{Int}) = xs[findfirst(>(0), xs)]
@testset "report invalid index" begin
    let result = report_call(func_invalid_index, (Vector{Int},Nothing))
        @test count(get_reports_with_test(result)) do r
            r isa SeriousExceptionReport
        end == 1
    end
    let result = report_call(func_invalid_index, (Vector{Int},))
        @test count(get_reports_with_test(result)) do r
            r isa SeriousExceptionReport
        end == 1
    end
end

@testset "DivideError" begin
    let result = report_call() do
            div(1, 0)
        end
        report = only(get_reports_with_test(result))
        @test report isa BuiltinErrorReport
        @test report.msg == JET.DIVIDE_ERROR_MSG
    end
    let result = report_call() do
            rem(1, 0)
        end
        report = only(get_reports_with_test(result))
        @test report isa BuiltinErrorReport
        @test report.msg == JET.DIVIDE_ERROR_MSG
    end
    # JETAnalyzer isn't sound
    let result = report_call((Int,Int)) do a, b
            div(a, b)
        end
        @test isempty(get_reports_with_test(result))
    end
end

func_throw_call_foo(a) = sum(a)
func_throw_call_bar(a) = throw(a)

@testset "report `throw` calls" begin
    # simplest case
    let result = report_call(()->throw("foo"))
        @test !isempty(get_reports_with_test(result))
        @test first(get_reports_with_test(result)) isa UncaughtExceptionReport
    end

    # throws in deep level
    let foo(a) = throw(a)
        result = report_call(()->foo("foo"))
        @test !isempty(get_reports_with_test(result))
        @test first(get_reports_with_test(result)) isa UncaughtExceptionReport
    end

    # don't report possibly false negative `throw`s
    let foo(a) = a ≤ 0 ? throw("a is $(a)") : a
        result = report_call(foo, (Int,))
        @test isempty(get_reports_with_test(result))
    end

    # constant prop sometimes helps exclude false negatives
    let foo(a) = a ≤ 0 ? throw("a is $(a)") : a
        result = report_call(()->foo(0))
        @test !isempty(get_reports_with_test(result))
        @test first(get_reports_with_test(result)) isa UncaughtExceptionReport
    end

    # report even if there're other "critical" error exist
    let result = report_call((Bool,String)) do b, s
            b && func_throw_call_foo(s)
            func_throw_call_bar(s)
        end
        @test length(get_reports_with_test(result)) === 3
        test_sum_over_string(get_reports_with_test(result))
    end

    # end to end
    let # this should report `throw(ArgumentError("Sampler for this object is not defined")`
        result = report_call(rand, (Char,))
        @test !isempty(get_reports_with_test(result))
        @test first(get_reports_with_test(result)) isa UncaughtExceptionReport

        # this should not report `throw(DomainError(x, "sin(x) is only defined for finite x."))`
        result = report_call(sin, (Int,))
        @test isempty(get_reports_with_test(result))

        # again, constant prop sometimes can exclude false negatives
        result = report_call(()->sin(Inf))
        @test !isempty(get_reports_with_test(result))
        @test first(get_reports_with_test(result)) isa UncaughtExceptionReport
    end
end

struct ThrowsAliasedField
    e::Any
end
throws_any(x) = Base.invokelatest(identity, x) # exception type `Any`
throw_aliased_field(k::ThrowsAliasedField) = k.e === nothing || throw(k.e)

# merging a `MustAlias` exception type with another exception type used to crash with
# `no method matching ⊑(::JLTypeLattice, ::MustAlias, ::Type{Any})`
@testset "`MustAlias` exception types" begin
    let result = report_call((ThrowsAliasedField,)) do k
            k.e === nothing || throw(k.e)
            throws_any(k)
            return 1
        end
        @test isempty(get_reports_with_test(result))
    end
    # through a callee's exception type
    let result = report_call((ThrowsAliasedField,)) do k
            throw_aliased_field(k)
            throws_any(k)
            return 1
        end
        @test isempty(get_reports_with_test(result))
    end
    # into a try/catch handler
    let result = report_call((ThrowsAliasedField,)) do k
            try
                k.e === nothing || throw(k.e)
                throws_any(k)
                1
            catch e
                e isa InterruptException && rethrow()
                2
            end
        end
        @test isempty(get_reports_with_test(result))
    end
end

func_keyword_argument(a; b = nothing, c = nothing) = nothing
let result = report_call((Any,)) do b
        func_keyword_argument(1; b)
    end
    @test isempty(get_reports_with_test(result))
end

@testset "don't early escape if type grows up to `Any`" begin
    vmod = gen_virtual_module()
    res = @analyze_toplevel context = vmod virtualize = false begin
        abstract type Foo end
        struct Foo1 <: Foo
            bar
        end
        struct Foo2 <: Foo
            baz # typo
        end
        struct Foo3 <: Foo
            qux # typo
        end
        bar(foo::Foo) = foo.bar

        global f::Union{Foo1, Foo2, Foo3} # COMBAK 1.12 update
        f = rand(Bool) ? Foo1(1) : rand(Bool) ? Foo2(1) : Foo3(1)
        bar(f)
    end

    # `bar(::Foo1)` is valid but its return type is `Any`, and so we can't collect possible
    # error points for `bar(::Foo2)` and `bar(::Foo3)` if we bail out on `Any`-grew return type
    @test length(res.res.inference_error_reports) === 2
    @test all(res.res.inference_error_reports) do report
        report isa BuiltinErrorReport && report.f === getfield
    end
end

abstract_invoke1(i::Integer) = throw(string(i))
abstract_invoke_onlyint(::Int) = :int
const ABSTRACT_INVOKE_VECTOR_SIG = Tuple{Vector{T}} where T
abstract_invoke_ambiguous(::Int, ::Any) = :int_any
abstract_invoke_ambiguous(::Any, ::Int) = :any_int
#== LINE SENSITIVITY START ===#
const _ABSTRACT_INVOKE2_LINE = (@__LINE__) + 2
const ABSTRACT_INVOKE2_LINE = (@__LINE__) + 4
_abstract_invoke2(a) = return a + undefvar
function abstract_invoke2(a)
    a += 1
    return @invoke _abstract_invoke2(a::Int) # `invoke` is valid, but error should happen within `bar`
end
#== LINE SENSITIVITY END ===#
abstract_invoke_ci_target() = error("x")
const ABSTRACT_INVOKE_CI = let
    method = only(methods(abstract_invoke_ci_target))
    mi = CC.specialize_method(method, Tuple{typeof(abstract_invoke_ci_target)}, Core.svec())
    CC.typeinf_ext(
        CC.NativeInterpreter(), mi, CC.SOURCE_MODE_NOT_REQUIRED)::Core.CodeInstance
end
abstract_invoke_ci() = Core.invoke(abstract_invoke_ci_target, ABSTRACT_INVOKE_CI)
@testset "abstract_invoke" begin
    # non-`Type` `argtypes`
    result = report_call() do
        invoke(sin, :this_should_be_type, 1.0)
    end
    @test length(get_reports_with_test(result)) == 1
    r = first(get_reports_with_test(result))
    @test isa(r, InvalidInvokeErrorReport)

    # invalid `argtype`
    result = report_call() do
        @invoke sin(1.0::Int)
    end
    @test length(get_reports_with_test(result)) == 1
    r = first(get_reports_with_test(result))
    @test isa(r, InvalidInvokeErrorReport)

    # no method matches the specified signature
    let result = report_call((String,)) do a
            invoke(abstract_invoke_onlyint, Tuple{String}, a)
        end
        r = only(get_reports_with_test(result))
        @test r isa MethodErrorReport
        @test r.t === Tuple{typeof(abstract_invoke_onlyint), String}
    end
    # the method is looked up with the specified signature, not with the argument types
    let result = report_call((Int,)) do a
            @invoke abstract_invoke_onlyint(a::Integer)
        end
        r = only(get_reports_with_test(result))
        @test r isa MethodErrorReport
        @test r.t === Tuple{typeof(abstract_invoke_onlyint), Integer}
    end
    # the intersection with the argument type is a `UnionAll` for `a::Vector`
    for argtype in (Vector{Int}, Vector)
        result = report_call((argtype,)) do a
            invoke(abstract_invoke_onlyint, ABSTRACT_INVOKE_VECTOR_SIG, a)
        end
        r = only(get_reports_with_test(result))
        @test r isa MethodErrorReport
        @test r.t == (Tuple{typeof(abstract_invoke_onlyint), Vector{T}} where T)
    end
    test_call((Int,)) do a
        @invoke abstract_invoke_onlyint(a::Int)
    end
    # ambiguous methods match the specified signature
    let result = report_call((Int,)) do a
            @invoke abstract_invoke_ambiguous(a::Int, a::Int)
        end
        r = only(get_reports_with_test(result))
        @test r isa AmbiguousMethodErrorReport
        @test r.t === Tuple{typeof(abstract_invoke_ambiguous), Int, Int}
    end
    test_call((Int,)) do a
        @invoke abstract_invoke_ambiguous(a::Int, a::Any)
    end
    test_call((String,); mode=:typo) do a
        invoke(abstract_invoke_onlyint, Tuple{String}, a)
    end

    # don't report errors collected in `invoke`d functions
    result = report_call((Int,)) do a
        @invoke abstract_invoke1(a::Integer)
    end
    @test !isempty(get_reports_with_test(result))
    @test !any(r->isa(r, InvalidInvokeErrorReport), get_reports_with_test(result))

    result = report_call(abstract_invoke2, (Any,))
    #== LINE SENSITIVITY END ===#
    @test !isempty(get_reports_with_test(result))
    @test !any(r->isa(r, InvalidInvokeErrorReport), get_reports_with_test(result))
    # virtual stack trace should include frames of both `bar` and `baz`
    # we already `@assert` it within `typeinf` when `JET_DEV_MODE` is enabled,
    # but test it explicitly here just to make sure it's working
    @test all(get_reports_with_test(result)) do r
        any(r.vst) do vf
            vf.file === Symbol(@__FILE__) &&
            vf.line == _ABSTRACT_INVOKE2_LINE && # `_abstract_invoke2`
            vf.linfo.def.name === :_abstract_invoke2
        end || return false
        any(r.vst) do vf
            vf.file === Symbol(@__FILE__) &&
            vf.line == ABSTRACT_INVOKE2_LINE && # `abstract_invoke2`
            vf.linfo.def.name === :abstract_invoke2
        end || return false
        return true
    end

    let result = report_call(abstract_invoke_ci)
        reports = get_reports_with_test(result)
        @test !any(r -> r isa InvalidInvokeErrorReport, reports)
        @test_broken any(r -> r isa UncaughtExceptionReport, reports)
    end
    let result = report_call(() -> Core.invoke(abstract_invoke_ci_target, ABSTRACT_INVOKE_CI, 1))
        @test only(get_reports_with_test(result)) isa InvalidInvokeErrorReport
    end
end

@generated function staged_func(a)
    if a <: Integer
        return :(a)
    elseif a <: Number
        return :(undefvar) # report me this case
    end
    throw("invalid argument")
end
call_staged_func(args...) = staged_func(args...)
const flaky_staged_count = Ref(0)
@generated function flaky_staged_func(a)
    flaky_staged_count[] += 1
    flaky_staged_count[] == 1 && throw("fails on the first expansion only")
    return :(a)
end
call_flaky_staged_func(a) = flaky_staged_func(a)
@testset "staged programming" begin
    let # successful code generation, valid code
        result = report_call(staged_func, (Int,))
        @test isempty(get_reports_with_test(result))
    end

    let # successful code generation, invalid code
        result = report_call(staged_func, (Float64,))
        @test length(get_reports_with_test(result)) == 1
        r = only(get_reports_with_test(result))
        @test is_global_undef_var(r, :undefvar)
    end

    let # unsuccessful code generation
        result = report_call(staged_func, (String,))
        @test length(get_reports_with_test(result)) == 1
        r = only(get_reports_with_test(result))
        @test isa(r, GeneratorErrorReport) && r.err == "invalid argument"
    end

    let # should work if cached
        result = report_call(call_staged_func, (String,))
        @test length(get_reports_with_test(result)) == 1
        r = first(get_reports_with_test(result))
        @test isa(r, GeneratorErrorReport) && r.err == "invalid argument"
    end

    let # generator that fails on its first expansion only (the re-run must not
        # write through an uninitialised `cache` pointer in `jl_code_for_staged`)
        result = report_call(call_flaky_staged_func, (Int,))
        @test isempty(get_reports_with_test(result))
    end
end

struct InvalidBuiltinStruct; v; end
access_field(x::InvalidBuiltinStruct, sym) = getfield(x, sym)
@testset "report invalid builtin call" begin
    let result = report_call((Int, Type{Int}, Any)) do a, b, c
            isa(a, b, c)
        end
        report = only(get_reports_with_test(result))
        @test report isa BuiltinErrorReport && report.f === isa
    end

    @testset "constant propagation" begin
        let result = report_call(x::InvalidBuiltinStruct->access_field(x,:v))
            @test isempty(get_reports_with_test(result))
        end
        let result = report_call(x::InvalidBuiltinStruct->access_field(x,:w))
            report = only(get_reports_with_test(result))
            @test report isa BuiltinErrorReport && report.f === getfield
        end
        let result = report_call(x::InvalidBuiltinStruct->access_field(x,:v))
            @test isempty(get_reports_with_test(result))
        end
    end
end

function test_builtinerror_compatibility(@nospecialize(reproducer), result)
    buf = IOBuffer()
    try
        reproducer()
        @assert false "reproducer doesn't produce a target error"
    catch err
        Base.showerror(buf, err)
    end
    expected = String(take!(buf))
    print(buf, result)
    got = String(take!(buf))
    @test occursin(expected, got)
end

mutable struct SingleField
    x
end
@testset "no field error report" begin
    let result = report_call() do
            x = SingleField("foo")
            getfield(x, :y)
        end
        @test only(get_reports_with_test(result)) isa BuiltinErrorReport
        test_builtinerror_compatibility(result) do
            x = SingleField("foo")
            getfield(x, :y)
        end
    end
    let result = report_call() do
            x = SingleField("foo")
            getfield(x, 2)
        end
        @test only(get_reports_with_test(result)) isa BuiltinErrorReport
        test_builtinerror_compatibility(result) do
            x = SingleField("foo")
            getfield(x, 2)
        end
    end
    let result = report_call() do
            fieldtype(SingleField, :y)
        end
        @test only(get_reports_with_test(result)) isa BuiltinErrorReport
        test_builtinerror_compatibility(result) do
            fieldtype(SingleField, :y)
        end
    end
    let result = report_call() do
            fieldtype(SingleField, 2)
        end
        @test only(get_reports_with_test(result)) isa BuiltinErrorReport
        # XXX Julia doesn't render this error nicely
        # test_builtinerror_compatibility(result) do
        #     fieldtype(SingleField, 2)
        # end
    end
    let result = report_call() do
            x = SingleField("foo")
            setfield!(x, :y, "bar")
        end
        @test only(get_reports_with_test(result)) isa BuiltinErrorReport
        test_builtinerror_compatibility(result) do
            x = SingleField("foo")
            setfield!(x, :y, "bar")
        end
    end
    let result = report_call() do
            x = SingleField("foo")
            setfield!(x, :y, 2)
        end
        @test only(get_reports_with_test(result)) isa BuiltinErrorReport
        test_builtinerror_compatibility(result) do
            x = SingleField("foo")
            setfield!(x, :y, 2)
        end
    end

    # field access on type objects
    let result = report_call() do
            getfield(SingleField, :y)
        end
        @test only(get_reports_with_test(result)) isa BuiltinErrorReport
        test_builtinerror_compatibility(result) do
            getfield(SingleField, :y)
        end
    end
    let result = report_call((Type{SingleField},)) do T
            getfield(T, :y)
        end
        report = only(get_reports_with_test(result))
        @test report isa BuiltinErrorReport
        if CC.isconstType(Type{SingleField})
            test_builtinerror_compatibility(result) do
                getfield(SingleField, :y)
            end
        else # on Julia 1.14+, `T` may be a representation of `SingleField` other than the `DataType`
            @test report.msg == JET.GENERAL_BUILTIN_ERROR_MSG
        end
    end
    let result = report_call() do
            setfield!(SingleField, :y, "bar")
        end
        @test only(get_reports_with_test(result)) isa BuiltinErrorReport
        test_builtinerror_compatibility(result) do
            setfield!(SingleField, :y, "bar")
        end
    end

    let result = report_call() do
            x = SingleField("foo")
            x.y
        end
        @test only(get_reports_with_test(result)) isa BuiltinErrorReport
        test_builtinerror_compatibility(result) do
            x = SingleField("foo")
            x.y
        end
    end
    let result = report_call() do
            x = SingleField("foo")
            x.y = "bar"
        end
        @test only(get_reports_with_test(result)) isa BuiltinErrorReport
        test_builtinerror_compatibility(result) do
            x = SingleField("foo")
            x.y = "bar"
        end
    end
end

@testset "getfield analysis" begin
    # analysis on malformed `getfield` shouldn't error
    let result = report_call((Any,)) do a
            getfield(a)
        end
        report = only(get_reports_with_test(result))
        @test report isa BuiltinErrorReport && report.f === getfield
    end

    let result = report_call() do
            getfield((1,2,3), :x)
        end
        report = only(get_reports_with_test(result))
        @test report isa BuiltinErrorReport && report.f === getfield
        test_builtinerror_compatibility(result) do
            getfield((1,2,3), :x)
        end
    end

    let result = report_call() do
            getfield(@__MODULE__, 42)
        end
        report = only(get_reports_with_test(result))
        @test report isa BuiltinErrorReport && report.f === getglobal
        # XXX Julia raises `BoundsError` when ran in the compiler
        # test_builtinerror_compatibility(result) do
        #     getfield(@__MODULE__, 42)
        # end
    end
end

@testset "setfield! analysis" begin
    # analysis on malformed `setfield!` shouldn't error
    let result = report_call((Any,)) do a
            setfield!(a)
        end
        report = only(get_reports_with_test(result))
        @test report isa BuiltinErrorReport && report.f === setfield!
    end

    # `setfield!` to a module raises an error
    let result = report_call() do
            setfield!(@__MODULE__, :___xxx___, 42)
        end
        report = only(get_reports_with_test(result))
        @test report isa BuiltinErrorReport && report.f === setfield!
        test_builtinerror_compatibility(result) do
            setfield!(@__MODULE__, :___xxx___, 42)
        end
    end

    # mutability check
    let result = report_call((String,)) do s
            x = Some("julia")
            x.value = s
        end
        report = only(get_reports_with_test(result))
        @test report isa BuiltinErrorReport && report.f === setfield!
    end
end

ordered_field_read(::Val{order}) where order =
    getfield(SingleField(1), :missing, order)
ordered_checked_field_read(::Val{order}) where order =
    getfield(SingleField(1), :missing, order, true)
ordered_field_write(::Val{order}) where order =
    setfield!(SingleField(1), :missing, 2, order)
unguarded_union_field(::Type{T}) where T = T.a
kind_specific_field(::Type{T}) where T =
    T isa Union ? T.a : T isa UnionAll ? T.body : T.name
guarded_missing_field(x::Type) = x isa DataType ? x.missing : nothing
guarded_union_field(::Type{T}) where T = T isa Union ? T.a : T
atomic_field_read(x) = @atomic x.missing

@testset "field access diagnostics" begin
    @testset "invalid selectors and receivers" begin
        for (f, probe) in (
                (getfield, () -> getfield(Real, "name")),
                (getfield, () -> getfield(SingleField(1), "x")),
                (getfield, () -> getfield(Any, nothing)),
                (getfield, () -> getfield(Real, Int8(1))), # `Int32` is `Int` on 32-bit platforms
                (getfield, () -> getfield((1,), true)),
                (setfield!, () -> setfield!(SingleField(1), "x", 2)),
                (setfield!, () -> setfield!(Ref(1), :x, "wrong type")),
                (fieldtype, () -> fieldtype(SingleField, "x")),
                (fieldtype, () -> fieldtype(SingleField(1), :missing)),
            )
            @test_throws TypeError probe()
            result = report_call(probe)
            report = only(get_reports_with_test(result))
            @test report isa BuiltinErrorReport && report.f === f
            @test report.msg == JET.GENERAL_BUILTIN_ERROR_MSG
        end
    end

    @testset "type objects and fieldtype targets" begin
        for (f, probe) in (
                (getfield, () -> getfield(Vector, :missing)),
                (fieldtype, () -> fieldtype(Vector, :missing)),
                (fieldtype, () -> fieldtype(Module, :missing)),
                (setfield!, () -> setfield!(Vector, :missing, 1)),
            )
            result = report_call(probe)
            report = only(get_reports_with_test(result))
            @test report isa BuiltinErrorReport && report.f === f
            test_builtinerror_compatibility(probe, result)
        end
        for probe in (
                () -> getfield(SingleField, :name),
                () -> fieldtype(SingleField, :x),
                () -> getfield(Vector, :body),
            )
            @test isempty(get_reports_with_test(report_call(probe)))
        end
        let result = report_call((Union{Type{SingleField},Int},)) do T
                fieldtype(T, :missing)
            end
            report = only(get_reports_with_test(result))
            @test report isa BuiltinErrorReport && report.f === fieldtype
            @test report.msg == JET.GENERAL_BUILTIN_ERROR_MSG
        end
        # a field access guarded by the kind of an unknown type object
        @test isempty(get_reports_with_test(report_call(guarded_union_field, (Type,))))
        # the same for a type object of a known kind
        for kind in (DataType, Union, UnionAll)
            @test isempty(get_reports_with_test(report_call(kind_specific_field, (kind,))))
        end
        for result in (report_call(unguarded_union_field, (DataType,)),
                       report_call(guarded_missing_field, (typejoin(DataType, Union),)))
            report = only(get_reports_with_test(result))
            @test report isa BuiltinErrorReport && report.f === getfield
        end
        let result = report_call(() -> Type{Int}.a)
            report = only(get_reports_with_test(result))
            @test report isa BuiltinErrorReport && report.f === getfield
        end
        # a field access on a value of an unknown type, which may also be a type object
        @test isempty(get_reports_with_test(report_call(atomic_field_read, (Any,))))
        let result = report_call(() -> @atomic Int.missing)
            report = only(get_reports_with_test(result))
            @test report isa BuiltinErrorReport && report.f === getfield
        end
    end

    @testset "optional arguments and arity" begin
        for (f, probe) in (
                (getfield, () -> getfield(SingleField(1), :missing, true)),
                (getfield, () -> getfield(SingleField(1), :missing, :not_atomic, true)),
                (setfield!, () -> setfield!(SingleField(1), :missing, 2, :not_atomic)),
                (fieldtype, () -> fieldtype(SingleField, :missing, false)),
                # `getindex(::Tuple, ::Int)` passes a non-constant `boundscheck`
                (getfield, () -> (1, 2)[3]),
            )
            result = report_call(probe)
            report = only(get_reports_with_test(result))
            @test report isa BuiltinErrorReport && report.f === f
            test_builtinerror_compatibility(probe, result)
        end
        for (f, probe) in (
                (getfield, () -> getfield(SingleField(1), :missing, 42)),
                (getfield, () -> getfield(SingleField(1), :missing, :invalid)),
                (getfield, () -> getfield(SingleField(1), :missing, :not_atomic, 42)),
                (setfield!, () -> setfield!(Some(1), :value)),
                (setfield!, () -> setfield!(Some(1), :missing, 2, :invalid)),
                (setfield!, () -> setfield!(SingleField(1), :missing, 2, :acquire)),
                (fieldtype, () -> fieldtype(SingleField, :missing, 42)),
            )
            @test_throws Exception probe()
            result = report_call(probe)
            report = only(get_reports_with_test(result))
            @test report isa BuiltinErrorReport && report.f === f
            @test report.msg == JET.GENERAL_BUILTIN_ERROR_MSG
        end
    end

    @testset "atomic ordering" begin
        read_orders = (:not_atomic, :unordered, :monotonic, :acquire, :sequentially_consistent)
        write_orders = (:not_atomic, :unordered, :monotonic, :release, :sequentially_consistent)
        for (f, probe, valid_orders, invalid_orders) in (
                (getfield, ordered_field_read, read_orders, (:release, :acquire_release, :invalid)),
                (getfield, ordered_checked_field_read, read_orders, (:release, :acquire_release, :invalid)),
                (setfield!, ordered_field_write, write_orders, (:acquire, :acquire_release, :invalid)),
            )
            for order in valid_orders
                arg = Val(order)
                @test_throws FieldError probe(arg)
                for mode in (:basic, :typo)
                    result = report_call(probe, (typeof(arg),); mode)
                    report = only(get_reports_with_test(result))
                    @test report isa BuiltinErrorReport && report.f === f
                    test_builtinerror_compatibility(() -> probe(arg), result)
                end
            end
            for order in invalid_orders
                arg = Val(order)
                @test_throws ConcurrencyViolationError probe(arg)
                let result = report_call(probe, (typeof(arg),))
                    report = only(get_reports_with_test(result))
                    @test report isa BuiltinErrorReport && report.f === f
                    @test report.msg == JET.GENERAL_BUILTIN_ERROR_MSG
                end
                let result = report_call(probe, (typeof(arg),); mode=:typo)
                    @test isempty(get_reports_with_test(result))
                end
            end
        end
        for (f, probe) in (
                (getfield, order -> getfield(SingleField(1), :missing, order)),
                (setfield!, order -> setfield!(SingleField(1), :missing, 2, order)),
            )
            let result = report_call(probe, (Symbol,))
                report = only(get_reports_with_test(result))
                @test report isa BuiltinErrorReport && report.f === f
                @test report.msg == JET.GENERAL_BUILTIN_ERROR_MSG
            end
            let result = report_call(probe, (Symbol,); mode=:typo)
                @test isempty(get_reports_with_test(result))
            end
        end
    end

    @testset "indefinite field layouts" begin
        let result = report_call((Tuple{Vararg{Int}},)) do x
                getfield(x, :missing)
            end
            report = only(get_reports_with_test(result))
            @test report isa BuiltinErrorReport && report.f === getfield
            @test report.msg == JET.GENERAL_BUILTIN_ERROR_MSG
        end
        let result = report_call((NamedTuple{(:x,)},)) do x
                getfield(x, :missing)
            end
            report = only(get_reports_with_test(result))
            @test report isa BuiltinErrorReport && report.f === getfield
            test_builtinerror_compatibility(result) do
                getfield((x=1,), :missing)
            end
        end
        let result = report_call((NamedTuple{names,Tuple{Int}} where names,)) do x
                getfield(x, :missing)
            end
            @test isempty(get_reports_with_test(result))
        end
        let result = report_call() do
                fieldtype(Tuple{Int,Vararg{String}}, 10)
            end
            @test isempty(get_reports_with_test(result))
        end
    end
end

issue363(f, args...) = f(args...)
func_report_entry(a::Int) = "hello"

@testset "BasicJETAnalyzer" begin
    @testset "basic_filter" begin
        # skip errors on abstract dispatch
        # https://github.com/aviatesk/JET.jl/issues/154
        let res = @analyze_toplevel analyze_from_definitions=true begin
                struct Foo
                    x::AbstractVector{<:AbstractString}
                end
            end
            @test isempty(res.res.inference_error_reports)
        end

        # https://github.com/aviatesk/JET.jl/issues/363
        let res = report_call() do
                issue363(sin, "42")
            end
            @test only(get_reports_with_test(res)) isa MethodErrorReport
        end

        # should still report anything within entry frame
        let res = report_call((AbstractString,)) do a # this abstract call isn't concrete dispatch
                func_report_entry(a)
            end
            @test !isempty(get_reports_with_test(res))
            @test any(r->isa(r,MethodErrorReport), get_reports_with_test(res))
        end
    end
end

@testset ":sound mode" begin
    let # `:basicfilter`
        m = Module()
        # `==(::Missing, ::Any) -> Missing` will be reported
        @eval m foo(a, b) = a == b ? 0 : 1
        result = @eval m $report_call((Any,Symbol)) do a, b
            foo(a, b)
        end
        @test isempty(get_reports_with_test(result))

        result = report_call((Any,Symbol); mode = :sound) do a, b
            a == b ? 0 : 1
        end
        @test any(get_reports_with_test(result)) do r
            isa(r, NonBooleanCondErrorReport) &&
            r.t == Type[Missing]
        end
    end

    let # `!(t ⊑ Bool)` -> error
        basic = report_call((Integer,)) do cond
            cond ? 0 : 1
        end
        @test isempty(get_reports_with_test(basic))

        sound = report_call((Integer,); mode=:sound) do cond
            cond ? 0 : 1
        end
        @test any(get_reports_with_test(sound)) do r
            isa(r, NonBooleanCondErrorReport) &&
            r.t == Integer
        end
    end

    # https://github.com/aviatesk/JET.jl/issues/311
    let result = report_call((Vector{Int},); mode=:sound) do xs
            xs[5]
        end
        reports = get_reports_with_test(result)
        @test length(reports) == 1 # bounds error check
    end
    let result = report_call((Vector{Any},); mode=:sound) do xs
            xs[5]
        end
        reports = get_reports_with_test(result)
        @test length(reports) == 2 # bounds error check + potential UndefRefError
    end
end

struct NoFieldStruct; v; end
access_field(x::NoFieldStruct, sym) = getfield(x, sym)

@testset ":typo mode" begin
    @test_call mode=:typo sum("julia") # don't report NoMethodError, etc.

    @testset "global undef var" begin
        let
            result = report_call(()->foo; mode=:typo)
            r = only(get_reports_with_test(result))
            @test is_global_undef_var(r, :foo)
        end

        let # deeper level
            m = @fixturedef begin
                foo(bar) = bar + baz
                qux(a) = foo(a)
            end

            result = Core.eval(m, :($report_call(qux, (Int,); mode=:typo)))
            r = only(get_reports_with_test(result))
            @test is_global_undef_var(r, :baz)

            # works when cached
            result = Core.eval(m, :($report_call(qux, (Int,); mode=:typo)))
            r = only(get_reports_with_test(result))
            @test is_global_undef_var(r, :baz)
        end
    end

    @testset "no field" begin
        result = report_call(x::NoFieldStruct->access_field(x,:w); mode=:typo)
        report = only(get_reports_with_test(result))
        @test report isa BuiltinErrorReport && report.f === getfield
    end
end

# https://github.com/aviatesk/JET.jl/issues/404
function issue_404(c::Bool)
    x = c ? () : (1,)
    for v in x
        println(v)
    end
end

using Libdl: Libdl

complex_divide(a, b) = complex(a, b) / 2

@testset "JET_METHOD_TABLE overlays" begin
    @testset "`iterate(::Tuple{}, ::Int)`" begin
        test_call(issue_404, (Bool,))
    end

    @testset "`include`" begin
        test_call(Base.include, (Module,String))
        test_call(Base.include, (typeof(identity),Module,String))
    end

    @testset "`in(x, ::Tuple)`" begin
        test_call((Any,)) do x
            x in (1, 2) ? 1 : 2
        end
    end

    @testset "`mapreduce_impl(f, op, ::SkipMissing, ...)` (JuliaLang/julia#63353)" begin
        # an array argument inferred as `Any` shouldn't pick up the `Union{Nothing,Some}`
        # results of the `SkipMissing` methods
        @test Base.infer_return_type((Any,Int); interp=JETAnalyzer()) do A, n
            Base.mapreduce_impl(x -> x isa Pair, &, A, 1, n)
        end === Bool
        test_call((Any,Int)) do A, n
            Base.mapreduce_impl(x -> x isa Pair, &, A, 1, n) ? 1 : 2
        end
        @test Base.infer_return_type((Vector{Union{Missing,Int}},); interp=JETAnalyzer()) do x
            sum(skipmissing(x))
        end === Int
        test_call((Vector{Union{Missing,Int}},)) do x
            sum(skipmissing(x))
        end
    end

    @testset "`join` on tuples (JuliaLang/julia#63999)" begin
        @test Base.infer_return_type(join, (Tuple{String,Vararg{String}},Char); interp=JETAnalyzer()) === String
        @test Base.infer_return_type(join, (Tuple{Vararg{String}},String,String); interp=JETAnalyzer()) === String
        test_call((Vector{String},)) do xs
            pointer(join((xs...,), ", "))
        end
        @test Base.infer_return_type((String,Vector{String}); interp=JETAnalyzer()) do x, xs
            join((x, xs...), ", ")
        end === String
        # without JuliaLang/julia#63999, this returns a `String` if there are no annotations
        @test Base.infer_return_type(join, (Tuple{String,Base.AnnotatedString{String}},Char); interp=JETAnalyzer()) ==
            (VERSION < v"1.15.0-DEV.63" ? Union{Base.AnnotatedString{String},String} : Base.AnnotatedString{String})
        @test Base.infer_return_type(join, (Tuple{Base.AnnotatedString{String},Base.AnnotatedString{String}},Char); interp=JETAnalyzer()) ===
            Base.AnnotatedString{String}
        @test Base.infer_return_type(join, (Vector{String},Char); interp=JETAnalyzer()) === String
    end

    @testset "`Libdl.dlsym`" begin
        @test Base.infer_return_type(Libdl.dlsym, (Ptr{Cvoid},Symbol); interp=JETAnalyzer()) === Ptr{Cvoid}
        @test Base.infer_return_type((Ptr{Cvoid},Symbol); interp=JETAnalyzer()) do hnd, name
            Libdl.dlsym(hnd, name; throw_error=false)
        end === Union{Nothing,Ptr{Cvoid}}
        test_call((Ptr{Cvoid},Symbol)) do hnd, name
            Ptr{Ptr{Float64}}(Libdl.dlsym(hnd, name))
        end
    end

    @testset "`Type{Union{}}` arities (JuliaLang/julia#63338)" begin
        @testset "$f $argtypes" for (f, argtypes, expected) in (
                (complex, (Type{Union{}},), Union{}),
                (real, (Type{Union{}},), Union{}),
                (float, (Type{Union{}},), Union{}),
                (Base.IndexStyle, (Type{Union{}},), IndexLinear()),
                (Base.BroadcastStyle, (Type{Union{}},), Base.Broadcast.Unknown()),
                (Base.OrderStyle, (Type{Union{}},), Base.Ordered()),
                (Base.ArithmeticStyle, (Type{Union{}},), Base.ArithmeticUnknown()),
                (Base.RangeStepStyle, (Type{Union{}},), Base.RangeStepIrregular()),
                (Base.elsize, (Type{Union{}},), 0),
                (Base.typeinfo_eltype, (Type{Union{}},), nothing),
                (Base.Iterators.flatten_iteratorsize, (Base.HasLength,Type{Union{}}), Base.HasLength()),
                (Base.Iterators.flatten_iteratorsize, (Base.HasShape{1},Type{Union{}}), Base.HasLength()),
                (Base.Iterators.flatten_length, (Any,Type{Union{}}), 0),
            )
            let result = report_call(f, argtypes)
                @test get_result(result) === CC.Const(expected)
                @test isempty(get_reports_with_test(result))
            end
            for extras in ((Any,), (Any,Any))
                result = report_call(f, (argtypes...,extras...))
                @test get_result(result) === Bottom
                @test widenconst(result.result.exc_result) === MethodError
            end
        end
    end

    @testset "numeric bottom guards" begin
        @test Base.infer_return_type(complex, (Any,Any); interp=JETAnalyzer()) === Complex
        test_call(complex_divide, (Any,Any))
        for f in (real, float)
            @test Base.infer_return_type(f, (Any,Any); interp=JETAnalyzer()) === Bottom
        end
        for T in (Float32, Float64)
            @test Base.infer_return_type(complex, (T,T); interp=JETAnalyzer()) === Complex{T}
            test_call((StridedVector{T},)) do x
                complex_divide(x[1], x[2])
            end
            test_call(complex, (StridedVector{T},))
            test_call((StridedVector{T},StridedVector{T})) do a, b
                complex_divide.(a, b)
            end
        end

        @testset "$f" for (f, T, R) in (
                (complex, Int, Complex{Int}),
                (real, ComplexF64, Float64),
                (float, Int, Float64),
            )
            # `Type{T}` no longer implies a constant type since JuliaLang/julia#62263
            for (argtype, expected) in (
                    (Core.Typeof(T), R),
                    (Core.Typeof(Missing), Missing),
                    (Core.Typeof(Union{T,Missing}), f(Union{T,Missing})),
                    (Missing, missing),
                )
                result = report_call(f, (argtype,))
                @test get_result(result) === CC.Const(expected)
                @test isempty(get_reports_with_test(result))
            end
            @test Base.infer_return_type(f, (T,); interp=JETAnalyzer()) === R
            @test Base.infer_return_type(f, (Union{T,Missing},); interp=JETAnalyzer()) === Union{R,Missing}
        end
    end

    @testset "trait combinators and empty flatten" begin
        @test Base.infer_return_type(Base.IndexStyle, (Any,IndexCartesian); interp=JETAnalyzer()) === IndexCartesian
        for (f, argtypes, expected) in (
                (Base.IndexStyle, (IndexLinear,IndexLinear), IndexLinear),
                (Base.IndexStyle, (IndexLinear,IndexCartesian), IndexCartesian),
                (Base.IndexStyle, (IndexCartesian,IndexLinear), IndexCartesian),
                (Base.BroadcastStyle, (Base.Broadcast.DefaultArrayStyle{1},Base.Broadcast.Unknown), Base.Broadcast.DefaultArrayStyle{1}),
                (Base.BroadcastStyle, (Base.Broadcast.DefaultArrayStyle{1},Base.Broadcast.DefaultArrayStyle{2}), Base.Broadcast.DefaultArrayStyle{2}),
                (Base.Iterators.flatten_iteratorsize, (Base.HasLength,Type{Tuple{Int,Int}}), Base.HasLength),
                (Base.Iterators.flatten_iteratorsize, (Base.HasShape{1},Type{Int}), Base.HasLength),
            )
            @test Base.infer_return_type(f, argtypes; interp=JETAnalyzer()) === expected
            test_call(f, argtypes)
        end
        for I in (Tuple{}, Vector{Union{}})
            T = Base.Iterators.Flatten{I}
            let result = report_call(Base.IteratorSize, (Type{T},))
                @test get_result(result) === CC.Const(Base.HasLength())
                @test isempty(get_reports_with_test(result))
            end
            let result = report_call(length, (T,))
                @test get_result(result) === CC.Const(0)
                @test isempty(get_reports_with_test(result))
            end
        end
    end
end

@testset "intrinsic errors" begin
    let result = report_call((Int32,Int64)) do x, y
            return Core.Intrinsics.add_int(x, y)
        end
        r = only(get_reports_with_test(result))
        @test r isa BuiltinErrorReport && r.f === Core.Intrinsics.add_int
        err = (try
            Core.Intrinsics.add_int(zero(Int32), zero(Int64))
        catch err
            err
        end)::ErrorException
        @test err.msg == r.msg
    end

    let result = report_call((Int32,)) do x
            return Core.Intrinsics.bitcast(Int64, x)
        end
        r = only(get_reports_with_test(result))
        @test r isa BuiltinErrorReport && r.f === Core.Intrinsics.bitcast
        err = (try
            Core.Intrinsics.bitcast(Int64, zero(Int32))
        catch err
            err
        end)::ErrorException
        @test err.msg == r.msg
    end

    # a `Union` target type may be any of its members
    test_call(signed, (Base.BitUnsigned,))
    test_call((Union{Type{Int8},Type{Int16}}, UInt8)) do T, x
        Core.Intrinsics.bitcast(T, x)
    end
    test_call((Union{Type{UInt16},Type{UInt32}}, UInt8)) do T, x
        Core.Intrinsics.zext_int(T, x)
    end

    # a `UnionAll` target type such as `Ptr` has the width of its body
    test_call((Type{Ptr{T}} where T, Ptr{Nothing})) do T, x
        Core.Intrinsics.bitcast(T, x)
    end
end

# https://github.com/JuliaLang/julia/pull/49801
test_call(Base.aligned_sizeof, (Union{DataType,Union},))

# special case on `reduce_empty` and `mapreduce_empty`
# In the `:basic` mode, downgrade `MethodErrorReport` on call of `reduce_empty` or `mapreduce_empty`
# to `UncaughtExceptionReport` so that it can be filtered out in common cases.
# xref: https://github.com/JuliaLang/julia/pull/41885/
@test_call maximum(length, ["f", "ba", "baz"])
@test_call maximum(length, ["f", "ba", "baz"]; init=0)

# We should still be able to get an error that is obvious from the original `reduce_empty` definitions:
# NOTE Since method matches with overlay method table do not consider method specialities
# across both the native method table and the overlay one, we can't do something like:
# `@overlay JET_METHOD_TABLE Base.reduce_empty(op, T) = Base._empty_reduce_error(op, T)`
# since it it does not allow dispatch on `Base.reduce_empty(::typeof(add_sum), ::Type{Union{}})`
# that is in the native method table (as the overlay definition fully-covers)
@test !isempty(get_reports_with_test(@report_call sum(())))
@test_call sum((1,2,3))
@test_call sum(Int[])

# allow concrete evaluation for core reflection methods
# https://github.com/aviatesk/JET.jl/issues/522
@test Base.infer_return_type(; interp=JET.JETAnalyzer()) do
    Val(fieldcount(Int))
end === Val{0}
@test Base.infer_return_type(; interp=JET.JETAnalyzer()) do
    Val(fieldcount(Vector))
end === Val{2}
struct CheckFieldIndex; a; end
@test Base.infer_return_type(; interp=JET.JETAnalyzer()) do
    Val(Base.fieldindex(CheckFieldIndex, :a))
end === Val{1}
@test @eval Base.infer_return_type(; interp=JET.JETAnalyzer()) do
    Val(length($(Core.svec(1,2,3))))
end === Val{3}
@test_call sort([1,2,3])
@test_call sort!([1,2,3])
# aviatesk/JET.jl#669
struct Point669{dim,T}
    coord::NTuple{dim,T}
end
getcoordinate669(n) = n.coord
f669(p) = getcoordinate669.(p)
let pts = Point669.(rand(NTuple{2,Float64}, 10))
    @test_call f669(pts)
end

@test isconcretetype(only(Base.return_types(pairs, (@NamedTuple{kw1::Int,kw2::String},); interp=JET.JETAnalyzer())))

# Broken: cache consistency with undefined bindings (xref: JuliaLang/julia#40399)
func40399() = sin(Main.binding40399)
let res = report_call() do
        func40399()
    end
    @test only(get_reports_with_test(res)) isa UndefVarErrorReport
end
global binding40399::Float64 = rand()
test_call(; broken=true) do
    func40399()
end

# aviatesk/JET.jl#695
test_call((Vector{Int},String)) do a, b
    if Base.isvatuple(Tuple{Int,Int})
        sum(b)
    else
        sum(a)
    end
end

# JuliaLang/julia#59884
@test_call 1.0 > π

@static if VERSION >= v"1.12.5"
struct PR60857A; x::Union{Nothing,Int}; end
struct PR60857B; x::Int; end
pr60857getx(a::PR60857A) = something(a.x, 0)
pr60857getx(b::PR60857B) = b.x
test_call((Union{PR60857A,PR60857B},)) do ab
    sin(pr60857getx(ab))
end
end

ntuple678(nt::Tuple, n::Integer) = ntuple(i->nt[i], n)
ntuple678(nt::Tuple, ::Val{N}) where N = ntuple678(nt, N)
ntuple_bounds678(x::Int, ::Val{N}) where N = ntuple(i->x, N)[N+1]

struct NTupleOverride678 end
(::NTupleOverride678)(i::Int) = i
Base.ntuple(::NTupleOverride678, ::Int) = sin("custom ntuple")

@testset "ntuple" begin
    @testset "unknown length" begin
        # aviatesk/JET.jl#678: do not analyze impossible manually unrolled indices.
        test_call(ntuple678, (NTuple{4,Float64},Int64))
        test_call(ntuple678, (NTuple{4,Float64},Int32))
        # Constant propagation of f alone must still use the unknown-length source.
        test_call((Float64,Int)) do x, n
            nt = (x, 1.0, 2.0, 3.0)
            ntuple(i->nt[i], n)
        end
        let res = report_call((String,Int)) do x, n
                ntuple(_->sin(x), n)
            end
            @test any(r->r isa MethodErrorReport, get_reports_with_test(res))
        end
    end

    @testset "constant length" begin
        for n in (0, 1, 2, 10)
            @test Base.infer_return_type(ntuple678, (NTuple{10,Float64},Val{n}); interp=JETAnalyzer()) === NTuple{n,Float64}
        end
        let res = report_call() do
                ntuple(identity,2)[3]
            end
            r = only(get_reports_with_test(res))
            @test r isa BuiltinErrorReport && r.f === getfield
        end
        for n in (0, 2)
            let res = report_call(ntuple_bounds678, (Int,Val{n}))
                r = only(get_reports_with_test(res))
                @test r isa BuiltinErrorReport && r.f === getfield
            end
        end
        let res = report_call((Int,)) do x
                ntuple(_->x, -1)
            end
            @test only(get_reports_with_test(res)) isa UncaughtExceptionReport
        end
        test_call((NTuple{4,Float64},)) do nt
            ntuple(i->nt[i], Val(4))
        end
    end

    @testset "dispatch and caching" begin
        let res = report_call((Int,)) do n
                ntuple(NTupleOverride678(), n)
            end
            @test only(get_reports_with_test(res)) isa MethodErrorReport
        end
        for _ in 1:2
            test_call(ntuple678, (NTuple{4,Float64},Int))
            test_call(ntuple678, (NTuple{4,Float64},Val{4}))
            let res = report_call(ntuple678, (NTuple{4,Float64},Val{5}))
                r = only(get_reports_with_test(res))
                @test r isa BuiltinErrorReport && r.f === getfield
            end
            test_call(ntuple678, (NTuple{4,Float64},Val{4}))
        end
        test_call((NTuple{4,Float64},)) do nt
            ntuple678(nt, 4), ntuple678(nt, 4)
        end
    end
end

end # module test_jetanalyzer
