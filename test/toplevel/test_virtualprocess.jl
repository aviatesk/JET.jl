module test_virtualprocess

include("../setup.jl")

@testset "syntax error reports" begin
    let s = """
        begin
            c = rand(Bool)
        end

        end
        """ |> strip

        res = report_text(s)
        report = res.res.toplevel_error_report
        @test report isa ParseErrorReport
        @test report.line == 5
    end

    # Only the first syntax error is reported.
    let s = """
        function f(W,X,Y)
            s = 0
            for i = 1:10
                s += g(W[i]*f(X[end-1] + Y[end÷2+]),
                    W[i+1]*f(X[end-2] + Y[end÷2]) +,
                    W[i+2]*f(X[end-3] + Y[end÷2-3]))
            end
            return s
        end
        """ |> strip

        res = report_text(s)
        report = res.res.toplevel_error_report
        @test report isa ParseErrorReport
        @test report.line == 4
    end
end

@testset "virtualize module context" begin
    # the context of the original module should be virtualized
    let actual = gen_virtual_module(@__MODULE__)
        Core.eval(actual, quote
            struct X end
            const Y = nothing
            Z() = return
        end)
        Core.@latestworld

        virtual = virtualize_module_context(actual)
        Core.@latestworld
        @test isdefinedglobal(virtual, :X)
        @test isdefinedglobal(virtual, :Y)
        @test isdefinedglobal(virtual, :Z)
    end

    # in the virtualized context, we can define a name that is already defined in the original module
    let actual = gen_virtual_module(@__MODULE__)
        Core.eval(actual, quote
            struct X end
            const Y = nothing
            Z() = return
        end)
        Core.@latestworld

        virtual = virtualize_module_context(actual)
        Core.@latestworld
        @test (Core.eval(virtual, quote
            struct X end
            const Y = nothing
            Z() = return
        end); true)
    end

    # end to end
    let orig = gen_virtual_module(@__MODULE__)
        Core.eval(orig, Expr(:toplevel, (quote
            module Foo
            bar() = return :baz
            export bar
            end
        end).args...))
        Core.@latestworld

        res = @analyze_toplevel context = orig begin
            module Foo
            bar() = return :baz
            export bar
            end
        end

        # "cannot assign a value to variable orig.Foo from module orig" shouldn't be reported
        @test isnothing(res.res.toplevel_error_report)
    end

    # don't error if there is undefined export
    let actual = gen_virtual_module(@__MODULE__)
        Core.eval(actual, :(export undefined))
        Core.@latestworld

        @test (virtualize_module_context(actual); true)

        res = @analyze_toplevel context = actual begin
            println(undefined)
        end

        @test isnothing(res.res.toplevel_error_report)
        @test any(res.res.inference_error_reports) do err
            isa(err, UndefVarErrorReport) &&
            err.var isa GlobalRef && err.var.name === :undefined
        end
    end

    # a whole-module usage of the context makes its exported names available
    let actual = Core.eval(@__MODULE__, :(module VirtualizedContext
            export foo
            foo() = 1
        end))
        Core.@latestworld

        res = @analyze_toplevel context = actual begin
            module Sub
            using ..VirtualizedContext
            f() = foo()
            end
            Sub.f()
        end

        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end
end

@testset "package origin of virtualized package" begin
    let pkgpath = mktempdir()
        pkgid = Base.PkgId(Base.UUID("6b1d2f0e-3c5a-4e8b-9f7d-0a2c4e6b8d13"), "VirtualPkg")
        write(joinpath(pkgpath, "Project.toml"), """
            name = "VirtualPkg"
            uuid = "$(pkgid.uuid)"
            version = "1.2.3"
            """)
        pkgfile = joinpath(mkpath(joinpath(pkgpath, "src")), "VirtualPkg.jl")
        write(pkgfile, """
            module VirtualPkg
            const DIR = pkgdir(@__MODULE__)
            const VERSION = pkgversion(@__MODULE__)
            srcdir() = pkgdir(@__MODULE__, "src")
            const SRCDIR = srcdir()
            module Sub
            const FILE = pathof(@__MODULE__)
            end
            end
            """)
        res = report_file(pkgfile, pkgid;
            concretization_patterns=[:(x_)], toplevel_logger=nothing)
        Core.@latestworld
        @test isnothing(res.res.toplevel_error_report)
        pkgmod = last(res.res.actual2virtual).VirtualPkg
        @test pkgmod.DIR == pkgpath
        @test pkgmod.VERSION == v"1.2.3"
        @test pkgmod.SRCDIR == joinpath(pkgpath, "src")
        @test pkgmod.Sub.FILE == pkgfile
        # the origin of the actual package is left untouched
        @test Base.PkgId(pkgmod) != pkgid
        @test !haskey(Base.pkgorigins, pkgid)
    end
end

@testset "package analysis in a precompile workload" begin
    mktempdir() do dir
        pkgfile = joinpath(dir, "VirtualPkg.jl")
        write(pkgfile, """
            module VirtualPkg
            f(x::Int) = x + 1
            end
            """)
        workload_dir = joinpath(dir, "JETWorkload")
        mkpath(joinpath(workload_dir, "src"))
        write(joinpath(workload_dir, "Project.toml"), """
            name = "JETWorkload"
            uuid = "0b0d6c0e-5f0e-4f43-9b53-3a1a0c5d7e11"
            [deps]
            JET = "$(Base.PkgId(JET).uuid)"
            """)
        write(joinpath(workload_dir, "src", "JETWorkload.jl"), """
            module JETWorkload
            using JET
            const PKGID = Base.PkgId(Base.UUID("6b1d2f0e-3c5a-4e8b-9f7d-0a2c4e6b8d13"), "VirtualPkg")
            report_file($(repr(pkgfile)), PKGID; context=@__MODULE__, toplevel_logger=nothing)
            end
            """)
        depots = join([joinpath(dir, "depot"); DEPOT_PATH], Sys.iswindows() ? ';' : ':')
        script = "push!(LOAD_PATH, $(repr(dir))); using JETWorkload"
        # the first process generates the image, which the second one has to reuse
        for compiled_modules in ("yes", "strict")
            cmd = `$(Base.julia_cmd()) --startup-file=no --project=$(Base.active_project())
                --compiled-modules=$compiled_modules -e $script`
            @test success(pipeline(addenv(cmd, "JULIA_DEPOT_PATH" => depots); stderr))
        end
    end
end

@static if isdefinedglobal(Core, :_eval_import)
function get_lowered_module_usage(ex::Expr)
    lwr = Meta.lower(@__MODULE__, ex)
    @assert JET.isexpr(lwr, :thunk)
    src = only(lwr.args)::Core.CodeInfo
    return only(filter(JET.is_lowered_module_usage, src.code))::Expr
end
@testset "to_module_usage" begin
    for ex in (:(using SomeModule),
               :(import SomeModule),
               :(using SomeModule: bar, foo),
               :(import SomeModule: bar, foo),
               :(using SomeModule: foo as baz),
               :(import SomeModule as SM))
        @test JET.to_module_usage(get_lowered_module_usage(ex)) == ex
    end
end

@static if isdefinedglobal(Base, :JuliaLowering)
function get_jl_lowered_module_usage(ex::Expr)
    lwr = Base.JuliaLowering.core_lowering_hook(
        @__MODULE__, ex, Base.get_world_counter(), false, LineNumberNode(1, :none))[1]
    @assert JET.isexpr(lwr, :thunk)
    src = only(lwr.args)::Core.CodeInfo
    return only(filter(JET.is_lowered_module_usage, src.code))::Expr
end
@testset "to_module_usage with JuliaLowering" begin
    for ex in (:(using SomeModule),
               :(import SomeModule),
               :(using SomeModule: bar, foo),
               :(import SomeModule: bar, foo),
               :(using SomeModule: foo as baz),
               :(import SomeModule as SM),
               Expr(:export, :foo, :bar),
               Expr(:public, :foo))
        @test JET.to_module_usage(get_jl_lowered_module_usage(ex)) == ex
    end
end
end
end

@testset "test to_simple_module_usages" begin
    @test JET.to_simple_module_usages(:(using A, B)) ==
        Expr[:(using A), :(using B)]
    @test JET.to_simple_module_usages(:(export a, b)) ==
        Expr[:(export a), :(export b)]
    @test JET.to_simple_module_usages(:(export a)) ==
        Expr[:(export a)]
    @test JET.to_simple_module_usages(:(import Pkg as P)) ==
        Expr[:(import Pkg as P)]
    @test JET.to_simple_module_usages(:(using A)) ==
        Expr[:(using A)]
    @test JET.to_simple_module_usages(:(using A: sym1, sym2)) ==
        Expr[:(using A: sym1), :(using A: sym2)]
    @test JET.to_simple_module_usages(:(import Pkg: status as s, gc as g)) ==
        Expr[:(import Pkg: status as s), :(import Pkg: gc as g)]
end

@testset "fix self-reference of virtual module" begin
    let res = @analyze_toplevel begin
            const foo = sum
            Main.foo("julia") # `Main.foo` should be resolved as constant
        end
        test_sum_over_string(res)
    end

    # aviatesk/JETLS.jl#1084
    let res = @analyze_toplevel begin
            global x = 1
            Main.x
            f() = Main.x
            f()
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end

    let res = @analyze_toplevel begin
            let Main = "julia" # local `Main` should not be resolved to virtual module
                sum(Main)
            end
        end
        test_sum_over_string(res)
    end

    # code evaluated by `eval` or expanded from macros refers to the virtual module too
    let res = @analyze_toplevel begin
            global __self_reference_eval__ = 1
            @eval Main.__self_reference_eval__ = 2
            macro m()
                return :(1)
            end
            Main.@m() + 1
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
        @test !(@invokelatest isdefinedglobal(Main, :__self_reference_eval__))
    end

    # so do the modules that the analyzed code defines
    let res = @analyze_toplevel begin
            global counter = 0
            module Helpers
            increment!() = Main.counter += 1
            module Inner
            current() = Main.counter
            end
            end
            Helpers.increment!()
            Helpers.Inner.current()
            module Hooks
            @eval Main __self_reference_hook__() = Main.counter
            total() = Main.counter + length(names(Main))
            root(mod::Module = Main) = mod
            const mods = (Main, Base)
            end
            Hooks.total()
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
        @test @invokelatest isdefinedglobal(last(res.res.actual2virtual), :__self_reference_hook__)
        @test !(@invokelatest isdefinedglobal(Main, :__self_reference_hook__))
    end

    # including the submodules of a package
    let pkgfile = joinpath(mktempdir(), "SelfReferencePkg.jl")
        write(pkgfile, """
            module SelfReferencePkg
            module Hooks
            @eval Main __self_reference_pkg_hook__() = 1
            end
            end
            """)
        res = report_file(pkgfile, Base.PkgId("SelfReferencePkg"); toplevel_logger=nothing)
        @test isnothing(res.res.toplevel_error_report)
        @test @invokelatest isdefinedglobal(last(res.res.actual2virtual), :__self_reference_pkg_hook__)
        @test !(@invokelatest isdefinedglobal(Main, :__self_reference_pkg_hook__))
    end

    # but not the modules defined outside the virtual module, e.g. in the actual `Main`
    let virtual = gen_virtual_module()
        sub = Core.eval(virtual, :(module Sub end))
        @test JET.in_virtual_module(nothing, sub, virtual)
        @test !JET.in_virtual_module(nothing, Main, virtual)
        @test !JET.in_virtual_module(nothing, Base, virtual)
    end

    # unless they may define or import a `Main` of their own
    let res = @analyze_toplevel begin
            module P
            Main() = 42
            Main()
            end
            module Q
            f() = Main
            const Main = 42
            f() + 1
            end
            module Outer
            module Main
            const x = 1
            const w = 2
            f() = Main.w
            end
            end
            using .Outer.Main: x
            x + Outer.Main.f()
            module A
            const y = 1
            end
            module R
            begin
                import ..A as Main
                using .Main: y
            end
            y + 1
            end
            module R2
            import ..A as Main, .Main.y
            y + 1
            end
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
        # `P.Main()` doesn't define `(::Module)()`
        @test !(@invokelatest applicable(Base))
    end
    @test !JET.may_bind_main(:(isdefined(Main, :x) || @eval Main x = 1))
    @test !JET.may_bind_main(:(f(mod::Module = Main) = (Main, mod)))
    @test JET.may_bind_main(:((Main, x) = (1, 2)))
    @test JET.may_bind_main(:(Main(x) = x))
    @test JET.may_bind_main(:(import ..A as Main))

    # which refers to the virtual module when imported from it
    let res = @analyze_toplevel begin
            export z
            global z = 1
            module S
            import Main
            g() = Main.z
            end
            S.g()
            module T
            using Main
            g() = z + Main.z
            end
            T.g()
            module T2
            using ..Main
            g() = z + Main.z
            end
            T2.g()
            module T3
            using Main
            const Main = 42
            end
            T3.Main + 1
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end

    # module paths that start with `Main` refer to the virtual module too
    let res = @analyze_toplevel begin
            module Foo
            export a
            const a = 1
            end
            using Main.Foo
            import Main.Foo as F
            import Main as M
            const z = 2
            module B
            using Main.Foo: a
            import Main: z
            end
            module C
            const root = true ? Main : Base # without the `Main` binding
            module D
            using ..Main.Foo: a
            end
            end
            a + F.a + M.z + B.a + B.z + C.D.a
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end

    # https://github.com/aviatesk/JET.jl/issues/151
    let res = @analyze_toplevel begin
            struct X end

            module A
            using ..Main: X
            X()
            end
        end

        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end

    let res = @analyze_toplevel begin
            struct X end

            module A
            using ..Main: X as X′
            X′()
            end
        end

        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end

    # stress test
    let res = @analyze_toplevel begin
            module A
            struct X end
            struct Y end
            export X, y
            end

            module B1
            import ..Main.A
            println(A.X)
            end
            module B2
            using ..Main.A
            println(A.X)
            end

            module C11
            import ..Main.A: X
            println(X)
            end
            module C12
            import ..Main.A: X, Y
            println(X, Y)
            end
            module C21
            using ..Main.A: X
            println(X)
            end
            module C22
            using ..Main.A: X, Y
            println(X, Y)
            end

            module D11
            import ..Main.A: X as x
            println(x)
            end
            module D12
            import ..Main.A: X as x, Y as y
            println(x, y)
            end
            module D21
            using ..Main.A: X as x
            println(x)
            end
            module D22
            using ..Main.A: X as x, Y as y
            println(x, y)
            end

            module E
            import ..Main.A as A′
            println(A′.X)
            end
        end

        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end
end

let res = @analyze_toplevel begin
        v = '1'
        v = if rand(Bool)
            rand(Int)
        else
            v
        end
        sin(v)
    end
    @test true
end

let res = @analyze_toplevel begin
        c = false
        if c
            throw("should be ignored")
        end
    end
    @test isnothing(res.res.toplevel_error_report)
    @test isempty(res.res.inference_error_reports)
end

@testset "'toplevel definitions'" begin
    let res = @analyze_toplevel begin
            foo() = nothing
            foo()
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end
    let res = @analyze_toplevel begin
            let c = rand(Bool)
                foo(a) = c || sum(a)
                foo("julia")
            end
        end
        @test isnothing(res.res.toplevel_error_report)
        test_sum_over_string(res)
    end
    let res = @analyze_toplevel begin
            macro foo(ex) ex end
            @foo func(a) = sum(a)
            func("julia")
        end
        @test isnothing(res.res.toplevel_error_report)
        test_sum_over_string(res)
    end
    let res = @analyze_toplevel begin
            abstract type Foo end
            struct Foo1 <: Foo
                val::Int
            end
            mutable struct Foo2 <: Foo
                val::Int
            end
            let val = 42
                println(Foo1(val))
                println(Foo2(val))
            end
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end
    let res = @analyze_toplevel begin
            primitive type Foo 32 end
            println(sizeof(Foo))
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end
    let res = @analyze_toplevel begin
            # import, using
            using Base: Fix1
            import Base: getproperty

            abstract type Foo end
            function getproperty(foo::Foo, sym::Symbol)
                return if sym === :val
                    getfield(foo, sym)::String
                else
                    getfield(foo, sym)
                end
            end

            struct Foo1 <: Foo
                val
            end

            global s::String = "julia"
            let foo = Foo1(s)
                sum(foo.val)
            end
        end
        @test isnothing(res.res.toplevel_error_report)
        test_sum_over_string(res)
    end

    # basic profiling with user-defined types
    let
        vmod, res = @analyze_toplevel2 begin
            gb = rand(Bool)

            struct Foo
                b::Bool
                Foo(b = gb) = new(b)
            end

            foo = Foo(gb)
        end

        # global variables aren't evaluated but kept in `analyzer` instead
        @test isabstract(res, vmod, :gb)
        @test isconcrete(res, vmod, :Foo)
        @test isabstract(res, vmod, :foo)
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end

    # definitions using type aliases
    let
        vmod, res = @analyze_toplevel2 begin
            const BT = Bool

            struct Foo
                b::BT
            end

            const c = Foo(rand(Bool))
            uc = Foo(rand(Bool))
        end

        @test isconcrete(res, vmod, :BT)
        @test isconcrete(res, vmod, :Foo)
        @test_broken isabstract(res, vmod, :c)
        @test isabstract(res, vmod, :uc)
    end

    @testset "toplevel definitions within a block" begin
        let
            vmod, res = @analyze_toplevel2 begin
                begin
                    struct Foo
                        bar
                    end

                    foo = Foo(:bar)
                    println(foo)
                end
            end

            @test isnothing(res.res.toplevel_error_report)
            @test isconcrete(res, vmod, :Foo)
            @test isanalyzed(res, vmod, :foo)
        end

        let
            vmod, res = @analyze_toplevel2 begin
                begin
                    abstract type Foo end
                    struct Foo1 <: Foo
                        foo
                    end

                    foo = Foo1(:foo)
                    println(foo)
                end
            end

            @test isnothing(res.res.toplevel_error_report)
            @test isconcrete(res, vmod, :Foo)
            @test isconcrete(res, vmod, :Foo1)
            @test isanalyzed(res, vmod, :foo)
        end

        let
            vmod, res = @analyze_toplevel2 begin
                begin
                    import Base: getproperty
                    struct Foo
                        bar
                    end
                    getproperty(foo::Foo, sym::Symbol) =
                        sym === :baz ? getfield(foo, :bar) : getfield(foo, :bar)
                end
                bar = Foo(gensym()).baz
            end

            @test isnothing(res.res.toplevel_error_report)
            @test isconcrete(res, vmod, :Foo)
            @test isabstract(res, vmod, :bar)
        end

        let
            vmod, res = mktemp() do path, io
                write(io, quote
                    struct Foo
                        bar
                    end
                end |> string)
                flush(io)

                @eval @analyze_toplevel2 begin
                    begin
                        include($path)
                        getbar(foo::Foo) = foo.bar
                    end
                    bar = getbar(Foo(gensym()))
                end
            end

            @test isnothing(res.res.toplevel_error_report)
            @test isconcrete(res, vmod, :Foo)
            @test isabstract(res, vmod, :bar)
        end
    end

    @testset "sequential definitions" begin
        let res = @analyze_toplevel begin
                foobar(1:1000)

                foobar(a) = length(a)
            end
            @test only(res.res.inference_error_reports) isa UndefVarErrorReport
        end

        let res = suppress_stderr() do
                @analyze_toplevel begin
                    usefunc(a) = sin(func_impl(a))

                    func_impl(a) = length(a)
                    usefunc("julia") # should not error

                    func_impl(a) = a
                    usefunc(42)  # should not error too
                end
            end
            @test isempty(res.res.inference_error_reports)
        end
    end
end

@testset "concretized call reports" begin
    for _ in 1:2
        let res = @analyze_toplevel analyze_from_definitions = true begin
                struct A{T}
                    x::T
                    A{T}(x) where T = new{T}(x)
                end
            end
            @test isnothing(res.res.toplevel_error_report)
            @test isempty(res.res.inference_error_reports)
        end
        # Suppressing the top-level call must not erase the cached callee reports.
        let res = report_call((x, name) -> getproperty(x, name), (Bool, Symbol))
            @test only(get_reports_with_test(res)) isa BuiltinErrorReport
        end
    end
end

@testset "macro expansions" begin
    let
        vmod, res = @analyze_toplevel2 begin
            @inline foo(a) = identity(a)
            foo(10)
        end

        @test isconcrete(res, vmod, :foo)
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end

    let
        vmod, res = @analyze_toplevel2 begin
            macro foo(ex)
                @assert Meta.isexpr(ex, :call)
                push!(ex.args, 1)
                return ex
            end

            @foo sin() # otherwise NoMethodError
        end

        @test isconcrete(res, vmod, Symbol("@foo"))
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end

    # macro expansions with access to global variables will fail
    let res = @analyze_toplevel begin
            const arg = rand((false,false,false,))

            macro foo(ex)
                @assert Meta.isexpr(ex, :call)
                arg && push!(ex.args, 1)
                return ex
            end

            @foo sin()
        end
        isexpected = !isnothing(res.res.toplevel_error_report)
        @test isexpected
        if isexpected
            report = res.res.toplevel_error_report
            # FIXME MissingConcretizationErrorReport support for macroexpansion
            # Broken since currently there is no way to use JuliaInterpreter for macroexpansion
            # Maybe some plugin system for JuliaLowering would fix this.
            # Don't pass `report` to `@test_broken` directly: stringifying it on failure
            # accesses `@foo` from a world prior to its definition
            ismissingconcretization = report isa MissingConcretizationErrorReport
            @test_broken ismissingconcretization
            # @test_broken report.var.name === :arg
        end
    end

    # macros should be able to expand :module or :toplevel expressions
    let # if we don't expand macros before we check `:toplevel` or `:module` expressions,
        # otherwise we end up passing `:toplevel` or `:module` expressions to
        # `partially_interpret!` and fail to concretize them and their toplevel definitions
        vmod, res = @analyze_toplevel2 begin
            macro wrap_in_mod(blk)
                ex = Expr(:module, true, esc(:foo), esc(blk))
                return Expr(:toplevel, ex)
            end

            @wrap_in_mod begin
                bar() = nothing
            end
        end
        # FIXME syntax: "module" expression not at top level
        @test isnothing(res.res.toplevel_error_report)
        @test isconcrete(res, vmod, :foo)
        foo = @invokelatest vmod.foo
        @test isconcrete(res, foo, :bar)

        vmod, res = @analyze_toplevel2 begin
            """
                foo

            Docstring for module `foo`
            """
            module foo
            bar() = nothing
            end
        end
        @test isconcrete(res, vmod, :foo)
        foo = @invokelatest vmod.foo
        @test isconcrete(res, foo, :bar)
    end

    # aviatesk/JETLS.jl#1074: a `:toplevel` within a block, as `Distributed.@everywhere` makes
    let res = @analyze_toplevel begin
            module Issue1074
            export issue1074
            issue1074() = 1074
            end
            macro using_issue1074()
                return Expr(:block, Expr(:toplevel, :(using .Issue1074)), :(issue1074()))
            end
            @using_issue1074
            issue1074()
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end
    let res = @analyze_toplevel begin
            macro nested_toplevel()
                return Expr(:block, Expr(:block, Expr(:toplevel, :(using Test))), nothing)
            end
            @nested_toplevel
            @test true
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end
end

# a `:toplevel` that remains in lowered code, e.g. from a macro called within a block
@testset "`:toplevel` statements" begin
    let res = @analyze_toplevel begin
            macro using_test()
                return Expr(:block, Expr(:toplevel, :(using Test)), nothing)
            end
            if true
                @using_test
            end
            @test true
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end

    let res = @analyze_toplevel begin
            module M
            export m
            m() = 1
            end
            macro using_m()
                return Expr(:block, Expr(:toplevel, :(using .M)), nothing)
            end
            using Test
            @testset "x" begin
                @using_m
                m()
            end
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end

    # the value of the statement is unknown to inference
    let res = @analyze_toplevel begin
            macro define_f()
                return Expr(:block, Expr(:toplevel, esc(:(f() = 1))))
            end
            let g = @define_f
                g()
            end
            f()
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end

    # the methods that such code defines are analyzed, also in a module and in the files it
    # includes, which JuliaLowering evaluates through `at_eval_hook`
    let res = @analyze_toplevel analyze_from_definitions=true begin
            macro define(ex)
                return esc(Expr(:toplevel, ex))
            end
            if true
                @define f(x::Int) = x + "a"
            end
        end
        @test isnothing(res.res.toplevel_error_report)
        @test only(res.res.inference_error_reports) isa MethodErrorReport
    end
    let res = @analyze_toplevel analyze_from_definitions=true begin
            macro define(ex)
                return esc(Expr(:toplevel, ex))
            end
            if true
                @define module Defined
                g(x::Int) = x + "a"
                end
            end
        end
        @test isnothing(res.res.toplevel_error_report)
        @test only(res.res.inference_error_reports) isa MethodErrorReport
    end
    mktempdir() do dir
        main = joinpath(dir, "main.jl")
        child = joinpath(dir, "child.jl")
        write(child, "h(x::Int) = x + \"a\"\n")
        res = report_text("""
            macro define(ex)
                return esc(Expr(:toplevel, ex))
            end
            if true
                @define module Including
                include("child.jl")
                end
            end
            """, main; analyze_from_definitions=true)
        @test isnothing(res.res.toplevel_error_report)
        @test child in JET.included_files(res.res)
        @test only(res.res.inference_error_reports) isa MethodErrorReport
    end
end

# aviatesk/JETLS.jl#1075
@testset "`Distributed.@everywhere`" begin
    let res = @analyze_toplevel begin
            using Distributed
            @everywhere f() = 1
            @everywhere struct S end
            @everywhere global x = 1
            @everywhere using Test
            f(), S(), x
            @test true
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end

    # the code is analyzed, not just evaluated
    let res = @analyze_toplevel begin
            using Distributed
            @everywhere undefined_procs() g() = undefined_global
            g()
        end
        @test isnothing(res.res.toplevel_error_report)
        @test length(res.res.inference_error_reports) == 2
        @test all(r -> r isa UndefVarErrorReport, res.res.inference_error_reports)
        @test Set(r.var.name for r in res.res.inference_error_reports) == Set((:undefined_procs, :undefined_global))
    end

    # the imports run first, so the code can use the macros they import
    let res = @analyze_toplevel begin
            using Distributed
            @everywhere begin
                using Test
                @test true
            end
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end

    # interpolations from the calling scope, but not those of nested quotes
    let res = @analyze_toplevel begin
            import Distributed
            Distributed.@everywhere Distributed.procs() h(x) = $sin(x)
            Distributed.@everywhere q(y) = :($y)
            h(1.0), sum(q(1))
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end

    # other macros of the same name are expanded as usual
    let res = @analyze_toplevel begin
            macro everywhere(ex) nothing end
            @everywhere f() = 1
            f()
        end
        @test isnothing(res.res.toplevel_error_report)
        @test only(res.res.inference_error_reports) isa UndefVarErrorReport
    end
end

@testset "lowering error" begin
    let res = @analyze_toplevel begin
            let
                const s = "julia"
                sum(s)
            end
        end

        @test !isnothing(res.res.toplevel_error_report)
        @test res.res.toplevel_error_report isa LoweringErrorReport
    end

    # The report prints the message after `Syntax error: `, without the `syntax: ` that the
    # messages of JuliaLowering start with.
    let res = report_text("f(x, x) = x")
        report = res.res.toplevel_error_report
        @test report isa LoweringErrorReport
        @test occursin("function argument name not unique", report.err)
        @test !startswith(report.err, "syntax: ")
    end
end

@testset "expression flattening" begin
    @test (let
        # internal error shouldn't occur
        res = @analyze_toplevel begin
            r = rand(); s = sin(a); c = cos(b); tan(c)
        end
    end; true)
end

@testset "handle `include`" begin
    let f1 = normpath(FIXTURES_DIR, "include1.jl"),
        f2 = normpath(FIXTURES_DIR, "include2.jl")

        context = gen_virtual_module(@__MODULE__)
        res = report_file2(f1; context, virtualize = false)

        @test f1 in JET.included_files(res.res)
        @test f2 in JET.included_files(res.res)
        @test isconcrete(res, context, :foo)
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end

    let f = normpath(FIXTURES_DIR, "nonexistinclude.jl")
        res = report_file2(f)

        @test f in JET.included_files(res.res)
        @test !isnothing(res.res.toplevel_error_report)
        @test res.res.toplevel_error_report isa ActualErrorWrapped
        @test isempty(res.res.inference_error_reports)
    end

    let f = normpath(FIXTURES_DIR, "selfrecursiveinclude.jl")
        res = report_file2(f)

        @test f in JET.included_files(res.res)
        @test !isnothing(res.res.toplevel_error_report)
        @test res.res.toplevel_error_report isa RecursiveIncludeErrorReport
    end

    let f1 = normpath(FIXTURES_DIR, "chainrecursiveinclude1.jl")
        f2 = normpath(FIXTURES_DIR, "chainrecursiveinclude2.jl")
        res = report_file2(f1)

        @test f1 in JET.included_files(res.res)
        @test f2 in JET.included_files(res.res)
        @test !isnothing(res.res.toplevel_error_report)
        let report = res.res.toplevel_error_report
            @test report isa RecursiveIncludeErrorReport
            @test report.duplicated_file == f1
            @test f1 in report.files
            @test f2 in report.files
            @test report.file == f2
            @test report.line == 1
        end
    end

    let f1 = normpath(FIXTURES_DIR, "includetwice.jl")
        f2 = normpath(FIXTURES_DIR, "include2.jl")
        res = report_file2(f1)

        @test f1 in JET.included_files(res.res)
        @test f2 in JET.included_files(res.res)
        @test isnothing(res.res.toplevel_error_report)
    end

    let modf = normpath(FIXTURES_DIR, "modinclude.jl")
        inc2 = normpath(FIXTURES_DIR, "include2.jl")

        context = gen_virtual_module(@__MODULE__)
        res = report_file2(modf; context, virtualize=false)

        @test modf in JET.included_files(res.res)
        @test inc2 in JET.included_files(res.res)
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
        outer = @invokelatest context.Outer
        @test isconcrete(res, outer, :foo)
    end

    # bad includes
    # ------------

    let res = @analyze_toplevel begin
            include(Symbol("somefile.jl"))
        end
        @test !isnothing(res.res.toplevel_error_report)
        report = res.res.toplevel_error_report
        @test report isa ActualErrorWrapped
        err = report.err
        @test err isa MethodError
        @test occursin("no method matching", sprint(JET.print_report, report))
    end
    let res = @analyze_toplevel begin
            module __xxx__ end
            Base.include("somefile.jl", __xxx__)
        end
        report = res.res.toplevel_error_report
        @test report isa ActualErrorWrapped
        err = report.err
        @test err isa MethodError
        @test err.f === Base.include
        @test occursin("no method matching", sprint(JET.print_report, report))
    end
    let res = @analyze_toplevel begin
            module __xxx__ end
            Core.include("somefile.jl", __xxx__)
        end
        report = res.res.toplevel_error_report
        @test report isa ActualErrorWrapped
        err = report.err
        @test err isa MethodError
        @test err.f === Core.include
        @test occursin("no method matching", sprint(JET.print_report, report))
    end
    let res = @analyze_toplevel begin
            module __xxx__ end
            Base.include(__xxx__, Symbol("somefile.jl"))
        end
        report = res.res.toplevel_error_report
        @test report isa ActualErrorWrapped
        err = report.err
        @test err isa MethodError
        @test occursin("no method matching", sprint(JET.print_report, report))
    end

    @testset "$call" for call in (
            "Base.include(1, @__MODULE__, \"somefile.jl\")",
            "Base.include(identity, 1, \"somefile.jl\")",
            "Base.include(identity, @__MODULE__, :somefile)",
            "Core.include(identity, @__MODULE__, \"somefile.jl\")",
            "include(identity, @__MODULE__, \"somefile.jl\")")
        res = report_text(call)
        report = res.res.toplevel_error_report
        @test report isa ActualErrorWrapped
        @test report.err isa MethodError
        @test isempty(res.res.toplevel_warning_reports)
    end

    # the error holds the virtual module's `include`, which Julia 1.14 and later declares in
    # a world newer than this code
    let stderr_output = mktemp() do path, io
            redirect_stderr(io) do
                res = report_text("include(identity, @__MODULE__, \"somefile.jl\")")
                report = res.res.toplevel_error_report
                @test occursin("no method matching", sprint(JET.print_report, report))
            end
            close(io)
            read(path, String)
        end
        @test !occursin("prior to its definition world", stderr_output)
    end

    # unsupported features
    # --------------------

    let res = @test_logs @analyze_toplevel begin
            function mymapexpr(x::Expr)
                println(x)
                nothing
            end
            include(mymapexpr, "somefile.jl")
        end
        @test only(res.res.toplevel_warning_reports) isa JET.UnsupportedFeatureReport
    end
end

@testset "custom `include` functions" begin
    let (context, res) = @analyze_toplevel2 begin
            baremodule CustomInclude
                using Base
                include(::String) = Integer
            end
            struct Trigger <: CustomInclude.include("not-a-file.jl") end
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
        @test isconcrete(res, context, :Trigger)
    end
    mktempdir() do dir
        main = joinpath(dir, "main.jl")
        child = joinpath(dir, "child.jl")
        write(child, "struct Included end\nundefined_included\n")
        context = gen_virtual_module()
        res = report_text("""
            baremodule CustomInclude
                using Base
                function include(stem::String)
                    Base.include(@__MODULE__, stem * ".jl")
                    return Integer
                end
            end
            struct Trigger <: CustomInclude.include("child") end
            """, main; context, virtualize=false)
        @test isnothing(res.res.toplevel_error_report)
        @test child in JET.included_files(res.res)
        custom = @invokelatest getglobal(context, :CustomInclude)
        @test isconcrete(res, custom, :Included)
        @test isconcrete(res, context, :Trigger)
        report = only(res.res.inference_error_reports)
        @test is_global_undef_var(report, custom, :undefined_included)
    end
end

@testset "`include` reports point to the call" begin
    mktempdir() do dir
        main = joinpath(dir, "main.jl")
        let res = report_text("""
                begin
                    x = 1
                    include("nonexistent.jl")
                end
                """, main)
            report = res.res.toplevel_error_report
            @test report isa ActualErrorWrapped
            @test report.err isa SystemError
            @test report.file == main
            @test report.line == 3
        end
        let res = report_text("""
                begin
                    x = 1
                    include("main.jl")
                end
                """, main)
            report = res.res.toplevel_error_report
            @test report isa RecursiveIncludeErrorReport
            @test report.file == main
            @test report.line == 3
        end
        let res = report_text("""
                function load_child()
                    include("nonexistent.jl")
                    return Integer
                end
                struct Trigger <: load_child() end
                """, main)
            report = res.res.toplevel_error_report
            @test report isa ActualErrorWrapped
            @test report.err isa SystemError
            @test report.file == main
            @test report.line == 2
        end
        write(joinpath(dir, "helper.jl"), """
            function load_child()
                include("nonexistent.jl")
                return Integer
            end
            """)
        let res = report_text("""
                include("helper.jl")
                begin
                    x = 1
                    struct Trigger <: load_child() end
                end
                """, main)
            report = res.res.toplevel_error_report
            @test report isa ActualErrorWrapped
            @test report.err isa SystemError
            @test report.file == main
            @test report.line == 4
        end
    end
end

function get_module_context(analyzed_file_info::JET.AnalyzedFileInfo, line::Int)
    _, idx = findmin(analyzed_file_info.module_range_infos) do (range, mod)
        line in range || return typemax(Int)
        return last(range) - first(range)
    end
    return last(analyzed_file_info.module_range_infos[idx])
end

@testset "analyzed_files" begin
    text = """
    #= L1=# module Foo
    #= L2=#     #=cursor Foo=#
    #= L3=#     export foo, bar
    #= L4=#     #=cursor Foo=#
    #= L5=#     function foo(x)
    #= L6=#         #=cursor Foo=#
    #= L7=#         x
    #= L8=#         #=cursor Foo=#
    #= L9=#     end
    #=L10=#     #=cursor Foo=#
    #=L11=#
    #=L12=#     module Bar
    #=L13=#         #=cursor Bar=#
    #=L14=#         export bar
    #=L15=#
    #=L16=#         #=cursor Bar=#
    #=L17=#         function bar(x)
    #=L18=#             #=cursor Bar=#
    #=L19=#             x
    #=L20=#             #=cursor Bar=#
    #=L21=#         end
    #=L22=#
    #=L23=#         #=cursor Bar=#
    #=L24=#     end # Bar
    #=L25=#     #=cursor Foo=#
    #=L26=#
    #=L27=#     using .Bar
    #=L28=#     #=cursor Foo=#
    #=L29=# end # module Foo
    #=L30=# #=cursor=#
    """

    lines = split(text, '\n')
    lines_Foo = Int[]
    lines_Bar = Int[]
    for (i, line) in enumerate(lines)
        if occursin(r"#=cursor Foo=#", line)
            push!(lines_Foo, i)
        elseif occursin(r"#=cursor Bar=#", line)
            push!(lines_Bar, i)
        end
    end

    res = report_text(text, "test_analyzed_files.jl")
    @test only(keys(res.res.analyzed_files)) == "test_analyzed_files.jl"
    analyzed_file_info = only(values(res.res.analyzed_files))

    for line in lines_Foo
        @test nameof(get_module_context(analyzed_file_info, line)) == :Foo
    end
    for line in lines_Bar
        @test nameof(get_module_context(analyzed_file_info, line)) == :Bar
    end
end

@testset "analyzed_files: macro-generated module" begin
    text = """
    #= L1=# module Foo
    #= L2=#     #=cursor Foo=#
    #= L3=#     macro defmod(name)
    #= L4=#         esc(Expr(:toplevel, Expr(:module, false, name, Expr(:block))))
    #= L5=#     end
    #= L6=#     #=cursor Foo=#
    #= L7=#     @defmod MyEnum
    #= L8=#     #=cursor Foo=#
    #= L9=# end
    """

    lines = split(text, '\n')
    lines_Foo = Int[]
    for (i, line) in enumerate(lines)
        if occursin(r"#=cursor Foo=#", line)
            push!(lines_Foo, i)
        end
    end

    res = report_text(text, "test_macro_generated_module.jl")
    analyzed_file_info = only(values(res.res.analyzed_files))

    for line in lines_Foo
        @test nameof(get_module_context(analyzed_file_info, line)) == :Foo
    end
end

@testset "analyzed_files: macro-wrapped module" begin
    text = """
    #= L1=# module Outer
    #= L2=#     #=cursor Outer=#
    #= L3=#     macro mywrap(ex)
    #= L4=#         esc(ex)
    #= L5=#     end
    #= L6=#     #=cursor Outer=#
    #= L7=#     @mywrap module Inner
    #= L8=#         #=cursor Inner=#
    #= L9=#     end
    #=L10=#     #=cursor Outer=#
    #=L11=# end
    """

    lines = split(text, '\n')
    lines_Outer = Int[]
    lines_Inner = Int[]
    for (i, line) in enumerate(lines)
        if occursin(r"#=cursor Outer=#", line)
            push!(lines_Outer, i)
        elseif occursin(r"#=cursor Inner=#", line)
            push!(lines_Inner, i)
        end
    end

    res = report_text(text, "test_macro_wrapped_module.jl")
    analyzed_file_info = only(values(res.res.analyzed_files))

    for line in lines_Outer
        @test nameof(get_module_context(analyzed_file_info, line)) == :Outer
    end
    for line in lines_Inner
        @test nameof(get_module_context(analyzed_file_info, line)) == :Inner
    end
end

@testset "analyzed_files: documented module" begin
    # the docstring of a module is evaluated within the module
    text = """
    #= L1=# \"\"\"
    #= L2=# #=cursor Foo=#
    #= L3=# \"\"\"
    #= L4=# module Foo
    #= L5=#     #=cursor Foo=#
    #= L6=#     \"\"\"
    #= L7=#     #=cursor Bar=#
    #= L8=#     \"\"\"
    #= L9=#     module Bar
    #=L10=#         #=cursor Bar=#
    #=L11=#     end
    #=L12=#     #=cursor Foo=#
    #=L13=#     "#=cursor Baz=#"
    #=L14=#     baremodule Baz
    #=L15=#         #=cursor Baz=#
    #=L16=#     end
    #=L17=#     #=cursor Foo=#
    #=L18=#     module Qux
    #=L19=#         #=cursor Qux=#
    #=L20=#     end
    #=L21=#     #=cursor Foo=#
    #=L22=# end
    """

    lines = split(text, '\n')
    lines_mod = Dict{Symbol,Vector{Int}}()
    for (i, line) in enumerate(lines)
        m = match(r"#=cursor (\w+)=#", line)
        m === nothing && continue
        push!(get!(Vector{Int}, lines_mod, Symbol(m[1])), i)
    end

    res = report_text(text, "test_documented_module.jl")
    @test isnothing(res.res.toplevel_error_report)
    analyzed_file_info = only(values(res.res.analyzed_files))

    for (mod, lines) in lines_mod, line in lines
        @test nameof(get_module_context(analyzed_file_info, line)) == mod
    end
end

@testset "module definition" for s in ("""
                                       module foo end
                                       """,
                                       """
                                       baremodule foo end
                                       """,
                                       """
                                       module foo
                                       module bar end
                                       end
                                       """
                                       )
    res = report_text(s)
    @test isnothing(res.res.toplevel_error_report)
end

# A macro can generate a module expression that native evaluation rejects.
@testset "malformed module expression: $badex" for (badex, msg) in (
        "Expr(:module, true, :M, :(x = 1))" =>
            "syntax: module expression third argument must be a block",
        "Expr(:module)" => "syntax: malformed module expression",
        "Expr(:module, true, GlobalRef(Main, :M), Expr(:block))" =>
            "TypeError: in module, expected Symbol, got a value of type GlobalRef")
    res = report_text("""
        macro badmodule()
            esc($badex)
        end
        @badmodule
        """)
    er = res.res.toplevel_error_report
    @test er isa ActualErrorWrapped
    @test sprint(showerror, er.err) == msg
end

@testset "malformed module usage: $badex" for badex in (
        "Expr(:import, :Base)",
        "Expr(:using, Expr(:(:), :Base, :sum))",
        "Expr(:module, true, :M, Expr(:block, Expr(:import, Expr(:.))))")
    res = report_text("""
        macro badusage()
            esc($badex)
        end
        @badusage
        """)
    @test !isnothing(res.res.toplevel_error_report)
end

@testset "module usage" begin
    # using
    let res = @analyze_toplevel begin
            module SomeModule
            using Base.Meta: isexpr
            isexpr(:(foo(bar)), :call)
            isexpr2(:(foo(bar)), :call)
            end # SomeModule
        end
        @test isnothing(res.res.toplevel_error_report)
        report = only(res.res.inference_error_reports)
        @test report isa UndefVarErrorReport
        @test occursin("isexpr2", get_msg(report))
    end
    let res = @analyze_toplevel begin
            module OuterModule
                somefunc(s) = sum(s)
                module InnerModule
                    using ..OuterModule
                    somefunc("julia") # -> UndefVarErrorReport
                end # module InnerModule
            end # module OuterModule
        end
        @test isnothing(res.res.toplevel_error_report)
        @test !isempty(res.res.inference_error_reports)
        @test only(res.res.inference_error_reports) isa UndefVarErrorReport
    end
    let res = @analyze_toplevel begin
            module OuterModule
                somefunc(s) = sum(s)
                module InnerModule
                    using ..OuterModule
                    OuterModule.somefunc("julia") # -> MethodErrorReports
                end # module InnerModule
            end # module OuterModule
        end
        @test isnothing(res.res.toplevel_error_report)
        test_sum_over_string(res)
    end
    let res = @analyze_toplevel begin
            module OuterModule
                somefunc(s) = sum(s)
                module InnerModule
                    using ..OuterModule: somefunc
                    somefunc("julia") # -> MethodErrorReports
                end # module InnerModule
            end # module OuterModule
        end
        @test isnothing(res.res.toplevel_error_report)
        test_sum_over_string(res)
    end
    # module usage within a block
    let res = @analyze_toplevel begin
            module OuterModule
                somefunc(s) = sum(s)
                module InnerModule
                    begin
                        using ..OuterModule: somefunc
                        somefunc("julia") # -> MethodErrorReports
                    end
                end # module InnerModule
            end # module OuterModule
        end
        @test isnothing(res.res.toplevel_error_report)
        test_sum_over_string(res)
    end

    # export
    let res = @analyze_toplevel begin
            module Exporter
            exported(s) = sum(s)
            export exported
            end # Exporter
            using .Exporter
            exported("julia") # -> MethodErrorReports
        end
        @test isnothing(res.res.toplevel_error_report)
        test_sum_over_string(res)
    end

    # public
    let res = report_text(
        """
        module PublicTest
            public getx
            getx() = :x
        end
        """)
        @test isnothing(res.res.toplevel_error_report)
    end
end

@testset "binding scope handling" begin
    let res = @analyze_toplevel begin
            let
                localvar = rand(Bool)
            end
            println(localvar)
        end
        isexpected = length(res.res.inference_error_reports) == 1
        @test isexpected
        if isexpected
            r = only(res.res.inference_error_reports)
            @test r isa UndefVarErrorReport
            @test r.var.name === :localvar
        end
    end

    let res = @analyze_toplevel begin
            begin
                local localvar = rand(Bool)
                global globalvar = rand(Bool)
                println(localvar)
            end
            println(globalvar)
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end

    let res = @analyze_toplevel begin
            begin
                local localvar = rand(Bool)
                globalvar = ~localvar
                println(localvar)
            end
            println(globalvar)
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end

    let res = @analyze_toplevel begin
            begin
                local localvar
                localvar = rand(Bool) # this shouldn't be annotated as `global`
                globalvar = localvar
                println(localvar)
            end
            println(globalvar)
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end

    let res = @analyze_toplevel begin
            globalvar2 = begin
                local localvar = rand(Bool)
                globalvar1 = ~localvar
                println(localvar)
            end
            println(globalvar1)
            println(globalvar2)
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end

    # loops
    # -----

    let res = @analyze_toplevel begin
            for i = 1:100
                localvar = i
            end
            println(localvar)
        end
        @test isnothing(res.res.toplevel_error_report)
        isexpected = length(res.res.inference_error_reports) == 1
        @test isexpected
        if isexpected
            report = only(res.res.inference_error_reports)
            @test report isa UndefVarErrorReport
            @test report.var.name === :localvar
        end
    end

    let res = @analyze_toplevel begin
            for i in 1:rand((0,10,100))
                localvar = rand(Bool)
                global globalvar = ~localvar
                println(localvar)
            end
            println(globalvar)
        end
        @test isnothing(res.res.toplevel_error_report)
        isexpected = length(res.res.inference_error_reports) == 1
        @test isexpected
        if isexpected
            report = only(res.res.inference_error_reports)
            @test report isa UndefVarErrorReport
            @test report.var.name === :globalvar
            @test report.maybeundef
        end
    end

    # the loop is left only after the assignment
    let res = @analyze_toplevel begin
            while true
                localvar = rand(Bool)
                global globalvar = ~localvar
                localvar && break
            end
            println(globalvar)
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end
end

@testset "binding states of replaced partitions" begin
    # `export` replaces the partition of the binding with one that differs only in its flags
    let res = @analyze_toplevel begin
            global globalvar = rand(Bool)
            export globalvar
            println(globalvar)
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end

    let res = @analyze_toplevel begin
            if rand(Bool)
                global globalvar = 1
            end
            export globalvar
            println(globalvar)
        end
        @test isnothing(res.res.toplevel_error_report)
        isexpected = length(res.res.inference_error_reports) == 1
        @test isexpected
        if isexpected
            report = only(res.res.inference_error_reports)
            @test report isa UndefVarErrorReport
            @test report.var.name === :globalvar
            @test report.maybeundef
        end
    end

    # an assignment after the replacement is merged with the state before it
    let res = @analyze_toplevel begin
            global globalvar = 1
            export globalvar
            if rand(Bool)
                global globalvar = 2
            end
            println(globalvar)
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end
end

@testset "toplevel throw" begin
    res = @analyze_toplevel begin
        throw("throw me")
    end
    @test only(res.res.inference_error_reports) isa UncaughtExceptionReport
end

@testset "`ccall` types that Julia can't resolve" begin
    # Julia resolves the types of the whole thunk before running any of it
    let context = gen_virtual_module()
        res = report_text("""
            sin("before")
            begin
                global xx = 1
                struct Handle end
                ccall(:jl_typeof_str, Ptr{Handle}, (Any,), 1)
            end
            sin("after")
            """; context, virtualize=false)
        report = res.res.toplevel_error_report
        @test report isa ActualErrorWrapped
        @test report.err isa UndefVarError && report.err.var === :Handle
        @test report.line == 2
        @test !(@invokelatest isdefinedglobal(context, :xx))
        @test !(@invokelatest isdefinedglobal(context, :Handle))
        @test only(res.res.inference_error_reports) isa MethodErrorReport
    end

    @testset "$code" for code in (
            "ccall(:foo, Ptr{Undefined}, ())",
            "@cfunction(identity, Ptr{Undefined}, (Ptr{Undefined},))",
            "Base.Experimental.@opaque () -> ccall(:foo, Ptr{Undefined}, ())")
        res = report_text(code)
        report = res.res.toplevel_error_report
        @test report isa ActualErrorWrapped
        @test report.err isa UndefVarError && report.err.var === :Undefined
    end

    let res = report_text("""
            const Ret = Cint
            ccall(:jl_ver_major, Ret, ())
            sin("after")
            """)
        @test isnothing(res.res.toplevel_error_report)
        @test only(res.res.inference_error_reports) isa MethodErrorReport
    end

    # a global that JET doesn't concretize is defined when Julia runs the code
    let res = report_text("""
            Ret = Cint
            ccall(:jl_ver_major, Ret, ())
            """)
        report = res.res.toplevel_error_report
        @test report isa MissingConcretizationErrorReport
        @test report.var.name === :Ret
        @test report.line == 2
    end

    # concretized code is interpreted as lowered: resolving it would create the opaque
    # closure in a world that precedes `helper`
    let context = gen_virtual_module()
        res = report_text("""
            helper() = 42
            oc = Base.Experimental.@opaque () -> helper()
            val = oc()
            """; context, virtualize=false, concretization_patterns=[:x_])
        @test isnothing(res.res.toplevel_error_report)
        @test (@invokelatest context.val) == 42
    end
end

@testset "macro expansion error report" begin
    let res = @analyze_toplevel begin
            macro badmacro(s) throw(s) end
            @badmacro "hi"
        end
        @test res.res.toplevel_error_report isa MacroExpansionErrorReport
    end
    let res = @analyze_toplevel begin
            macro badmacro(s) throw(s) end
            x = @badmacro "hi"
        end
        @test res.res.toplevel_error_report isa MacroExpansionErrorReport
    end
    # no macro runs for these errors
    let res = report_text("f() = @assert()")
        report = res.res.toplevel_error_report
        @test report isa MacroExpansionErrorReport
        @test report.err isa MethodError
        @test isempty(report.st)
    end
    let res = report_text("f() = @undefined_macro")
        report = res.res.toplevel_error_report
        @test report isa MacroExpansionErrorReport
        @test report.err isa UndefVarError
        @test isempty(report.st)
    end
end

@testset ":hygienic-scope handling" begin
    res = report_text("""
        macro typdef(T)
            Expr(:toplevel, :(baremodule \$(esc(T)) end))
        end
        @typdef T42
        """)
    @test isnothing(res.res.toplevel_error_report)
end

@testset "lowering error report" begin
    let res = report_text("macro badmacro(x) \$(x) end")
        @test res.res.toplevel_error_report isa LoweringErrorReport
    end
end

@testset "byte-precise locations" begin
    res = report_text("""
        f(x) = sin(x) + undefined_global(x)
        "documented"
        g(x) = undefined_global(x)
        f(1); g(1)
        """, "byte-precise-locations.jl")
    reports = filter(get_reports_with_test(res)) do report
        last(report.vst).file === Symbol("byte-precise-locations.jl")
    end
    @test length(reports) == 2
    f_report, g_report = sort(reports; by = report -> last(report.vst).line)
    f_toplevel_frame, f_frame = f_report.vst
    g_toplevel_frame, g_frame = g_report.vst
    @test f_toplevel_frame.line == g_toplevel_frame.line == 4
    @test f_frame.line == 1
    @test g_frame.line == 3
    if BYTE_PRECISE_LOCATIONS
        @test f_toplevel_frame.span.column == 1
        @test JET.byte_range(f_toplevel_frame.span) == 77:80
        @test f_frame.span.column == 17
        @test JET.byte_range(f_frame.span) == 17:32
        @test g_toplevel_frame.span.column == 7
        @test JET.byte_range(g_toplevel_frame.span) == 83:86
        @test g_frame.span.column == 8
        @test JET.byte_range(g_frame.span) == 57:72
        s = sprint(print_reports, InferenceErrorReport[f_report])
        @test occursin("byte-precise-locations.jl:4:1", s)
        @test occursin("byte-precise-locations.jl:1:17", s)
    else
        for frame in (f_toplevel_frame, f_frame, g_toplevel_frame, g_frame)
            @test frame.span === nothing
        end
    end

    # the macro calls within a documented definition are expanded once
    context = gen_virtual_module()
    res = report_text("""
        const counter = Ref(0)
        macro tick()
            counter[] += 1
            return nothing
        end
        "documented"
        h() = @tick
        """; context, virtualize=false, concretization_patterns=[:(const counter = x_)])
    @test isnothing(res.res.toplevel_error_report)
    @test (@invokelatest context.counter)[] == 1

    # a macro call in the body of a documented definition, or `@nospecialize` and
    # `@specialize` in its signature, unlike another macro call in its signature
    res = report_text("""
        macro id(x) esc(x) end
        "documented"
        k(x) = (@assert x > 0; undefined_global(x))
        "documented"
        l(@nospecialize(x)) = undefined_global(x)
        "documented"
        const m = x -> (@assert x > 0; undefined_global(x))
        "documented"
        n(@specialize(x)) = undefined_global(x)
        "documented"
        o(@id(x)) = undefined_global(x)
        k(1); l(1); m(1); n(1); o(1)
        """, "byte-precise-documented.jl")
    reports = filter(get_reports_with_test(res)) do report
        report isa UndefVarErrorReport &&
            last(report.vst).file === Symbol("byte-precise-documented.jl")
    end
    @test length(reports) == 5
    k_frame, l_frame, m_frame, n_frame, o_frame =
        sort!([last(report.vst) for report in reports]; by = frame -> frame.line)
    @test k_frame.line == 3
    @test l_frame.line == 5
    @test m_frame.line == 7
    @test n_frame.line == 9
    @test o_frame.line == 11
    if BYTE_PRECISE_LOCATIONS
        @test k_frame.span.column == 24
        @test JET.byte_range(k_frame.span) == 60:75
        @test l_frame.span.column == 23
        @test JET.byte_range(l_frame.span) == 116:131
        @test m_frame.span.column == 32
        @test JET.byte_range(m_frame.span) == 180:195
        @test n_frame.span.column == 21
        @test JET.byte_range(n_frame.span) == 234:249
    else
        for frame in (k_frame, l_frame, m_frame, n_frame)
            @test frame.span === nothing
        end
    end
    @test o_frame.span === nothing
end

@testset "error handling within ConcreteInterpreter" begin
    @assert !isdefinedglobal(@__MODULE__, :BType)
    mktemp() do filename, io
        res = report_text("""
        struct AType <: BType end # L1
        """, filename)
        er = res.res.toplevel_error_report
        @test er isa ActualErrorWrapped
        @test er.err isa UndefVarError && er.err.var === :BType
        @test er.file == filename && er.line == 1 # L1
    end

    # JET's own signals are not caught by `try`/`catch` in interpreted callees
    let context = gen_virtual_module()
        res = report_text("""
            x = rand(Int)
            function g()
                try
                    return x
                catch
                    return 0
                end
            end
            struct S <: g() end
            """; context, virtualize=false)
        report = res.res.toplevel_error_report
        @test report isa MissingConcretizationErrorReport
        @test !(@invokelatest isdefinedglobal(context, :S))
    end

    @testset "stacktrace scrubbing" begin
        # JuliaLang/julia#61699 names macro method frames "macro expansion"
        badmacro_func = VERSION ≥ v"1.14.0-DEV.2272" ? Symbol("macro expansion") : Symbol("@badmacro")

        # scrub internal frames until (errored) user macro
        mktemp() do filename, io
            res = report_text("""
                macro badmacro(s) throw(s) end # L1
                @badmacro "hi"                 # L2
            """, filename)
            er = res.res.toplevel_error_report
            @test er isa MacroExpansionErrorReport
            @test er.file == filename && er.line == 2 # L2
            @test length(er.st) == 1
            sf = only(er.st)
            @test sf.file === Symbol(filename) && sf.line == 1
            @test sf.func === badmacro_func
        end

        @testset "documented macro expansion errors" begin
            for source in (raw"""
                    macro badmacro(s) throw(s) end
                    "doc"
                    @badmacro "hi"
                    """, raw"""
                    macro badmacro(s) throw(s) end
                    "$(@badmacro "hi")"
                    f() = nothing
                    """)
                mktemp() do filename, io
                    res = report_text(source, filename)
                    er = res.res.toplevel_error_report
                    @test er isa MacroExpansionErrorReport
                    @test er.err == "hi"
                    @test er.file == filename && er.line == 2
                    @test length(er.st) == 1
                    sf = only(er.st)
                    @test sf.file === Symbol(filename) && sf.line == 1
                    @test sf.func === badmacro_func
                end
            end
            mktemp() do filename, io
                res = report_text(raw"""
                    macro badmacro(s) throw(s) end
                    "doc"
                    f() = @badmacro "hi"
                    """, filename)
                er = res.res.toplevel_error_report
                @test er isa MacroExpansionErrorReport
                @test er.err == "hi"
                @test er.file == filename && er.line == (BYTE_PRECISE_LOCATIONS ? 3 : 2)
                @test length(er.st) == 1
                sf = only(er.st)
                @test sf.file === Symbol(filename) && sf.line == 1
                @test sf.func === badmacro_func
            end
        end

        # TODO add test for `eval_with_err_handling` and `lower_with_err_handling`

        # scrub all the internal frame when errors happens in `maybe_evaluate_builtin`
        mktemp() do filename, io
            res = report_text("""
                struct A # L1
                    fld::UndefinedType
                end
            """, filename)
            er = res.res.toplevel_error_report
            @test er isa ActualErrorWrapped
            @test er.err isa UndefVarError && er.err.var === :UndefinedType
            @test er.file == filename && er.line == 1 # L1
            @test isempty(er.st)
        end

        # errors from interpreted user functions carry the interpreted frames
        mktemp() do filename, io
            res = report_text("""
                foo() = throw("don't call me, pal") # L1
                struct A <: foo() end # L2
            """, filename)

            er = res.res.toplevel_error_report
            @test er isa ActualErrorWrapped
            @test er.err == "don't call me, pal"
            @test er.file == filename && er.line == 2
            sf = only(er.st)
            @test sf.func === :foo
            @test sf.file === Symbol(filename) && sf.line == 1
        end
        mktemp() do filename, io
            res = report_text("""
                inner() = throw("deep")  # L1
                outer() = inner()        # L2
                struct A <: outer() end  # L3
            """, filename)
            er = res.res.toplevel_error_report
            @test er isa ActualErrorWrapped
            @test er.err == "deep"
            @test er.file == filename && er.line == 3
            @test length(er.st) == 2
            @test er.st[1].func === :inner && er.st[1].line == 1
            @test er.st[2].func === :outer && er.st[2].line == 2
            @test all(sf -> sf.file === Symbol(filename), er.st)
        end

        # the location of a call in the interpreter can be attributed to Base code inlined
        # into it, which must not count as user code
        let StackFrame = Base.StackTraces.StackFrame
            jifile = Symbol(joinpath(dirname(pathof(JET.JuliaInterpreter)), "builtins.jl"))
            basefile = Symbol("essentials.jl")
            user = StackFrame(:foo, Symbol("/tmp/user.jl"), 1, nothing, false, false, 0)
            user_inlined = StackFrame(:getindex, basefile, 1107, nothing, false, true, 0)
            base_inlined = StackFrame(:checkbounds, basefile, 387, nothing, false, true, 0)
            ji_inlined = StackFrame(:getargs, jifile, 7, nothing, false, true, 0)
            ji = StackFrame(:maybe_evaluate_builtin, jifile, 41, nothing, false, false, 0)
            @test isempty(JET.native_user_frames([base_inlined, ji_inlined, ji, user]))
            @test isempty(JET.native_user_frames([base_inlined, ji, user]))
            @test JET.native_user_frames([user_inlined, user, base_inlined, ji]) == [user_inlined, user]
            @test isempty(JET.native_user_frames([user]))
        end

        @testset "captured exception stack lifecycle" begin
            mktemp() do filename, io
                res = report_text("""
                    firstcall() = throw(DivideError())
                    secondcall() = throw(DivideError())
                    function f()
                        try
                            firstcall()
                        catch
                        end
                        secondcall()
                    end
                    struct A <: f() end
                    """, filename)
                er = res.res.toplevel_error_report
                @test er isa ActualErrorWrapped
                @test er.err isa DivideError
                @test er.file == filename && er.line == 10
                @test [(sf.func, sf.line) for sf in er.st] == [(:secondcall, 2), (:f, 8)]
                @test all(sf -> sf.file === Symbol(filename), er.st)
            end

            @testset "throw from catch: $action" for (action, errtype, stack) in (
                    ("throw(err)", DivideError, [(:f, 7)]),
                    ("rethrow()", DivideError, [(:firstcall, 1), (:f, 5)]),
                    ("propagate()", DivideError, [(:firstcall, 1), (:f, 5)]),
                    ("rethrow(ArgumentError(\"replacement\"))", ArgumentError, [(:firstcall, 1), (:f, 5)]),
                )
                mktemp() do filename, _
                    res = report_text("""
                        firstcall() = throw(DivideError())
                        propagate() = rethrow()
                        function f()
                            try
                                firstcall()
                            catch err
                                $action
                            end
                        end
                        struct A <: f() end
                        """, filename)
                    er = res.res.toplevel_error_report
                    @test er isa ActualErrorWrapped
                    @test er.err isa errtype
                    @test er.file == filename && er.line == 10
                    @test [(sf.func, sf.line) for sf in er.st] == stack
                    @test all(sf -> sf.file === Symbol(filename), er.st)
                end
            end

            @testset "nested catch: $inner_error" for inner_error in (
                    "DivideError()",
                    "ArgumentError(\"inner\")",
                )
                mktemp() do filename, _
                    res = report_text("""
                        firstcall() = throw(DivideError())
                        secondcall() = throw($inner_error)
                        function f()
                            try
                                firstcall()
                            catch
                                try
                                    secondcall()
                                catch
                                end
                                rethrow()
                            end
                        end
                        struct A <: f() end
                        """, filename)
                    er = res.res.toplevel_error_report
                    @test er isa ActualErrorWrapped
                    @test er.err isa DivideError
                    @test er.file == filename && er.line == 14
                    @test [(sf.func, sf.line) for sf in er.st] == [(:firstcall, 1), (:f, 5)]
                    @test all(sf -> sf.file === Symbol(filename), er.st)
                end
            end

            @testset "helper-caught rethrow preserves outer origin" begin
                mktemp() do filename, _
                    res = report_text("""
                        firstcall() = throw(DivideError())
                        secondcall() = throw(DivideError())
                        function consume_rethrow()
                            try
                                rethrow()
                            catch
                            end
                        end
                        function f()
                            try
                                firstcall()
                            catch
                                consume_rethrow()
                                try
                                    secondcall()
                                catch
                                end
                                rethrow()
                            end
                        end
                        struct A <: f() end
                        """, filename)
                    er = res.res.toplevel_error_report
                    @test er isa ActualErrorWrapped
                    @test er.err isa DivideError
                    @test er.file == filename && er.line == 21
                    @test [(sf.func, sf.line) for sf in er.st] == [(:firstcall, 1), (:f, 11)]
                    @test all(sf -> sf.file === Symbol(filename), er.st)
                end
            end

            @testset "return from catch before frame reuse" begin
                mktemp() do filename, _
                    res = report_text("""
                        firstcall() = throw(DivideError())
                        secondcall() = throw(DivideError())
                        function swallow()
                            try
                                firstcall()
                            catch
                                return nothing
                            end
                        end
                        function f()
                            swallow()
                            secondcall()
                        end
                        struct A <: f() end
                        """, filename)
                    er = res.res.toplevel_error_report
                    @test er isa ActualErrorWrapped
                    @test er.err isa DivideError
                    @test er.file == filename && er.line == 14
                    @test [(sf.func, sf.line) for sf in er.st] == [(:secondcall, 2), (:f, 12)]
                    @test all(sf -> sf.file === Symbol(filename), er.st)
                end
            end

            @testset "finally" begin
                # an error passing through `finally` keeps its origin
                mktemp() do filename, _
                    res = report_text("""
                        firstcall() = throw(DivideError())  # L1
                        function f()
                            try
                                firstcall()                  # L4
                            finally
                                nothing
                            end
                        end
                        struct A <: f() end                  # L9
                        """, filename)
                    er = res.res.toplevel_error_report
                    @test er isa ActualErrorWrapped
                    @test er.err isa DivideError
                    @test er.file == filename && er.line == 9
                    @test [(sf.func, sf.line) for sf in er.st] == [(:firstcall, 1), (:f, 4)]
                    @test all(sf -> sf.file === Symbol(filename), er.st)
                end
                # a throw inside `finally` replaces the error
                mktemp() do filename, _
                    res = report_text("""
                        firstcall() = throw(DivideError())
                        function f()
                            try
                                firstcall()
                            finally
                                throw(ArgumentError("from finally"))  # L6
                            end
                        end
                        struct A <: f() end                           # L9
                        """, filename)
                    er = res.res.toplevel_error_report
                    @test er isa ActualErrorWrapped
                    @test er.err isa ArgumentError
                    @test er.file == filename && er.line == 9
                    @test [(sf.func, sf.line) for sf in er.st] == [(:f, 6)]
                end
                # the do-block resource pattern; closure names vary across Julia versions
                mktemp() do filename, _
                    res = report_text("""
                        firstcall() = throw(DivideError())  # L1
                        function withresource(g)
                            r = Ref(0)
                            try
                                return g(r)                  # L5
                            finally
                                r[] = -1
                            end
                        end
                        function f()
                            withresource() do r              # L11
                                firstcall()                  # L12
                            end
                        end
                        struct A <: f() end                  # L15
                        """, filename)
                    er = res.res.toplevel_error_report
                    @test er isa ActualErrorWrapped
                    @test er.err isa DivideError
                    @test er.file == filename && er.line == 15
                    st = [(sf.func, sf.line) for sf in er.st]
                    @test length(st) == 4
                    @test st[1] == (:firstcall, 1)
                    @test st[2][2] == 12
                    @test st[3] == (:withresource, 5)
                    @test st[4] == (:f, 11)
                    @test all(sf -> sf.file === Symbol(filename), er.st)
                end
            end
        end

        # frames of natively executed user code come before the interpreted frames
        mktemp() do filename, io
            res = report_text("""
                bad() = throw("native")           # L1
                run_native() = invokelatest(bad)  # L2
                struct A <: run_native() end      # L3
            """, filename)
            er = res.res.toplevel_error_report
            @test er isa ActualErrorWrapped
            @test er.err == "native"
            @test er.file == filename && er.line == 3
            @test er.st[1].func === :bad && er.st[1].line == 1
            @test er.st[end].func === :run_native && er.st[end].line == 2
        end

        # the native origin survives the handlers of interpreted callees, whose re-raise
        # replaces the native backtrace
        @testset "native origin through $kind" for (kind, handler) in (
                ("finally", "finally\n nothing"),
                ("rethrow", "catch\n rethrow()"),
            )
            mktemp() do filename, _
                res = report_text("""
                    nativebad() = throw(DivideError())              # L1
                    function f()
                        try
                            Core.eval(@__MODULE__, :(nativebad()))  # L4
                        $handler
                        end
                    end
                    struct A <: f() end
                    """, filename)
                er = res.res.toplevel_error_report
                @test er isa ActualErrorWrapped
                @test er.err isa DivideError
                st = [(sf.func, sf.line) for sf in er.st]
                @test st[1] == (:nativebad, 1)
                @test st[end] == (:f, 4)
                @test er.st[1].file === Symbol(filename)
                @test er.st[end].file === Symbol(filename)
            end
        end

        # callees of statements selected by `concretization_patterns` run natively, so
        # their errors carry native frames (which have an instruction pointer)
        mktemp() do filename, io
            res = report_text("""
                bad() = throw("native")  # L1
                struct A <: bad() end    # L2
            """, filename; concretization_patterns=[:x_])
            er = res.res.toplevel_error_report
            @test er isa ActualErrorWrapped
            @test er.err == "native"
            @test er.file == filename && er.line == 2
            sf = only(er.st)
            @test sf.func === :bad && sf.file === Symbol(filename) && sf.line == 1
            @test sf.pointer != 0
        end

        # `try`/`catch` in interpreted callees works as usual
        let res = @analyze_toplevel begin
                function guarded()
                    try
                        error("boom")
                    catch
                        return Integer
                    end
                end
                struct A <: guarded() end
            end
            @test isnothing(res.res.toplevel_error_report)
        end
    end
end

# JuliaInterpreter interprets the code passed to `Core.eval` from this feature on, so the
# timeout, error reports and definition analysis extend into `@eval`ed code
@testset "`Core.eval`ed code is interpreted" begin
    let res = report_text("@eval while true end\n"; concretization_timeout=0.1)
        report = res.res.toplevel_error_report
        @test report isa JET.ConcretizationTimeoutErrorReport
        @test any(sf -> sf.func === Symbol("top-level scope"), report.st)
    end
    let res = report_text("""
            @eval f(x::Int) = x + "a"
            g(x::Int) = x + "b"
            """; analyze_from_definitions=true)
        @test length(res.res.inference_error_reports) == 2
    end
    let context = gen_virtual_module()
        res = report_text("""
            @eval using Base.Iterators: flatten
            @eval import Base.Iterators
            struct A
                f::typeof(flatten)
                g::typeof(Iterators.flatten)
            end
            """; context, virtualize=false)
        @test isnothing(res.res.toplevel_error_report)
        @test (@invokelatest isdefinedglobal(context, :A))
    end
    let res = @analyze_toplevel begin
            function guarded()
                try
                    @eval error("boom")
                catch
                    return Integer
                end
            end
            struct B <: guarded() end
        end
        @test isnothing(res.res.toplevel_error_report)
    end
    mktemp() do filename, _
        res = report_text("""
            bad() = throw("in eval")                    # L1
            function h()
                Core.eval(@__MODULE__, :(bad()))        # L3
            end
            struct C <: h() end                         # L5
            """, filename)
        er = res.res.toplevel_error_report
        @test er isa ActualErrorWrapped
        @test er.err == "in eval"
        st = [(sf.func, sf.line) for sf in er.st]
        @test st[1] == (:bad, 1)
        @test any(sf -> sf.func === Symbol("top-level scope"), er.st)
        @test st[end] == (:h, 3)
    end
    mktempdir() do dir
        write(joinpath(dir, "included.jl"), "included_f() = 1\n")
        main = joinpath(dir, "main.jl")
        write(main, """
            @eval include("included.jl")
            struct D <: (included_f() == 1 ? Integer : Real) end
            """)
        res = report_file2(main)
        @test isnothing(res.res.toplevel_error_report)
        @test any(endswith("included.jl"), keys(res.res.analyzed_files))
    end
    # Module usages and `include`s in code evaluated into another module apply to it.
    let context = gen_virtual_module()
        res = report_text("""
            module M end
            @eval M using Base.Iterators: flatten
            struct E
                f::typeof(M.flatten)
            end
            """; context, virtualize=false)
        @test isnothing(res.res.toplevel_error_report)
        M = @invokelatest getglobal(context, :M)
        @test (@invokelatest isdefinedglobal(M, :flatten))
        @test !(@invokelatest isdefinedglobal(context, :flatten))
    end
    mktempdir() do dir
        write(joinpath(dir, "included_into.jl"), "included_g() = 2\n")
        main = joinpath(dir, "main.jl")
        write(main, """
            module M2 end
            Core.eval(M2, :(include("included_into.jl")))
            struct G <: (M2.included_g() == 2 ? Integer : Real) end
            """)
        res = report_file2(main)
        @test isnothing(res.res.toplevel_error_report)
    end
    # A failing module usage in evaluated code reaches the caller's `catch`.
    let res = @analyze_toplevel begin
            function guarded_using()
                try
                    @eval using JETNonexistentPackage
                catch
                    return Integer
                end
            end
            struct F <: guarded_using() end
        end
        @test isnothing(res.res.toplevel_error_report)
    end
    # Module expressions are evaluated as natively: each evaluation creates a fresh
    # module, runs its `__init__` and evaluates to the module.
    let context = gen_virtual_module()
        res = report_text("""
            @eval module EvalMod
                const initialized = Ref(false)
                __init__() = initialized[] = true
            end
            @eval const OldEvalMod = EvalMod
            evalmod() = @eval module EvalMod end
            struct H <: (evalmod() isa Module ? Integer : Real) end
            """; context, virtualize=false)
        @test isnothing(res.res.toplevel_error_report)
        old = @invokelatest getglobal(context, :OldEvalMod)
        new = @invokelatest getglobal(context, :EvalMod)
        @test old !== new
        @test (@invokelatest getglobal(old, :initialized))[]
        @test !(@invokelatest isdefinedglobal(new, :initialized))
        @test supertype(@invokelatest getglobal(context, :H)) === Integer
    end
    let res = report_text("""
            @eval module EvalInitError
                __init__() = error("init failed")
            end
            """)
        er = res.res.toplevel_error_report
        @test er isa ActualErrorWrapped
        @test er.err isa InitError && er.err.mod === :EvalInitError
        @test any(sf -> sf.func === :__init__, er.st)
    end
end

@testset "getglobal with abstract global variable" begin
    # nested module access will be resolved as a direct call of `getfield`
    let res = @analyze_toplevel begin
            module foo

            const bar = sum

            module baz

            using ..foo

            foo.bar("julia") # -> MethodErrorReports

            end # module bar

            end # module foo
        end

        @test isnothing(res.res.toplevel_error_report)
        test_sum_over_string(res)
    end

    let res = report_text("""
            module LatestWorldGetproperty

            const bar = sum

            module Inner

            using ..LatestWorldGetproperty

            let
                Core.@latestworld
                LatestWorldGetproperty.bar("julia")
            end

            end # module Inner

            end # module LatestWorldGetproperty
        """)
        @test isnothing(res.res.toplevel_error_report)
        test_sum_over_string(res)
    end

    # this should work even if the accessed variable is not constant
    let res = @analyze_toplevel begin
            module foo

            bar = sum

            module baz

            using ..foo

            foo.bar("julia") # -> MethodErrorReports

            end # module bar

            end # module foo
        end

        @test isnothing(res.res.toplevel_error_report)
        test_sum_over_string(res; broken=true)
    end

    let context = gen_virtual_module(@__MODULE__)
        Core.eval(context, :(module ExternalMutation
            bar = sum
            change() = (global bar = identity)
        end))
        Core.@latestworld

        res = report_text("""
            ExternalMutation.change()
            ExternalMutation.bar("julia")
        """; context=context, virtualize=false)
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end
end

@testset "docstrings" begin
    # can find errors within docstring generation
    let
        vmod, res = @analyze_toplevel2 begin
            """
                foo

            This is a invalid docstring for `$(foo)`,
            becuase `foo` is undefined at this point.
            """
            :(foo)
        end
        r = only(res.res.inference_error_reports)
        @test r isa UndefVarErrorReport
        @test r.var isa GlobalRef && r.var.name === :foo
    end

    # Julia 1.13 wraps documented definitions in `if true ... end`, which must neither
    # make them look conditional nor hide them from `concretization_patterns`
    let res = @analyze_toplevel begin
            "doc for x"
            x = 1
            "doc for getx"
            getx() = x
            getx()
        end
        @test isnothing(res.res.toplevel_error_report)
        # Ignore the unrelated false positive from Base.active_module().
        reports = filter(res.res.inference_error_reports) do r
            !is_global_undef_var(r, Base, :active_repl)
        end
        @test isempty(reports)
    end

    @testset "documented binding concretization" begin
        vmod, res = @analyze_toplevel2 concretization_patterns = [:(const foo = Dict())] begin
            "doc for foo"
            const foo = Dict()
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isconcrete(res, vmod, :foo)
        foo = @invokelatest vmod.foo
        @test foo isa Dict
        foo[:key] = 42
        @test foo[:key] == 42
    end

    @testset "macro-generated field documentation" begin
        vmod = gen_virtual_module()
        res = report_text(raw"""
            macro make_type()
                quote
                    if true
                        val = "field documentation"
                    end
                    Core.@__doc__ struct $(esc(:S))
                        "$val"
                        x
                    end
                end
            end
            "doc for S"
            @make_type
            """; context=vmod, virtualize=false, concretization_patterns=[:x_])
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
        @test isconcrete(res, vmod, :S)
        docs = @invokelatest Base.Docs.meta(vmod)
        doc = docs[Base.Docs.Binding(vmod, :S)].docs[Union{}]
        @test only(doc.text) == "doc for S"
        @test doc.data[:fields][:x] == "field documentation"
    end

    @testset "documented macros expand once" begin
        vmod, res = @analyze_toplevel2 concretization_patterns = [:x_] begin
            const outer_expansions = Ref(0)
            const inner_expansions = Ref(0)
            macro decorate(ex::Expr)
                outer_expansions[] += 1
                return esc(ex)
            end
            macro body()
                inner_expansions[] += 1
                return :(42)
            end
            "doc for f"
            @decorate f() = @body
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
        @test (@invokelatest vmod.outer_expansions[]) == 1
        @test (@invokelatest vmod.inner_expansions[]) == 1
        @test (@invokelatest vmod.f()) == 42
        docs = @invokelatest Base.Docs.meta(vmod)
        doc = docs[Base.Docs.Binding(vmod, :f)].docs[Tuple{}]
        @test only(doc.text) == "doc for f"
    end

    @testset "documented macro literals" begin
        vmod, res = @analyze_toplevel2 concretization_patterns = [:x_] begin
            "doc for owner"
            owner() = @__MODULE__
            "doc for mod"
            const mod = @__MODULE__
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
        @test (@invokelatest vmod.owner()) === vmod
        @test (@invokelatest vmod.mod) === vmod
    end

    @testset "documented macro returning nothing" begin
        vmod = gen_virtual_module()
        Core.eval(vmod, :(macro no_definition(); nothing; end))
        ex = Meta.parse("\"doc\"\n@no_definition")
        expanded = @invokelatest JET.macroexpand_doc(vmod, ex)
        expected = @invokelatest macroexpand(vmod, ex)
        @test expanded !== nothing
        @test expanded == expected
    end

    @testset "documentation-only method signature" begin
        vmod, res = @analyze_toplevel2 concretization_patterns = [:x_] begin
            const calls = Ref(0)
            f() = (calls[] += 1; nothing)
            "doc for f"
            f()
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
        @test (@invokelatest vmod.calls[]) == 0
        docs = @invokelatest Base.Docs.meta(vmod)
        doc = docs[Base.Docs.Binding(vmod, :f)].docs[Tuple{}]
        @test only(doc.text) == "doc for f"
    end

    @testset "undocumentable expression" begin
        res = report_text("""
            "doc"
            if true
                f() = 1
            end
            """, "undocumentable.jl")
        er = res.res.toplevel_error_report
        @test er isa ActualErrorWrapped
        @test er.err isa ErrorException
        @test startswith(er.err.msg, "cannot document the following expression")
        @test er.file == "undocumentable.jl" && er.line == 1
    end

    @testset "explicit `@doc`" begin
        # a definition documented by calling `@doc` is analyzed like one with a docstring
        for docmacro in ("@doc", "Core.@doc", "Base.@doc", "Base.Docs.@doc")
            res = report_text("""
                $docmacro "doc for x" x = 1
                $docmacro raw"doc for getx" getx() = x
                getx()
                """)
            @test isnothing(res.res.toplevel_error_report)
            reports = filter(res.res.inference_error_reports) do r
                !is_global_undef_var(r, Base, :active_repl)
            end
            @test isempty(reports)
        end
        let res = report_text("""
                import Core: @doc as @document
                @document "doc for x" x = 1
                @document "doc for getx" getx() = x
                getx()
                """)
            @test isnothing(res.res.toplevel_error_report)
            reports = filter(res.res.inference_error_reports) do r
                !is_global_undef_var(r, Base, :active_repl)
            end
            @test isempty(reports)
        end

        let (vmod, res) = @analyze_toplevel2 concretization_patterns = [:(const foo = Dict())] begin
                @doc "doc for foo" const foo = Dict()
            end
            @test isnothing(res.res.toplevel_error_report)
            @test isconcrete(res, vmod, :foo)
            @test (@invokelatest vmod.foo) isa Dict
        end

        let res = report_text("""
                @doc "doc" if true
                    f() = 1
                end
                """, "undocumentable.jl")
            er = res.res.toplevel_error_report
            @test er isa ActualErrorWrapped
            @test er.err isa ErrorException
            @test startswith(er.err.msg, "cannot document the following expression")
            @test er.file == "undocumentable.jl" && er.line == 1
        end

        # a macro that only shares the name is expanded as it is
        let res = report_text("""
                macro doc(str, ex)
                    return esc(ex)
                end
                @doc "not a docstring" f() = 1
                f()
                """)
            @test isnothing(res.res.toplevel_error_report)
            @test isempty(res.res.inference_error_reports)
        end
    end

    @testset "documented block from a macro" begin
        # Since Julia 1.13, `@doc` keeps the value of such a block in a hygienic global that
        # it assigns and reads in separate `if true ... end` wrappers
        res = report_text("""
            "doc for Documented"
            Base.@kwdef struct Documented
                x::Int = 1
            end
            Documented()
            """)
        @test isnothing(res.res.toplevel_error_report)
        reports = filter(res.res.inference_error_reports) do r
            !is_global_undef_var(r, Base, :active_repl)
        end
        @test isempty(reports)
    end

    @testset "documented module" begin
        # the docstring of a module is evaluated within the module
        let res = report_text("""
                \"\"\"
                \$(VAR)
                \"\"\"
                module Documented
                const VAR = 1
                end
                """, "documented_module.jl")
            @test isnothing(res.res.toplevel_error_report)
            reports = filter(res.res.inference_error_reports) do r
                !is_global_undef_var(r, Base, :active_repl)
            end
            @test isempty(reports)
        end
        let res = report_text("""
                const OUTER = 1
                \"\"\"
                \$(OUTER)
                \"\"\"
                module Documented
                end
                """, "documented_module.jl")
            @test isnothing(res.res.toplevel_error_report)
            r = only(filter(res.res.inference_error_reports) do r
                !is_global_undef_var(r, Base, :active_repl)
            end)
            @test is_global_undef_var(r, :OUTER)
            @test nameof(r.var.mod) === :Documented
            @test only(r.vst).line == 2
        end

        # the body is analyzed with its source locations
        let res = report_text("""
                \"\"\"
                docstring
                \"\"\"
                module Documented
                x = 1
                sin(undefined_var)
                end
                """, "documented_module.jl")
            @test isnothing(res.res.toplevel_error_report)
            r = only(filter(r -> is_global_undef_var(r, :undefined_var),
                            res.res.inference_error_reports))
            @test only(r.vst).line == 6
        end

        let vmod = gen_virtual_module()
            res = report_text("""
                "docstring"
                baremodule Documented
                f() = 1
                end
                """; context=vmod, virtualize=false, concretization_patterns=[:x_])
            @test isnothing(res.res.toplevel_error_report)
            Documented = @invokelatest vmod.Documented
            @test (@invokelatest Documented.f()) == 1
            @test @invokelatest isdefinedglobal(Documented, Symbol("@doc"))
            docs = @invokelatest Base.Docs.meta(Documented)
            doc = docs[Base.Docs.Binding(vmod, :Documented)].docs[Union{}]
            @test only(doc.text) == "docstring"
        end
    end
end

@testset "world age" begin
    let res = @analyze_toplevel concretization_patterns = [:(outer())] begin
            too_new_for_outer(::String) = 1
            function outer()
                @eval too_new_for_outer(::Int) = 2
                return too_new_for_outer(1)
            end
            outer()
        end
        @test !isnothing(res.res.toplevel_error_report)
        report = res.res.toplevel_error_report
        @test report isa ActualErrorWrapped
        @test report.err isa MethodError
    end

    # https://github.com/aviatesk/JET.jl/issues/104
    @test let res = @analyze_toplevel begin
            using Test
            @testset begin
                a = @inferred(ones(Int,ntuple(d->1,1)), ntuple(x->x+1,1))
            end
        end
        @test isnothing(res.res.toplevel_error_report)
        true
    end

    @test let res = @analyze_toplevel begin
            using Test
            @test_warn "foo" println(stderr, "foo")
        end
        @test isnothing(res.res.toplevel_error_report)
        true
    end
end

@testset "avoid too much bail out from `_virtual_process!`" begin
    let res = @analyze_toplevel begin
            sin′
        end
        @test !isempty(res.res.inference_error_reports)
    end

    let res = @analyze_toplevel begin
            s = nothing
            sin′
        end
        @test !isempty(res.res.inference_error_reports)
    end
end

const CONCRETIZATION_PATTERNS_FILE =
    normpath(pkgdir(JET), "test", "fixtures", "concretization_patterns.jl")

@testset "custom concretization pattern" begin
    # custom concretization pattern should work on AST level
    mktemp() do path, io
        res = @eval @analyze_toplevel begin
            const foo = (print($io, "written if concretized"); Dict()) # shouldn't be concretized by default
        end
        flush(io)
        @test isempty(read(path, String))
    end
    mktemp() do path, io
        res = @eval @analyze_toplevel concretization_patterns = [:(const foo = x_)] begin
            const foo = (print($io, "written if concretized"); Dict()) # now this will be forcibly concretized
        end
        flush(io)
        @test read(path, String) == "written if concretized"
    end

    # the analysis on `test/fixtures/concretization_patterns.jl` will produce inappropriate
    # top-level error report because of missing concretization
    let res = report_file2(CONCRETIZATION_PATTERNS_FILE)
        isexpected = !isnothing(res.res.toplevel_error_report)
        @test isexpected
        if isexpected
            report = res.res.toplevel_error_report
            # FIXME MissingConcretizationErrorReport support for macroexpansion
            # Don't pass `report` to `@test_broken` directly (see the `@foo` case above)
            ismissingconcretization = report isa MissingConcretizationErrorReport
            @test_broken ismissingconcretization
        end
    end

    # we can circumvent the issue by using the `concretization_patterns` configuration !
    let res = report_file2(CONCRETIZATION_PATTERNS_FILE;
                           concretization_patterns = [:(const GLOBAL_CODE_STORE = Dict())],
                           )
        @test isnothing(res.res.toplevel_error_report)
    end

    # we can specify whatever pattern `@capture` can accept
    let (vmod, res) = @analyze_toplevel2 begin
            foo() = rand((1,2,3))
            a = foo()
            b = foo()
        end concretization_patterns = [:x_] # means "concretize everything"
        @test isconcrete(res, vmod, :a)
        @test isconcrete(res, vmod, :b)
    end

    # `concretization_patterns` should "intuitively" work for code with documentations attached
    let (vmod, res) = @analyze_toplevel2 begin
            """
                foo

            This is a documentation for `foo`
            """
            const foo = Dict()
        end concretization_patterns = [:(const foo = Dict())]
        @test isconcrete(res, vmod, :foo)
    end
end

# whether the native code cache, i.e. the cache owned by `nothing`, has a `CodeInstance`
# for `mi`
function has_native_cache(mi::Core.MethodInstance)
    isdefined(mi, :cache) || return false
    ci = mi.cache
    while true
        ci.owner === nothing && return true
        isdefined(ci, :next) || return false
        ci = ci.next
    end
end

@testset "`precompile` calls are not compiled" begin
    vmod, res = @analyze_toplevel2 begin
        f(x::Int) = x
        precompile(f, (Int,))
    end concretization_patterns = [:x_]
    @test isnothing(res.res.toplevel_error_report)
    f = @invokelatest vmod.f
    @test !has_native_cache(Base.method_instance(f, (Int,)))
end

@testset "`precompile` with an explicit method" begin
    let (vmod, res) = @analyze_toplevel2 begin
            f(x::Number) = x
            f(x::Int) = x + 1
            m = which(f, (Number,))
            @assert precompile(f, (Int,), m)
            @assert precompile(Tuple{typeof(f), Int}, m)
        end concretization_patterns = [:x_]
        @test isnothing(res.res.toplevel_error_report)
        f = @invokelatest vmod.f
        m = @invokelatest vmod.m
        mi = CC.specialize_method(m, Tuple{typeof(f),Int}, Core.svec())
        @test !has_native_cache(mi)
    end

    @testset "$call" for call in (
            "precompile(f, (String,), m)",
            "precompile(Tuple{typeof(f), String}, m)",
            "precompile(Int, m)",
            "precompile(f, (Int[],), m)")
        res = report_text("""
            f(x::Int) = x
            m = which(f, (Int,))
            $call
            """; concretization_patterns=[:x_], toplevel_logger=nothing)
        report = res.res.toplevel_error_report
        @test report isa ActualErrorWrapped
        if report isa ActualErrorWrapped
            @test report.err isa TypeError
        end
    end
end

@testset "`collect_toplevel_signature!`" begin
    res = @analyze_toplevel analyze_from_definitions=false begin
        foo() = return
        bar(a) = return a
        baz(a) = return a
        baz(a::Int) = return a
        qux(a::T) where T<:Integer = return a
    end
    @test isempty(res.res.signature_infos)

    vmod, res = @analyze_toplevel2 analyze_from_definitions=true begin
        foo() = return
        bar(a) = return a
        baz(a) = return a
        baz(a::Int) = return a
        qux(a::T) where T<:Integer = return a
    end
    @test !isempty(res.res.signature_infos)
    foo = @invokelatest vmod.foo
    bar = @invokelatest vmod.bar
    baz = @invokelatest vmod.baz
    qux = @invokelatest vmod.qux
    @test any(res.res.signature_infos) do (; tt)
        tt === Tuple{typeof(foo)}
    end
    @test any(res.res.signature_infos) do (; tt)
        tt === Tuple{typeof(bar),Any}
    end
    @test any(res.res.signature_infos) do (; tt)
        tt === Tuple{typeof(baz),Any}
    end
    @test any(res.res.signature_infos) do (; tt)
        tt === Tuple{typeof(baz),Int}
    end
    @test any(res.res.signature_infos) do (; tt)
        tt <: Tuple{typeof(qux),Integer} # `Tuple{typeof(qux),TypeVar}`
    end

    vmod, res = @analyze_toplevel2 analyze_from_definitions=true begin
        # borrowed from LinearAlgebra's definition
        struct Diagonal{T,V<:AbstractVector{T}} <: AbstractMatrix{T}
            diag::V
        end
        function issue474(out::Vector{Diagonal{T, V}}, A::Diagonal{T, V}, k::Integer;
                          caches = nothing) where {T <: Number, V <: AbstractVector{T}}
            nothing
        end
    end
    @test !isempty(res.res.signature_infos)
    @test all(res.res.signature_infos) do (; tt)
        !Base.has_free_typevars(tt)
    end
end

@testset "signature locations" begin
    res = suppress_stderr() do
        report_text("""
            f() = 1

            function g(x)
                x
            end
            for i in 1:2
                @eval h() = \$i
            end
            """, "signature-locations.jl"; analyze_from_definitions=true)
    end
    @test [linenode.line for (; linenode) in res.res.signature_infos] == [1, 3, 7, 7]
    @test all(res.res.signature_infos) do (; linenode)
        linenode.file === Symbol("signature-locations.jl")
    end
end

@testset "failed method definition signatures" begin
    @testset "caught: $analyze_from_definitions" for analyze_from_definitions in (true, false, :g, :f)
        context = gen_virtual_module()
        res = report_text("""
            @eval begin
                try
                    f(x::Union{}) = x
                catch
                end
                g(x::Int) = undefined_after_catch
            end
            """; context, virtualize=false, analyze_from_definitions)
        @test isnothing(res.res.toplevel_error_report)
        @test (@invokelatest isdefinedglobal(context, :g))
        should_analyze_g = analyze_from_definitions === true || analyze_from_definitions === :g
        @test length(res.res.signature_infos) == (should_analyze_g ? 1 : 0)
        if should_analyze_g
            @test is_global_undef_var(only(res.res.inference_error_reports), :undefined_after_catch)
        else
            @test isempty(res.res.inference_error_reports)
        end
    end
    let res = report_text("@eval f(x::Union{}) = x"; analyze_from_definitions=true)
        report = res.res.toplevel_error_report
        @test report isa ActualErrorWrapped
        @test report.err isa ErrorException
        @test isempty(res.res.signature_infos)
    end
end

@testset "`analyze_from_definitions=true`" begin
    let res = @analyze_toplevel analyze_from_definitions=false begin
            foo() = return undefvar
        end
        @test isempty(res.res.inference_error_reports)

        res = @analyze_toplevel analyze_from_definitions=true begin
            foo() = return undefvar
        end
        @test !isempty(res.res.inference_error_reports)
        let r = only(res.res.inference_error_reports)
            @test is_global_undef_var(r, :undefvar)
        end
    end

    # COMBAK use different aggregation policy for "user-script" analysis ?
    let res = @analyze_toplevel analyze_from_definitions=true begin
            foo(a) = b # typo
            bar() = foo("julia")
        end
        @test length(res.res.inference_error_reports) ≥ 1
        @test_broken any(res.res.inference_error_reports) do r # report analyzed from `foo`
            is_global_undef_var(r, :b) && length(r.vst) == 1
        end &&       any(res.res.inference_error_reports) do r # report analyzed from `bar`
            is_global_undef_var(r, :b) && length(r.vst) == 2
        end
    end

    let res = @analyze_toplevel analyze_from_definitions=true begin
            foo(a) = sum(a)
            bar() = foo("julia")
        end
        test_sum_over_string(res)
    end

    # avoid error report from branching on the return value of uninferred comparison operator calls
    # https://github.com/aviatesk/JET.jl/issues/542
    let res = @analyze_toplevel analyze_from_definitions=true ignore_missing_comparison=true begin
            struct Issue542 end
            isa542(x) = x == Issue542() ? true : false
        end
        @test isempty(res.res.inference_error_reports)
    end
    let res = @analyze_toplevel analyze_from_definitions=true ignore_missing_comparison=true begin
            struct Issue542; x; end
            isa542(x) = x in (Issue542, Issue542) ? true : false
        end
        @test isempty(res.res.inference_error_reports)
    end
    # xref: https://github.com/JuliaGraphs/Graphs.jl/pull/249#issuecomment-1605290837
    let res = @analyze_toplevel analyze_from_definitions=true ignore_missing_comparison=true begin
            f(a::Vector{T}, b::Vector{T}) where T<:Integer = a == b ? true : false
        end
        # This also tests JuliaLang/julia#64108: `typeof(::Memory{T})` is inferred as a
        # `Type{Memory{T}}` that is not a `DataType` since JuliaLang/julia#62263, for which
        # `supertype(::UnionAll)` would otherwise be analyzed and reported
        @test isempty(res.res.inference_error_reports)
    end
    # make sure we get the error report from the interactive entry
    let res = report_call((Any, Nothing)) do x, y
            x == y ? true : false
        end
        @test isa(only(get_reports_with_test(res)), NonBooleanCondErrorReport)
    end

    # https://github.com/aviatesk/JET.jl/issues/426
    let res = @analyze_toplevel analyze_from_definitions=true begin
            function f1(func, x::String)
                return 1 + x
            end

            function f2(x::String)
                return 1 + x
            end
        end
        reports = res.res.inference_error_reports
        @test length(reports) == 2
        @test all(r->isa(r,MethodErrorReport), reports)
    end

    # avoid unassigned keyword argument error from top-level definition analysis
    # https://github.com/aviatesk/JET.jl/issues/487
    let res = @analyze_toplevel analyze_from_definitions=true ignore_throws=true begin
            struct Bar
                x
            end
            Bar(; x) = Bar(x)
        end
        @test isempty(res.res.inference_error_reports)
    end

    # avoid error report from methods that are written to throw
    # https://github.com/aviatesk/JET.jl/issues/477
    let res = @analyze_toplevel analyze_from_definitions=true ignore_throws=true begin
            function foo end
            @noinline foo(::T) where T = error(lazy"`foo(::$T)` is not implemented")
        end
        @test isempty(res.res.inference_error_reports)
    end
end

@testset "`analyze_from_definitions=name::Symbol`" begin
    let res = @analyze_toplevel analyze_from_definitions=:entryfunc begin
            entryfunc() = undefvar
        end
        let r = only(res.res.inference_error_reports)
            @test is_global_undef_var(r, :undefvar)
        end
    end
    # test used together with `@main`
    @static if isdefined(@__MODULE__, Symbol("@main"))
    let res = @analyze_toplevel analyze_from_definitions=:main begin
            (@main)(args) = println("hello main: ", join(undefvar))
        end
        let r = only(res.res.inference_error_reports)
            @test is_global_undef_var(r, :undefvar)
        end
    end
    let res = @analyze_toplevel analyze_from_definitions=:main begin
            module SomeApp
            export main
            (@main)(args) = println("hello main: ", join(undefvar))
            end
            using .SomeApp
        end
        let r = only(res.res.inference_error_reports)
            @test is_global_undef_var(r, :undefvar)
        end
    end
    end # @static if
end

mutable struct ConcretizationDelayLogger <: IO
    delayed::Bool
end
function Base.unsafe_write(io::ConcretizationDelayLogger, p::Ptr{UInt8}, n::UInt)
    if occursin("concretization plan", unsafe_string(p, n))
        sleep(2.0)
        io.delayed = true
    end
    return n
end

function deprecation_flags(mod::Module, name::Symbol)
    kind = Base.lookup_binding_partition(Base.get_world_counter(), GlobalRef(mod, name)).kind
    return (kind & Base.PARTITION_FLAG_DEPRECATED ≠ 0, kind & Base.PARTITION_FLAG_DEPWARN ≠ 0)
end

@testset "top-level statement selection" begin
    # simplest example
    let # global function
        vmod, res = @analyze_toplevel2 begin
            foo() = return # should be concretized
        end
        @test isconcrete(res, vmod, :foo)

        # inner function
        vmod, res = @analyze_toplevel2 analyze_from_definitions=true let
            foo(a) = a # should be concretized, and its signature should have been collected
        end
        @test length(res.res.signature_infos) == 1
    end

    # simple negative case test, which checks we do NOT select statements not involved with any definition
    # this particular example is adapted from https://en.wikipedia.org/wiki/Program_slicing
    let src = @src let
            N = 10
            s = 0
            product = 1 # should NOT be selected
            w = 7
            for i in 1:N
                s += i + w
                product *= i # should NOT be selected
            end
            write(product) # should NOT be selected
        end
        slotid = findfirst(n::Symbol->n===:s, src.slotnames)::Int
        slice = JET.select_statements(@__MODULE__, src, Core.SlotNumber(slotid))

        found_N = found_sum = found_product = found_w = found_write = false
        for (i, stmt) in enumerate(src.code)
            if JET.isexpr(stmt, :(=))
                lhs, rhs = stmt.args
                if isa(lhs, Core.SlotNumber)
                    if src.slotnames[lhs.id] === :w
                        found_w = true
                        @test slice[i]
                    elseif src.slotnames[lhs.id] === :s
                        found_sum = true
                        @test slice[i]
                    elseif src.slotnames[lhs.id] === :N
                        found_N = true
                        @test slice[i]
                    elseif src.slotnames[lhs.id] === :product
                        found_product = true
                        @test !slice[i]
                    end
                end
            elseif JET.@capture(stmt, write(x_))
                found_write = true
                @test !slice[i]
            elseif (JET.isexpr(stmt, :call) && (arg1 = stmt.args[1]; arg1 isa Core.SSAValue) &&
                    let stmt′ = src.code[arg1.id]
                        stmt′ === :write || (stmt′ isa GlobalRef && stmt′.name === :write)
                    end)
                found_write = true
                @test !slice[i]
            end
        end
        @test found_N; @test found_sum; @test found_product; @test found_w; @test found_write
    end
    let s = mktemp() do path, io # high level test
            redirect_stdout(io) do
                vmod, res = @analyze_toplevel2 let
                    N = 10
                    s = 0
                    product = 1 # should NOT be selected
                    w = 7
                    for i in 1:N
                        s += i + w
                        product *= i # should NOT be selected
                    end
                    @eval global getsum() = $s # concretization is forced
                    println("This should not be printed: ", product) # should NOT be selected
                end
                @test isnothing(res.res.toplevel_error_report)
                @test isconcrete(res, vmod, :getsum)
            end
            flush(io)
            read(path, String)
        end
        @test isempty(s)
    end

    # the code after a `try` block whose `EnterNode` is selected runs outside its scope
    let (vmod, res) = @analyze_toplevel2 begin
            begin # a single top-level statement, so that `sv` gets concretized
                sv = Base.ScopedValues.ScopedValue(0)
                Base.ScopedValues.@with sv => 1 begin
                    global inside() = 1
                end
                @eval outside() = $(sv[])
            end
        end
        @test isnothing(res.res.toplevel_error_report)
        @test isconcrete(res, vmod, :inside)
        @test isconcrete(res, vmod, :outside)
        @test @invokelatest(vmod.outside()) == 0
    end

    @testset "untyped global declarations" begin
        isdecl(stmt, stmts) = JET.isexpr(stmt, :globaldecl, 1) ||
            JET.is_known_call(stmt, :declare_global, stmts)

        # declarations under control flow are materialized, hoisted ones are selected
        let mod = Module()
            Core.eval(mod, :(global nums::Vector{String}))
            src = only(Meta.lower(mod, quote
                while true
                    global nums = String[]
                end
            end).args)::CodeInfo
            plan = JET.ConcretizationPlan()
            JET.select_statements!(plan, mod, src)
            cfg = JET.CC.compute_basic_blocks(src.code)
            postdomtree = JET.CC.construct_postdomtree(cfg.blocks)
            unconditional(i) = JET.CC.postdominates(postdomtree, JET.CC.block_for_inst(cfg, i), 1)
            found_decl = found_latestworld = false
            for (i, stmt) in enumerate(src.code)
                if isdecl(stmt, src.code)
                    found_decl = true
                    @test plan.selected[i] == unconditional(i)
                    @test plan.materialized[i] == !unconditional(i)
                elseif JET.islatestworld(stmt)
                    found_latestworld = true
                    @test plan.selected[i] == unconditional(i)
                    @test plan.materialized[i] == !unconditional(i)
                elseif stmt isa Core.GotoNode || stmt isa Core.GotoIfNot
                    @test !plan.concretized[i]
                end
            end
            @test found_decl
            @test found_latestworld
            @test !any(i -> plan.selected[i] && !unconditional(i), eachindex(src.code))
        end
        @analyze_toplevel begin # this should terminate
            global nums::Vector{String}
            while true
                global nums = String[]
            end
        end
        let (vmod, res) = @analyze_toplevel2 begin # this should terminate
                while true
                    global nums = String[]
                end
            end
            @test isnothing(res.res.toplevel_error_report)
            gr = GlobalRef(vmod, :nums)
            partition = Base.lookup_binding_partition(Base.get_world_counter(), gr)
            @test Base.binding_kind(partition) != Base.PARTITION_KIND_GUARD
        end
        let res = report_text("""
            begin
                global nums::Vector{String}
                while true
                    global nums = String[]
                end
            end
            """, "declared_in_block.jl")
            @test isnothing(res.res.toplevel_error_report)
        end

        # the enclosing condition is not concretized for the declaration
        let mod = Module()
            Core.eval(mod, :(global s::Vector{Int}))
            src = only(Meta.lower(mod, quote
                if rand(Bool)
                    global s = rand(Int, 10)
                end
            end).args)::CodeInfo
            plan = JET.ConcretizationPlan()
            JET.select_statements!(plan, mod, src)
            @test !any(plan.selected)
            @test any(eachindex(src.code)) do i
                plan.materialized[i] && isdecl(src.code[i], src.code)
            end
        end
        let res = @analyze_toplevel begin
                global s::Vector{Int} = Int[]
                n = 3
                if n > 2
                    global s = rand(Int, 10)
                end
            end
            @test isnothing(res.res.toplevel_error_report)
        end
        let res = @analyze_toplevel begin
                xs = [1, 2, 3]
                for x in xs
                    global acc = x
                end
            end
            @test isnothing(res.res.toplevel_error_report)
        end
        # the weak form leaves a later typed declaration intact
        let res = @analyze_toplevel begin
                n = 1
                if n > 2
                    global x = 1
                end
                global x::Int
            end
            @test isnothing(res.res.toplevel_error_report)
        end

        # unconditional and typed declarations keep the concrete processing
        let mod = Module()
            src = only(Meta.lower(mod, :(global value = 1)).args)::CodeInfo
            slice = JET.select_statements(mod, src)
            idxs = findall(stmt -> isdecl(stmt, src.code), src.code)
            @test !isempty(idxs)
            @test all(slice[idxs])
        end
        let res = @analyze_toplevel begin
                global x
                x = 1
                global x::Int # errors: `x` is already a global
            end
            @test !isnothing(res.res.toplevel_error_report)
        end
        let mod = Module()
            Core.eval(mod, :(global value::Int))
            src = only(Meta.lower(mod, :(global value::String)).args)::CodeInfo
            slice = JET.select_statements(mod, src)
            idx = findfirst(src.code) do stmt
                return JET.isexpr(stmt, :globaldecl, 2) ||
                    (JET.is_known_call(stmt, :declare_global, src.code) &&
                     length(stmt.args) == 5)
            end
            @test idx isa Int
            idx isa Int && @test slice[idx]
        end
    end

    @testset "concretization timeout" begin
        @test JET.ToplevelConfig().concretization_timeout == 10.0

        @testset "preparation time is excluded" begin
            logger = ConcretizationDelayLogger(false)
            context = gen_virtual_module()
            config = JET.ToplevelConfig(; context, virtualize=false,
                concretization_timeout=1.0,
                toplevel_logger=IOContext(logger, :JET_LOGGER_LEVEL=>1))
            interp = JETConcreteInterpreter(JETAnalyzer())
            # Use the current world so the test logger's IO method is visible.
            res = JET.virtual_process(interp, "f() = nothing", "top-level", config)
            @test logger.delayed
            @test isnothing(res.toplevel_error_report)
            @test (@invokelatest isdefinedglobal(context, :f))
        end

        # Finite loops terminate even if the timeout does not work.
        let res = @analyze_toplevel concretization_timeout=0.1 begin
                for i in 1:3
                    @eval begin
                        sleep(0.2)
                        f(::Val{$i}) = $i
                    end
                end
            end
            report = res.res.toplevel_error_report
            @test report isa JET.ConcretizationTimeoutErrorReport
            @test report.timeout == 0.1
            msg = @invokelatest sprint(JET.print_report, report)
            @test occursin("concretization_timeout", msg)
        end
        # loops that terminate within the timeout are unaffected
        let (vmod, res) = @analyze_toplevel2 begin
                for i in 1:3
                    @eval g(::Val{$i}) = $i
                end
            end
            @test isnothing(res.res.toplevel_error_report)
            g = @invokelatest getglobal(vmod, :g)
            @test length(methods(g)) == 3
        end
        @testset "runtime still times out" for concretization_patterns in (Any[], [:x_])
            res = report_text("""
                begin
                    @eval sleep(0.2)
                    @eval h() = 1
                end
                """; concretization_timeout=0.1, concretization_patterns)
            report = res.res.toplevel_error_report
            @test report isa JET.ConcretizationTimeoutErrorReport
            msg = sprint(JET.print_report, report)
            if isempty(concretization_patterns)
                # the code passed to `Core.eval` is interpreted, so the timeout stops `sleep`
                @test any(sf -> sf.func === :sleep, report.st)
                @test any(sf -> sf.func === Symbol("top-level scope"), report.st)
                @test occursin("Stacktrace:", msg)
            else
                @test isempty(report.st) # stopped in the top-level frame itself
                @test !occursin("Stacktrace:", msg)
                @test sprint(JET.print_report, report; context=:markdown_rendering=>true) == msg
            end
        end
        # The time spent in `include`d files does not count: each included statement stays
        # within the timeout, while the included file as a whole exceeds it.
        mktempdir() do dir
            write(joinpath(dir, "included.jl"), "@eval sleep(0.6)\n@eval sleep(0.6)\n")
            main = joinpath(dir, "main.jl")
            write(main, """
                for i in 1:2
                    i == 1 && include("included.jl")
                end
                """)
            res = report_file2(main; concretization_timeout = 1.0)
            @test isnothing(res.res.toplevel_error_report)
        end
        # The statement's own runtime still counts after the pause for an `include`.
        mktempdir() do dir
            write(joinpath(dir, "included.jl"), "@eval sleep(0.6)\n@eval sleep(0.6)\n")
            main = joinpath(dir, "main.jl")
            write(main, """
                for i in 1:1
                    include("included.jl")
                    @eval sleep(1.2)
                    @eval finished = true
                end
                """)
            context = gen_virtual_module()
            res = report_file2(main; context, virtualize=false, concretization_timeout=1.0)
            report = res.res.toplevel_error_report
            @test report isa JET.ConcretizationTimeoutErrorReport
            @test report.file == main
            @test !(@invokelatest isdefinedglobal(context, :finished))
        end
        @testset "loops inside callees are stopped" begin
            context = gen_virtual_module()
            # The loop body makes no calls, so the timeout always fires in `spin` itself;
            # otherwise the interpreted frames of callees such as `+` would lead the stack.
            res = report_text("""
                function spin()
                    while true
                    end
                end
                drive() = spin()
                struct A <: drive() end
                """; context, virtualize=false, concretization_timeout=0.1)
            report = res.res.toplevel_error_report
            @test report isa JET.ConcretizationTimeoutErrorReport
            @test report.line == 6
            @test !(@invokelatest isdefinedglobal(context, :A))
            # the report shows the interpreted calls that were running, innermost first
            @test length(report.st) == 2
            @test report.st[1].func === :spin && 2 ≤ report.st[1].line ≤ 3
            @test report.st[2].func === :drive && report.st[2].line == 5
            msg = sprint(JET.print_report, report)
            @test occursin("spin()", msg)
            @test occursin(r"raise `concretization_timeout`\.\s+Stacktrace:", msg)
            @test !occursin("```", msg)
            msg_md = sprint(JET.print_report, report; context=:markdown_rendering=>true)
            @test occursin("raise `concretization_timeout`.\n\n```\nStacktrace:", msg_md)
            @test endswith(msg_md, "\n```\n")
        end
        @testset "the timeout bypasses `try`/`catch` in callees" begin
            context = gen_virtual_module()
            res = report_text("""
                function spin_guarded()
                    try
                        while true end
                    catch
                        return :caught
                    end
                end
                struct B <: spin_guarded() end
                """; context, virtualize=false, concretization_timeout=0.1)
            report = res.res.toplevel_error_report
            @test report isa JET.ConcretizationTimeoutErrorReport
            @test only(report.st).func === :spin_guarded
            @test !(@invokelatest isdefinedglobal(context, :B))
        end
        @testset "code selected by `concretization_patterns` runs natively" begin
            context = gen_virtual_module()
            # interpreting this loop would take far longer than the timeout
            res = report_text("""
                function fillup!(v)
                    for i in 1:100_000
                        push!(v, i)
                    end
                    return v
                end
                const V = fillup!(Int[])
                """; context, virtualize=false, concretization_timeout=1.0,
                concretization_patterns=[:(const V = fillup!(Int[]))])
            @test isnothing(res.res.toplevel_error_report)
            @test length(@invokelatest getglobal(context, :V)) == 100_000
        end
        @test_throws ArgumentError JET.ToplevelConfig(; concretization_timeout=0)
    end

    # A more complex test case (xref: https://github.com/JuliaDebug/LoweredCodeUtils.jl/pull/99#issuecomment-2236373067)
    # This test case might seem simple at first glance, but note that `x2` and `a2` are
    # defined at the top level (because of the `begin` at the top).
    # Since global variable type declarations have been allowed since v1.10,
    # a conditional branch that includes `Core.get_binding_type` is generated for
    # these simple global variable assignments.
    # Specifically, the code is lowered into something like this:
    #     1      1: conditional branching based on `x2`'s binding type
    #     │╲
    #     │ ╲
    #     │  ╲   2: goto block for the case when no conversion is required for the value of `x2`
    #     2   3  3: fall-through block for the case when a conversion is required for the value of `x2`
    #     │  ╱
    #     │ ╱
    #     │╱
    #     4      4: assignment to `x2`, **and**
    #     │╲        conditional branching based on `a2`'s binding type
    #     │ ╲
    #     │  ╲   5: goto block for the case when no conversion is required for the value of `a2`
    #     5   6  6: fall-through block for the case when a conversion is required for the value of `a2`
    #     │  ╱
    #     │ ╱
    #     │╱
    #     7      7: assignment to `a2`
    # What's important to note here is that since there's an assignment to `a2`,
    # concretization of the blocks 4-6 is necessary. However, at the same time we also want
    # to skip concretizing the blocks 1-3.
    let src = @src begin
            x2 = 5
            a2 = 1
        end
        slice = JET.select_statements(@__MODULE__, src, :a2)

        found_a2 = found_a2_get_binding_type = found_x2 = found_x2_get_binding_type = false
        for (i, stmt) in enumerate(src.code)
            if (JET.@capture(stmt, f_(_, :a2, _)) &&
                f isa GlobalRef && f.name === :setglobal!)
                found_a2 = true
                @test slice[i]
            elseif (JET.@capture(stmt, f_(_, :x2, _)) &&
                    f isa GlobalRef && f.name === :setglobal!)
                found_x2 = true
                @test !slice[i] # this is easy to meet
            elseif (JET.@capture(stmt, f_(_, :a2)) &&
                    f isa GlobalRef && f.name === :get_binding_type)
                found_a2_get_binding_type = true
                @test slice[i]
            elseif (JET.@capture(stmt, f_(_, :x2)) &&
                    f isa GlobalRef && f.name === :get_binding_type)
                found_x2_get_binding_type = true
                @test !slice[i] # this is difficult to meet
            end
        end
        @test found_a2; @test found_a2_get_binding_type; @test found_x2; @test found_x2_get_binding_type
    end
    let src = @src begin
            cond = true
            if cond
                x = 1
                y = 1
            else
                x = 2
                y = 2
            end
        end
        slice = JET.select_statements(@__MODULE__, src, :x)

        found_cond = found_cond_get_binding_type = false
        found_x = found_x_get_binding_type = found_y = found_y_get_binding_type = 0
        for (i, stmt) in enumerate(src.code)
            if (JET.@capture(stmt, f_(_, :cond, _)) &&
                f isa GlobalRef && f.name === :setglobal!)
                found_cond = true
                @test slice[i]
            elseif (JET.@capture(stmt, f_(_, :x, _)) &&
                    f isa GlobalRef && f.name === :setglobal!)
                found_x += 1
                @test slice[i]
            elseif (JET.@capture(stmt, f_(_, :y, _)) &&
                    f isa GlobalRef && f.name === :setglobal!)
                found_y += 1
                @test !slice[i]
            elseif (JET.@capture(stmt, f_(_, :cond)) &&
                    f isa GlobalRef && f.name === :get_binding_type)
                found_cond_get_binding_type = true
                @test slice[i]
            elseif (JET.@capture(stmt, f_(_, :x)) &&
                    f isa GlobalRef && f.name === :get_binding_type)
                found_x_get_binding_type += 1
                @test slice[i]
            elseif (JET.@capture(stmt, f_(_, :y)) &&
                    f isa GlobalRef && f.name === :get_binding_type)
                found_y_get_binding_type += 1
                @test !slice[i]
            end
        end
        @test found_cond; @test found_cond_get_binding_type
        @test found_x == found_x_get_binding_type == found_y == found_y_get_binding_type == 2
    end

    @testset "captured variables" begin
        let (vmod, res) = @analyze_toplevel2 begin
                begin
                    s = join(rand(Char, 100))
                    foo() = return s
                end
            end
            @test isconcrete(res, vmod, :foo)
            @test isabstract(res, vmod, :s)
        end

        # captured variables for global functions
        let # XXX `s` below aren't necessarily concretized, but concretization of `foo` requires
            # it (since `s` will be embedded into `foo`'s body wrapped in `QuoteNode`)
            # and thus we can't abstract it away as far as we depend on JuliaInterpreter ...
            vmod, res = @analyze_toplevel2 let
                s = "julia"
                global foo() = return s
            end
            @test isconcrete(res, vmod, :foo)

            vmod, res = @analyze_toplevel2 let
                s = undefvar # actual top-level error is better not to happen here
                global foo() = return s
            end
            @test_broken isnothing(res.res.toplevel_error_report)

            # more realistic example
            vmod, res = @analyze_toplevel2 let s = sprint(showerror, DivideError())
                global errmsg(s = s) = string("error: ", s)
            end
            @test isconcrete(res, vmod, :errmsg)
            @test isnothing(res.res.toplevel_error_report)
        end
    end

    @testset "conditional control flow" begin
        # ignore last statement of a definition block if possible
        let
            vmod, res = @analyze_toplevel2 if true # force multiple blocks
                foo() = return
                throw("foo")
            end
            @test isconcrete(res, vmod, :foo)
            @test isempty(res.res.signature_infos)
        end
    end

    # NOTE here we test "try/catch"-involved control flow in a fine-grained level
    # we want to enrich this test suite as much as possible since this control flow often
    # appears in test files with the test macros, while we will do the e2e level tests
    # with those macros
    @testset "try/catch control flow" begin
        # https://github.com/aviatesk/JET.jl/issues/150
        let res = @analyze_toplevel analyze_from_definitions=true try
                foo(a) = sum(a) # essentially same as inner function, should be concretized
                foo("julia") # shouldn't be concretized
            catch err
                err
            end

            @test isnothing(res.res.toplevel_error_report)
            @test length(res.res.signature_infos) == 1
            test_sum_over_string(res)
        end

        # captured variables within a try clause
        let res = @analyze_toplevel analyze_from_definitions=true try
                s = "julia"
                foo(f) = f(s) # should be concretized
                foo(sum) # shouldn't be concretized
            catch err
                err
            end

            @test isnothing(res.res.toplevel_error_report)
            @test length(res.res.signature_infos) == 1
            test_sum_over_string(res)
        end

    end

    @testset "top-level `eval` statement" begin
        let
            vmod, res = @analyze_toplevel2 let
                sym = :foo
                @eval $sym() = :foo # should be concretized
            end
            @test isconcrete(res, vmod, :foo)
        end
    end

    @testset "`Base.deprecate` calls" begin
        let (vmod, res) = @analyze_toplevel2 begin
                const new = 1
                Base.@deprecate_binding old new
                Base.@deprecate_moved moved SomePkg
                const x = 1
                Base.deprecate(@__MODULE__, :x)
                using Base: deprecate
                const y = 1
                deprecate(@__MODULE__, :y, 2)
            end
            @test isnothing(res.res.toplevel_error_report)
            @test deprecation_flags(vmod, :old) == (true, true)
            @test (@invokelatest getglobal(vmod, :_dep_message_old)) == ", use new instead."
            @test deprecation_flags(vmod, :moved) == (true, false)
            @test deprecation_flags(vmod, :x) == (true, true)
            @test deprecation_flags(vmod, :y) == (true, false)
        end

        # the binding is flagged, but its non-constant assignment is not concretized
        let (vmod, res) = @analyze_toplevel2 begin
                global gnew = 2
                Base.@deprecate_binding gold gnew true nothing false
            end
            @test isnothing(res.res.toplevel_error_report)
            @test deprecation_flags(vmod, :gold) == (true, true)
            @test !(@invokelatest isdefinedglobal(vmod, :gold))
        end
        # and the binding is still known to be assigned
        let res = @analyze_toplevel begin
                global gnew = 2
                Base.@deprecate_binding gold gnew true nothing false
                println(gold)
            end
            @test isnothing(res.res.toplevel_error_report)
            @test isempty(res.res.inference_error_reports)
        end

        # only `Base.deprecate` on the module being analyzed is selected
        let mod = Module()
            Core.eval(mod, :(deprecate(m::Module, s::Symbol) = nothing))
            Core.eval(mod, :(module Fake
                deprecate(m::Module, s::Symbol) = nothing
            end))
            src = only(Meta.lower(mod, :(Base.deprecate($mod, :x))).args)::CodeInfo
            @test any(JET.select_statements(mod, src))
            for ex in (:(deprecate($mod, :x)), :(Fake.deprecate($mod, :x)),
                       :(Base.deprecate(Fake, :x)))
                src = only(Meta.lower(mod, ex).args)::CodeInfo
                @test !any(JET.select_statements(mod, src))
            end
        end
    end

    @testset "toplevel definitions involved within a loop" begin
        let
            vmod, res = @analyze_toplevel2 begin
                # these definitions should be concretized
                for fname in (:foo, :bar, :baz)
                    @eval begin
                        @inline ($(Symbol("is", fname)))(a) = a === $(QuoteNode(fname))
                    end
                end
            end

            @test isconcrete(res, vmod, :isfoo)
            @test isconcrete(res, vmod, :isbar)
            @test isconcrete(res, vmod, :isbaz)
        end

        let
            vmod, res = @analyze_toplevel2 let
                # these definitions should be concretized
                stack = [:foo, :bar, :baz]
                while !isempty(stack)
                    fname = popfirst!(stack)
                    @eval begin
                        @inline ($(Symbol("is", fname)))(a) = a === $(QuoteNode(fname))
                    end
                end
            end

            @test isconcrete(res, vmod, :isfoo)
            @test isconcrete(res, vmod, :isbar)
            @test isconcrete(res, vmod, :isbaz)
        end

        # xref: https://github.com/aviatesk/JETLS.jl/issues/555
        # An in-loop `:latestworld` (here emitted into the comprehension closure's `for` body)
        # must not, on its own, force the loop's control flow (and thus `THETA`'s value)
        # to be concretized. E2E counterpart in test/toplevel/test_toplevel_inference.jl.
        let src = @src for θ in THETA
                push!(ys_all, [calc_kite_pos(deg2rad(ta))[2] for ta in turn_angles])
            end
            slice = JET.select_statements(@__MODULE__, src)
            found_def = found_iterate = false
            for (i, stmt) in enumerate(src.code)
                rhs = JET.isexpr(stmt, :(=)) ? stmt.args[2] : stmt
                if JET.LoweredCodeUtils.ismethod(stmt) || JET.LoweredCodeUtils.istypedef(stmt)
                    found_def = true
                    @test slice[i]  # closure definition is concretized
                elseif JET.is_known_call(rhs, :iterate, src.code)
                    found_iterate = true
                    @test !slice[i] # loop control flow stays abstract
                end
            end
            @test found_def
            @test found_iterate
        end
    end

    @testset "concretize inplace operations" begin
        let (vmod, res) = @analyze_toplevel2 let
                N = 10
                tpl = (Any[i for i in 1:N]...,)
                @eval gettpl() = $tpl # `tpl` here should be fully concretized
            end
            @test isnothing(res.res.toplevel_error_report)
            @test isconcrete(res, vmod, :gettpl)
        end

        let (vmod, res) = @analyze_toplevel2 let
                N = 10
                ary = Vector{Any}(undef, N)
                for i in 1:N
                    ary[i] = i
                end
                tpl = (ary...,)
                @eval gettpl() = $tpl # `tpl` here should be fully concretized
            end
            @test isnothing(res.res.toplevel_error_report)
            @test isconcrete(res, vmod, :gettpl)
        end

        let s = mktemp() do path, io
                redirect_stdout(io) do
                    vmod, res = @analyze_toplevel2 let
                        N = 10
                        S = "This should not be printed\n"
                        tpl1 = (Any[i for i in 1:N]...,)
                        tpl2 = (Any[print(i) for i in S]...,)
                        @eval gettpl1() = $tpl1 # `tpl` here should be fully concretized
                    end
                    @test isnothing(res.res.toplevel_error_report)
                    @test isconcrete(res, vmod, :gettpl1)
                end
                flush(io)
                read(path, String)
            end
            @test isempty(s)
        end
    end

    # code expanded by `@enum` is fairly complex and it couldn't be handled well by JET's
    # general statement selection logic; so currently JET special case it and concretize
    # the whole macro context by pre-defined `concretization_patterns` configurations
    # (xref: originally reported from https://github.com/aviatesk/JET.jl/issues/175)
    @testset "test with @enum macro" begin
        res = @analyze_toplevel begin
            @enum Fruit apple orange
        end
        @test isnothing(res.res.toplevel_error_report)
    end

    # force concretization of type aliases
    @testset "concretization of type aliases" begin
        let res = @analyze_toplevel begin
                const ParamType = Tuple{Real, Vararg{Real}}
                const OptParamType = Vector{ParamType}
                f(o::OptParamType) = true
            end
            @test isnothing(res.res.toplevel_error_report)
        end
        let res = @analyze_toplevel begin
                ParamType = Tuple{Real, Vararg{Real}}
                OptParamType = Vector{ParamType}
                f(o::OptParamType) = true
            end
            @test isnothing(res.res.toplevel_error_report)
        end
    end

    @testset "concretization of `@MethodTable`" begin
        let (vmod, res) = @analyze_toplevel2 begin
                Base.Experimental.@MethodTable MT
                Base.Experimental.@overlay MT sin(x::Float64) = 1.0
            end
            @test isnothing(res.res.toplevel_error_report)
            mt = @invokelatest getglobal(vmod, :MT)
            @test mt isa Core.MethodTable
            @test only(Base.MethodList(mt)).sig == Tuple{typeof(sin),Float64}
        end
        let res = @analyze_toplevel begin
                using Base.Experimental: @MethodTable, @overlay
                @MethodTable(MT)
                @overlay MT sin(x::Float64) = 1.0
            end
            @test isnothing(res.res.toplevel_error_report)
        end
        let (vmod, res) = @analyze_toplevel2 begin
                module OverlayMod
                @static if isdefined(Base.Experimental, Symbol("@overlay"))
                    Base.Experimental.@MethodTable(MT)
                else
                    const MT = nothing
                end
                f(x) = :ordinary
                Base.Experimental.@overlay OverlayMod.MT f(x::Int) = :overlay
                end
            end
            @test isnothing(res.res.toplevel_error_report)
            OverlayMod = @invokelatest getglobal(vmod, :OverlayMod)
            @test (@invokelatest OverlayMod.f(1)) === :ordinary
            mt = @invokelatest getglobal(OverlayMod, :MT)
            @test mt isa Core.MethodTable
            @test only(Base.MethodList(mt)).sig == Tuple{typeof(OverlayMod.f),Int}
        end
    end

    @testset "`@overlay` method tables" begin
        let (vmod, res) = @analyze_toplevel2 begin
                module OverlayMod
                module Tables
                Base.Experimental.@MethodTable MT
                end
                f(x) = :ordinary
                Base.Experimental.@overlay OverlayMod.Tables.MT f(x::Int) = :overlay
                end
            end
            @test isnothing(res.res.toplevel_error_report)
            OverlayMod = @invokelatest getglobal(vmod, :OverlayMod)
            @test (@invokelatest OverlayMod.f(1)) === :ordinary
            @test only(Base.MethodList(OverlayMod.Tables.MT)).sig == Tuple{typeof(OverlayMod.f),Int}
        end
        let (vmod, res) = @analyze_toplevel2 begin
                module OverlayMod
                Base.Experimental.@MethodTable table
                MT = table
                f(x) = :ordinary
                Base.Experimental.@overlay OverlayMod.MT f(x::Int) = :overlay
                end
            end
            report = res.res.toplevel_error_report
            @test report isa MissingConcretizationErrorReport
            @test report.var.name === :MT
            OverlayMod = @invokelatest getglobal(vmod, :OverlayMod)
            @test (@invokelatest OverlayMod.f(1)) === :ordinary
        end
        @testset "undefined method table: $mt" for mt in (:Undefined, :(OverlayMod.Undefined))
            vmod = gen_virtual_module()
            res = report_text("""
                module OverlayMod
                f(x) = :ordinary
                Base.Experimental.@overlay $mt f(x::Int) = :overlay
                end
                """; context=vmod, virtualize=false)
            report = res.res.toplevel_error_report
            @test report isa ActualErrorWrapped
            @test report.err isa UndefVarError
            OverlayMod = @invokelatest getglobal(vmod, :OverlayMod)
            @test (@invokelatest OverlayMod.f(1)) === :ordinary
        end
    end
end

function eval_replaced_test_macro(mod::Module, ex::Expr)
    return Core.eval(mod, JET.replace_test_macrocalls(ex, mod))
end

function has_globalref(@nospecialize(x), mod::Module, name::Symbol)
    x isa GlobalRef && return x.mod === mod && x.name === name
    x isa Expr || return false
    return any(arg -> has_globalref(arg, mod, name), x.args)
end

# in this e2e test suite, we just check usage of test macros doesn't lead to (false positive)
# top-level errors (e.g. world age, etc.)
# TODO
# - leave where these sample code are extracted from
# - add test for `@inferred`
@testset "@test macros" begin
    vmod = Module()
    Core.eval(vmod, :(using Test))

    @testset "lightweight replacements" begin
        let mod = Module()
            Core.eval(mod, :(using Test))

            @test eval_replaced_test_macro(mod, :(@test true)) === nothing
            @test eval_replaced_test_macro(mod, :(@test false)) === nothing
            @test eval_replaced_test_macro(mod, :(@test error("x"))) === nothing
            @test eval_replaced_test_macro(mod, :(Test.@test true)) === nothing

            @test eval_replaced_test_macro(mod, :(@test 1 ≈ 1 atol=0.1)) === nothing
            @test eval_replaced_test_macro(mod, :(@test true broken=true)) === nothing
            @test eval_replaced_test_macro(mod, :(@test false broken=true)) === nothing

            Core.eval(mod, :(const conditional_closure_calls = Ref(0)))
            conditional_closure_calls = @invokelatest getglobal(mod, :conditional_closure_calls)
            conditional_closure = quote
                @test true && any((1,)) do _
                    conditional_closure_calls[] += 1
                    true
                end
            end
            @test eval_replaced_test_macro(mod, conditional_closure) === nothing
            @test conditional_closure_calls[] == 1

            for (skip, expected_calls) in ((true, 0), (false, 1))
                conditional_closure_calls[] = 0
                conditional_closure = quote
                    @test any((1,)) do _
                        conditional_closure_calls[] += 1
                        true
                    end skip=$skip
                end
                @test eval_replaced_test_macro(mod, conditional_closure) === nothing
                @test conditional_closure_calls[] == expected_calls
            end

            # Keep this expression inline so `return` still targets the enclosing function,
            # even though its conditional closure would otherwise make it a thunk candidate.
            control_transfer = quote
                function return_from_test()
                    @test begin
                        true && any((1,)) do _
                            true
                        end
                        return 42
                    end
                    return 0
                end
            end
            Core.eval(mod, JET.replace_test_macrocalls(control_transfer, mod))
            return_from_test = @invokelatest getglobal(mod, :return_from_test)
            @test @invokelatest(return_from_test()) == 42

            Core.eval(mod, :(const test_ran = Ref(false)))
            skipped = eval_replaced_test_macro(mod, :(@test (test_ran[] = true) skip=true))
            @test skipped === nothing
            test_ran = @invokelatest getglobal(mod, :test_ran)
            @test !test_ran[]

            @test eval_replaced_test_macro(mod, :(@test_broken false)) === nothing
            @test eval_replaced_test_macro(mod, :(@test_skip error("not evaluated"))) === nothing
            @test eval_replaced_test_macro(mod, :(@test_throws ErrorException error("x"))) === nothing
            @test eval_replaced_test_macro(mod, :(@test_throws "x" error("x"))) === nothing
            @test eval_replaced_test_macro(mod, :(@test_throws ArgumentError error("x"))) === nothing
            @test eval_replaced_test_macro(mod, :(@test_throws ErrorException 42)) === nothing

            @test eval_replaced_test_macro(mod, :(@test_logs (:info, "message") 42)) == 42
            Core.eval(mod, :(const logged_value = Ref(0)))
            @test eval_replaced_test_macro(mod, :(@test_logs logged_value[] = 42)) == 42
            logged_value = @invokelatest getglobal(mod, :logged_value)
            @test logged_value[] == 42
            @test eval_replaced_test_macro(mod, :(@test_warn "warning" 42)) == 42
            @test eval_replaced_test_macro(mod, :(@test_nowarn 42)) == 42
            @test eval_replaced_test_macro(mod, :(@test_deprecated 42)) == 42
            @test eval_replaced_test_macro(mod, :(@inferred identity(42))) == 42
            @test eval_replaced_test_macro(mod, :(@testset let v = 42; v end)) == 42
            if JET.TEST_THROWS_ACCEPTS_PATTERN
                @test eval_replaced_test_macro(mod,
                    :(@test_throws ErrorException "x" error("x"))) === nothing
                # the pattern is evaluated in the original scope as Test.jl does
                eval_replaced_test_macro(mod,
                    :(@test_throws ErrorException (pattern_binding = "x") error("x")))
                @test @invokelatest isdefinedglobal(mod, :pattern_binding)
            end
            # the test expression of `@test_throws` is evaluated in a marked `try` block
            for ex in (:(@test_throws ErrorException error("x")),
                       :(@test_throws ErrorException x = error("x")))
                replaced = JET.replace_test_macrocalls(ex, mod)
                @test has_globalref(replaced, JET, :enter_test_exception)
                @test has_globalref(replaced, JET, :check_test_exception)
            end
            # `@test_throws` with keyword arguments is kept for the expansion of Test.jl
            for ex in (:(@test_throws MethodError sin("x") broken=true),
                       :(@test_throws MethodError sin("x") skip=true),
                       :(@test_throws MethodError sin("x") context="x"))
                @test JET.replace_test_macrocalls(ex, mod).head === :macrocall
            end

            # the macros that do not catch exceptions propagate them as Test.jl does
            for ex in (:(@test_warn "warning" error("x")), :(@test_nowarn error("x")),
                       :(@inferred error("x")), :(@testset let v = 1; error("x") end))
                @test_throws ErrorException eval_replaced_test_macro(mod, ex)
            end
            eval_replaced_test_macro(mod, :(@test_nowarn scoped_in_test = 1))
            @test !isdefinedglobal(mod, :scoped_in_test)
            @test JET.replace_test_macrocalls(:(@testset "x" let v = 1; end), mod).head ===
                :macrocall

            testset = eval_replaced_test_macro(mod, quote
                @testset "scope" begin
                    local_only = 1
                    @test local_only == 1
                    @testset "nested" begin
                        @test local_only == 1
                    end
                end
            end)
            @test testset === nothing
            @test !isdefinedglobal(mod, :local_only)

            Core.eval(mod, :(const description_ran = Ref(false)))
            eval_replaced_test_macro(mod, quote
                @testset "scope $(description_ran[] = true)" begin
                    @test true
                end
            end)
            description_ran = @invokelatest getglobal(mod, :description_ran)
            @test description_ran[]

            Core.eval(mod, :(const loop_values = Int[]))
            eval_replaced_test_macro(mod, quote
                @testset "i=$i" for i in 1:2
                    push!(loop_values, i)
                    @test i > 0
                end
            end)
            loop_values = @invokelatest getglobal(mod, :loop_values)
            @test loop_values == [1, 2]

            Core.eval(mod, :(const failfast_steps = Int[]))
            eval_replaced_test_macro(mod, quote
                @testset failfast=true begin
                    push!(failfast_steps, 1)
                    @test true
                    push!(failfast_steps, 2)
                    @test false
                    push!(failfast_steps, 3)
                end
                @testset failfast=true begin
                    push!(failfast_steps, 4)
                    @test error("x")
                    push!(failfast_steps, 5)
                end
            end)
            failfast_steps = @invokelatest getglobal(mod, :failfast_steps)
            @test failfast_steps == [1, 2, 4]
        end

        let failfast_of(ex::Expr, failfast) = JET.testset_failfast(ex.args, failfast)
            @test failfast_of(:(@testset failfast=true begin end), false) === true
            @test failfast_of(:(@testset "name" failfast=true begin end), false) === true
            @test failfast_of(:(@testset begin end), true) === true
            @test failfast_of(:(@testset begin end), false) === false
            @test failfast_of(:(@testset failfast=false begin end), true) === false
            @test failfast_of(:(@testset failfast=flag begin end), false) === false
            @test failfast_of(:(@testset MyTestSet failfast=true begin end), false) === nothing
            @test failfast_of(:(@testset M.MyTestSet begin end), true) === nothing
            @test failfast_of(:(@testset failfast=true begin end), nothing) === nothing
        end

        let ex = :(pred(x) && any(items) do item
                    check(item, x)
                end)
            @test JET.is_test_expression_thunk_safe(ex)
            @test JET.should_wrap_test_expression_in_thunk(ex)
        end

        let ex = :(any(items) do item
                    check(item)
                end)
            @test JET.is_test_expression_thunk_safe(ex)
            @test !JET.should_wrap_test_expression_in_thunk(ex)
        end

        let ex = :(pred() && function (value)
                    assigned_in_function = compute_value(value)
                    return assigned_in_function
                end)
            @test JET.is_test_expression_thunk_safe(ex)
            @test JET.should_wrap_test_expression_in_thunk(ex)
        end

        for ex in (:(pred() || any(items) do item
                            check(item)
                        end),
                   :(if pred()
                        any(items) do item
                            check(item)
                        end
                    else
                        false
                    end),
                   :(lower() < middle() < (any(items) do item
                            check(item)
                        end)),
                   :(pred(Tuple{T} where T) && any(items) do item
                            check(item)
                        end))
            @test JET.is_test_expression_thunk_safe(ex)
            @test JET.has_conditionally_defined_test_function(ex)
            @test JET.should_wrap_test_expression_in_thunk(ex)
        end

        for ex in (:(begin
                        value = compute_value()
                        pred() && any(items) do item
                            check(item, value)
                        end
                    end),
                   :(begin
                        @unknown_test_helper check(value)
                        pred() && any(items) do item
                            check(item)
                        end
                    end),
                   :(begin
                        function check(value)
                            return value
                        end
                        pred() && any(items) do item
                            check(item)
                        end
                    end))
            @test JET.has_conditionally_defined_test_function(ex)
            @test !JET.is_test_expression_thunk_safe(ex)
            @test !JET.should_wrap_test_expression_in_thunk(ex)
        end

        let mod = Module()
            Core.eval(mod, :(using Test))
            ex = JET.replace_test_macrocalls(quote
                @testset "nested replacement" begin
                    @test true
                    @test_throws ErrorException error("x")
                end
            end, mod)
            expanded = macroexpand(mod, ex)
            @test has_globalref(expanded, Base, :inferencebarrier)
            @test !has_globalref(expanded, Test, :do_test)
            @test !has_globalref(expanded, Test, :do_test_throws)
        end

        let mod = Module()
            Core.eval(mod, :(macro test(ex); :(99); end))
            ex = JET.replace_test_macrocalls(:(@test true), mod)
            @test Core.eval(mod, ex) == 99
        end

        let mod = Module()
            Core.eval(mod, :(using Test))
            Core.eval(mod, :(macro preserve(ex); QuoteNode(ex); end))
            ex = JET.replace_test_macrocalls(:(@preserve @test true), mod)
            preserved = Core.eval(mod, ex)
            @test preserved isa Expr
            @test preserved.head === :macrocall
        end
    end

    @testset "conditional closures" begin
        let res = @analyze_toplevel context = vmod virtualize = false begin
                test_macro_items = [1]
                @test_broken any(test_macro_items) do _
                    undefined_in_broken_test
                end && any(test_macro_items) do _
                    false
                end
            end
            @test isnothing(res.res.toplevel_error_report)
            @test any(res.res.inference_error_reports) do report
                is_global_undef_var(report, :undefined_in_broken_test)
            end
        end
    end

    @testset "report locations" begin
        res = report_text("""
            using Test
            @testset "report locations" begin
                x = rand((0, nothing))
                @test sin(x) == 0
                @test begin
                    y = x
                    undefined_in_test
                end
            end
            """, "test_report_locations.jl")
        @test isnothing(res.res.toplevel_error_report)
        @test any(res.res.inference_error_reports) do report
            report isa JET.MethodErrorReport && last(report.vst).line == 4
        end
        @test any(res.res.inference_error_reports) do report
            is_global_undef_var(report, :undefined_in_test) && last(report.vst).line == 7
        end
    end

    @testset "failfast" begin
        # a failing test aborts a fail-fast test set, so the code after `@test x isa Int`
        # runs only when `x` is an `Int`
        let res = @analyze_toplevel context = vmod virtualize = false testset_failfast = false begin
                @testset "failfast" failfast=true begin
                    x = rand((0, nothing))
                    @test x isa Int
                    sin(x)
                    @testset "inherited" begin
                        y = rand((0, nothing))
                        @test y isa Int
                        sin(y)
                    end
                    foreach((rand((0, nothing)),)) do z
                        @test z isa Int
                        sin(z)
                    end
                end
            end
            @test isnothing(res.res.toplevel_error_report)
            @test isempty(res.res.inference_error_reports)
        end

        let res = @analyze_toplevel context = vmod virtualize = false testset_failfast = false begin
                @testset "default" begin
                    x = rand((0, nothing))
                    @test x isa Int
                    sin(x)
                end
            end
            @test isnothing(res.res.toplevel_error_report)
            @test any(report -> report isa JET.MethodErrorReport,
                res.res.inference_error_reports)
        end

        # `testset_failfast = true`, the default, analyzes test sets as fail-fast unless they
        # specify `failfast=false`
        let res = @analyze_toplevel context = vmod virtualize = false begin
                @testset "default" begin
                    x = rand((0, nothing))
                    @test x isa Int
                    sin(x)
                    @testset "disabled" failfast=false begin
                        y = rand((0, nothing))
                        @test y isa Int
                        sin(y)
                    end
                end
            end
            @test isnothing(res.res.toplevel_error_report)
            @test only(res.res.inference_error_reports) isa JET.MethodErrorReport
        end

        let res = @analyze_toplevel context = vmod virtualize = false testset_failfast = false begin
                @testset "failfast" failfast=true begin
                    @testset "disabled" failfast=false begin
                        x = rand((0, nothing))
                        @test x isa Int
                        sin(x)
                    end
                end
            end
            @test isnothing(res.res.toplevel_error_report)
            @test any(report -> report isa JET.MethodErrorReport,
                res.res.inference_error_reports)
        end

        # included files inherit the fail-fast mode of the test set enclosing `include`
        mktempdir() do dir
            testset = """
                @testset "inner" begin
                    x = rand((0, nothing))
                    @test x isa Int
                    sin(x)
                end
                """
            for name in ("grandchild", "oneline", "default", "disabled", "custom")
                write(joinpath(dir, "$name.jl"), testset)
            end
            write(joinpath(dir, "child.jl"), testset * "include(\"grandchild.jl\")\n")
            text = """
                using Test
                @testset "failfast" failfast=true begin
                    include("child.jl")
                end
                @testset "failfast one-line" failfast=true include("oneline.jl")
                @testset "default" begin
                    include("default.jl")
                end
                @testset "outer" failfast=true begin
                    @testset "disabled" failfast=false begin
                        include("disabled.jl")
                    end
                end
                @testset Test.DefaultTestSet failfast=true begin
                    include("custom.jl")
                end
                """
            reported_files(res) = Set(basename(String(last(report.vst).file))
                                      for report in res.res.inference_error_reports)
            res = report_text(text, joinpath(dir, "main.jl"); testset_failfast = false)
            @test isnothing(res.res.toplevel_error_report)
            @test reported_files(res) == Set(("default.jl", "disabled.jl", "custom.jl"))
            res = report_text(text, joinpath(dir, "main.jl"))
            @test isnothing(res.res.toplevel_error_report)
            @test reported_files(res) == Set(("disabled.jl", "custom.jl"))
        end
    end

    @testset "failing tests" begin
        # analyze the tests after a test that always fails
        let res = @analyze_toplevel context = vmod virtualize = false testset_failfast = false begin
                @testset "failing tests" begin
                    x = nothing
                    @test x isa Int
                    y = rand((0, nothing))
                    @test y
                    @test x isa Int skip=rand(Bool)
                    @test false
                end
            end
            @test isnothing(res.res.toplevel_error_report)
            reports = res.res.inference_error_reports
            @test length(reports) == 4
            @test all(report -> report isa JET.FailingTestReport, reports)
            @test count(report -> report.t === Bool, reports) == 3
            @test count(report -> report.t === Union{Nothing,Int}, reports) == 1
        end

        # tests that may pass or are expected to fail
        let res = @analyze_toplevel context = vmod virtualize = false begin
                @testset "not failing tests" begin
                    x = nothing
                    y = rand((0, nothing))
                    @test y isa Int
                    @test_broken x isa Int
                    @test x isa Int broken=true
                    @test_skip x isa Int
                    # inferred separately for `z::Int` and `z::Nothing`
                    foreach((rand((0, nothing)),)) do z
                        @test z isa Int
                    end
                end
            end
            @test isnothing(res.res.toplevel_error_report)
            @test isempty(res.res.inference_error_reports)
        end

        # a failing test aborts a fail-fast test set, so the code after it is unreachable
        let res = @analyze_toplevel context = vmod virtualize = false begin
                @testset "failfast" failfast=true begin
                    x = rand((0, nothing))
                    @test x
                    sin(x)
                end
            end
            @test isnothing(res.res.toplevel_error_report)
            report = only(res.res.inference_error_reports)
            @test report isa JET.FailingTestReport && report.t === Union{Nothing,Int}
        end

        # a top-level `@test` in an included fail-fast file throws uncaught on failure, which
        # is reported by `FailingTestReport` rather than `UncaughtExceptionReport`
        mktempdir() do dir
            write(joinpath(dir, "child.jl"), "@test nothing\n")
            res = report_text("""
                using Test
                @testset "failfast" failfast=true begin
                    include("child.jl")
                end
                """, joinpath(dir, "main.jl"))
            @test isnothing(res.res.toplevel_error_report)
            report = only(res.res.inference_error_reports)
            @test report isa JET.FailingTestReport && report.t === Nothing
        end
    end

    @testset "`@test_throws`" begin
        # the reports from the test expressions are discarded, since they are expected to throw
        let res = @analyze_toplevel context = vmod virtualize = false begin
                @testset "expected exceptions" begin
                    @test_throws MethodError sin("x")
                    @test_throws UndefVarError undefined_in_test_throws
                    @test_throws Exception sin("x")
                    @test_throws "no method" sin("x")
                    # inference does not model stack overflows
                    @test_throws StackOverflowError error("x")
                    @test_throws MethodError x = sin("x")
                    @test_throws MethodError try
                        sin("x")
                    finally
                    end
                end
                function test_throws_in_function()
                    @test_throws MethodError sin("x")
                end
                test_throws_in_function()
                @generated generated_in_test_throws(x) = error("generation")
                @test_throws ErrorException generated_in_test_throws(1)
            end
            @test isnothing(res.res.toplevel_error_report)
            @test isempty(res.res.inference_error_reports)
        end

        # but the tests whose expressions always throw unexpected exceptions are reported
        let res = @analyze_toplevel context = vmod virtualize = false begin
                @testset "unexpected exceptions" begin
                    @test_throws ArgumentError sin("x")
                    @test_throws ArgumentError("x") error("x")
                end
            end
            @test isnothing(res.res.toplevel_error_report)
            reports = res.res.inference_error_reports
            @test length(reports) == 2
            @test all(report -> report isa JET.FailingTestReport, reports)
            @test any(reports) do report
                report.t === MethodError && report.expected === ArgumentError
            end
            @test any(reports) do report
                report.t === ErrorException && report.expected == ArgumentError("x")
            end
        end
        if JET.TEST_THROWS_ACCEPTS_PATTERN
            let res = @analyze_toplevel context = vmod virtualize = false begin
                    @testset "unexpected exception with pattern" begin
                        @test_throws ArgumentError "no method" sin("x")
                    end
                end
                @test isnothing(res.res.toplevel_error_report)
                report = only(res.res.inference_error_reports)
                @test report isa JET.FailingTestReport && report.t === MethodError
            end
        end

        # the code around the tests is analyzed as is, including the expected exceptions,
        # and the local variables used in the test expressions keep their types
        let res = @analyze_toplevel context = vmod virtualize = false begin
                @testset "expected exception" begin
                    @test_throws undefined_exception_type identity(1)
                end
                @testset "reassigned variable" begin
                    x = 1
                    @test_throws MethodError sin(string(x))
                    x = "x"
                    sin(x)
                end
            end
            @test isnothing(res.res.toplevel_error_report)
            reports = res.res.inference_error_reports
            @test length(reports) == 2
            @test any(report -> report isa JET.MethodErrorReport, reports)
            @test any(report -> report isa JET.UndefVarErrorReport, reports)
        end
        # including a call on the same line, whose reports are not filtered out by the
        # constant propagation of the call in the test expression
        let res = @analyze_toplevel context = vmod virtualize = false begin
                same_line_callee(x::Int) = x > 0 ? 1 : sin("x")
                let x = rand(Int); same_line_callee(x); @test_throws MethodError same_line_callee(0); end
            end
            @test isnothing(res.res.toplevel_error_report)
            @test only(res.res.inference_error_reports) isa JET.MethodErrorReport
        end
        if JET.TEST_THROWS_ACCEPTS_PATTERN
            let res = @analyze_toplevel context = vmod virtualize = false begin
                    @test_throws ErrorException (pattern_binding = "x") error("x")
                    identity(pattern_binding)
                end
                @test isnothing(res.res.toplevel_error_report)
                @test isempty(res.res.inference_error_reports)
            end
        end

        # `throw` calls in the test expressions are not reported as uncaught, nor are the
        # calls of `reduce_empty` and `mapreduce_empty`, which are reported in the same way
        let res = @analyze_toplevel context = vmod virtualize = false begin
                let
                    @test_throws ErrorException throw(ErrorException("expected"))
                    @test_throws MethodError Base.reduce_empty()
                    @test_throws MethodError Base.mapreduce_empty()
                    sin("x")
                end
            end
            @test isnothing(res.res.toplevel_error_report)
            @test only(res.res.inference_error_reports) isa JET.MethodErrorReport
        end
        let res = @analyze_toplevel context = vmod virtualize = false mode = :sound begin
                let
                    @test_throws ErrorException throw(ErrorException("expected"))
                end
            end
            @test isnothing(res.res.toplevel_error_report)
            @test isempty(res.res.inference_error_reports)
        end
    end

    @testset "exceptions in tests" begin
        # the code after the tests that catch exceptions is analyzed
        let res = @analyze_toplevel context = vmod virtualize = false begin
                @testset "catching" begin
                    @test_throws ErrorException error("x")
                    @test_logs (:warn, "x") error("x")
                    @testset "inner" begin
                        error("x")
                    end
                    sin("x")
                end
            end
            @test isnothing(res.res.toplevel_error_report)
            @test only(res.res.inference_error_reports) isa JET.MethodErrorReport
        end

        # but not the code after the ones that propagate them
        let res = @analyze_toplevel context = vmod virtualize = false begin
                @testset "test_warn" begin
                    @test_warn "x" error("x")
                    sin("x")
                end
                @testset "inferred" begin
                    @inferred error("x")
                    sin("x")
                end
                @testset "let" begin
                    @testset let v = 1
                        error("x")
                    end
                    sin("x")
                end
            end
            @test isnothing(res.res.toplevel_error_report)
            @test isempty(res.res.inference_error_reports)
        end
    end

    @testset "testset statement order" begin
        let res = @analyze_toplevel context = vmod virtualize = false begin
                consume_test_closure(f::Function) = nothing
                @testset "local type annotation" begin
                    Typ = Any
                    for _ = 1:2
                        Typ = Tuple{Typ}
                    end
                    consume_test_closure() do x::Typ
                        x
                    end
                end
            end
            @test isnothing(res.res.toplevel_error_report)
        end
    end

    let # @test
        res = @analyze_toplevel context = vmod virtualize = false begin
            @test true
            @test [1, 2] + [2, 1] == [3, 3]
            @test π ≈ 3.14 atol=0.01
            @test 2 + 2 ≈ 6 atol=1 broken=true
            @test 2 + 2 ≈ 5 atol=1 broken=false
            @test 2 + 2 == 5 skip=true
            @test 2 + 2 == 4 skip=false
        end
        @test isnothing(res.res.toplevel_error_report)
    end

    let # @test_skip
        res = @analyze_toplevel context = vmod virtualize = false begin
            @test_skip 1 == 2
            @test_skip 1 == 2 atol=0.1
        end
        @test isnothing(res.res.toplevel_error_report)
    end

    let # @test_broken
        res = @analyze_toplevel context = vmod virtualize = false begin
            @test_broken 1 == 2
            @test_broken 1 == 2 atol=0.1
        end
        @test isnothing(res.res.toplevel_error_report)
    end

    let # @test_throws
        res = @analyze_toplevel context = vmod virtualize = false begin
            @test_throws BoundsError [1, 2, 3][4]
            @test_throws DimensionMismatch [1, 2, 3] + [1, 2]
        end
        @test isnothing(res.res.toplevel_error_report)
    end

    let # @test_logs
        res = @analyze_toplevel context = vmod virtualize = false begin
            using Logging: Warn, Debug

            function foo(n)
                @info "Doing foo with n=$n"
                for i=1:n
                    @debug "Iteration $i"
                end
                42
            end
            @test_logs (:info, "Doing foo with n=2") foo(2)
            @test_logs (:info,"Doing foo with n=2") (:debug,"Iteration 1") (:debug,"Iteration 2") min_level=Debug foo(2)
            @test_logs (:info,) (:debug,"Iteration 42") min_level=Debug match_mode=:any foo(100)
            @test (@test_logs (:info,"Doing foo with n=2") foo(2)) == 42

            f() = return
            @test_logs min_level=Warn f()  # test `f` logs no messages when the logger level is warn.
        end
        @test isnothing(res.res.toplevel_error_report)
    end

    let # @test_warn, @test_nowarn
        res = @analyze_toplevel context = vmod virtualize = false begin
            @test 1234 === @test_nowarn(1234)
            @test 5678 === @test_warn("WARNING: foo", begin println(stderr, "WARNING: foo"); 5678; end)
            let a
                @test_throws UndefVarError(:a, :local) a
                @test_nowarn a = 1
                @test a === 1
            end
        end
        @test isnothing(res.res.toplevel_error_report)
    end

    let # @test_deprecated
        res = @analyze_toplevel context = vmod virtualize = false begin
            a() = 1
            b() = 2
            @test_deprecated a()
        end
        @test isnothing(res.res.toplevel_error_report)
    end

    let # @testset
        res = @analyze_toplevel context = vmod virtualize = false begin
            @testset "trigonometric identities" begin
                θ = 2/3*π
                @test sin(-θ) ≈ -sin(θ)
                @test cos(-θ) ≈ cos(θ)
                @test sin(2θ) ≈ 2*sin(θ)*cos(θ)
                @test cos(2θ) ≈ cos(θ)^2 - sin(θ)^2
            end
        end
        @test isnothing(res.res.toplevel_error_report)
    end

    let # @testset with actual type-level errors
        res = @analyze_toplevel context = vmod virtualize = false begin
            @testset "JET example" begin
                @test sum("julia") == "julia" # actual errors
            end
        end
        @test isnothing(res.res.toplevel_error_report)
        test_sum_over_string(res)
    end

    let # nested @test in a value position
        res = @analyze_toplevel context = vmod virtualize = false begin
            result = @test sum("julia") == "julia"
        end
        @test isnothing(res.res.toplevel_error_report)
        test_sum_over_string(res)
    end

    let
        # adapted from https://github.com/JuliaLang/julia/blob/ddeba0ba8aa452cb2064eb2d03bea47fe6b0ebbe/test/dict.jl#L469-L478
        res = @analyze_toplevel begin
            using Test
            @testset "IdDict{Any,Any} and partial inference" begin
                a = IdDict{Any,Any}()
                a[1] = a
                a[a] = 2

                ca = copy(a)
                ca = empty!(ca)
                @assert length(a) == 2 # FIXME this statement should be abstracted

                d = @inferred IdDict{Any,Any}(i=>i for i=1:3)
            end
        end
        @test isnothing(res.res.toplevel_error_report)
    end
end

# in this e2e test suite, we run JET against a selection of Julia's base test suite
# (i.e. from https://github.com/JuliaLang/julia/tree/master/test) and check that it won't
# produce (false positive) top-level errors (e.g., by actually running test code, etc.)
# NOTE this could be very fragile ...
@testset "test file targets" begin
    TARGET_DIR = normpath(FIXTURES_DIR, "targets")

    let res = report_file2(normpath(TARGET_DIR, "error.jl"))
        @test isnothing(res.res.toplevel_error_report)
    end

    let res = report_file2(normpath(TARGET_DIR, "dict.jl"))
        @test isnothing(res.res.toplevel_error_report)
    end
end

@testset "@generated function" begin
    genex = :(@generated function foo(a)
        if a <: Integer
            return :(a)
        elseif a <: Number
            return :(undefvar) # report me this case
        end
        throw("invalid argument")
    end)

    let res = @eval @analyze_toplevel begin
            $genex

            foo(100) # generate valid code
        end
        @test isempty(res.res.inference_error_reports)
    end

    let res = @eval @analyze_toplevel begin
            $genex

            foo(100.0) # generate invalid code
        end
        r = only(res.res.inference_error_reports)
        @test is_global_undef_var(r, :undefvar)
    end

    let res = @eval @analyze_toplevel begin
            $genex

            foo("julia") # unsuccessful code generation
        end
        r = only(res.res.inference_error_reports)
        @test isa(r, GeneratorErrorReport) && r.err == "invalid argument"
    end

    # when `analyze_from_definitions = true`, code generation will likely fail, because we
    # generally can't expect method signatures to be concrete, but the `may_invoke_generator`
    # guard in the `GeneratorErrorReport` error check pass will ignore that case
    let res = @eval @analyze_toplevel analyze_from_definitions=true begin
            $genex
        end
        @test isempty(res.res.inference_error_reports)
    end

    # when `analyze_from_definitions = true`, we can still analyze generator itself
    let res = @analyze_toplevel analyze_from_definitions = true begin
            @generated function foo(a)
                if a <: Integer
                    return :(a)
                elseif t <: Number # `t` is undefined
                    return :(2a)
                end
                throw("invalid argument")
            end
        end
        r = only(res.res.inference_error_reports)
        @test is_global_undef_var(r, :t)
    end
end

using Pkg
function test_package_file(test_func::Function, module_ex::Expr;
                           base_setup=function ()
                               Pkg.develop(; path=normpath(FIXTURES_DIR, "PkgAnalysisDep"), io=devnull)
                               Pkg.precompile(; io=devnull)
                           end,
                           additional_setup=()->nothing,
                           additional_sources::Vector{Pair{String,String}}=
                               Pair{String,String}[],
                           ignore_missing_comparison::Bool=true,
                           ignore_throws::Bool=true,
                           jetconfigs...)
    Meta.isexpr(module_ex, :module) || throw(ArgumentError("Expected :module expression"))
    nameidx = findfirst(arg -> arg isa Symbol, module_ex.args)::Int
    pkgname = String(module_ex.args[nameidx]::Symbol)
    old = Pkg.project().path
    pkgcode = Base.remove_linenums!(module_ex)
    mktempdir() do tempdir
        try
            pkgpath = normpath(tempdir, pkgname)
            Pkg.generate(pkgpath; io=devnull)
            Pkg.activate(pkgpath; io=devnull)

            base_setup(); additional_setup();

            Pkg.activate(; temp=true, io=devnull)
            Pkg.develop(; path=pkgpath, io=devnull)

            pkgfile = normpath(pkgpath, "src", "$pkgname.jl")
            write(pkgfile, string(pkgcode))
            for (file, source) in additional_sources
                write(normpath(pkgpath, "src", file), source)
            end
            pkgid = Base.identify_package(pkgname)::Base.PkgId
            interp = JETConcreteInterpreter(JETAnalyzer(;
                ignore_missing_comparison, ignore_throws, jetconfigs...))
            res = JET.analyze_and_report_file!(interp, pkgfile, pkgid;
                analyze_from_definitions=true, concretization_patterns=[:(x_)],
                toplevel_logger=nothing, jetconfigs...)

            @eval @testset $pkgname $test_func($res)

            return res
        finally
            Pkg.activate(old; io=devnull)
        end
    end
end

@testset "package dependency" begin
    test_package_file(:(module UsingCore
            using Core: Box
            makebox() = Core.Box()
        end)) do res
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end
    test_package_file(:(module ImportBase
            import Base: show
            struct XXX end
            show(io::IO, ::XXX) = xxx
        end)) do res
        @test isnothing(res.res.toplevel_error_report)
        r = only(res.res.inference_error_reports)
        @test isa(r, UndefVarErrorReport) && r.var.name === :xxx
    end

    test_package_file(:(module UsingSimple
            using PkgAnalysisDep
            callfunc1() = func1()
            callfunc3() = func3()
        end)) do res
        @test isnothing(res.res.toplevel_error_report)
        r = only(res.res.inference_error_reports)
        @test isa(r, UndefVarErrorReport) && r.var.name === :func3
    end
    test_package_file(:(module UsingSpecific
            using PkgAnalysisDep: func1
            callfunc1() = func1()
        end)) do res
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end
    test_package_file(:(module UsingAlias
            using PkgAnalysisDep: func1 as func
            callfunc1() = func()
        end)) do res
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end
    test_package_file(:(module UsingInner
            using PkgAnalysisDep.Inner
            callfunc1() = func1()
            callfunc3() = func3()
        end)) do res
        @test isnothing(res.res.toplevel_error_report)
        r = only(res.res.inference_error_reports)
        @test isa(r, UndefVarErrorReport) && r.var.name === :func1
    end
    test_package_file(:(module UsingBlock
            begin
                using PkgAnalysisDep
                callfunc1() = func1()
                callfunc3() = func3()
            end
        end)) do res
        @test isnothing(res.res.toplevel_error_report)
        r = only(res.res.inference_error_reports)
        @test isa(r, UndefVarErrorReport) && r.var.name === :func3
    end
    test_package_file(:(module UsingBlock
            global truecond::Bool = true
            if truecond
                using PkgAnalysisDep
                callfunc1() = func1()
                callfunc3() = func3()
            end
        end)) do res
        @test isnothing(res.res.toplevel_error_report)
        r = only(res.res.inference_error_reports)
        @test isa(r, UndefVarErrorReport) && r.var.name === :func3
    end

    test_package_file(:(module ImportSimple
            import PkgAnalysisDep
            callfunc1() = PkgAnalysisDep.func1()
        end)) do res
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end
    test_package_file(:(module ImportAlias
            import PkgAnalysisDep as PAD
            callfunc1() = PAD.func1()
        end)) do res
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end
    test_package_file(:(module ImportInnerAlias
            import PkgAnalysisDep.Inner as PADI
            callfunc3() = PADI.func3()
        end)) do res
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end
    test_package_file(:(module ImportSpecific
            import PkgAnalysisDep: func1
            callfunc1() = func1()
        end)) do res
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end
    test_package_file(:(module ImportAlias
            import PkgAnalysisDep: func1 as func
            callfunc1() = func()
        end)) do res
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end
    test_package_file(:(module ImportInner
            import PkgAnalysisDep.Inner
            callfunc1() = Inner.func1()
            callfunc3() = Inner.func3()
        end)) do res
        @test isnothing(res.res.toplevel_error_report)
        r = only(res.res.inference_error_reports)
        @test isa(r, UndefVarErrorReport) && r.var.name === :func1
    end
    test_package_file(:(module ImportBlock
            begin
                import PkgAnalysisDep
                callfunc1() = PkgAnalysisDep.func1()
            end
        end)) do res
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end
    test_package_file(:(module ImportBlock
            global truecond::Bool = true
            if truecond
                import PkgAnalysisDep
                callfunc1() = PkgAnalysisDep.func1()
            end
        end)) do res
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end

    test_package_file(:(module RelativeDependency
            import PkgAnalysisDep
            using .PkgAnalysisDep: func2
            callfunc1() = func1()
            callfunc2() = func2()
        end)) do res
        @test isnothing(res.res.toplevel_error_report)
        r = only(res.res.inference_error_reports)
        @test isa(r, UndefVarErrorReport) && r.var.name === :func1
    end
    test_package_file(:(module RelativeInner
            module Inner
            struct XXX end
            export XXX
            end
            using .Inner
            Base.show(io::IO, ::XXX) = xxx
        end)) do res
        @test isnothing(res.res.toplevel_error_report)
        r = only(res.res.inference_error_reports)
        @test isa(r, UndefVarErrorReport) && r.var.name === :xxx
    end

    test_package_file(:(module MultiModuleInclude
            module A
            include("shared.jl")
            end
            module B
            include("shared.jl")
            end
        end);
        base_setup=Returns(nothing),
        additional_sources=["shared.jl" => "shared() = shared_missing\n"]) do res
        @test isnothing(res.res.toplevel_error_report)
        reports = res.res.inference_error_reports
        @test count(r -> is_global_undef_var(r, :shared_missing), reports) == 2
    end

    test_package_file(:(module BadRelativeInner
            module Inner end
            using Inner # should be `using .Inner`
        end)) do res
        r = res.res.toplevel_error_report
        @test isa(r, DependencyError) && r.pkg == "BadRelativeInner" && r.dep == "Inner"
    end
    test_package_file(:(module UninstalledDependency
            using UninstalledDep
        end)) do res
        r = res.res.toplevel_error_report
        @test isa(r, DependencyError) && r.pkg == "UninstalledDependency" && r.dep == "UninstalledDep"
    end

    test_package_file(:(module LoadPreferences
            using Preferences

            @load_preference("LoadRootConfig", false)
            const LoadRootConfig = @load_preference("LoadRootConfig", false)

            module Submodule
            using Preferences
            @load_preference("LoadSubConfig", false)
            const LoadSubConfig = @load_preference("LoadSubConfig", false)
            end
        end);
        additional_setup = function ()
            Pkg.add("Preferences"; io=devnull)
        end) do res
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end

    test_package_file(:(module SelfImport1
            function overload end
            module SubModule
            using SelfImport1
            import SelfImport1: overload
            overload(::Integer) = :integer
            end # module SubModule
            call_overload(x::Number) = overload(x)
        end)) do res
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end

    test_package_file(:(module SelfImport2
            function overload end
            module SubModule
            using SelfImport2
            import SelfImport2: overload
            overload(::Integer) = :integer
            module SubSubModule
            using SelfImport2
            import SelfImport2: overload
            overload(::Int) = :int
            end # module SubSubModule
            end # module SubModule
            call_overload(x::Number) = overload(x)
        end)) do res
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end

    test_package_file(:(module SelfImport5
            function overload end
            module SubModule
            module SubSubModule
            module SubSubSubModule
            module SubSubSubSubModule
            module SubSubSubSubSubModule
            using SelfImport5
            import SelfImport5: overload
            overload(::Int) = :int
            end # module SubSubSubSubSubModule
            end # module SubSubSubSubModule
            end # module SubSubSubModule
            end # module SubSubModule
            end # module SubModule
            call_overload(x::Number) = overload(x)
        end)) do res
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end

    # Suppress noisy `missing` comparisons when analyzing from broad signatures.
    test_package_file(:(module Issue542_1
            struct Issue542Typ end
            isa542(x) = x == Issue542Typ() ? true : false
        end);
        base_setup=Returns(nothing)) do res
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end
    test_package_file(:(module Issue542_2
            struct Issue542Typ end
            isa542(x) = x == Issue542Typ() ? true : false
        end);
        base_setup=Returns(nothing),
        ignore_missing_comparison=false) do res
        @test isnothing(res.res.toplevel_error_report)
        @test isa(only(res.res.inference_error_reports), NonBooleanCondErrorReport)
    end

    # special cases for `reduce_empty` and `mapreduce_empty`
    test_package_file(:(module ReduceEmpty
            reducer(a::Vector{String}) = maximum(length, a)
        end);
        base_setup=Returns(nothing)) do res
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end

    test_package_file(:(module Issue554_1
            using PkgAnalysisDep: Inner.func3
            callfunc3() = func3()
        end)) do res
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end
    test_package_file(:(module Issue554_2
            using PkgAnalysisDep: Inner.func3 as func
            callfunc() = func()
        end)) do res
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end
    test_package_file(:(module Issue554_3
            import PkgAnalysisDep: Inner.func3
            callfunc3() = func3()
        end)) do res
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end
    test_package_file(:(module Issue554_4
            import PkgAnalysisDep: Inner.func3 as func
            callfunc() = func()
        end)) do res
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end
    test_package_file(:(module Issue554
            using LinearAlgebra: BLAS.BlasFloat
            issue554(x::BlasFloat) = x
        end);
        base_setup = function ()
            Pkg.add("LinearAlgebra", io=devnull)
        end) do res
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end

    # aviatesk/JET.jl#619: allow relative module that is overly deep in a package loading
    test_package_file(:(module Issue619
            module Inner
            abstract type AbstractType619 end
            end # module Inner
            using .Inner
            import ..Inner: AbstractType619 # this line works if loaded as a package
            struct ConcreteType619 <: AbstractType619 end
        end)) do res
        @test isnothing(res.res.toplevel_error_report)
        @test isempty(res.res.inference_error_reports)
    end
    let res = @analyze_toplevel module Issue619
            module Inner
            abstract type AbstractType619 end
            end # module Inner
            using .Inner
            import ..Inner: AbstractType619 # this line should error if loaded as a script
            struct ConcreteType619 <: AbstractType619 end
        end # module Issue619
        report = res.res.toplevel_error_report
        @test report isa ActualErrorWrapped
        @test report.err isa UndefVarError
        @test report.err.var === :Inner
    end
end

# aviatesk/JET.jl#597: don't try to concrete-interpret `:jl_extern_c`
@testset "repeated @ccallable analysis" begin
    old = Pkg.project().path
    try
        Pkg.activate(; temp=true, io=devnull)
        Pkg.develop(; path=normpath(FIXTURES_DIR, "JET597"), io=devnull)
        Pkg.precompile(; io=devnull)

        using JET597

        filename = pathof(JET597)::String
        pkgid = Base.PkgId(JET597)
        for _ in 1:2
            interp = JETConcreteInterpreter(JETAnalyzer(;
                ignore_missing_comparison=true, ignore_throws=true))
            res = JET.analyze_and_report_file!(interp, filename, pkgid;
                analyze_from_definitions=true, concretization_patterns=[:(x_)],
                toplevel_logger=nothing)
            @test isnothing(res.res.toplevel_error_report)
        end
    finally
        Pkg.activate(old; io=devnull)
    end
end

end # module test_virtualprocess
