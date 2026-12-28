"""
    abstract type ToplevelErrorReport end

An interface type for reports that JET collects during top-level processing,
including parsing and partial concrete interpretation.
All concrete subtypes of `ToplevelErrorReport` must have the following fields:
- `file::String`: the path to the source file associated with the report
- `line::Int`: the source line associated with the report

See also: [`virtual_process`](@ref), [`ConcreteInterpreter`](@ref)
"""
abstract type ToplevelErrorReport end

"""
    ToplevelErrorReport()

In order for `Report <: ToplevelErrorReport` to implement the interface,
it should satisfy the following requirements:

- **Required fields** \\
  `Report` should have the following fields:
  * `file::String`: the filename of this error
  * `line::Int`: the line number of this error

- **Required overloads** \\

  * [`JETInterface.print_report(io::IO, report::Report)`](@ref print_report)
"""
ToplevelErrorReport()

"""
    abstract type ToplevelWarningReport end

A nonfatal diagnostic produced by JET during top-level processing. Concrete
subtypes must have `file::String` and `line::Int` fields and implement
[`JETInterface.print_report(io::IO, report)`](@ref print_report).
Warnings are stored in `VirtualProcessResult.toplevel_warning_reports` and do
not stop analysis. Warnings logged by user code or dependencies are not captured.
"""
abstract type ToplevelWarningReport end

# Top-level diagnostic interface
function Base.getproperty(er::Union{ToplevelErrorReport,ToplevelWarningReport}, sym::Symbol)
    return if sym === :file
        getfield(er, sym)::String
    elseif sym === :line
        getfield(er, sym)::Int
    else
        getfield(er, sym) # fallback
    end
end

function print_syntax_diagnostic(io::IO, diagnostic::JS.Diagnostic, source::JS.SourceFile)
    if markdown_rendering(io)
        print_markdown_codeblock(io, sprint(JS.show_diagnostic, diagnostic, source; context=io))
    else
        JS.show_diagnostic(io, diagnostic, source)
    end
end

struct ParseErrorReport <: ToplevelErrorReport
    diagnostic::JS.Diagnostic
    source::JS.SourceFile
    file::String
    line::Int
    function ParseErrorReport(diagnostic::JS.Diagnostic, source::JS.SourceFile)
        line = JS.source_line(source, JS.first_byte(diagnostic))
        return new(diagnostic, source, source.filename::String, line)
    end
end
function print_report(io::IO, report::ParseErrorReport)
    print_summary(io, "Syntax error: $(report.diagnostic.message)")
    print_syntax_diagnostic(io, report.diagnostic, report.source)
end

"""
    ParseWarningReport <: ToplevelWarningReport

A nonfatal parser diagnostic, with its source location and source text.
"""
struct ParseWarningReport <: ToplevelWarningReport
    diagnostic::JS.Diagnostic
    source::JS.SourceFile
    file::String
    line::Int
    function ParseWarningReport(diagnostic::JS.Diagnostic, source::JS.SourceFile)
        line = JS.source_line(source, JS.first_byte(diagnostic))
        return new(diagnostic, source, source.filename::String, line)
    end
end
function print_report(io::IO, report::ParseWarningReport)
    print_summary(io, "Syntax warning: $(report.diagnostic.message)")
    print_syntax_diagnostic(io, report.diagnostic, report.source)
end

"""
    UnsupportedFeatureReport <: ToplevelWarningReport

A limitation for which JET continues analysis with an approximation. The message
explains the unsupported feature and how the analyzed code differs from it, and is
printed below a header common to all unsupported features.
For example, JET reports `include(mapexpr, filename)` with this report and analyzes the
included file without applying `mapexpr`.
"""
struct UnsupportedFeatureReport <: ToplevelWarningReport
    message::String
    file::String
    line::Int
end
function print_report(io::IO, report::UnsupportedFeatureReport)
    print_summary(io,
        "JET analyzes this code approximately because it uses an unsupported feature.")
    print_wrapped(io, report.message)
end

# TODO Use JuliaLowering.jl
struct MacroExpansionErrorReport <: ToplevelErrorReport
    err
    st::Base.StackTraces.StackTrace
    file::String
    line::Int
end
print_report(io::IO, report::MacroExpansionErrorReport) =
    print_error_report(io, "JET could not expand a macro in this code", report.err, report.st)

# TODO Use JuliaLowering.jl
struct LoweringErrorReport <: ToplevelErrorReport
    err
    file::String
    line::Int
    st::Base.StackTraces.StackTrace
    LoweringErrorReport(@nospecialize(err), file::String, line::Int, st::Base.StackTraces.StackTrace) = new(err, file, line, st)
    LoweringErrorReport(@nospecialize(msg), file::String, line::Int) = new(msg, file, line)
end
function print_report(io::IO, report::LoweringErrorReport)
    if isdefined(report, :st)
        print_error_report(io, "JET could not lower this code", report.err, report.st)
    else
        print_summary(io, "Syntax error: $(report.err)"; body = false)
    end
end

# wraps general errors from actual execution
struct ActualErrorWrapped <: ToplevelErrorReport
    err
    st::Base.StackTraces.StackTrace
    file::String
    line::Int
    function ActualErrorWrapped(@nospecialize(err), st, file, line)
        return new(err, st, file, line)
    end
end
print_report(io::IO, report::ActualErrorWrapped) =
    print_error_report(io, "JET could not execute this top-level code", report.err, report.st)

struct DependencyError <: ToplevelErrorReport
    pkg::String
    dep::String
    file::String
    line::Int
end
function print_report(io::IO, report::DependencyError)
    (; pkg, dep) = report
    # NOTE the wording should sync with `Base.require`
    print_summary(io, "Package $pkg does not have $dep in its dependencies.")
    println_wrapped(io,
        "You may have a partially installed environment. Try `Pkg.instantiate()` to ensure " *
        "all packages in the environment are installed.";
        prefix="- ")
    println_wrapped(io,
        "Or, if you have $pkg checked out for development and have added $dep as a " *
        "dependency but haven't updated your primary environment's manifest file, try " *
        "`Pkg.resolve()`.";
        prefix="- ")
    print_wrapped(io, "Otherwise you may need to report an issue with $pkg"; prefix="- ")
end

struct RecursiveIncludeErrorReport <: ToplevelErrorReport
    duplicated_file::String
    files::Vector{String}
    file::String
    line::Int
end
function print_report(io::IO, report::RecursiveIncludeErrorReport)
    (; duplicated_file, files) = report
    print_summary(io, "Recursive `include` detected: `$duplicated_file` is already being included.")
    println(io, "Include chain:")
    for file in files
        println(io, "- `$file`")
    end
    print(io, "- `$duplicated_file`")
end

# thrown by `JuliaInterpreter.step_expr!(::ConcreteInterpreter, ...)` when the concrete
# execution of a single top-level statement exceeds `concretization_timeout`
struct ConcretizationTimeoutError <: Exception
    timeout::Float64
end

struct ConcretizationTimeoutErrorReport <: ToplevelErrorReport
    timeout::Float64
    st::Base.StackTraces.StackTrace # interpreted calls that were running, innermost first
    file::String
    line::Int
end
function print_report(io::IO, report::ConcretizationTimeoutErrorReport)
    print_summary(io,
        "JET stopped the concrete execution of this top-level statement after " *
        "$(report.timeout) seconds (`concretization_timeout`).")
    println_wrapped(io,
        "JET executes top-level code concretely when it contains `function` or `struct` " *
        "definitions, `@eval` calls, in-place updates of concretized values, or code matching " *
        "`concretization_patterns`. This statement exceeded the time limit, possibly due to " *
        "interpretation overhead, a long-running computation, or nontermination. The rest of " *
        "the statement was not executed, and JET stopped the entire top-level analysis without " *
        "analyzing this statement or any subsequent statements.")
    println(io)
    println_wrapped(io,
        "Move the definitions or `@eval` calls out of the long-running code, so that JET " *
        "analyzes the code instead of executing it.";
        prefix="- ")
    if !isempty(report.st)
        println_wrapped(io,
            "If the stacktrace shows code that normally finishes quickly, interpretation " *
            "overhead may be causing the timeout. Add a `concretization_patterns` entry " *
            "matching the enclosing top-level block to run its function calls natively. This " *
            "executes the entire matching block, including any side effects, and " *
            "`concretization_timeout` cannot interrupt those native calls.";
            prefix="- ")
    end
    println_wrapped(io,
        "If the code is expected to run this long, raise `concretization_timeout`.";
        prefix="- ")
    if !isempty(report.st)
        if markdown_rendering(io)
            println(io)
            # `show_backtrace` prints a newline before its `Stacktrace:` heading
            stacktrace = sprint(Base.show_backtrace, report.st; context=io)
            print_markdown_codeblock(io, lstrip(stacktrace, '\n'))
        else
            Base.show_backtrace(io, report.st) # adds a `Stacktrace:` heading
        end
    end
end

# An error raised in an interpreted callee frame, with the native backtrace of the throw
# and the interpreted stack at that point. Both are recorded at the innermost frame: the
# frames are recycled while the error unwinds toward the top-level frame, and a rethrow
# from an interpreted handler replaces the native backtrace. The backtrace is kept raw and
# symbolized only when reported, since interpreted code may catch errors in a loop.
struct CalleeError
    err
    bt::Vector{Union{Ptr{Nothing},Base.InterpreterIP}}
    st::Base.StackTraces.StackTrace
    CalleeError(@nospecialize(err), bt::Vector{Union{Ptr{Nothing},Base.InterpreterIP}},
                st::Base.StackTraces.StackTrace) = new(err, bt, st)
end

# a special exception type that is supposed to be thrown only by `JuliaInterpreter.lookup(::ConcreteInterpreter)`
struct MissingConcretizationError <: Exception
    isconst::Bool
    var::GlobalRef
    assignment::Union{Nothing,ToplevelAssignment}
end

struct MissingConcretizationErrorReport <: ToplevelErrorReport
    isconst::Bool
    var::GlobalRef
    assignment::Union{Nothing,ToplevelAssignment}
    file::String
    line::Int
end
function print_report(io::IO, report::MissingConcretizationErrorReport)
    (; isconst, var, assignment) = report
    (; mod, name) = var
    print_summary(io,
        "`$mod.$name` is used while JET is processing top-level definitions, so JET needs " *
        "its concrete value (the actual runtime value).")
    assignment_desc = assignment === nothing ? "the assignment" :
        "the assignment at `$(assignment.file):$(assignment.line)`"
    println_wrapped(io,
        "JET tracked that the binding exists, but it did not actually evaluate " *
        "$assignment_desc that gives this binding its value.")
    println(io)
    if !isconst
        println_wrapped(io,
            "If `$name` is intended to be a stable configuration value, consider declaring it " *
            "as a constant, e.g. `const $name = ...`. This helps only when JET can infer the " *
            "concrete value from the right-hand side without executing the assignment.";
            prefix="- ")
        add_entry = "Otherwise, or if JET still cannot determine the value, add"
    else
        add_entry = "Add"
    end
    entry = "$add_entry a `concretization_patterns` entry for the assignment. This tells " *
        "JET to actually evaluate top-level code that matches the pattern."
    patternex = assignment === nothing ? nothing : assignment.pattern
    if patternex !== nothing
        pattern = sprint(Base.show_unquoted, patternex)
        println_wrapped(io, "$entry For example:"; prefix="- ")
        println(io, "  `report_file(\"path/to/file.jl\"; concretization_patterns = [:($pattern)])`")
        println_wrapped(io,
            "Use a specific pattern when possible, because matching code is executed.";
            prefix="  ")
    elseif contains_macrotools_metavariable(name)
        println_wrapped(io,
            "$entry However, `MacroTools.@capture` treats `$name` itself as a catchall that " *
            "matches any expression, so a pattern like `:($name = x_)` would match every " *
            "assignment, not just this one. Consider renaming the binding first.";
            prefix="- ")
    elseif assignment !== nothing
        println_wrapped(io,
            "$entry Patterns are matched against whole top-level statements, and JET could " *
            "not derive one from the statement holding that assignment, so the pattern has " *
            "to be written by hand to match the statement as it appears in the source.";
            prefix="- ")
    else
        println_wrapped(io,
            "$entry Patterns are matched against whole top-level statements, and JET could " *
            "not identify the statement that assigns this binding, so the pattern has to be " *
            "written by hand to match that statement as it appears in the source.";
            prefix="- ")
    end
    print_wrapped(io,
        "As a last resort, use `concretization_patterns = [:(x_)]` to evaluate all top-level " *
        "code in the module. This may run side effects and can make analysis slower.";
        prefix="- ")
end

const DEFAULT_CONCRETIZATION_TIMEOUT = 10.0

"""
Configuration options for top-level analysis.
These options apply to all entry points described in the
[top-level analysis entry points](@ref jetanalysis-toplevel-entry) section.

---
- `context::Module = Main` \\
  The module context in which JET simulates top-level execution.

  This option is useful for analyzing a submodule's source file without
  starting analysis from the root module. For example, analyze `Base.Math`
  with `Base` as its parent module:
  ```julia-repl
  julia> report_file(JET.fullbasepath("math.jl");
                     context = Base,
                     analyze_from_definitions = true)
  ```

  By default, JET virtualizes `context`. This allows repeated analysis in the
  same session without errors such as `invalid redefinition of constant ...`
  and prevents analyzed definitions from being written directly into the
  original module. See [`virtualize_module_context`](@ref) for details.
---
- `analyze_from_definitions::Union{Bool,Symbol} = false` \\
  If `true`, after top-level processing completes, JET starts analysis from
  collected signatures of top-level definitions, such as method signatures.
  It does so only when top-level processing completes without a fatal error.

  This is useful for packages that contain definitions but no top-level call
  sites that exercise them. It allows JET to begin analysis from method or
  type definitions without requiring a separate driver file that calls the
  package.

  When set to `name::Symbol`, JET uses the interpreted signatures of methods
  named `name` as analysis entry points. For example, a script that uses
  `@main` can set `analyze_from_definitions = :main`.

  !!! warning
      This feature is experimental and may produce many false-positive errors,
      especially for large packages with many dependencies. When a file containing
      top-level call sites is available, such as `test/runtests.jl`, analyzing that
      file is generally preferable.
      Concrete call sites usually produce more accurate results than potentially
      abstract method signatures.

  Also see: [`report_file`](@ref), [`report_package`](@ref)
---
- `concretization_patterns = Any[]` \\
  Accepts an iterable of surface-syntax expression patterns that customize
  which top-level code blocks JET concretely executes. JET normalizes each
  supplied pattern, collects the patterns in a `Vector{Any}`, and combines
  them with built-in patterns that concretize type-alias assignments.

  JET splits top-level input into code blocks and processes them sequentially
  to simulate Julia's top-level execution. Within each block, JET concretely
  interprets statements required to establish top-level definitions and their
  dependencies. It analyzes the remaining statements abstractly rather than
  executing application code and its possible side effects.

  JET does not currently track concrete-value dependencies between separately
  processed blocks. Concretization can therefore fail when a selected
  statement needs a global value assigned in another block that JET left for
  abstract interpretation instead of concretely executing.

  This can occur when macro expansion accesses a global variable, as in:
  > test/fixtures/concretization_patterns.jl
  $(let path = normpath(
        @__DIR__, "..", "..", "test", "fixtures", "concretization_patterns.jl")
      text = read(path, String)
      lines = split(text, '\n')
      pushfirst!(lines, "```julia"); push!(lines, "```")
      join(lines, "\n  ")
  end)

  To work around this limitation, list surface-syntax expression patterns in
  `concretization_patterns`. Before macro expansion and lowering, JET matches
  each top-level block against these patterns. When a pattern matches, JET
  concretely executes the entire block, overriding its default per-statement
  selection. The calls made by such a block run natively rather than in the
  interpreter, so they execute at full speed, but `concretization_timeout` can
  then stop the block only between its own statements.

  JET uses MacroTools.jl [expression patterns](https://fluxml.ai/MacroTools.jl/stable/pattern-matching/),
  so any pattern accepted by `MacroTools.@capture` can be used. For example:
  ```julia
  concretization_patterns = [:(const GLOBAL_CODE_STORE = Dict())]
  ```
  This ensures that the assignment to `GLOBAL_CODE_STORE` is concretely
  executed before later macro expansion needs its value.

  To inspect JET's concretization plan, set the `$(repr(JET_LOGGER_LEVEL))` property of
  `toplevel_logger` to `$JET_LOGGER_LEVEL_DEBUG` ("debug"). Debug output shows:
  - which blocks match `concretization_patterns` and are concretely executed
  - which statements JET selects by default, where `t` marks concretely
    interpreted statements, `m` marks global declarations materialized without
    concretizing the enclosing control flow, and `f` marks abstractly analyzed
    statements
  ```julia-repl
  julia> report_file("test/fixtures/concretization_patterns.jl";
                     concretization_patterns = [:(const GLOBAL_CODE_STORE = Dict())],
                     toplevel_logger = IOContext(stdout, :JET_LOGGER_LEVEL => 1))
  ```
  ```
  [toplevel-debug] virtualized the context of Main (took 0.003 sec)
  [toplevel-debug] entered into test/fixtures/concretization_patterns.jl
  [toplevel-debug] concretization pattern `const GLOBAL_CODE_STORE = Dict()` matched `const GLOBAL_CODE_STORE = Dict()` at test/fixtures/concretization_patterns.jl:2
  [toplevel-debug] concretization plan at test/fixtures/concretization_patterns.jl:4:
  1 f 1 ─      \$(Expr(:thunk, CodeInfo(
      @ none within `top-level scope`
  1 ─     return \$(Expr(:method, Symbol("@with_code_record")))
  )))
  2 t │        \$(Expr(:method, Symbol("@with_code_record")))
  3 t │   %3 = Core.Typeof(var"@with_code_record")
  4 t │   %4 = Core.svec(%3, Core.LineNumberNode, Core.Module, Core.Any)
  5 t │   %5 = Core.svec()
  6 t │   %6 = Core.svec(%4, %5, \$(QuoteNode(:(#= test/fixtures/concretization_patterns.jl:4 =#))))
  7 t │        \$(Expr(:method, Symbol("@with_code_record"), :(%6), CodeInfo(
      @ test/fixtures/concretization_patterns.jl:5 within `none`
  1 ─      \$(Expr(:meta, :nospecialize, :(a)))
  │        Base.setindex!(GLOBAL_CODE_STORE, a, __source__)
  │   @ test/fixtures/concretization_patterns.jl:6 within `none`
  │   %3 = esc(a)
  └──      return %3
  )))
  8 f └──      return var"@with_code_record"
  [toplevel-debug] concretization plan at test/fixtures/concretization_patterns.jl:11:
  1 f 1 ─      \$(Expr(:thunk, CodeInfo(
      @ none within `top-level scope`
  1 ─     return \$(Expr(:method, :foo))
  )))
  2 t │        \$(Expr(:method, :foo))
  3 t │   %3 = Core.Typeof(foo)
  4 t │   %4 = Core.svec(%3, Core.Any)
  5 t │   %5 = Core.svec()
  6 t │   %6 = Core.svec(%4, %5, \$(QuoteNode(:(#= test/fixtures/concretization_patterns.jl:11 =#))))
  7 t │        \$(Expr(:method, :foo, :(%6), CodeInfo(
      @ test/fixtures/concretization_patterns.jl:11 within `none`
  1 ─ %1 = identity(a)
  └──      return %1
  )))
  8 f └──      return foo
  [toplevel-debug] concretization plan at test/fixtures/concretization_patterns.jl:13:
  1 f 1 ─ %1 = foo(10)
  2 f └──      return %1
  [toplevel-debug]  exited from test/fixtures/concretization_patterns.jl (took 0.032 sec)
  ```

  Also see: the `toplevel_logger` section below and [`virtual_process`](@ref).
---
- `concretization_timeout::Real = $(DEFAULT_CONCRETIZATION_TIMEOUT)` \\
  The time in seconds that JET allows for concretely executing a single
  top-level statement, excluding statement selection and interpreter setup.
  JET executes top-level code concretely when it contains
  `function` or `struct` definitions, `@eval` calls or in-place updates of
  concretized values, and such code may run for a long time or, within a loop,
  never terminate. When the execution is still running after the timeout, JET
  stops it at the next interpreted statement, including statements of functions
  called from the top-level code, reports a `ConcretizationTimeoutErrorReport`
  showing the calls that were running, and stops the entire top-level analysis.
  Code passed to `Core.eval`, as by `@eval`, is interpreted as well. Code that
  runs natively, such as `ccall`s, builtins, the `__init__` functions of modules
  evaluated by `Core.eval` and the calls of blocks selected by
  `concretization_patterns`, cannot be interrupted.
  The time spent in `include`d files and in module-loading statements handled
  by JET is not counted.
  Set `Inf` to disable the timeout.
---
- `testset_failfast::Bool = true` \\
  When `true`, JET analyzes test sets as if they were declared with
  `failfast=true`, i.e. as if the tests were run with `JULIA_TEST_FAILFAST=true`.
  Since a failing test aborts a fail-fast test set, JET analyzes the code after
  `@test ex` assuming that `ex` is `true`, and does not report errors in the
  cases that the test rules out:
  ```julia
  @testset "foo" begin
      x = rand((0, nothing))
      @test x isa Int
      sin(x) # not reported as `sin(::Nothing)`, since `x` is an `Int` here
  end
  ```
  Test sets that specify `failfast=false`, test sets of a custom type, and the
  test sets nested in them are analyzed as declared. When `false`, JET analyzes
  as fail-fast only the test sets that specify `failfast=true`, the test sets
  nested in them, and the files included from them.
  Note that the code after a test that always fails is not analyzed, while
  JET reports such a test.
---
- `toplevel_logger::Union{Nothing,IO} = nothing` \\
  If an `IO` object is provided, JET writes top-level analysis logs to it.
  Set the logging level with the `$(repr(JET_LOGGER_LEVEL))` `IO` property.
  Supported logging levels are $(JET_LOGGER_LEVELS_DESC).

  Examples:
  - Write logs to `stdout` at the default level:
    ```julia-repl
    julia> report_file(filename; toplevel_logger = stdout)
    ```
  - Write logs to `io::IOBuffer` at the "debug" level:
    ```julia-repl
    julia> logger = IOContext(
               io, $(repr(JET_LOGGER_LEVEL)) => $JET_LOGGER_LEVEL_DEBUG)

    julia> report_file(filename; toplevel_logger = logger)
    ```
---
- `virtualize::Bool = true` \\
  When `true`, JET processes input in a virtualized version of the root module context.

  Disabling virtualization is intended mainly for testing or debugging,
  because top-level processing can mutate `context` and repeated analysis can
  trigger redefinition errors.
  See [`virtualize_module_context`](@ref) for implementation details.
---
"""
struct ToplevelConfig
    pkgid::Union{Nothing,PkgId}
    context::Module
    analyze_from_definitions::Union{Bool,Symbol}
    concretization_patterns::Vector{Any}
    concretization_timeout::Float64
    testset_failfast::Bool
    virtualize::Bool
    toplevel_logger # ::Union{Nothing,IO}
    function ToplevelConfig(
        pkgid::Union{Nothing,PkgId} = nothing;
        context::Module = Main,
        analyze_from_definitions::Union{Bool,Symbol} = false,
        concretization_patterns = Any[],
        concretization_timeout::Real = DEFAULT_CONCRETIZATION_TIMEOUT,
        testset_failfast::Bool = true,
        virtualize::Bool = true,
        toplevel_logger::Union{Nothing,IO} = nothing,
        __jetconfigs...)
        concretization_timeout > 0 || throw(ArgumentError(
            "`concretization_timeout` must be positive, got $concretization_timeout"))
        concretization_patterns = Any[striplines(normalise(x)) for x in concretization_patterns]
        for pat in default_concretization_patterns()
            push!(concretization_patterns, striplines(normalise(pat)))
        end
        if isa(toplevel_logger, IO)
            @assert jet_logger_level(toplevel_logger) in keys(JET_LOGGER_LEVELS) "toplevel_logger's $JET_LOGGER_LEVEL should be either of $JET_LOGGER_LEVELS_DESC"
        end
        return new(
            pkgid,
            context,
            analyze_from_definitions,
            concretization_patterns,
            Float64(concretization_timeout),
            testset_failfast,
            virtualize,
            toplevel_logger)
    end
end

should_analyze_from_definitions(config::ToplevelConfig) = config.analyze_from_definitions !== false

default_concretization_patterns() = (
    # concretize type aliases
    # https://github.com/aviatesk/JET.jl/issues/237
    :(const T_ = U_{P__}), :(T_ = U_{P__}),
)

const toplevel_logger_io_lock = ReentrantLock()

@nospecialize
toplevel_logger(f, config::ToplevelConfig; kwargs...) =
    toplevel_logger(f, config.toplevel_logger; kwargs...)
function toplevel_logger(
        f, io;
        filter = ≥(DEFAULT_LOGGER_LEVEL),
        pre = nothing
    )
    isa(io, IO) || return false
    level = jet_logger_level(io)
    filter(level) || return
    # N.B. When calling this logger from a parallel execution task (`Threads.@spawn`),
    # particularly when calling multiple `print`s, irregular scrambling of print
    # behavior was observed (Julia v1.12).
    # The workaround here is that we first use `IOBuffer` to initially obtain the string
    # that should be printed, and then perform the actual IO writing with a single `print`
    # call (while also setting a global lock for IO writing).
    # By doing this, printing does not seem to get scrambled when called from `Threads.@spawn`.
    buf = IOBuffer()
    ioctx = IOContext(buf, io)
    pre === nothing || pre(ioctx)
    print(ioctx, "[toplevel-", JET_LOGGER_LEVELS[level], "] ")
    f(ioctx)
    log = String(take!(buf))
    if Threads.nthreads(:interactive) == 0 && Threads.nthreads(:default) == 1
        # In this case, the original task is busy, so without sequential execution,
        # logs will not be output
        print(io, log)
    else
        # Without `Threads.@spawn :interactive`, when the caller's task thread is busy,
        # task switching may not occur and logs may not appear
        wait(Threads.@spawn :interactive @lock toplevel_logger_io_lock print(io, log))
    end
end
@specialize

const Actual2Virtual = Pair{Module,Module}

const ModuleRangeInfo = Pair{UnitRange{Int},Module}
struct AnalyzedFileInfo
    module_range_infos::Vector{ModuleRangeInfo}
end
AnalyzedFileInfo() = AnalyzedFileInfo(ModuleRangeInfo[])

struct SignatureInfo
    filename::String
    mod::Module
    tt::Type
    src
    # the location of the definition, as `Method.file` and `Method.line`:
    # `src` may carry no line information, e.g. for `f() = 1`
    linenode::LineNumberNode
    SignatureInfo(
        filename::AbstractString, mod::Module, @nospecialize(tt::Type), @nospecialize(src),
        linenode::LineNumberNode
    ) = new(filename, mod, tt, src, linenode)
end

"""
    res::VirtualProcessResult

- `res.analyzed_files::Dict{String,AnalyzedFileInfo}`: analyzed files and the
  source ranges associated with each module in those files.
- `res.toplevel_error_report::Union{Nothing,ToplevelErrorReport}`: the first
  fatal error during parsing, macro expansion, lowering, or partial concrete
  interpretation, or `nothing` on success. A fatal error stops the entire
  top-level analysis and takes precedence over warning and inference reports.
- `res.toplevel_warning_reports::Vector{ToplevelWarningReport}`: nonfatal
  diagnostics produced by JET, including parser warnings and unsupported
  features. These are returned alongside inference reports when processing
  succeeds, rather than also being logged with `@warn`.
- `res.inference_error_reports::Vector{InferenceErrorReport}`: reports of
  potential errors found by `ToplevelAbstractAnalyzer`.
- `res.signature_infos::Vector{SignatureInfo}`: method signatures collected
  for analysis from top-level definitions.
- `res.actual2virtual::Union{Actual2Virtual,Nothing}`: maps the actual root
  module to its virtual counterpart, or is `nothing` when module
  virtualization is disabled.

The legacy `res.toplevel_error_reports` property is deprecated and will be
removed in a future release. It emits a deprecation warning and returns a fresh
vector containing the error, or an empty vector on success. Mutating that vector
does not change `res`. Use `res.toplevel_error_report` instead.
"""
mutable struct VirtualProcessResult
    const analyzed_files::Dict{String,AnalyzedFileInfo}
    toplevel_error_report::Union{Nothing,ToplevelErrorReport}
    const toplevel_warning_reports::Vector{ToplevelWarningReport}
    const inference_error_reports::Vector{InferenceErrorReport}
    const signature_infos::Vector{SignatureInfo}
    const actual2virtual::Union{Actual2Virtual,Nothing}
    VirtualProcessResult(actual2virtual::Union{Actual2Virtual,Nothing}) =
        new(Dict{String,AnalyzedFileInfo}(),
            nothing,
            ToplevelWarningReport[],
            InferenceErrorReport[],
            Type[],
            actual2virtual)
end

function Base.getproperty(res::VirtualProcessResult, name::Symbol)
    if name === :toplevel_error_reports
        Base.depwarn("`VirtualProcessResult.toplevel_error_reports` is deprecated and " *
                     "will be removed in a future release. Use `toplevel_error_report`, " *
                     "which is `nothing` on success or a single `ToplevelErrorReport`.",
                     :getproperty)
        report = getfield(res, :toplevel_error_report)
        return report === nothing ? ToplevelErrorReport[] : ToplevelErrorReport[report]
    end
    return getfield(res, name)
end

Base.propertynames(::VirtualProcessResult, private::Bool=false) =
    private ? (fieldnames(VirtualProcessResult)..., :toplevel_error_reports) :
    fieldnames(VirtualProcessResult)

# Unwinds nested modules, includes, and interpreted calls without entering user catch blocks.
struct ToplevelAbort <: Exception end

# Unlike analysis failures, invariant violations escape the analysis API as exceptions.
struct ToplevelInternalError <: Exception
    message::String
end
Base.showerror(io::IO, err::ToplevelInternalError) =
    print(io, "JET internal error: ", err.message)

function defined_modules(res::VirtualProcessResult)
    ret = Set{Module}()
    for (_, analyzed_file_info) in res.analyzed_files
        for module_range_info in analyzed_file_info.module_range_infos
            push!(ret, last(module_range_info))
        end
    end
    ret
end
included_files(res::VirtualProcessResult) = keys(res.analyzed_files)

"""
    InterpretationState

Holds the state needed by ConcreteInterpreter implementations.
"""
mutable struct InterpretationState
    const filename::String
    curline::Int
    world::UInt
    const dependencies::Set{Symbol}
    const context::Module
    const config::ToplevelConfig
    const res::VirtualProcessResult
    const pkg_mod_depth::Int
    const files_stack::Vector{String}
    const syntax_trees::IdDict{JS.SourceFile,Any}
    concretization_deadline::UInt64 # in `time_ns()`, for the current top-level statement
    callee_error::Union{Nothing,CalleeError} # currently unwinding
    # The interpreted stacks of the errors caught in each frame, parallel to the frame's
    # active exceptions. JuliaInterpreter pools frames for reuse, so an entry must be
    # removed whenever its frame exits, whether by returning or by unwinding.
    const caught_callee_errors::IdDict{Frame,Vector{CalleeError}}
    native_calls::Bool # the current statement was selected by `concretization_patterns`
    # The fail-fast mode of the test set enclosing the code of this file (see
    # `testset_failfast`), which is inherited from the test set enclosing the `include` call
    const failfast::Union{Nothing,Bool}
    # The fail-fast modes of the test sets enclosing each line of the code processed so far,
    # from which an `include` call finds the mode for the included file
    const failfast_modes::Dict{Int,Union{Nothing,Bool}}
end
function InterpretationState(
        state::InterpretationState;
        filename::String = state.filename,
        curline::Int = state.curline,
        world::UInt = state.world,
        dependencies::Set{Symbol} = state.dependencies,
        context::Module = state.context,
        pkg_mod_depth::Int = state.pkg_mod_depth,
        failfast::Union{Nothing,Bool} = state.failfast
    )
    # these fields should be shared across all states
    config::ToplevelConfig = state.config
    res::VirtualProcessResult = state.res
    files_stack::Vector{String} = state.files_stack
    syntax_trees::IdDict{JS.SourceFile,Any} = state.syntax_trees
    concretization_deadline = typemax(UInt64)
    return InterpretationState(
        filename,
        curline,
        world,
        dependencies,
        context,
        config,
        res,
        pkg_mod_depth,
        files_stack,
        syntax_trees,
        concretization_deadline,
        #=callee_error=#nothing,
        #=caught_callee_errors=#IdDict{Frame,Vector{CalleeError}}(),
        #=native_calls=#false,
        failfast,
        #=failfast_modes=#Dict{Int,Union{Nothing,Bool}}())
end

"""
    abstract type ConcreteInterpreter <: JuliaInterpreter.Interpreter end

An interface for concretely interpreting selected top-level statements during
[`virtual_process`](@ref) using JuliaInterpreter.

Subtypes must implement:
- `InterpretationState(interp::T) -> InterpretationState`:
  return the interpreter state.
- `ConcreteInterpreter(interp::T, state::InterpretationState) -> T`:
  return an interpreter of type `T` associated with `state`.
- `ToplevelAbstractAnalyzer(interp::T) -> ToplevelAbstractAnalyzer`:
  return the top-level analyzer associated with the interpreter.
"""
:(ConcreteInterpreter)

@noinline function InterpretationState(interp::ConcreteInterpreter)
    InterpType = nameof(typeof(interp))
    error(lazy"""
    Missing `JET.ConcreteInterpreter` API:
    `$InterpType` is required to implement the `JET.InterpretationState(interp::$InterpType) -> JET.InterpretationState` interface.
    """)
end

@noinline function ConcreteInterpreter(interp::ConcreteInterpreter, ::InterpretationState)
    InterpType = nameof(typeof(interp))
    error(lazy"""
    Missing `JET.ConcreteInterpreter` API:
    `$InterpType` is required to implement the `JET.ConcreteInterpreter(interp::$InterpType, state::JET.InterpretationState) -> interp::$InterpType` interface.
    """)
end

@noinline function ToplevelAbstractAnalyzer(interp::ConcreteInterpreter)
    InterpType = nameof(typeof(interp))
    error(lazy"""
    Missing `JET.ConcreteInterpreter` API:
    `$InterpType` is required to implement the `JET.AbstractAnalyzer(interp::$InterpType) -> analyzer::JET.ToplevelAbstractAnalyzer` interface.
    """)
end

"""
    JETConcreteInterpreter

The default implementation of ConcreteInterpreter used by JET's virtual process.
With a built-in analyzer, interpretation can run in JET's fixed world. Custom
analyzers use the calling world so their interface methods remain visible.
"""
struct JETConcreteInterpreter{Analyzer<:ToplevelAbstractAnalyzer} <: ConcreteInterpreter
    analyzer::Analyzer
    state::InterpretationState
    JETConcreteInterpreter(analyzer::Analyzer) where Analyzer<:ToplevelAbstractAnalyzer = new{Analyzer}(analyzer)
    JETConcreteInterpreter(analyzer::Analyzer, state::InterpretationState) where Analyzer<:ToplevelAbstractAnalyzer = new{Analyzer}(analyzer, state)
end

# `ConcreteInterpreter` required interface
InterpretationState(interp::JETConcreteInterpreter) = interp.state
ConcreteInterpreter(interp::JETConcreteInterpreter, state::InterpretationState) = JETConcreteInterpreter(interp.analyzer, state)
ToplevelAbstractAnalyzer(interp::JETConcreteInterpreter) = interp.analyzer

# `ConcreteInterpreter` optional interface
interpret_world(interp::JETConcreteInterpreter) =
    (interp.analyzer isa BasicJETAnalyzer ||
     interp.analyzer isa SoundJETAnalyzer ||
     interp.analyzer isa TypoJETAnalyzer) ? JET_INTERPRET_WORLD[] : nothing

"""
    concretization_patterns(interp::ConcreteInterpreter, filename::AbstractString)

Return an iterable of surface-syntax expression patterns to use while processing
`filename`. The returned patterns are normalized before matching.

This optional interface defaults to the patterns configured in the current
`ToplevelConfig`.
"""
concretization_patterns(interp::ConcreteInterpreter, ::AbstractString) =
    InterpretationState(interp).config.concretization_patterns

"""
    virtual_process(interp::ConcreteInterpreter,
                    x::Union{AbstractString,JS.SyntaxNode},
                    filename::AbstractString,
                    config::ToplevelConfig;
                    overrideex::Union{Nothing,Expr}=nothing) -> res::VirtualProcessResult

Simulates Julia's top-level execution and returns a `VirtualProcessResult`.
The first fatal top-level error aborts processing, including enclosing modules
and files, and is returned as `res.toplevel_error_report`. Ordinary exceptions
caught by interpreted user code do not abort analysis; JET's own interruption
signals cannot be caught by user code. Internal invariant and extension contract
violations are thrown as exceptions rather than returned as reports.

If `x` is an `AbstractString`, this function first parses it into a `JS.SyntaxNode`.
The internal `overrideex` keyword may be used only when `x` is a `JS.SyntaxNode`,
and its value must be an `Expr` with head `:toplevel`.
The expression is analyzed in place of the syntax represented by `x`.
`AbstractString` input does not accept this override.

The function processes each top-level code block (`blk`) in the resulting or
supplied syntax tree as follows:
1. If `blk` is or expands to a `:module` expression, define the module and
   recursively analyze its body in that new module.
2. Otherwise, expand macros and lower `blk`. Skip literal results; a `:thunk`
   result supplies the lowered `CodeInfo`.
3. Use `ConcreteInterpreter` to concretely interpret statements that must not
   be abstracted, such as `:method` definitions; see
   [`partially_interpret!`](@ref).
4. Use `ToplevelAbstractAnalyzer` to analyze the remaining statements
   abstractly.

!!! warning
    To process top-level code sequentially, as the Julia runtime does,
    `virtual_process` splits the input into code blocks and simulates them one
    at a time. This approach does not track concrete-value dependencies
    between separately processed blocks. Consequently, partial interpretation
    of a top-level definition can fail when it needs a global value defined in
    another block that was abstractly rather than concretely interpreted. Use
    `concretization_patterns` to force the relevant blocks to be concretely
    interpreted. See [`ToplevelConfig`](@ref) for details.

!!! warning "Cleanup on interruption"
    When processing aborts, whether because of a fatal error, a concretization
    timeout, a missing concretization, or an internal error, the interpreter unwinds
    without running active user `catch` handlers or `finally` blocks. Side effects
    of concrete execution are not rolled back: for example, `cd(...) do` can leave
    the working directory changed, and `lock(...) do` can leave a lock held after
    analysis exits. Run analysis in a separate Julia process when the state of the
    current process must be preserved.
"""
function virtual_process(interp::ConcreteInterpreter,
                         x::Union{AbstractString,JS.SyntaxNode},
                         filename::AbstractString,
                         config::ToplevelConfig;
                         overrideex::Union{Nothing,Expr}=nothing)
    if config.virtualize
        actual  = config.context

        start = time()
        virtual = virtualize_module_context(actual)
        toplevel_logger(config) do @nospecialize(io::IO)
            sec = round(time() - start; digits = 3)
            println(io, "virtualized the context of $actual (took $sec sec)")
        end

        actual2virtual = Actual2Virtual(actual, virtual)
        context = virtual
    else
        actual2virtual = nothing
        context = config.context
    end

    # Override the configurations for the virtualized module with that for the original package
    # to prevent Preferences.jl from throwing errors. Without this, we will encounter
    # the issues reported at https://github.com/aviatesk/JET.jl/issues/497:
    # ```
    # │ ArgumentError: Module XXX does not correspond to a loaded package!
    # │ Stacktrace:
    # │  [1] get_uuid(m::Module)
    # │    @ Preferences ~/.julia/packages/Preferences/VmJXL/src/utils.jl:8
    # │  [2] var"@load_preference"(__source__::LineNumberNode, __module__::Module, key::Any, default::Any)
    # │    @ Preferences ~/.julia/packages/Preferences/VmJXL/src/Preferences.jl:45
    # ```
    # Note that we can't use the CassetteOverlay-like mechanism here for a cleaner
    # implementation, since Preferences.jl might be called within `macroexpand` or `lower`
    # of the main `_virtual_process!` loop, where we don't have control over execution.
    # Registering the virtual module in the internal `uuid_cache` keeps the override in effect
    # after this analysis, e.g. when a language server expands macros in the virtual module,
    # whereas the documented `main_uuid` is effective only while it is set.
    pkgid = config.pkgid
    old_main_uuid = Preferences.main_uuid[]
    if pkgid !== nothing && pkgid.uuid !== nothing
        if actual2virtual !== nothing
            register_preferences_uuid!(context, pkgid.uuid)
        else
            Preferences.main_uuid[] = pkgid.uuid
        end
    end
    res = VirtualProcessResult(actual2virtual)
    world = Base.get_world_counter()
    state = InterpretationState(
        filename, #=curline=#0, world, #=dependencies=#Set{Symbol}(), context, config,
        res, #=pkg_mod_depth=#0, #=files_stack=#String[],
        #=syntax_trees=#IdDict{JS.SourceFile,Any}(),
        #=concretization_deadline=#typemax(UInt64), #=callee_error=#nothing,
        #=caught_callee_errors=#IdDict{Frame,Vector{CalleeError}}(), #=native_calls=#false,
        #=failfast=#config.testset_failfast,
        #=failfast_modes=#Dict{Int,Union{Nothing,Bool}}())
    interp = ConcreteInterpreter(interp, state)
    try
        virtual_process!(interp, x, overrideex)
    catch err
        err isa ToplevelAbort || rethrow()
        @assert res.toplevel_error_report !== nothing
    finally
        Preferences.main_uuid[] = old_main_uuid
    end

    # analyze collected signatures unless critical error happened
    if should_analyze_from_definitions(config) && res.toplevel_error_report === nothing
        analyze_from_definitions!(interp, config)
    end

    # TODO move this aggregation to `analyze_from_definitions!`?
    unique!(aggregation_policy(ToplevelAbstractAnalyzer(interp)), res.inference_error_reports)

    return res
end

const PREFERENCES_PKGID = Base.PkgId(Base.UUID("21216c6a-2e73-6563-6e65-726566657250"), "Preferences")

# The analyzed code uses the copy of Preferences.jl loaded under its registered UUID, which
# is not JET's own copy when JET is vendored under another UUID in JETLS releases.
# The entries are never removed: virtual modules stay bound in `Main` and are never released,
# so removing them would not free anything. Remove them, including the entries `get_uuid`
# caches for their submodules, if virtual modules ever become releasable.
function register_preferences_uuid!(virtual::Module, uuid::Base.UUID)
    preferences = Base.maybe_root_module(PREFERENCES_PKGID)
    preferences isa Module || return nothing
    uuid_cache = resolve_latest_global(GlobalRef(preferences, :uuid_cache))
    uuid_cache isa Dict{Module,Base.UUID} || return nothing
    uuid_cache[virtual] = uuid
    return nothing
end

# analysis is initiated or entered into new file
function virtual_process!(interp::ConcreteInterpreter,
                          x::Union{AbstractString,JS.SyntaxNode},
                          overrideex::Union{Nothing,Expr}=nothing)
    _virtual_process!(interp, x; overrideex)
end

"""
    virtualize_module_context(actual::Module)

Return a fresh virtual module that provides access to the bindings of `actual`.

Virtualization proceeds in two steps:
1. Use `using` to make the defined names of `actual` available in a sandbox
   module, then export those names from the sandbox.
2. Use `using` in the virtual module to make the sandbox's exported names
   available.

This allows JET to define names in the virtual module even when the same names
already exist in `actual`, without triggering errors such as `cannot assign a
value to variable ... from module ...`. It also allows JET to analyze an
existing module other than `Main` without defining analyzed code directly in
that module.

When `actual` is `Main`, the virtual module also binds `Main` to itself, as `Main` does, so
that e.g. `Main` of `Main.x` in the analyzed code refers to the virtual module.

!!! warning "TODO"
    Because this function relies on `Base.names`, it cannot reproduce names
    made available through `using`.
"""
function virtualize_module_context(actual::Module)
    modpath = split_module_path(actual)

    if length(modpath) ≥ 2
        if modpath[1] === :Main && modpath[2] === :anonymous
            error("can't virtualize an anonymous module")
        end
    end

    virtual = gen_virtual_module(actual)
    sandbox = gen_virtual_module(actual; name = :JETSandboxModule)

    uex = Expr(:(:), Expr(:., :., :., modpath...))
    usage = Expr(:using, uex)
    exprt = Expr(:export)
    unames = uex.args
    enames = exprt.args
    for n in names(actual; all = true, imported = true)
        @invokelatest(isdefinedglobal(sandbox, n)) && continue
        @invokelatest(isdefinedglobal(actual, n)) && push!(unames, Expr(:., n)) # an exported name can be undefined, and `using` of it will throw otherwise
        push!(enames, n)
    end
    Core.eval(sandbox, usage)
    Core.eval(sandbox, exprt)

    usage = Expr(:using, Expr(:., :., :., split_module_path(sandbox)...))
    Core.eval(virtual, usage)
    actual === Main && Core.eval(virtual, :(const Main = $virtual))

    return virtual
end

# A module `mod` defined in the module `virtual` virtualized from `Main` sees the actual
# `Main` through `Core`, so bind `Main` to `virtual` in `mod` as well, unless the body `body`
# of `mod` may define or import a `Main` of its own, which the binding would conflict with.
function bind_virtual_main!(state::InterpretationState, mod::Module, body::Expr)
    actual2virtual = state.res.actual2virtual
    actual2virtual === nothing && return nothing
    actual, virtual = actual2virtual
    if (actual === Main && nameof(mod) !== :Main &&
        in_virtual_module(state.config.pkgid, mod, virtual) && !may_bind_main(body))
        Core.eval(mod, :(const Main = $virtual))
    end
    return nothing
end

# Whether `mod` is `virtual` or a module defined in it, including the virtual package module
# of `pkgid`, which `setup_package_module!` makes its own parent. A module that the analyzed
# code defines elsewhere, e.g. in a file that it includes into the actual `Main`, outlives the
# analysis and keeps referring to the actual `Main`.
function in_virtual_module(pkgid::Union{Nothing,PkgId}, mod::Module, virtual::Module)
    while mod !== virtual
        parent = parentmodule(mod)
        if parent === mod
            return pkgid !== nothing && Base.PkgId(mod) == virtual_package_id(pkgid)
        end
        mod = parent
    end
    return true
end

# Whether `ex` may define or import `Main`, i.e. whether `Main` appears in it other than as
# the module of a qualified name, e.g. `Main.x`, as a value, e.g. in `isdefined(Main, :x)`,
# `@eval Main ex` or `(Main,)`, or in a module path that does not bind it
function may_bind_main(@nospecialize ex)
    ex === :Main && return true
    ex isa Expr || return false
    if isexpr(ex, :., 2) && ex.args[1] === :Main
        return false
    elseif isexpr(ex, :call) && !isempty(ex.args)
        # an argument is a value, or a local variable in a method signature
        return may_bind_main(ex.args[1]) || any(may_bind_main_as_value, ex.args[2:end])
    elseif isexpr(ex, (:kw, :return, :tuple, :vect, :ref))
        return any(may_bind_main_as_value, ex.args)
    elseif isexpr(ex, :(=), 2)
        lhs, rhs = ex.args
        # unlike a method signature, an assignment target, e.g. `(Main, x)`, binds its names
        return (isexpr(lhs, (:call, :where)) ? may_bind_main(lhs) : mentions_main(lhs)) ||
            may_bind_main_as_value(rhs)
    elseif (isexpr(ex, :macrocall, 4) && ex.args[3] === :Main &&
            ex.args[1] in (Symbol("@eval"), :(Base.var"@eval")))
        return may_bind_main(ex.args[4])
    elseif isexpr(ex, :module) # whose body is checked when the module is defined
        return length(ex.args) ≥ 3 && ex.args[end-1] === :Main
    elseif isexpr(ex, (:using, :import))
        # a module usage binds the last name of each path, or its alias, except that `using`
        # binds the name of a whole module only implicitly, which a definition can override
        return any(ex.args) do arg
            isexpr(arg, :(:)) && return any(name -> bound_name(name) === :Main, arg.args[2:end])
            return ex.head === :import && bound_name(arg) === :Main
        end
    end
    return any(may_bind_main, ex.args)
end
may_bind_main_as_value(@nospecialize ex) = ex !== :Main && may_bind_main(ex)
mentions_main(@nospecialize ex) = ex === :Main ||
    (ex isa Expr && !(isexpr(ex, :., 2) && ex.args[1] === :Main) && any(mentions_main, ex.args))
function bound_name(@nospecialize path)
    isexpr(path, (:as, :.)) || return path
    return isempty(path.args) ? nothing : path.args[end]
end

const VIRTUAL_MODULE_NAME = :JETVirtualModule

gen_virtual_module(parent::Module = Main; name = VIRTUAL_MODULE_NAME) =
    Core.eval(parent, :(module $(gensym(name)) end))::Module

struct VirtualSignatureAnalysisJob{Interpreter<:ConcreteInterpreter} <: AbstractSignatureAnalysisJob
    interp::Interpreter
    res::VirtualProcessResult
    progress::PackageAnalysisProgress
    index::Int
    config::ToplevelConfig
    n_sigs::Int
    completion::Base.Event
end

# NOTE when `@generated` function has been defined, signatures of both its entry and
# generator should have been collected, and we will just analyze them separately
# if code generation has failed given the entry method signature, the overload of
# `InferenceState(..., ::AbstractAnalyzer)` will collect `GeneratorErrorReport`
function (job::VirtualSignatureAnalysisJob)()
    (; interp, res, progress, index, config, n_sigs) = job
    (; tt) = res.signature_infos[index]
    try
        # Create a new analyzer with fresh local caches (`inf_cache` and `analysis_results`)
        # to avoid data races between concurrent signature analysis tasks
        analyzer = ToplevelAbstractAnalyzer(interp, non_toplevel_concretized)
        inf_world = CC.get_inference_world(analyzer)
        match = Base._which(tt;
            # NOTE use the latest world counter with `method_table(analyzer)` unwrapped,
            # otherwise it may use a world counter when this method isn't defined yet
            method_table = CC.method_table(analyzer),
            world = inf_world,
            raise = false)
        entrypoint = config.analyze_from_definitions
        if (match !== nothing &&
            (!(entrypoint isa Symbol) || # implies `analyze_from_definitions===true`
             match.method.name === entrypoint))
            @atomic progress.analyzed += 1
            result = analyze_method_signature!(
                analyzer, match.method, match.spec_types, match.sparams)
            reports = get_reports(analyzer, result)
            isempty(reports) || @lock progress.reports_lock append!(progress.reports, reports)
        else
            toplevel_logger(config; pre=clearline) do @nospecialize(io::IO)
                println(io, "couldn't find a single method matching the signature `", tt, "`")
            end
        end
    catch err
        @error "Error analyzing method signature" tt
        Base.showerror(stderr, err, catch_backtrace())
    finally
        done = (@atomic progress.done += 1)
        current_next = @atomic progress.next_interval
        if done >= current_next
            @atomicreplace progress.next_interval current_next => current_next + progress.interval
            toplevel_logger(config; pre=clearline) do @nospecialize(io::IO)
                analyzed = @atomic progress.analyzed
                print(io, "analyzing from top-level definitions ($analyzed/$n_sigs)")
            end
        end
    end
end

function analyze_from_definitions!(interp::ConcreteInterpreter, config::ToplevelConfig)
    start = time()
    res = InterpretationState(interp).res
    n_sigs = length(res.signature_infos)
    n_sigs == 0 && return nothing

    progress = PackageAnalysisProgress(n_sigs)

    toplevel_logger(config) do @nospecialize(io::IO)
        print(io, "analyzing from top-level definitions (0/$n_sigs)")
    end

    jobs = VirtualSignatureAnalysisJob[]
    sizehint!(jobs, n_sigs)
    for i = 1:n_sigs
        push!(jobs, VirtualSignatureAnalysisJob(
            interp, res, progress, i, config, n_sigs, Base.Event()))
    end
    run_signature_analysis_jobs!(jobs)

    append!(res.inference_error_reports, progress.reports)

    toplevel_logger(config; pre=clearline) do @nospecialize(io::IO)
        done = @atomic progress.done
        print(io, "analyzing from top-level definitions ($done/$n_sigs)")
    end
    toplevel_logger(config; pre=println) do @nospecialize(io::IO)
        sec = round(time() - start; digits = 3)
        analyzed = @atomic progress.analyzed
        println(io, "analyzed $analyzed top-level definitions (took $sec sec)")
    end

    return nothing
end

# Clear the entire line and return cursor to beginning
# \e[2K clears the entire line (K=erase line, 2=entire line)
# \r returns cursor to beginning of line
clearline(io) = print(io, "\e[2K\r")

function abort_toplevel_analysis!(state::InterpretationState, @nospecialize report::ToplevelErrorReport)
    if state.res.toplevel_error_report === nothing
        state.res.toplevel_error_report = report
    end
    empty!(state.caught_callee_errors)
    state.callee_error = nothing
    throw(ToplevelAbort())
end

function _virtual_process!(interp::ConcreteInterpreter,
                           s::AbstractString;
                           overrideex::Union{Nothing,Expr}=nothing)
    overrideex === nothing ||
        error("Given full code text `overrideex` does not need to be provided")

    start = time()
    state = InterpretationState(interp)
    (; config, filename) = state
    toplevel_logger(config) do @nospecialize(io::IO)
        println(io, "entered into $(filename)")
    end

    s = String(s)::String
    stream = JS.ParseStream(s)
    JS.parse!(stream; rule=:all)
    sourcefile = JS.SourceFile(stream; filename)
    for diagnostic in stream.diagnostics
        if diagnostic.level === :error
            first_line = JS.source_line(sourcefile, JS.first_byte(stream))
            last_line = JS.source_line(sourcefile, JS.last_byte(stream))
            state.res.analyzed_files[filename] = AnalyzedFileInfo(
                ModuleRangeInfo[first_line:last_line => state.context])
            abort_toplevel_analysis!(state, ParseErrorReport(diagnostic, sourcefile))
        elseif diagnostic.level === :warning
            push!(state.res.toplevel_warning_reports, ParseWarningReport(diagnostic, sourcefile))
        end
    end
    parsed = JS.build_tree(JS.SyntaxNode, stream; filename)
    _virtual_process!(interp, parsed)

    toplevel_logger(config) do @nospecialize(io::IO)
        sec = round(time() - start; digits = 3)
        println(io, " exited from $(filename) (took $sec sec)")
    end

    return state.res
end

struct ConcretizationPlan
    # statements selected for concrete execution together with their data and control
    # dependencies; the control flow of the concrete pass is computed from these alone
    selected::BitVector
    # untyped global declarations under control flow, evaluated in their weak form in
    # program order without selecting the enclosing control flow, and the `:latestworld`s
    # they make redundant
    materialized::BitVector
    # `selected .| materialized`: the statements evaluated by the concrete pass, whose
    # effects the abstract analysis then treats as already in place
    concretized::BitVector
end
ConcretizationPlan() = ConcretizationPlan(falses(0), falses(0), falses(0))

# Print `src` marking each statement `t` (selected), `m` (materialized) or `f` (abstract).
function print_concretization_plan(io::IO, src::CodeInfo, plan::ConcretizationPlan)
    nd = ndigits(length(src.code))
    preprint(::IO) = nothing
    function preprint(io::IO, idx::Int)
        if plan.selected[idx]
            mark, color = "t ", :cyan
        elseif plan.materialized[idx]
            mark, color = "m ", :yellow
        else
            mark, color = "f ", :plain
        end
        printstyled(io, lpad(idx, nd), ' ', mark; color)
    end
    postprint(::IO) = nothing
    postprint(::IO, ::Int, ::Bool) = nothing
    LoweredCodeUtils.print_with_code(preprint, postprint, io, src)
end

# check if all statements of `src` have been concretized
function bail_out_concretized(concretized::BitVector, src::CodeInfo)
    if all(concretized)
        return true
    elseif (length(concretized) == 2 && (concretized[1] && ismoduleusage(src.code[1])) &&
            (!concretized[2] && src.code[2] isa ReturnNode))
        # special case module usage statements
        return true
    end
    return false
end

function contains_macrotools_metavariable(@nospecialize(x))
    if x isa Symbol
        return x === :_ || x === :__ || occursin(r"[^_]_(?:_|_str)?$", String(x))
    elseif x isa Expr
        return contains_macrotools_metavariable(x.head) ||
            any(contains_macrotools_metavariable, x.args)
    elseif x isa QuoteNode
        return contains_macrotools_metavariable(x.value)
    end
    return false
end

"""
    concretization_pattern(@nospecialize x) -> pattern::Union{Nothing,Expr}

Build a `concretization_patterns` entry matching the top-level assignment statement `x`,
by replacing its innermost right-hand side with the `MacroTools` wildcard `x_`.
Only the assignment spine is copied, so the right-hand side, which can be arbitrarily
large, is neither copied nor retained.

Returns `nothing` when `x` is not itself a top-level assignment, e.g. when the assignment
is nested within a `let` block. Since patterns are matched against whole top-level
statements, no useful pattern can be derived from the assignment alone in that case.
Short-form function definitions are rejected too: they never give a global binding its
value, and `:(f(x) = x_)` would concretize every definition of `f`.

A pattern is also rejected when its retained left-hand side contains a symbol that
MacroTools would interpret as a metavariable. Julia allows bindings such as `CONFIG_`,
but MacroTools provides no syntax for matching such symbols literally, so a generated
`:(CONFIG_ = x_)` pattern would match unrelated assignments.
"""
function concretization_pattern(@nospecialize(x))
    if isexpr(x, (:global, :const), 1)
        inner = concretization_pattern(only((x::Expr).args))
        return inner === nothing ? nothing : Expr((x::Expr).head, inner)
    elseif isexpr(x, :(=), 2) && !Base.is_short_function_def(x)
        lhs, rhs = (x::Expr).args
        contains_macrotools_metavariable(lhs) && return nothing
        return Expr(:(=), deepcopy(lhs), @something concretization_pattern(rhs) :x_)
    end
    return nothing
end

toplevel_assignment(@nospecialize(x), file::String, line::Int) =
    ToplevelAssignment(concretization_pattern(x), file, line)

struct VNode
    force_concretize::Bool
    node::JS.SyntaxNode
    x # set if `node` has been expanded (or overridden) # TODO Remove this after JL integration
    VNode(node::JS.SyntaxNode, force_concretize::Bool) = new(force_concretize, node)
    VNode(node::JS.SyntaxNode, @nospecialize(x), force_concretize::Bool) =
        new(force_concretize, node, x)
end

function push_vnode_stack!(vnodes::Vector{VNode}, newnode::JS.SyntaxNode, force_concretize::Bool)
    for i = JS.numchildren(newnode):-1:1
        push!(vnodes, VNode(newnode[i], force_concretize))
    end
    return vnodes
end
function push_vnode_stack!(vnodes::Vector{VNode}, node::JS.SyntaxNode, newex::Expr, force_concretize::Bool)
    for i = length(newex.args):-1:1
        push!(vnodes, VNode(node, newex.args[i], force_concretize))
    end
    return vnodes
end

contains_toplevel(@nospecialize x) =
    isexpr(x, :toplevel) || (isexpr(x, :block) && any(contains_toplevel, x.args))

function find_module_node(node::JS.SyntaxNode)
    for i in 1:JS.numchildren(node)
        child = node[i]
        JS.kind(child) === K"module" && return child
        return @something find_module_node(child) continue
    end
    nothing
end

# `"docstring" module M ... end`
is_moduledoc_node(node::JS.SyntaxNode) =
    JS.kind(node) === K"doc" && JS.kind(node[end]) === K"module"

# `Base.Docs.moduledoc` documents a module from within it, by adding `import Base: @doc` to
# the beginning of a `baremodule` body and the call documenting the module to the end
function split_moduledoc_code(modparts::JuliaInterpreter.ModuleExprParts)
    args = modparts.body.args
    nprologue = modparts.std_imports ? 0 : 1
    length(args) > nprologue || return nothing
    prologue = args[1:nprologue]
    all(isequal(:(import Base: @doc)), prologue) || return nothing
    docex = args[end]
    (isexpr(docex, :call) && !isempty(docex.args) && docex.args[1] === Base.Docs.doc!) ||
        return nothing
    return prologue, docex
end

function general_err_handler(
        @nospecialize(err), st::Vector{Base.StackTraces.StackFrame},
        state::InterpretationState
    )
    report = ActualErrorWrapped(err, st, state.filename, state.curline)
    abort_toplevel_analysis!(state, report)
end

function macro_expansion_err_handler(
        @nospecialize(err), st::Vector{Base.StackTraces.StackFrame},
        state::InterpretationState
    )
    report = MacroExpansionErrorReport(err, st, state.filename, state.curline)
    abort_toplevel_analysis!(state, report)
end

function lowering_err_handler(
        @nospecialize(err), st::Vector{Base.StackTraces.StackFrame},
        state::InterpretationState
    )
    report = LoweringErrorReport(err, state.filename, state.curline, st)
    abort_toplevel_analysis!(state, report)
end

function eval_with_err_handling(state::InterpretationState, x::Expr)
    # `scrub_offset = 1`: `Core.eval`
    with_err_handling(general_err_handler, state; scrub_offset=1) do
        Base.invoke_in_world(state.world, Core.eval, state.context, x)
    end
end

# Make the virtualized module of the analyzed package look like the root module that loading
# the package defines, so that `pathof`, `pkgdir` and `pkgversion` work for it and its
# submodules, wherever they are called from. Like package loading, this gives the module a
# UUID, makes it its own parent, and registers the analyzed file as its origin in
# `Base.pkgorigins`. The UUID is derived from the package UUID rather than being the package
# UUID itself, so that the origin is not shared with the actual package when it is loaded in
# this process from another path, e.g. by Revise. Preferences.jl thus needs the package UUID
# to be registered separately.
function setup_package_module!(state::InterpretationState, pkgmod::Module)
    pkgid = @something state.config.pkgid return nothing
    state.res.actual2virtual === nothing && return nothing
    nameof(pkgmod) === Symbol(pkgid.name) || return nothing
    vpkgid = virtual_package_id(pkgid)
    @ccall jl_set_module_uuid(pkgmod::Any, convert(NTuple{2,UInt64}, vpkgid.uuid::Base.UUID)::NTuple{2,UInt64})::Cvoid
    # Don't do this while generating an image, e.g. in a precompile workload that analyzes a
    # package: Julia takes a module that is its own parent for the package that the image
    # provides, so it would reject the image, or crash when loading it without
    # JuliaLang/julia#65564. The cost is that `pathof` returns `nothing` there, and `pkgdir`
    # and `pkgversion` refer to the package that the image is generated for.
    generating_output() || @ccall jl_set_module_parent(pkgmod::Any, pkgmod::Any)::Cvoid
    @lock Base.require_lock begin
        origin = get!(Base.PkgOrigin, Base.pkgorigins, vpkgid)
        origin.path = state.filename
        # `pkgversion` caches the version here, which may be stale since the last analysis
        origin.version = nothing
    end
    if pkgid.uuid !== nothing
        register_preferences_uuid!(pkgmod, pkgid.uuid)
    end
    return nothing
end

function virtual_package_id(pkgid::PkgId)
    key = pkgid.uuid === nothing ? pkgid.name : string(pkgid.uuid)
    return PkgId(Base.uuid5(VIRTUAL_PACKAGE_UUID_NAMESPACE, key), pkgid.name)
end
const VIRTUAL_PACKAGE_UUID_NAMESPACE = Base.UUID("2f1c5d24-7b0e-4a39-9d6e-8c3b1a5f0e72")

# If `x` is a `function`/`=` definition whose signature contains `@main`,
# rewrite the `@main` macrocall to a plain `main` identifier. This avoids
# macro expansion failure when multiple standalone files defining `@main`
# are analyzed in the same session — the second file's virtual module
# already has `main` imported from the first, causing `@main` expansion
# to error.
# Handles both parenthesized (`(@main)(args)`) and bare (`@main(args)`) forms.
function desugar_main_macrocall(@nospecialize x)
    x isa Expr || return x
    (isexpr(x, :function) || isexpr(x, :(=))) && length(x.args) >= 2 || return x
    sig = x.args[1]
    sig isa Expr || return x
    if isexpr(sig, :call) && length(sig.args) >= 1
        callee = sig.args[1]
        if isexpr(callee, :macrocall) && length(callee.args) >= 1 && callee.args[1] === Symbol("@main")
            # Parenthesized: (:call (:macrocall @main LNN) args...) → (:call :main args...)
            x = Expr(x.head, Expr(:call, :main, sig.args[2:end]...), x.args[2:end]...)
        end
    elseif isexpr(sig, :macrocall) && length(sig.args) >= 1 && sig.args[1] === Symbol("@main")
        # Bare: (:macrocall @main LNN args...) → (:call :main args...)
        call_args = Any[:main]
        for i in 2:length(sig.args)
            sig.args[i] isa LineNumberNode && continue
            push!(call_args, sig.args[i])
        end
        x = Expr(x.head, Expr(:call, call_args...), x.args[2:end]...)
    end
    return x
end

function macroexpand_with_err_handling(state::InterpretationState, x::Expr)
    # `scrub_offset = 3`: `invoke_in_world` -> `macroexpand` -> kwfunc (`macroexpand`)
    with_err_handling(macro_expansion_err_handler, state; scrub_offset=3) do
        # XXX we want to non-recursive, sequential partial macro expansion here,
        # which allows us to collect more fine-grained error reports within macro expansions
        # but it can lead to invalid macro hygiene escaping because of https://github.com/JuliaLang/julia/issues/20241
        Base.invoke_in_world(state.world, macroexpand, state.context, x; recursive = true)
    end
end

function macroexpand_doc_with_err_handling(state::InterpretationState, x::Expr,
                                           expand::Function = macroexpand_doc)
    # `scrub_offset = 3`: `expand` -> `macroexpand` -> kwfunc (`macroexpand`)
    with_err_handling(macro_expansion_err_handler, state; scrub_offset=3) do
        Base.invoke_in_world(state.world, expand, state.context, x)
    end
end

# The parser refers to `Core.@doc` directly for a docstring, whereas an explicit call names
# it through a binding, as in `@doc`, `Base.@doc` or an alias of them
function is_doc_macrocall(state::InterpretationState, x::Expr)
    isexpr(x, :macrocall) && !isempty(x.args) || return false
    name = first(x.args)
    name === GlobalRef(Core, Symbol("@doc")) && return true
    return Base.invoke_in_world(state.world, resolve_global, state.context, name) === Core.var"@doc"
end

# Look up the global that the possibly qualified `name` refers to, without evaluating code
function resolve_global(mod::Module, @nospecialize(name))
    if name isa GlobalRef
        mod, name = name.mod, name.name
    elseif isexpr(name, :., 2)
        mod = resolve_global(mod, name.args[1])
        mod isa Module || return nothing
        name = name.args[2]
        name isa QuoteNode && (name = name.value)
    end
    name isa Symbol && isdefinedglobal(mod, name) || return nothing
    return getglobal(mod, name)
end

# `Base.Docs.docerror` defers the error for an undocumentable expression to the call site
is_docerror(@nospecialize x) = isexpr(x, :call) && !isempty(x.args) && x.args[1] === error

const DOCUMENTED_DEFINITION_HEADS =
    (:(=), :const, :global, :function, :macro, :struct, :abstract, :primitive)

function macroexpand_doc(mod::Module, x::Expr)
    # Reuse the expanded target so that user macros run only once, including when
    # falling back to ordinary `@doc` expansion for macro-generated blocks.
    target = macroexpand(mod, x.args[4]; recursive=true)
    split = isexpr(target, DOCUMENTED_DEFINITION_HEADS)
    doccall = Expr(:macrocall, x.args[1], x.args[2], x.args[3], split ? copy(target) : target)
    if split
        # Base's `define=false` mode registers documentation without redefining the
        # target or introducing the conditional value wrapper used since Julia 1.13.
        # Keep modules and `@__doc__` blocks intact to preserve documentation scope.
        push!(doccall.args, false)
    end
    expanded = macroexpand(mod, doccall; recursive=true)
    if split
        @assert isexpr(expanded, :block)
        return Expr(:block, target, expanded.args...)
    end
    return expanded
end

# The node of the definition that the docstring `x` of `node` documents, if the definition
# can be lowered from `Base.Syntax` separately from the documentation, like `macroexpand_doc`
# splits them
function documented_definition_node(state::InterpretationState, node::JS.SyntaxNode, x::Expr)
    target = x.args[4]
    isexpr(target, DOCUMENTED_DEFINITION_HEADS) || return nothing
    defnode = node[end]
    find_base_syntax(state, defnode) === nothing && return nothing
    # `@doc` expands the macro calls in what it registers as `Expr`s, and lowering the
    # definition would expand them again, which is harmless only for the macros that just
    # annotate arguments, like `@nospecialize`
    contains_macrocall(state, registration_target(target)) && return nothing
    Expr(defnode) == target || return nothing
    return defnode
end

function contains_macrocall(state::InterpretationState, @nospecialize x)
    x isa Expr || return false
    if x.head === :macrocall
        isempty(x.args) && return true
        mac = Base.invoke_in_world(state.world, resolve_global, state.context, x.args[1])
        mac === Base.var"@nospecialize" || mac === Base.var"@specialize" || return true
    end
    return any(@nospecialize(a) -> contains_macrocall(state, a), x.args)
end

# `Base.Docs.docm` registers the documentation of a function, macro or binding from its
# signature or name, so the body or value of `target` can be left out
function registration_target(target::Expr)
    if isexpr(target, (:function, :macro, :(=)), 2)
        return Expr(target.head, target.args[1], nothing)
    elseif isexpr(target, (:const, :global), 1) && isexpr(target.args[1], :(=), 2)
        return Expr(target.head, registration_target(target.args[1]))
    end
    return target
end

# The code registering the documentation of the definition that `documented_definition_node`
# finds
function macroexpand_doc_registration(mod::Module, x::Expr)
    reg = copy(registration_target(x.args[4]))
    doccall = Expr(:macrocall, x.args[1], x.args[2], x.args[3], reg, false)
    expanded = macroexpand(mod, doccall; recursive=true)
    @assert isexpr(expanded, :block)
    return expanded
end

"""
    lower_with_err_handling(
            interp::ConcreteInterpreter, node::JS.SyntaxNode, xblk::Expr, st::Union{Nothing,Base.Syntax}
        ) -> lowered

Lower the top-level statement of `node`. `st` is the `Base.Syntax` of `node` found by
[`find_base_syntax`](@ref) if `xblk` is the unmodified code of `node`, and `nothing` otherwise.
JuliaLowering lowers `st` with its macro calls into code whose debug information records the
byte ranges of the code, whereas the code lowered from `xblk` records only its lines.
"""
function lower_with_err_handling(
        interp::ConcreteInterpreter, ::JS.SyntaxNode, xblk::Expr, st
    )
    state = InterpretationState(interp)

    if st !== nothing
        # `scrub_offset = 1`: `lower_syntax`
        lwr = with_err_handling(syntax_lowering_err_handler, state; scrub_offset=1) do
            Base.invoke_in_world(state.world, lower_syntax, state.context, st, state.world)
        end
        if lwr isa Expr
            check_lowering_error(state, lwr)
            return lwr
        end
    end

    xexpanded = macroexpand_with_err_handling(state, xblk)

    # `scrub_offset = 1`: `lower`
    lwr = with_err_handling(lowering_err_handler, state; scrub_offset=1) do
        Base.invoke_in_world(state.world, lower, state.context, xexpanded)
    end
    check_lowering_error(state, lwr)
    return lwr
end

function check_lowering_error(state::InterpretationState, @nospecialize lwr)
    if isexpr(lwr, :error)
        msg = first(lwr.args)
        # The messages of JuliaLowering start with the `syntax: ` that the report prints as `Syntax error: `.
        msg isa String && (msg = String(chopprefix(msg, "syntax: ")))
        abort_toplevel_analysis!(state, LoweringErrorReport(msg, state.filename, state.curline))
    end
end

@static if isdefinedglobal(Base, :JuliaLowering) && isdefinedglobal(Base, :Syntax)

@doc """
    find_base_syntax(state::InterpretationState, node::JS.SyntaxNode) -> Union{Nothing,Base.Syntax}

Return the `Base.Syntax` of the code of `node` if JuliaLowering lowers the code, parsing the
file of `node` into `Base.Syntax` on the first call for it.
"""
function find_base_syntax(state::InterpretationState, node::JS.SyntaxNode)
    Core._lower === Base.JuliaLowering.core_lowering_hook || return nothing
    sourcefile = JS.sourcefile(node)
    sourcefile.byte_offset == 0 || return nothing
    root = get!(state.syntax_trees, sourcefile) do
        Meta.parseall(String(sourcefile.code);
            filename = something(sourcefile.filename, state.filename),
            lineno = sourcefile.first_line, mod = state.context, type = Base.Syntax)
    end
    # e.g. the parser of JuliaSyntax.jl enabled by `JuliaSyntax.enable_in_core!` returns `Expr`
    root isa Base.Syntax || return nothing
    return find_base_syntax(root, JS.first_byte(node), JS.last_byte(node))
end

# The outermost statement within `st` that spans the bytes from `first_byte` to `last_byte`.
# A node synthesized by the parser, e.g. the `Core.@doc` of a docstring, spans its parent.
function find_base_syntax(st::Base.Syntax, first_byte::Int, last_byte::Int)
    spans(st) = (sr = Base.sourceref(st); sr isa Base.SourceRef &&
                 sr.first_byte == first_byte && sr.last_byte == last_byte)
    while true
        head = Base.head(st)
        if head !== :toplevel && spans(st)
            return head in (:error, :incomplete) ? nothing : st
        end
        Base.is_leaf(st) && return nothing
        parent, st = st, nothing
        for child in Base.children(parent)
            sr = Base.sourceref(child)
            if sr isa Base.SourceRef && sr.first_byte ≤ first_byte && last_byte ≤ sr.last_byte &&
               (!Base.is_leaf(child) || spans(child))
                st = child
                break
            end
        end
        st === nothing && return nothing
    end
end

# Unlike `Meta.lower`, which expands macros in the latest world, expand them in `world`
lower_syntax(mod::Module, st::Base.Syntax, world::UInt) =
    Core._lower(mod, st, world, false, LineNumberNode(0, :none))[1]

# JuliaLowering expands the macro calls in `Base.Syntax` while lowering it, and throws
# `LoadError` for an error raised by the expansion
function syntax_lowering_err_handler(
        @nospecialize(err), st::Vector{Base.StackTraces.StackFrame},
        state::InterpretationState
    )
    err isa LoadError || return lowering_err_handler(err, st, state)
    idx = findfirst(frame -> parentmodule(frame) === Base.JuliaLowering, st)
    idx === nothing || (st = st[1:idx-1])
    # no macro has run if e.g. the macro is not defined
    all(frame -> parentmodule(frame) === Base, st) && (st = empty(st))
    return macro_expansion_err_handler(err.error, st, state)
end

else
find_base_syntax(::InterpretationState, ::JS.SyntaxNode) = nothing
lower_syntax(mod::Module, @nospecialize(st), ::UInt) = lower(mod, st)
syntax_lowering_err_handler(@nospecialize(err), st, state::InterpretationState) =
    lowering_err_handler(err, st, state)
end

function _virtual_process!(interp::ConcreteInterpreter,
                           toplevelnode::JS.SyntaxNode;
                           force_concretize::Bool = false,
                           # HACK allow expanded `Expr` to be analyzed instead of `toplevelnode`
                           overrideex::Union{Nothing,Expr}=nothing) # TODO Remove this after JL integration)
    toplevelkind = JS.kind(toplevelnode)
    if overrideex === nothing
        (toplevelkind === K"toplevel" || toplevelkind === K"module") ||
            error(lazy"Can't analyze SyntaxNode with $(toplevelkind)")
    else
        @assert isexpr(overrideex, :toplevel)
    end

    state = InterpretationState(interp)

    sourcefile = JS.sourcefile(toplevelnode)
    first_line = JS.source_line(sourcefile, JS.first_byte(toplevelnode))
    last_line = JS.source_line(sourcefile, JS.last_byte(toplevelnode))
    if toplevelkind === K"toplevel" || toplevelkind === K"module"
        analyzed_file_info = get!(AnalyzedFileInfo, state.res.analyzed_files, state.filename)
        if sourcefile.code == JS.sourcetext(toplevelnode)
            push!(analyzed_file_info.module_range_infos, 1:typemax(Int) => state.context)
        else
            # the docstring of a module is evaluated within the module
            parent = toplevelnode.parent
            rangenode = parent !== nothing && is_moduledoc_node(parent) ? parent : toplevelnode
            range_first_line = JS.source_line(sourcefile, JS.first_byte(rangenode))
            push!(analyzed_file_info.module_range_infos, range_first_line:last_line => state.context)
        end
    end
    state.curline = first_line
    push!(state.files_stack, state.filename)
    try
        return process_toplevel!(interp, toplevelnode, force_concretize, overrideex)
    finally
        pop!(state.files_stack)
        toplevelkind === K"toplevel" && delete!(state.syntax_trees, sourcefile)
    end
end

function process_toplevel!(interp::ConcreteInterpreter, toplevelnode::JS.SyntaxNode,
                           force_concretize::Bool, overrideex::Union{Nothing,Expr})
    state = InterpretationState(interp)
    file_concretization_patterns = Any[
        striplines(normalise(pattern))
        for pattern in concretization_patterns(interp, state.filename)]

    # transform, and then analyze sequentially
    # IDEA the following code has some of duplicated work with `JuliaInterpreter.ExprSpliter` and we may want to factor them out
    vnodes = VNode[]
    if overrideex === nothing
        if JS.kind(toplevelnode) === K"toplevel"
            push_vnode_stack!(vnodes, toplevelnode, force_concretize)
        else
            local blk = toplevelnode[end]
            @assert JS.kind(blk) === K"block"
            push_vnode_stack!(vnodes, blk, force_concretize)
        end
    else
        push_vnode_stack!(vnodes, toplevelnode, overrideex, force_concretize)
    end
    concretization = ConcretizationPlan()
    while !isempty(vnodes)
        local ex = pop!(vnodes)
        (; node, force_concretize) = ex
        local x, isexpanded::Bool
        if isdefined(ex, :x)
            isexpanded = true
            x = ex.x
        else
            isexpanded = false
            x = Expr(node)
        end
        state.curline = JS.source_line(node)
        state.world = Base.get_world_counter()

        # apply user-specified concretization strategy, which is configured as expression
        # pattern match on surface level AST code representation; if any of the specified
        # patterns matches `x`, JET just concretizes everything involved with it
        # since patterns are expected to work on surface level AST, we should configure it
        # here before macro expansion and lowering
        if !force_concretize
            for pat in file_concretization_patterns
                if @capture(x, $pat)
                    let x=x; toplevel_logger(state.config; filter=≥(JET_LOGGER_LEVEL_DEBUG)) do @nospecialize(io::IO)
                        x′ = striplines(normalise(x))
                        println(io, "concretization pattern `$pat` matched `$x′` at $(state.filename):$(state.curline)")
                    end; end
                    force_concretize = true
                    break
                end
            end
        end

        everywhere = desugar_everywhere_macrocall(state, x)
        if everywhere !== nothing
            push_vnode_stack!(vnodes, node, everywhere, force_concretize)
            continue
        end

        original = x
        x = desugar_main_macrocall(x)
        x = replace_test_macrocalls(x, state.context, state.failfast, state.failfast_modes)

        # although we will lower `x` after special-handling `:toplevel` and `:module` expressions,
        # expand `macrocall`s here because macro can arbitrarily generate those expressions
        if (isexpr(x, :macrocall) ||
            # This kind of code occurs when a macro returns a `:toplevel` expression.
            # This expression contains information about the macro expansion position and module context,
            # but for now we just ignore that.
            isexpr(x, :var"hygienic-scope"))

            isdoc = is_doc_macrocall(state, x)
            if isdoc && isexpr(x, :macrocall, 4) && !isexpanded
                defnode = documented_definition_node(state, node, x)
                if defnode !== nothing
                    registration = macroexpand_doc_with_err_handling(state, x, macroexpand_doc_registration)
                    push_vnode_stack!(vnodes, node, registration, force_concretize)
                    push!(vnodes, VNode(defnode, force_concretize))
                    continue
                end
            end
            newx = if isdoc && isexpr(x, :macrocall, 4)
                macroexpand_doc_with_err_handling(state, x)
            else
                macroexpand_with_err_handling(state, x)
            end

            # A macro can expand to `nothing`.
            isnothing(newx) && continue

            # special case and flatten the resulting expression expanded from `@doc` macro
            # the macro expands to a block expression and so it makes it difficult to specify
            # concretization pattern correctly since `@doc` macro is attached implicitly
            # `@doc` macro usually produces :block expression, but may also produce :toplevel
            # one when attached to a module expression
            if isdoc && (isexpr(newx, :block) || isexpr(newx, :toplevel))
                push_vnode_stack!(vnodes, node, newx, force_concretize)
            elseif isdoc && is_docerror(newx)
                # A docstring attached to an undocumentable expression, e.g. an `if` block,
                # expands to code that throws only when evaluated: evaluate it so that the
                # analysis stops with the error Julia raises
                push!(vnodes, VNode(node, newx, #=force_concretize=#true))
            else
                push!(vnodes, VNode(node, newx, force_concretize))
            end

            continue
        end

        # flatten container expression
        if isexpr(x, :toplevel)
            if isexpanded
                push_vnode_stack!(vnodes, node, x, force_concretize)
            else
                push_vnode_stack!(vnodes, node, force_concretize)
            end
            continue
        elseif isexpanded && isexpr(x, :block) && any(contains_toplevel, x.args)
            # Lowering keeps a `:toplevel` within a block as a statement, which is just
            # evaluated. A top-level block introduces no scope, so its statements can be
            # analyzed one by one instead, analyzing the code of the `:toplevel` as well.
            push_vnode_stack!(vnodes, node, x, force_concretize)
            continue
        end

        # handle `:module` definition and module usage;
        # should happen here because modules need to be loaded sequentially while
        # "toplevel definitions" inside of the loaded modules shouldn't be evaluated in a
        # context of `context` module

        lnn = LineNumberNode(state.curline, state.filename)

        if isexpr(x, :module)
            @static if !isdefinedglobal(Base, :set_syntax_version)
                # Older Julia versions accept any standard-imports flag; only `true` enables it.
                if length(x.args) == 3
                    x.args[1] = x.args[1] === true
                end
            end
            # A macro can generate a malformed module expression: reject it with the error
            # native evaluation raises, before its body is replaced below.
            modparts = try
                JuliaInterpreter.ModuleExprParts(x)
            catch err
                general_err_handler(err, Base.StackTraces.StackFrame[], state)
            end
            x.args[end] = Expr(:block, lnn) # empty module's code body
            newcontext = eval_with_err_handling(state, x)::Module
            bind_virtual_main!(state, newcontext, modparts.body)
            if state.pkg_mod_depth == 0
                setup_package_module!(state, newcontext)
            end
            newstate = InterpretationState(state;
                                           context = newcontext,
                                           pkg_mod_depth = state.pkg_mod_depth + 1,
                                           dependencies = Set{Symbol}())
            newinterp = ConcreteInterpreter(interp, newstate)
            moduledoc_code = isexpanded && is_moduledoc_node(node) ?
                split_moduledoc_code(modparts) : nothing
            if moduledoc_code !== nothing
                # Analyze the body of a documented module from its syntax, which retains the
                # source locations, and the code `@doc` adds to it at the docstring
                prologue, docex = moduledoc_code
                if !isempty(prologue)
                    _virtual_process!(newinterp, node;
                                      force_concretize, overrideex = Expr(:toplevel, prologue...))
                end
                _virtual_process!(newinterp, node[end];
                                  force_concretize)
                _virtual_process!(newinterp, node;
                                  force_concretize, overrideex = Expr(:toplevel, docex))
            elseif isexpanded
                overrideex = Expr(:toplevel, modparts.body.args...)
                modnode = something(find_module_node(node), node)
                _virtual_process!(newinterp, modnode;
                                  force_concretize, overrideex)
            else
                @assert JS.kind(node) === K"module"
                _virtual_process!(newinterp, node;
                                  force_concretize)
            end
            continue
        end

        # avoid wrapping 1-arg `:global` declaration into a block
        if isexpr(x, :global) && length(x.args) == 1 && only(x.args) isa Symbol
            eval_with_err_handling(state, x)
            continue
        end

        current_toplevel_assignment = toplevel_assignment(x, state.filename, state.curline)
        blk = Expr(:block, lnn, x) # attach current line number info
        st = isexpanded ? nothing : find_base_syntax(state, node)
        if st !== nothing && x != original
            st = nothing
        end
        lwr = lower_with_err_handling(interp, node, blk, st)

        isexpr(lwr, :thunk) || continue # literal

        src = only(lwr.args)::CodeInfo

        state.callee_error = nothing
        empty!(state.caught_callee_errors)
        state.native_calls = force_concretize
        if force_concretize
            frame = Frame(state.context, src; world=state.world)
            start_concretization_timeout!(state)
            JuliaInterpreter.finish!(interp, frame, true)
            continue
        end
        resolved = resolve_with_err_handling(interp, src)
        partially_interpret!(interp, concretization, state.context, src)

        if bail_out_concretized(concretization.concretized, src)
            # bail out if nothing to analyze (just a performance optimization)
            continue
        end

        analyzer = ToplevelAbstractAnalyzer(interp, concretization.concretized;
                                            current_toplevel_assignment)

        result = analyze_toplevel!(analyzer, resolved, state.context)

        append!(state.res.inference_error_reports, get_reports(analyzer, result)) # collect error reports
    end

    return state.res
end

function split_module_path(m::Module)
    ret = Symbol[]
    split_module_path!(m, ret)
    return ret
end
function split_module_path!(m::Module, ret)
    mp = parentmodule(m)
    if m === Main || m === Base || m === Core || mp === m
        push!(ret, nameof(m))
        return
    end
    split_module_path!(mp, ret)
    push!(ret, nameof(m))
end

struct ModuleUsage
    head::Symbol
    modpath::Vector{Any}
    namepath::Union{Vector{Any},Nothing}
    alias::Union{Symbol,Nothing}
end
function ModuleUsage(m::ModuleUsage;
                     head::Symbol = m.head,
                     modpath::Vector{Any} = m.modpath,
                     namepath::Union{Vector{Any},Nothing} = m.namepath,
                     alias::Union{Symbol,Nothing} = m.alias)
    return ModuleUsage(head, modpath, namepath, alias)
end

function pattern_match_module_usage(usage::Expr)
    local modpath
    local namepath = local alias = nothing
    if @capture(usage, import modpath__)
        head = :import
    elseif @capture(usage, using modpath__)
        head = :using
    elseif @capture(usage, import modpath__: namepath__)
        head = :import
    elseif @capture(usage, using modpath__: namepath__)
        head = :using
    elseif @capture(usage, import modpath__ as alias_)
        head = :import
    elseif @capture(usage, import modpath__: namepath__ as alias_)
        head = :import
    elseif @capture(usage, using modpath__: namepath__ as alias_)
        head = :using
    else
        error(lazy"unexpected module usage found: $usage")
    end
    return ModuleUsage(head, modpath::Vector{Any}, namepath::Union{Nothing,Vector{Any}}, alias::Union{Nothing,Symbol})
end

function form_module_usage(moduleusage::ModuleUsage)
    (; head, modpath, namepath, alias) = moduleusage
    if isa(alias, Symbol)
        if !isnothing(namepath)
            return form_module_usage_alias(head, modpath, namepath, alias)
        else
            return form_module_import_alias(modpath, alias)
        end
    elseif !isnothing(namepath)
        return form_module_usage_specific(head, modpath, namepath)
    end
    return form_module_usage(head, modpath)
end

# using A.B.C
form_module_usage(head::Symbol, modpath::Vector{Any}) =
    Expr(head, Expr(:., modpath...))
# using A.B.C: abc
form_module_usage_specific(head::Symbol, modpath::Vector{Any}, namepath::Vector{Any}) =
    Expr(head, Expr(:(:), Expr(:., modpath...), Expr(:., namepath...)))
# using A.B.C: abc as abc′
form_module_usage_alias(head::Symbol, modpath::Vector{Any}, namepath::Vector{Any}, alias::Symbol) =
    Expr(head, Expr(:(:), Expr(:., modpath...), Expr(:as, Expr(:., namepath...), alias)))
# import A.B.C as abc
form_module_import_alias(modpath::Vector{Any}, alias::Symbol) =
    Expr(:import, Expr(:as, Expr(:., modpath...), alias))

"""
    partially_interpret!(interp::ConcreteInterpreter, plan::ConcretizationPlan,
                         mod::Module, src::CodeInfo) -> plan::ConcretizationPlan

Fill `plan` with one entry per statement of `src` (see `ConcretizationPlan`), evaluate
`plan.concretized` using JuliaInterpreter.jl, and return `plan`.

The selection includes:
- Top-level definitions, including `:method`, `:struct_type`, `:abstract_type`,
  and `:primitive_type` expressions, together with their dependencies.
- Module-usage expressions, which are directly evaluated so that invalid
  usages can be reported. Modules loaded by `import` or `using` are not
  recursively analyzed.
- `include` calls, which cause top-level analysis to recursively enter the
  included file.
- `Base.deprecate` calls on the module being analyzed, such as those emitted by
  `Base.@deprecate_binding`, so that the deprecated bindings are flagged, and
  the `_dep_message_*` constants that hold the rest of their deprecation
  warnings.
- Untyped global declarations emitted by assignments; ones under control flow
  are materialized rather than selected.
"""
function partially_interpret!(
        interp::ConcreteInterpreter, plan::ConcretizationPlan, mod::Module, src::CodeInfo
    )
    state = InterpretationState(interp)
    controller = LoweredCodeUtils.SelectiveEvalController()
    select_statements!(plan, mod, src, controller)

    toplevel_logger(state.config; filter=≥(JET_LOGGER_LEVEL_DEBUG)) do @nospecialize(io::IO)
        println(io, "concretization plan at $(state.filename):$(state.curline):")
        print_concretization_plan(io, src, plan)
    end

    # rewrite the materialized declarations into their weak form in a copy of `src`,
    # keeping the original for abstract analysis
    src′ = src
    for idx in eachindex(src.code)
        plan.materialized[idx] || continue
        stmt = src.code[idx]
        untyped_global_declaration(stmt) === nothing && continue
        if src′ === src
            src′ = copy(src)
        end
        src′.code[idx] = weak_global_declaration(stmt)
    end

    # Create the frame without JuliaInterpreter's optimizations: for top-level code they
    # compile `ccall`s and `@cfunction`s into wrappers when the frame is built, evaluating
    # their type and library expressions natively, even for statements `plan` does not select.
    # Statement indices are preserved either way, so `plan` stays aligned with the frame.
    frame = Frame(mod, src′; optimize=false, world=state.world)
    # The controller's gotos and shortcuts come from `plan.selected` alone, so the loops
    # and branches enclosing materialized declarations fall through and each declaration
    # is evaluated once in program order.
    start_concretization_timeout!(state)
    LoweredCodeUtils.selective_eval_fromstart!(
        interp, frame, plan.concretized, controller, #=istoplevel=#true)

    return plan
end

# select statements that should be concretized, and actually interpreted rather than abstracted
function select_statements!(
        plan::ConcretizationPlan, mod::Module, src::CodeInfo,
        controller::LoweredCodeUtils.SelectiveEvalController =
            LoweredCodeUtils.SelectiveEvalController()
    )
    # the plan is always computed from scratch, so callers need not clear it beforehand
    nstmts = length(src.code)
    fill!(resize!(plan.selected, nstmts), false)
    fill!(resize!(plan.materialized, nstmts), false)
    resize!(plan.concretized, nstmts)
    cl = LoweredCodeUtils.CodeLinks(mod, src) # make `CodeEdges` hold `CodeLinks`?
    edges = LoweredCodeUtils.CodeEdges(src, cl)
    cfg = CC.compute_basic_blocks(src.code)
    postdomtree = CC.construct_postdomtree(cfg.blocks)
    select_direct_requirement!(plan, mod, src, edges, cfg, postdomtree)
    if any(plan.materialized)
        add_required_latestworld!(plan.materialized, src, cfg)
    end
    select_dependencies!(plan.selected, src, edges, cl, cfg, postdomtree, controller)
    plan.concretized .= plan.selected .| plan.materialized
    # the termination points must cover the materialized statements too
    empty!(controller.termination_points)
    LoweredCodeUtils.record_termination_points!(controller, plan.concretized, cfg)
    return plan
end

function select_statements!(
        concretize::BitVector, mod::Module, src::CodeInfo,
        controller::LoweredCodeUtils.SelectiveEvalController =
            LoweredCodeUtils.SelectiveEvalController()
    )
    n = length(src.code)
    plan = ConcretizationPlan(concretize, falses(n), falses(n))
    select_statements!(plan, mod, src, controller)
    return concretize
end

# just for testing, and debugging
select_statements(mod::Module, src::CodeInfo) = select_statements!(falses(length(src.code)), mod, src)
function select_statements(mod::Module, src::CodeInfo, names::Symbol...)
    idxs = findall(src.code) do @nospecialize stmt
        return any(names) do name
            isexpr(stmt, :call) || return false
            length(stmt.args) == 4 || return false
            f = stmt.args[1]
            f isa GlobalRef || return false
            f.name === :setglobal! || return false
            arg3 = stmt.args[3]
            if arg3 isa QuoteNode
                arg3 = arg3.value
            end
            return arg3 === name
        end
    end
    return select_statements(mod, src, idxs...)
end
function select_statements(mod::Module, src::CodeInfo, slots::SlotNumber...)
    cl = LoweredCodeUtils.CodeLinks(mod, src) # make `CodeEdges` hold `CodeLinks`?
    edges = LoweredCodeUtils.CodeEdges(src, cl)
    concretize = falses(length(src.code))
    for slot in slots
        for d in cl.slotassigns[slot.id]
            concretize[d] = true
        end
    end
    cfg = CC.compute_basic_blocks(src.code)
    postdomtree = CC.construct_postdomtree(cfg.blocks)
    select_dependencies!(concretize, src, edges, cl, cfg, postdomtree)
    return concretize
end
function select_statements(mod::Module, src::CodeInfo, idxs::Int...)
    cl = LoweredCodeUtils.CodeLinks(mod, src) # make `CodeEdges` hold `CodeLinks`?
    edges = LoweredCodeUtils.CodeEdges(src, cl)
    concretize = falses(length(src.code))
    for idx = idxs
        concretize[idx] |= true
    end
    cfg = CC.compute_basic_blocks(src.code)
    postdomtree = CC.construct_postdomtree(cfg.blocks)
    select_dependencies!(concretize, src, edges, cl, cfg, postdomtree)
    return concretize
end

is_declare_global_call(@nospecialize(stmt)) =
    isexpr(stmt, :call) && length(stmt.args) ≥ 1 &&
    stmt.args[1] == GlobalRef(Core, :declare_global)

# Returns the `GlobalRef` declared by an untyped global declaration statement, i.e.
# `Expr(:globaldecl, gr)` (Julia 1.12) or `Core.declare_global(mod, name, strong)`
# (Julia 1.13 and later), and `nothing` for typed or unrecognized declarations.
function untyped_global_declaration(@nospecialize(stmt))
    if isexpr(stmt, :globaldecl, 1)
        gr = only(stmt.args)
        gr isa GlobalRef && return gr
    elseif is_declare_global_call(stmt) && length(stmt.args) == 4
        mod, name, strong = stmt.args[2], stmt.args[3], stmt.args[4]
        if mod isa Module && name isa QuoteNode && name.value isa Symbol && strong isa Bool
            return GlobalRef(mod, name.value)
        end
    end
    return nothing
end

# The weak form declares the binding without committing to a strong global, so that a
# materialized declaration in a branch that would not run at runtime leaves later typed
# or constant declarations of the same binding intact.
function weak_global_declaration(@nospecialize(stmt))
    if isexpr(stmt, :globaldecl, 1)
        gr = only(stmt.args)::GlobalRef
        return Expr(:global, gr.name)
    else
        @assert is_declare_global_call(stmt) && length(stmt.args) == 4
        mod, name = stmt.args[2], stmt.args[3]
        return Expr(:call, GlobalRef(Core, :declare_global), mod, name, false)
    end
end

# TODO: Compiler-generated closure setup is selected here like user-visible definitions.
# For a branch-local closure, control-dependency selection can therefore execute preceding
# user conditions merely to materialize its type and method for inference. A general fix
# should distinguish definition-only materialization from runtime concretization: materialize
# closure setup without selecting enclosing control flow when its signature and setup have no
# runtime-value dependencies, and retain the current control-sensitive behavior otherwise.
# `maybe_wrap_test_expression_in_thunk` is a Test-specific mitigation until then.
function select_direct_requirement!(
        plan::ConcretizationPlan, mod::Module, src::CodeInfo,
        edges::LoweredCodeUtils.CodeEdges, cfg::CC.CFG, postdomtree::CC.PostDomTree
    )
    (; selected, materialized) = plan
    stmts = src.code
    for (idx, stmt) in enumerate(stmts)
        if isexpr(stmt, :global, 1) && only(stmt.args) isa Symbol
            # Julia 1.12's weak declarations need no control-flow dependencies.
            materialized[idx] = true
            continue
        end
        if isexpr(stmt, :globaldecl) || is_declare_global_call(stmt)
            # An untyped declaration has no data dependencies, so selecting it would only
            # pull in the enclosing control flow (possibly a nonterminating loop); under
            # control flow it is materialized instead.
            gr = untyped_global_declaration(stmt)
            if (gr !== nothing && gr.mod === mod &&
                !CC.postdominates(postdomtree, CC.block_for_inst(cfg, idx), 1))
                materialized[idx] = true
            else
                selected[idx] = true
            end
            continue
        end

        if (LoweredCodeUtils.ismethod(stmt) ||    # don't abstract away method definitions
            LoweredCodeUtils.istypedef(stmt) ||   # don't abstract away type definitions
            LoweredCodeUtils.is_defaultctors_call(stmt) ||
            (ismoduleusage(stmt) || is_lowered_module_usage(stmt)) ||
            # nested top-level code, e.g. that a macro called within a block expands to
            isexpr(stmt, :toplevel))
            selected[idx] = true
            continue
        end

        # Julia reads the rest of the deprecation warning of a binding from this constant
        if is_dep_message_declaration(stmt, mod)
            selected[idx] = true
            continue
        end

        if isexpr(stmt, :(=))
            _, rhs = stmt.args
            stmt = rhs
        end
        # `include` calls are special cased
        if is_known_call(stmt, :include, stmts)
            selected[idx] = true
        elseif is_known_getproperty(stmt, :include, stmts)
            # this is something like:
            # ```
            # %1 = getproperty(Base, :include)
            # ...
            # %x = Expr(:call, %1, ...)
            # ```
            # so require `%x` too
            selected[idx] = true
            selected[edges.succs[idx]] .= true
        # `eval` calls are difficult to analyze, but since they may contain toplevel
        # definitions, JET just concretizes them always
        elseif is_known_call(stmt, :eval, stmts) || is_lowered_eval_call(stmt)
            selected[idx] = true
        elseif is_known_getproperty(stmt, :eval, stmts)
            selected[idx] = true
            selected[edges.succs[idx]] .= true
        # deprecation flags of bindings are part of the analysis world
        elseif is_base_deprecate_call(stmt, mod, stmts)
            selected[idx] = true
        # `Base.Experimental.@overlay` definitions need the actual method table, so select the
        # constant declaration that binds it too
        elseif is_method_table_creation(stmt)
            selected[idx] = true
            for succ in edges.succs[idx]
                if is_const_declaration(stmts[succ])
                    selected[succ] = true
                end
            end
        end
    end
end

# `Base.Experimental.@MethodTable` expands to a call of this function, which is local to Base
const method_table_creator = let ex = macroexpand(@__MODULE__, :(Base.Experimental.@MethodTable mt))
    if isexpr(ex, :const, 1) && isexpr(ex.args[1], :(=), 2) && isexpr(ex.args[1].args[2], :call)
        ex.args[1].args[2].args[1]
    else
        nothing
    end
end

is_method_table_creation(@nospecialize stmt) =
    method_table_creator !== nothing && isexpr(stmt, :call) && !isempty(stmt.args) &&
    stmt.args[1] === method_table_creator

is_const_declaration(@nospecialize stmt) =
    isexpr(stmt, :const, 2) || # Julia 1.12
    (isexpr(stmt, :call, 4) && stmt.args[1] == GlobalRef(Core, :declare_const))

# Only deprecations of bindings in `mod` are selected, as emitted by `@deprecate_binding`
# and `Base.deprecate(@__MODULE__, ...)`, so that concretization does not mark bindings of
# other, possibly actual, modules.
function is_base_deprecate_call(@nospecialize(stmt), mod::Module, stmts::Vector{Any})
    isexpr(stmt, :call) && length(stmt.args) ≥ 3 || return false
    stmt.args[2] === mod || return false
    f = stmt.args[1]
    if f isa SSAValue
        f = stmts[f.id]
    end
    if f isa GlobalRef
        f.name === :deprecate || return false
        return resolve_latest_global(f) === Base.deprecate
    end
    is_known_getproperty(f, :deprecate, stmts) || return false
    obj = (f::Expr).args[2]
    if obj isa SSAValue
        obj = stmts[obj.id]
    end
    if obj isa GlobalRef
        obj = resolve_latest_global(obj)
    end
    return obj === Base
end

function is_dep_message_declaration(@nospecialize(stmt), mod::Module)
    if isexpr(stmt, :const, 2) # Julia 1.12
        gr = stmt.args[1]
        gr isa GlobalRef && gr.mod === mod || return false
        name = gr.name
    elseif isexpr(stmt, :call, 4) && stmt.args[1] == GlobalRef(Core, :declare_const)
        stmt.args[2] === mod || return false
        name = stmt.args[3]
        name isa QuoteNode || return false
        name = name.value
        name isa Symbol || return false
    else
        return false
    end
    return startswith(String(name), "_dep_message_")
end

function resolve_latest_global(gr::GlobalRef)
    @invokelatest(isdefinedglobal(gr.mod, gr.name)) || return nothing
    return @invokelatest getglobal(gr.mod, gr.name)
end

# adapted from
# - https://github.com/timholy/Revise.jl/blob/266ed68d7dd3bea67c39f96513cda30bbcd7d441/src/lowered.jl#L53
# - https://github.com/timholy/Revise.jl/blob/266ed68d7dd3bea67c39f96513cda30bbcd7d441/src/lowered.jl#L87-L88
function is_known_call(@nospecialize(stmt), func::Symbol, stmts::Vector{Any})
    isexpr(stmt, :call) || return false
    f = stmt.args[1]
    if f isa SSAValue
        f = stmts[f.id]
    end
    isa(f, Symbol) && f === func && return true
    isa(f, GlobalRef) && f.name === func && return true
    return false
end
function is_known_getproperty(@nospecialize(stmt), func::Symbol, stmts::Vector{Any})
    isexpr(stmt, :call) || return false
    length(stmt.args) ≥ 3 || return false
    f = stmt.args[1]
    if f isa SSAValue
        f = stmts[f.id]
    end
    if (callee_matches(f, Base, :getproperty) ||
        callee_matches(f, Core, :getproperty) ||
        callee_matches(f, CC, :getproperty))
        if JuliaInterpreter.is_quotenode_egal(stmt.args[3], func)
            return true
        end
    end
    return false
end

function add_required_inplace!(
        concretize::BitVector, src::CodeInfo, edges::LoweredCodeUtils.CodeEdges,
        cl::LoweredCodeUtils.CodeLinks
    )
    changed = false
    for i = 1:length(src.code)
        stmt = src.code[i]
        if isexpr(stmt, :call) && length(stmt.args) ≥ 2
            func = stmt.args[1]
            if (callee_matches(func, Base, :push!) ||
                callee_matches(func, Base, :pop!) ||
                callee_matches(func, Base, :empty!) ||
                callee_matches(func, Base, :setindex!))
                if is_arg_requested(stmt.args[2], concretize, edges, cl)
                    if !concretize[i]
                        changed = concretize[i] = true
                    end
                end
            end
        end
    end
    return changed
end
# check if the first argument is requested to be concretized
function is_arg_requested(
        @nospecialize(arg), concretize::BitVector, edges::LoweredCodeUtils.CodeEdges,
        cl::LoweredCodeUtils.CodeLinks
    )
    if arg isa SSAValue
        return concretize[arg.id] || any(@view concretize[edges.preds[arg.id]])
    elseif arg isa SlotNumber
        return any(@view concretize[cl.slotassigns[arg.id]])
    end
    return false
end

# The purpose of this function is to find other statements that affect the execution of the
# statements choosen by `select_direct_dependencies!`. In other words, it extracts the
# minimal amount of code necessary to realize the required concretization.
# This technique is generally referred to as "program slicing," and specifically as
# "static program slicing". The basic algorithm implemented here is an extension of the one
# proposed in https://dl.acm.org/doi/10.5555/800078.802557, which is especially tuned for
# Julia's intermediate code representation.
function select_dependencies!(
        concretize::BitVector, src::CodeInfo, edges::LoweredCodeUtils.CodeEdges,
        cl::LoweredCodeUtils.CodeLinks, cfg::CC.CFG, postdomtree::CC.PostDomTree,
        controller::LoweredCodeUtils.SelectiveEvalController =
            LoweredCodeUtils.SelectiveEvalController()
    )
    typedefs = LoweredCodeUtils.find_typedefs(src)

    while true
        changed = false

        # Discover struct/method definitions at the beginning,
        # and propagate the definition requirements by tracking SSA precedessors.
        # (TODO maybe hoist this out of the loop?)
        changed |= LoweredCodeUtils.add_typedefs!(concretize, src, edges, typedefs, ())
        changed |= add_ssa_preds!(concretize, src, edges, ())

        # Mark some common inplace operations like `push!(x, ...)` and `setindex!(x, ...)`
        # when `x` has been marked already: otherwise we may end up using it with invalid state.
        # However, note that this is an incomplete approach, and note that the slice created
        # by this routine will not be sound because of this. This is because
        # `add_required_inplace!` only requires certain special-cased function calls and
        # does not take into account the possibility that arguments may be mutated in
        # arbitrary function calls. Ideally, function calls should be required while
        # considering the effects of these statements, or by some sort of an
        # inter-procedural program slicing
        changed |= add_required_inplace!(concretize, src, edges, cl)
        changed |= add_ssa_preds!(concretize, src, edges, ())

        # `:latestworld` only matters when concrete execution is already needed in the
        # same block. By itself, it should not activate an otherwise abstract branch.
        changed |= add_required_latestworld!(concretize, src, cfg)

        # Mark necessary control flows.
        changed |= LoweredCodeUtils.add_control_flow!(concretize, src, cfg, postdomtree)
        changed |= LoweredCodeUtils.add_handler_exits!(concretize, src, edges, ())
        changed |= add_ssa_preds!(concretize, src, edges, ())

        changed || break
    end

    # now mark the active goto nodes
    LoweredCodeUtils.add_active_gotos!(concretize, src, cfg, postdomtree, controller)
    LoweredCodeUtils.record_termination_points!(controller, concretize, cfg)

    nothing
end

islatestworld(@nospecialize stmt) = isexpr(stmt, :latestworld)

function add_required_latestworld!(concretize::BitVector, src::CodeInfo, cfg::CC.CFG)
    changed = false
    for bb in cfg.blocks
        stmts = bb.stmts
        any(stmts) do idx::Int
            return concretize[idx] && !islatestworld(src.code[idx])
        end || continue
        for idx in stmts
            if islatestworld(src.code[idx]) && !concretize[idx]
                concretize[idx] = true
                changed = true
            end
        end
    end
    return changed
end

function JuliaInterpreter.lookup(interp::ConcreteInterpreter, frame::Frame, @nospecialize(node))
    if node isa Symbol
        node = GlobalRef(JuliaInterpreter.moduleof(frame), node)
    end
    if node isa GlobalRef
        if Base.invoke_in_world(frame.world, isdefinedglobal, node.mod, node.name)
            val = Base.invoke_in_world(frame.world, getglobal, node.mod, node.name)
            if val isa AbstractBindingState
                # HACK/FIXME Concretize `AbstractBindingState`
                if isdefined(val, :typ)
                    typ = val.typ
                    if typ isa Const
                        # allow ConcreteInterpreter to use actual concrete values that have
                        # been figured out by the abstract analyzer
                        return typ.val
                    end
                end
                throw(MissingConcretizationError(val.isconst, node, val.assignment))
            end
            return val
        else
            binding_states = get_binding_states(ToplevelAbstractAnalyzer(interp))
            partition = Base.lookup_binding_partition(frame.world, node)
            binding_state = get(binding_states, partition, nothing)
            if binding_state !== nothing
                if binding_state.maybeundef
                    # if this binding is undefined at this point, just make it raise `UndefVarError`
                else
                    # allow ConcreteInterpreter to use actual concrete values that have been
                    # figured out by the abstract analyzer
                    if isdefined(binding_state, :typ)
                        typ = binding_state.typ
                        if typ isa Const
                            return typ.val
                        end
                    end
                    # if this binding is not concrete, then propagate this error type so that
                    # it can be handled by `handle_err`
                    throw(MissingConcretizationError(binding_state.isconst, node, binding_state.assignment))
                end
            end
        end
    end
    return @invoke JuliaInterpreter.lookup(interp::Interpreter, frame::Frame, node::Any)
end

function usemodule_with_err_handling(interp::ConcreteInterpreter, ex::Expr, world::UInt)
    state = InterpretationState(interp)
    mod = state.context
    if isexpr(ex, (:export, :public))
        @goto eval_usemodule
    end
    # TODO recursive analysis on dependencies?
    config = state.config
    pkgid = config.pkgid
    if pkgid !== nothing
        module_usage = pattern_match_module_usage(ex)
        (; modpath) = module_usage
        dep = first(modpath)::Symbol
        if !(dep === :. || # relative module doesn't need to be fixed
             dep === :Base || dep === :Core) # modules available by default
            if dep === Symbol(pkgid.name)
                # it's somehow allowed to use the package itself without the relative module path,
                # so we need to special case it and fix it to use the relative module path
                for _ = 1:state.pkg_mod_depth
                    pushfirst!(modpath, :.)
                end
            else
                dependencies = state.dependencies
                if dep ∉ dependencies
                    depstr = String(dep)
                    depid = Base.identify_package(pkgid, depstr)
                    if depid === nothing
                        # IDEA better message in a case of `any(m::Module->dep===nameof(m), res.defined_modules))`?
                        local report = DependencyError(pkgid.name, depstr, state.filename, state.curline)
                        abort_toplevel_analysis!(state, report)
                    end
                    require_ex = :(const $dep = Base.require($depid))
                    # TODO better handling of loading errors that may happen here
                    let mod=mod; with_err_handling(general_err_handler, state; scrub_offset=2) do
                        Base.invoke_in_world(world, Core.eval, mod, require_ex)
                    end; end
                    push!(dependencies, dep)
                    # Preferences.jl may be loaded only now, directly or as a dependency of `dep`
                    actual2virtual = state.res.actual2virtual
                    if actual2virtual !== nothing && pkgid.uuid !== nothing
                        register_preferences_uuid!(last(actual2virtual), pkgid.uuid)
                        pkgmod = Base.moduleroot(mod)
                        if Base.PkgId(pkgmod) == virtual_package_id(pkgid)
                            register_preferences_uuid!(pkgmod, pkgid.uuid)
                        end
                    end
                end
                pushfirst!(modpath, :.)
            end
            fixed_module_usage = ModuleUsage(module_usage; modpath)
            ex = form_module_usage(fixed_module_usage)
        elseif dep === :.
            # The syntax `import ..Submod` refers to the name that is available within
            # a parent module specified by the number of `.` dots, indicating how many
            # levels up the module hierarchy to go. However, when it comes to package
            # loading, it seems to work regardless of the number of dots. For now, in
            # `report_package`, adjust `modpath` here to mimic the package loading behavior.
            topmodidx = findfirst(@nospecialize(mp)->mp!==:., modpath)::Int
            topmodsym = modpath[topmodidx]
            curmod = mod
            for i = 1:(topmodidx-1)
                if topmodsym isa Symbol && isdefined(curmod, topmodsym)
                    modpath = modpath[topmodidx:end]
                    for _ = 1:i
                        pushfirst!(modpath, :.)
                    end
                    fixed_module_usage = ModuleUsage(module_usage; modpath)
                    ex = form_module_usage(fixed_module_usage)
                    break
                else
                    curmod = parentmodule(curmod)
                end
            end
        end
    end
    @label eval_usemodule
    ex = fix_self_module_usage(state, ex)
    # `scrub_offset = 2`: `invoke_in_world` -> `Core.eval`
    let mod=mod, ex=ex; with_err_handling(general_err_handler, state; scrub_offset=2) do
        Base.invoke_in_world(world, Core.eval, mod, ex)
    end; end
    return nothing
end

# If virtualized from `Main`, make the simple module usage `ex` in the module `state.context`
# refer to the virtual module with a module path that refers to `Main`. Other references to
# `Main`, e.g. `Main` of `Main.x`, refer to the virtual module through the bindings that
# `virtualize_module_context` and `bind_virtual_main!` make, but the first name of a module
# path may still refer to the actual `Main`: as the root module of an absolute path, e.g.
# `Main` of `using Main.Foo`, or in a module without such a binding.
function fix_self_module_usage(state::InterpretationState, ex::Expr)
    actual2virtual = state.res.actual2virtual
    actual2virtual === nothing && return ex
    actualmod, virtualmod = actual2virtual
    mod = state.context
    if !(actualmod === Main && isexpr(ex, (:using, :import), 1) &&
         in_virtual_module(state.config.pkgid, mod, virtualmod))
        return ex
    end
    arg = ex.args[1]
    if isexpr(arg, :(:)) && !isempty(arg.args) # `using A: x` imports `x` from the module of `A`
        path = fix_self_path(virtualmod, mod, arg.args[1])
        path === nothing && return ex
        return Expr(ex.head, Expr(:(:), path, arg.args[2:end]...))
    end
    path, alias = isexpr(arg, :as, 2) ? (arg.args[1], arg.args[2]) : (arg, nothing)
    fixed = fix_self_path(virtualmod, mod, path)
    fixed === nothing && return ex
    if ex.head === :import && alias === nothing && fixed.args[end] !== path.args[end]
        alias = path.args[end] # keep binding the name, e.g. `Main` of `import Main`
    end
    return Expr(ex.head, alias === nothing ? fixed : Expr(:as, fixed, alias))
end

# The module path `path` in `mod` with the name of `virtualmod`, a child of `Main`, inserted
# after its first name if that name, e.g. `Main` of `Main.Foo`, refers to the actual `Main`
function fix_self_path(virtualmod::Module, mod::Module, @nospecialize path)
    isexpr(path, :.) || return nothing
    i = findfirst(name -> name !== :., path.args)
    i === nothing && return nothing
    name = path.args[i]
    name isa Symbol || return nothing
    if i == 1
        name === :Main || return nothing
    else # relative path, whose `i-1` dots go up `i-2` levels from `mod`
        m = mod
        for _ = 1:i-2
            m = parentmodule(m)
        end
        # in the latest world, in which a preceding usage of the same statement is visible
        resolve_latest_global(GlobalRef(m, name)) === Main || return nothing
    end
    return Expr(:., path.args[1:i]..., nameof(virtualmod), path.args[i+1:end]...)
end

function start_concretization_timeout!(state::InterpretationState)
    timeout_ns = state.config.concretization_timeout * 1e9
    now = time_ns()
    state.concretization_deadline = timeout_ns < typemax(UInt64) - now ?
        now + round(UInt64, timeout_ns) : typemax(UInt64)
    return state
end

function extend_concretization_deadline!(state::InterpretationState, elapsed::UInt64)
    deadline = state.concretization_deadline
    state.concretization_deadline =
        deadline < typemax(UInt64) - elapsed ? deadline + elapsed : typemax(UInt64)
    return state
end

# Runs `f` without counting its time against `concretization_timeout`. This is for work
# that belongs to other code than the current top-level statement: `include`d files,
# whose statements have their own timeouts, and module loading.
function pause_concretization_timeout(f, state::InterpretationState)
    t0 = time_ns()
    try
        return f()
    finally
        extend_concretization_deadline!(state, time_ns() - t0)
    end
end

# This runs for every statement of the top-level frame and of the frames of interpreted
# callees, so the timeout also stops loops inside functions called from top-level code.
function JuliaInterpreter.step_expr!(interp::ConcreteInterpreter, frame::Frame, @nospecialize(node), istoplevel::Bool)
    state = InterpretationState(interp)
    if time_ns() > state.concretization_deadline
        # the generic `step_expr!` catches errors only around its own evaluation, so route
        # this one through `handle_err` here (which needs a caught backtrace)
        try
            throw(ConcretizationTimeoutError(state.config.concretization_timeout))
        catch err
            return JuliaInterpreter.handle_err(interp, frame, err)
        end
    end

    # Module usages in code that a method evaluates with `Core.eval` are left to the generic
    # `step_expr!`, which evaluates them natively as actual execution does: in the module
    # evaluated into, and raising errors to the calling code.
    if istoplevel && (ismoduleusage(node) || is_lowered_module_usage(node)) && !is_evaled_frame(frame)
        moduleusage = ismoduleusage(node) ? node : to_module_usage(node)
        world = frame.world
        pause_concretization_timeout(state) do
            for ex in to_simple_module_usages(moduleusage)
                usemodule_with_err_handling(interp, ex, world)
            end
        end
        return frame.pc += 1
    end

    res = @invoke JuliaInterpreter.step_expr!(interp::Interpreter, frame::Frame, node::Any, istoplevel::Bool)

    if node isa ReturnNode
        delete!(state.caught_callee_errors, frame)
    elseif isexpr(node, :pop_exception)
        caught = get(state.caught_callee_errors, frame, nothing)
        if caught !== nothing
            n = length(frame.framedata.exceptions)
            length(caught) > n && resize!(caught, n)
            isempty(caught) && delete!(state.caught_callee_errors, frame)
        end
    end

    return res
end

# Whether `frame` runs code that a method evaluates with `Core.eval`, rather than the
# top-level code being analyzed.
function is_evaled_frame(frame::Frame)
    while true
        frame = @something frame.caller return false
        JuliaInterpreter.scopeof(frame) isa Method && return true
    end
end

function JuliaInterpreter.evaluate_methoddef(interp::ConcreteInterpreter, frame::Frame, node::Expr)
    # A failed definition may be caught by `step_expr!`; collect only after success.
    ret = @invoke JuliaInterpreter.evaluate_methoddef(interp::Interpreter, frame::Frame,
        with_method_table(interp, frame, node)::Expr)
    if should_analyze_from_definitions(InterpretationState(interp).config)
        collect_toplevel_signature!(interp, frame, node)
    end
    return ret
end

# Give the method table of an overlay method definition, named as `MT` or `M.MT`, as its
# value obtained by `lookup`. JuliaInterpreter would otherwise read it natively, and given an
# `AbstractBindingState`, define an ordinary method or fail to define a function of its name.
function with_method_table(interp::ConcreteInterpreter, frame::Frame, node::Expr)
    LoweredCodeUtils.ismethod3(node) || return node
    i = isexpr(node, :method) ? 1 : 3
    mt = lookup_method_table(interp, frame, node.args[i])
    mt isa Core.MethodTable || return node
    node = Expr(node.head, node.args...)
    node.args[i] = mt
    return node
end

function lookup_method_table(interp::ConcreteInterpreter, frame::Frame, @nospecialize x)
    if isexpr(x, :call, 3) && x.args[1] == GlobalRef(Base, :getproperty)
        mod = lookup_method_table(interp, frame, x.args[2])
        name = x.args[3]
        name isa QuoteNode && (name = name.value)
        mod isa Module && name isa Symbol || return nothing
        x = GlobalRef(mod, name)
    end
    x isa Expr && return nothing
    return JuliaInterpreter.lookup(interp, frame, x)
end

function collect_toplevel_signature!(interp::ConcreteInterpreter, frame::Frame, @nospecialize(node))
    LoweredCodeUtils.ismethod3(node) || return nothing
    node = node::Expr
    if isexpr(node, :method)
        methname, sig, body = node.args
    else # `Core.define_method(mod, name, sig, body)` on Julia 1.14 and later
        _, _, methname, sig, body = node.args
    end
    state = InterpretationState(interp)
    entrypoint = state.config.analyze_from_definitions
    if entrypoint isa Symbol
        if methname isa GlobalRef
            methname = methname.name
        end
        if !(methname isa Symbol && methname === entrypoint)
            return nothing
        end
    end
    atype_params, sparams, linenode =
        JuliaInterpreter.lookup(frame, sig)::SimpleVector
    tt = form_method_signature(atype_params::SimpleVector, sparams::SimpleVector)
    tt isa Type || throw(ToplevelInternalError("Expected a method signature type, got $(typeof(tt))"))
    CC.has_free_typevars(tt) &&
        throw(ToplevelInternalError("Free type variable left in signature_infos"))
    mod = JuliaInterpreter.moduleof(frame)
    src = JuliaInterpreter.lookup(frame, body)
    push!(state.res.signature_infos,
        SignatureInfo(state.filename, mod, tt, src, linenode::LineNumberNode))
end

# form a method signature from the first and second parameters of lowered `:method` expression
function form_method_signature(atype_params::SimpleVector, sparams::SimpleVector)
    atype = Tuple{atype_params...}
    for i = length(sparams):-1:1
        atype = UnionAll(sparams[i]::TypeVar, atype)
    end
    return atype
end

ismoduleusage(@nospecialize(x)) = isexpr(x, (:import, :using, :export, :public))

# Code lowered by `Base.JuliaLowering` calls its runtime functions as values, not through
# `GlobalRef`s.
@static if isdefinedglobal(Base, :JuliaLowering)
is_base_jl_callee(@nospecialize(f), name::Symbol) =
    isdefinedglobal(Base.JuliaLowering, name) &&
    (f === getglobal(Base.JuliaLowering, name) || callee_matches(f, Base.JuliaLowering, name))
else
is_base_jl_callee(@nospecialize(f), name::Symbol) = false
end

# JuliaLowering lowers `@eval` and a `:toplevel` within a block to a call of `at_eval_hook`
is_lowered_eval_call(@nospecialize(x)) =
    isexpr(x, :call) && !isempty(x.args) && is_base_jl_callee(x.args[1], :at_eval_hook)

@static if isdefinedglobal(Core, :_eval_import)
function is_lowered_module_usage(@nospecialize(x))
    isexpr(x, :call) || return false
    return lowered_module_usage_kind(x.args[1]) !== nothing
end
function lowered_module_usage_kind(@nospecialize f)
    if callee_matches(f, Base, :_eval_using) || is_base_jl_callee(f, :eval_using)
        return :using
    elseif callee_matches(f, Base, :_eval_import) || is_base_jl_callee(f, :eval_import)
        return :import
    elseif is_base_jl_callee(f, :eval_public)
        return :public
    end
    return nothing
end
function to_module_usage(x::Expr)
    kind = lowered_module_usage_kind(x.args[1])
    if kind === :using
        @assert length(x.args) == 3
        path = x.args[3]::QuoteNode
        return Expr(:using, path.value)
    elseif kind === :public
        @assert length(x.args) == 4
        head = x.args[3]::Bool ? :export : :public
        return Expr(head, Symbol[Symbol(name) for name in x.args[4]::Vector{String}]...)
    end
    @assert kind === :import && length(x.args) ≥ 5
    explicit = x.args[2]::Bool
    from = x.args[4]
    paths = Any[(x.args[i]::QuoteNode).value for i = 5:length(x.args)]
    head = explicit ? :import : :using
    if from === nothing
        return Expr(head, paths...)
    end
    from = (from::QuoteNode).value
    return Expr(head, Expr(:(:), from, paths...))
end
else
is_lowered_module_usage(@nospecialize(x)) = false
to_module_usage(x::Expr) = error(lazy"unexpected module usage found: $x")
end

# assuming `ismoduleusage(x)` holds
function to_simple_module_usages(x::Expr)
    @assert ismoduleusage(x)
    ret = _to_simple_module_usages(x)
    foreach(ret) do ex::Expr
        @assert ex.head === x.head && length(ex.args) == 1
    end
    return ret
end
function _to_simple_module_usages(x::Expr)
    if length(x.args) != 1
        # `using A, B`, `export a, b`, `public a, b`
        return Expr[Expr(x.head, arg) for arg in x.args]
    end
    arg = only(x.args)
    if isexpr(arg, :as)
        # `import Pkg as P`
        arg = first(arg.args)
    end
    if isexpr(arg, :.)
        # `using A`
        return Expr[x]
    end
    if isexpr(arg, :(:))
        # `using A: sym1, sym2, ...`
        a, as... = arg.args
        return Expr[Expr(x.head, ex) for ex in Expr[Expr(arg.head, a, a′) for a′ in as]]
    else
        # `export a`, `public a`
        return Expr[x]
    end
end

# Calls are interpreted recursively (JuliaInterpreter's default), so that
# `concretization_timeout` also stops loops inside callees. Statements selected by
# `concretization_patterns` are the exception: the user asked for them to be executed, so
# their calls run natively at full speed, with the timeout checked only between the
# statements of the top-level frame. This overload also adds a few adjustments specific
# to JET's virtual process:
# - Special handling for `include` calls: recursively apply JET analysis to included files.
# - Ignore C-side function definitions created via `Base._ccallable`. These definitions
#   are not namespaced in the module and can cause false-positive name conflict errors
#   when running analysis multiple times (see aviatesk/JET.jl#597).
# - Skip the native compilation requested by `precompile` calls, which packages often
#   make at top level. It doesn't contribute to the analysis but can take long.
# - Run the functions that type definitions are lowered to call on Julia 1.14 and later
#   natively. Interpreting them fails during precompilation, since their `ccall`s are then
#   evaluated in the closed `Core` and `Base` modules.
function JuliaInterpreter.evaluate_call!(
        interp::ConcreteInterpreter, frame::Frame, fargs::Vector{Any}, enter_generated::Bool
    )
    f = fargs[1]
    state = InterpretationState(interp)
    if isinclude(f)
        popfirst!(fargs)
        # `curline` is the first line of the top-level statement, which may contain the
        # call in a nested block or a callee; reports and `try_read_file` overloads read it
        curline = state.curline
        state.curline = something(line_in_file(frame, state.filename), curline)
        try
            return handle_include(interp, f, fargs)
        finally
            state.curline = curline
        end
    elseif f === Base._ccallable
        # skip concrete-interpretation of `jl_extern_c`, but only when the method dispatch
        # would succeed; otherwise the call goes through and raises the `MethodError`
        if length(fargs) == 3 && fargs[2] isa Type && fargs[3] isa Type
            return nothing
        end
    elseif f === Base.precompile
        ret = precompile_without_compiling(fargs[2:end]...)
        ret === nothing || return ret
    end
    if f === Base.rethrow
        # Even native calls must rethrow the interpreted frame's active exception.
        restore_callee_error!(state, frame, fargs)
    elseif state.native_calls || is_typedef_function(f)
        popfirst!(fargs)
        return Base.invoke_in_world(frame.world, f, fargs...)
    end
    return @invoke JuliaInterpreter.evaluate_call!(
        interp::Interpreter, frame::Frame, fargs::Vector{Any}, enter_generated::Bool)
end

isinclude(@nospecialize f) = f isa Base.IncludeInto || f === Base.include || f === Core.include

@static if isdefinedglobal(Core, :resolve_typegroup)
is_typedef_function(@nospecialize f) = f === Core.resolve_typegroup || f === Base._defaultctors
else
is_typedef_function(@nospecialize f) = false
end

# the return value of `precompile(args...)`, or `nothing` when no `Base.precompile` method
# accepts `args`, so that the call goes through and raises the `MethodError`
precompile_without_compiling(@nospecialize(f), @nospecialize(argtypes::Tuple)) =
    precompile_without_compiling(Tuple{Core.Typeof(f), argtypes...})
@static if isdefinedglobal(Base, :isprecompilable)
precompile_without_compiling(@nospecialize(argt::Type)) = Base.isprecompilable(argt)
else
precompile_without_compiling(@nospecialize(argt::Type)) = true
end
precompile_without_compiling(::MethodInstance) = true
precompile_without_compiling(::MethodInstance, ::UInt) = true
precompile_without_compiling(@nospecialize(f), @nospecialize(argtypes::Tuple), m::Method) =
    precompile_without_compiling(Tuple{Core.Typeof(f), argtypes...}, m)
function precompile_without_compiling(@nospecialize(argt::Type), m::Method)
    atype, sparams = (@ccall jl_type_intersection_with_env(argt::Any, m.sig::Any)::Any)::SimpleVector
    # Keep Base's specialization checks, but do not compile the MethodInstance.
    specialize_method(m, atype, sparams)
    return true
end
precompile_without_compiling(@nospecialize _args...) = nothing

# the line of the innermost frame in `filename`, i.e. where the current call is written in
# the file being analyzed when it happens in a callee defined elsewhere
function line_in_file(frame::Frame, filename::String)
    f = frame
    while f !== nothing
        loc = CodeTracking.whereis(f)
        if loc !== nothing
            file, line = loc
            file == filename && return line
        end
        f = f.caller
    end
    return nothing
end

function handle_include(interp::ConcreteInterpreter, @nospecialize(include_func), args::Vector{Any})
    state = InterpretationState(interp)
    filename = state.filename
    line = state.curline
    # `include` of another module, e.g. called in code evaluated into that module
    include_context = include_func isa Base.IncludeInto ? include_func.m : state.context

    function abort_method_error!(args::Vector{Any})
        err = MethodError(include_func, Tuple(args), state.world)
        local report = ActualErrorWrapped(err, [], filename, line)
        abort_toplevel_analysis!(state, report)
    end

    nargs = length(args)
    fname = nothing
    mapexpr_signature = nothing
    if nargs == 1
        fname = only(args)
    elseif nargs == 2
        x, fname = args
        if isa(x, Module)
            include_context = x
            # TODO propagate appropriate `dependencies` to `newstate`
        elseif isa(x, Function)
            mapexpr_signature = "include(mapexpr::Function, filename::String)"
        else
            abort_method_error!(args)
        end
    elseif nargs == 3 && include_func === Base.include
        mapexpr, mod, fname = args
        if !(isa(mapexpr, Function) && isa(mod, Module))
            abort_method_error!(args)
        end
        include_context = mod
        mapexpr_signature = "include(mapexpr::Function, mod::Module, filename::String)"
    else
        abort_method_error!(args)
    end
    if !isa(fname, String)
        abort_method_error!(args)
    end
    if mapexpr_signature !== nothing
        push!(state.res.toplevel_warning_reports, UnsupportedFeatureReport(
            "JET does not support `$mapexpr_signature`. " *
            "The included file is analyzed without applying `mapexpr`.", filename, line))
    end

    include_file = normpath(dirname(filename), fname)
    # handle recursive `include`s
    if include_file in state.files_stack
        local report = RecursiveIncludeErrorReport(include_file, copy(state.files_stack), filename, line)
        abort_toplevel_analysis!(state, report)
    end

    included = try_read_file(interp, include_context, include_file)
    # the default `try_read_file` aborts on read errors, but an overload may skip the file
    isnothing(included) && return nothing
    if !(included isa AbstractString || included isa JS.SyntaxNode)
        throw(ToplevelInternalError(
            "Unexpected return type $(typeof(included)) from " *
            "try_read_file(interp::$(nameof(typeof(interp))), ...); " *
            "expected AbstractString, JuliaSyntax.SyntaxNode, or nothing"))
    end

    failfast = get(state.failfast_modes, line, state.failfast)
    newstate = InterpretationState(state;
                                   filename = include_file,
                                   curline = 0,
                                   context = include_context,
                                   failfast)
    newinterp = ConcreteInterpreter(interp, newstate)
    pause_concretization_timeout(state) do
        virtual_process!(newinterp, included)
    end

    # TODO: actually, here we need to try to get the lastly analyzed result of the `_virtual_process!` call above
    nothing
end

function try_read_file(
        interp::ConcreteInterpreter, _include_context::Module, include_file::AbstractString
    )
    # `scrub_offset = 1`: `f`
    return with_err_handling(general_err_handler, InterpretationState(interp); scrub_offset=1) do
        return read(include_file, String)
    end
end

const JET_VIRTUALPROCESS_FILE = Symbol(@__FILE__)
const INTERPRETER_SRC_DIRS = (
    normpath(@__DIR__, ".."), # JET
    dirname(pathof(JuliaInterpreter)::String),
    dirname(pathof(LoweredCodeUtils)::String))

# Frames of JET's own concrete interpretation or of the interpreter packages; the frames of
# user code executed natively (e.g. by `Core.eval` or builtins) come before the first of
# these. The module identifies frames of code cached in a package image, which may carry
# no source location, and the file identifies inlined frames, which may carry no method.
function is_interpreter_frame(frame::Base.StackTraces.StackFrame)
    mod = Base.parentmodule(frame)
    if mod !== nothing
        root = Base.moduleroot(mod)
        if root === JET || root === JuliaInterpreter || root === LoweredCodeUtils
            return true
        end
    end
    file = String(frame.file)
    return any(dir -> startswith(file, dir), INTERPRETER_SRC_DIRS)
end

# handle errors from user code
function JuliaInterpreter.handle_err(
        interp::ConcreteInterpreter, frame::Frame, @nospecialize(err)
    )
    state = InterpretationState(interp)
    if err isa ToplevelAbort || err isa ToplevelInternalError
        # Forced unwinding skips `finally` too. Lowered handlers do not distinguish catch
        # from finally; recognizing rethrow is insufficient. Running handlers would execute
        # catch bodies, and cleanup itself can return, throw, or fail to terminate.
        empty!(state.caught_callee_errors)
        state.callee_error = nothing
        frame.caller === nothing || JuliaInterpreter.return_from(frame)
        rethrow()
    end
    # The root frame can also contain a user catch handler.
    if (frame.caller !== nothing || (!isempty(frame.framedata.exception_frames) &&
        !(err isa ConcretizationTimeoutError || err isa MissingConcretizationError)))
        return handle_callee_err(interp, state, frame, err)
    end

    # catch stack trace
    bt = catch_backtrace()
    st = stacktrace(bt)

    # if the last error is raised from `evaluate_call!`, it's likely to be a serious error of JET
    lastframe = last(st)
    if lastframe.file === JET_VIRTUALPROCESS_FILE && lastframe.func === :evaluate_call!
        rethrow(err)
    end

    # the record made while `err` unwound through callee frames, if any
    callee_error = state.callee_error
    if callee_error !== nothing && callee_error.err !== err
        callee_error = nothing
    end

    if err isa MissingConcretizationError
        report = MissingConcretizationErrorReport(err.isconst, err.var, err.assignment, state.filename, state.curline)
    elseif err isa ConcretizationTimeoutError
        # raised by `step_expr!` itself, so no natively executed user code is involved
        callee_st = callee_error === nothing ? Base.StackTraces.StackFrame[] : callee_error.st
        report = ConcretizationTimeoutErrorReport(err.timeout, callee_st, state.filename, state.curline)
    elseif callee_error === nothing
        st = native_user_stacktrace(bt)
        report = ActualErrorWrapped(err, st, state.filename, state.curline)
    else
        # the native frames come from the original throw, which the record preserves
        # across the handlers of interpreted callees
        st = native_user_stacktrace(callee_error.bt)
        append!(st, callee_error.st)
        report = ActualErrorWrapped(err, st, state.filename, state.curline)
    end
    abort_toplevel_analysis!(state, report)
end

# The frames of natively executed user code in `bt`: those before the first frame of the
# interpreter. Errors raised directly by builtins keep none, since they are hopefully
# self-explanatory, and so does a backtrace whose interpreter frames cannot be identified.
native_user_stacktrace(bt::Vector{Union{Ptr{Nothing},Base.InterpreterIP}}) =
    native_user_frames(stacktrace(bt))

# Inlined frames precede the frame they are inlined into and are cut along with it: the
# location of a call in the interpreter may be attributed to Base code inlined into it
# (as seen with code compiled at run time on Julia 1.15).
function native_user_frames(st::Vector{Base.StackTraces.StackFrame})
    i = findfirst(is_interpreter_frame, st)
    i === nothing && return st[1:0]
    while i > 1 && st[i-1].inlined
        i -= 1
    end
    return st[1:i-1]
end

# Errors in interpreted callees follow JuliaInterpreter's own handling, so `try`/`catch` in
# user code works as usual. JET's own signals are the exception: they must not be caught by
# user code, so they unwind frame by frame, skipping finally as in `handle_err`.
function handle_callee_err(
        interp::ConcreteInterpreter, state::InterpretationState, frame::Frame,
        @nospecialize(err)
    )
    callee_error = state.callee_error
    if callee_error === nothing || callee_error.err !== err
        callee_error = state.callee_error =
            CalleeError(err, catch_backtrace(), callee_stacktrace(frame))
    end
    if err isa ConcretizationTimeoutError || err isa MissingConcretizationError
        delete!(state.caught_callee_errors, frame)
        JuliaInterpreter.return_from(frame)
        rethrow(err)
    end
    if isempty(frame.framedata.exception_frames)
        delete!(state.caught_callee_errors, frame)
    end
    res = @invoke JuliaInterpreter.handle_err(interp::Interpreter, frame::Frame, err::Any)
    if res isa Int
        # Keep caught stacks parallel to JuliaInterpreter's active exceptions. A fresh
        # throw must not reuse them, even when its value is identical to a caught error.
        caught = get!(Vector{CalleeError}, state.caught_callee_errors, frame)
        resize!(caught, length(frame.framedata.exceptions))
        caught[end] = callee_error
        state.callee_error = nothing
    end
    return res
end

function restore_callee_error!(state::InterpretationState, frame::Frame, fargs::Vector{Any})
    while true
        exceptions = frame.framedata.exceptions
        if !isempty(exceptions)
            caught = get(state.caught_callee_errors, frame, nothing)
            # without a recorded stack, the rethrow is reported like a fresh throw
            if caught === nothing || !isassigned(caught, lastindex(caught))
                return nothing
            end
            err = length(fargs) > 1 ? fargs[2] : exceptions[end]
            recorded = caught[end]
            state.callee_error = CalleeError(err, recorded.bt, recorded.st)
            return nothing
        end
        frame = @something frame.caller return nothing
    end
end

function callee_stacktrace(frame::Frame)
    st = Base.StackTraces.StackFrame[]
    while true
        caller = @something frame.caller break # the top-level frame is not part of the stack
        framecode = frame.framecode
        if framecode.is_toplevel_surface
            # JuliaInterpreter's driver frames for `Core.eval`ed code run each statement
            # in a child frame, which carries the location
        else
            sf = Base.StackTraces.StackFrame(frame)
            if framecode.scope isa Module
                # the thunk of `Core.eval`ed code, named as in native stack traces
                sf = Base.StackTraces.StackFrame(Symbol("top-level scope"),
                    sf.file, sf.line, sf.linfo, sf.from_c, sf.inlined, sf.pointer)
            end
            push!(st, sf)
        end
        frame = caller
    end
    return st
end

@noinline function with_err_handling(f, err_handler, handler_args...; scrub_offset::Int)
    try
        return @noinline f()
    catch err
        (err isa ToplevelAbort || err isa ToplevelInternalError) && rethrow()
        bt = catch_backtrace()
        st = stacktrace(bt)

        # scrub the original stacktrace so that it only contains frames from user code
        for (i, frame) in enumerate(st)
            if frame.file === JET_VIRTUALPROCESS_FILE && frame.func === :with_err_handling
                st = st[1:(i-(3+scrub_offset))] # 3 denotes `with_err_handling` + `kwfunc(with_err_handling)` + `f`
                break
            end
        end

        return err_handler(err, st, handler_args...)
    end
end

# `src` must have been resolved by `resolve_with_err_handling`.
function analyze_toplevel!(analyzer::ToplevelAbstractAnalyzer, src::CodeInfo, context_module::Module)
    src = replace_toplevel_statements(src)
    mi = @ccall jl_method_instance_for_thunk(src::Any, context_module::Any)::Ref{Core.MethodInstance}

    result = InferenceResult(mi);
    init_result!(analyzer, result)
    # NOTE toplevel frames don't really need to be cached, but still better to be optimized
    # in order to get reasonable `UncaughtExceptionReport`, and also, otherwise
    # `typeinf_edge` won't add "toplevel-to-callee" edges
    frame = InferenceState(result, src, #=cache_mode=#:global, analyzer)::InferenceState

    return analyze_frame!(analyzer, frame)
end

# Inference cannot handle `:toplevel` statements, which `ConcreteInterpreter` evaluates
# instead, so give them values of unknown types in a copy of `src`. So are the calls that
# JuliaLowering lowers them and `@eval` to, whose inference would analyze the lowering of
# the evaluated code instead of the code itself.
function replace_toplevel_statements(src::CodeInfo)
    any(is_toplevel_statement, src.code) || return src
    src = copy(src)
    for i in eachindex(src.code)
        stmt = src.code[i]
        if isexpr(stmt, :toplevel) || is_lowered_eval_call(stmt)
            src.code[i] = unknown_value()
        elseif isexpr(stmt, :(=), 2) && is_lowered_eval_call(stmt.args[2])
            src.code[i] = Expr(:(=), stmt.args[1], unknown_value())
        end
    end
    return src
end
unknown_value() = Expr(:call, GlobalRef(Base, :inferencebarrier), nothing)
is_toplevel_statement(@nospecialize stmt) =
    isexpr(stmt, :toplevel) || is_lowered_eval_call(stmt) ||
    (isexpr(stmt, :(=), 2) && is_lowered_eval_call(stmt.args[2]))

# Like Julia, resolve the thunk before running any of it: this evaluates e.g. the types of
# its `ccall`s, and an error there, such as an undefined type, aborts the top-level code.
# Only the analysis uses the resolved copy: JuliaInterpreter would create the opaque closures
# of resolved code in the world of the analysis, which can't see the concretized methods.
function resolve_with_err_handling(interp::ConcreteInterpreter, src::CodeInfo)
    state = InterpretationState(interp)
    resolved = copy(src)
    try
        # The evaluation must see the bindings of the latest world where top-level code runs
        @invokelatest resolve_toplevel_symbols!(resolved, state.context)
    catch err
        report = missing_concretization_report(interp, err)
        if report === nothing
            st = native_user_stacktrace(catch_backtrace())
            report = ActualErrorWrapped(err, st, state.filename, state.curline)
        end
        abort_toplevel_analysis!(state, report)
    end
    return resolved
end

# The global is undefined because JET has not concretized it, unlike when Julia runs the code
function missing_concretization_report(interp::ConcreteInterpreter, @nospecialize err)
    err isa UndefVarError && isdefined(err, :scope) || return nothing
    scope = err.scope
    scope isa Module || return nothing
    var = GlobalRef(scope, err.var)
    partition = Base.lookup_binding_partition(Base.get_world_counter(), var)
    binding_state = get(get_binding_states(ToplevelAbstractAnalyzer(interp)), partition, nothing)
    (binding_state === nothing || binding_state.maybeundef) && return nothing
    state = InterpretationState(interp)
    return MissingConcretizationErrorReport(
        binding_state.isconst, var, binding_state.assignment, state.filename, state.curline)
end

# Perform some post-hoc mutation on lowered code, as expected by some abstract interpretation
# routines, especially for `:foreigncall` and `:cglobal`.
function resolve_toplevel_symbols!(src::CodeInfo, mod::Module)
    @ccall jl_resolve_definition_effects_in_ir(
        #=jl_array_t *stmts=# src.code::Any,
        #=jl_module_t *m=# mod::Any,
        #=jl_svec_t *sparam_vals=# svec()::Any,
        #=jl_value_t *binding_edge=# C_NULL::Ptr{Cvoid},
        #=int binding_effects=# 0::Int)::Cvoid
    return src
end
