let README = normpath(dirname(@__DIR__), "README.md")
    s = read(README, String)
    s = replace(s,
        # replace the GitHub README admonition syntax with that of the Julia documentation
        "> [!NOTE]" => "!!! note",
        "> [!WARNING]" => "!!! warning",
        "> [!IMPORTANT]" => "!!! note",
        r"^\> (.+)$"m => s"    \1",
        r"^\>$"m => s"",
        # drop HTML comments: Julia's Markdown parser has no notion of HTML blocks,
        # so they would otherwise show up verbatim in `?JET` and in the manual
        r"^<!-- @doc (.*?) -->$"ms => s"```@docs\n\1\n```\n",
        r"^<!--.*?-->$"ms => "")
    @doc s JET
    include_dependency(README)
end

Base.Experimental.@optlevel 1

# usings
# ======

using Compiler: Compiler as CC

using Core: Builtin, IntrinsicFunction, Intrinsics, SimpleVector, svec

using Core.IR

using .CC: @nospecs, AbstractInterpreter, AbstractLattice, ArgInfo, Bottom,
    CachedMethodTable, CallMeta, EFFECTS_THROWS, Future, InferenceParams,
    InferenceResult, InferenceState, InvokeCallInfo, MethodCallResult, MethodMatchInfo,
    NOT_FOUND, OptimizationParams, OptimizationState, OverlayMethodTable, RTEffects,
    StatementState, StmtInfo, UnionSplitInfo, VarState, VarTable, WorldRange,
    argextype, argtype_by_index, argtypes_to_type, hasintersect, ignorelimited,
    instanceof_tfunc, singleton_type, slot_id, specialize_method, tmeet, tmerge,
    widenconst, widenlattice, ⊑

using Base: PkgId, generating_output, get_world_counter

using Base.Meta: isexpr, lower

using Base.Experimental: @MethodTable, @overlay

using Libdl: Libdl

using JuliaSyntax: @K_str, JuliaSyntax as JS

using CodeTracking: CodeTracking

using LoweredCodeUtils: LoweredCodeUtils, add_ssa_preds!, callee_matches

using JuliaInterpreter: Frame, Interpreter, JuliaInterpreter, _INACTIVE_EXCEPTION

using MacroTools: @capture, @q, normalise, striplines

using InteractiveUtils: InteractiveUtils

using Revise

using Test:
    Broken, DefaultTestSet, Error, Fail, FallbackTestSet, FallbackTestSetException, Pass,
    Result, TESTSET_PRINT_ENABLE, Test, get_testset

# common
# ======

const Argtypes = Vector{Any}

# TODO define all interface functions in JETInterface?

function copy_report end
function print_report_message end
function print_signature end

"""
    JETInterface

This `baremodule` exports names that form the APIs of
[`AbstractAnalyzer` framework](@ref AbstractAnalyzer-framework).
`using JET.JETInterface` loads all names that are necessary to define a plugin analysis.
"""
baremodule JETInterface end

# hooks
# -----

const INIT_HOOKS = Function[]
push_inithook!(f) = push!(INIT_HOOKS, f)
__init__() = foreach(@nospecialize(f)->f(), INIT_HOOKS)

global debug_toplevel_logger::IO = devnull
push_inithook!() do
    global debug_toplevel_logger = IOContext(stderr, JET_LOGGER_LEVEL=>1)
end

@static if ALLOW_UNSUPPORTED_JULIA && !JET_DEV_MODE && !_is_supported_julia(VERSION)
    push_inithook!() do
        # avoid cluttering the precompilation output of packages that depend on JET
        generating_output() || @warn """
            Julia $VERSION is not officially supported by this version of JET.
            Full JET functionality was loaded since the `allow_unsupported_julia`
            preference is enabled, but JET may not work correctly.
            """ |> strip
    end
end

# compat
# ------

using .CC.IRShow: LineInfoNode
using .CC: ConstCallResult

const HAS_INFERENCE_CACHE = isdefined(CC, :InferenceCache)
const HAS_TASK_BODY_ANALYSIS = isdefined(Core, :PartialTask)
@static if HAS_INFERENCE_CACHE
    const LocalInferenceCache = CC.InferenceCache
    new_inference_cache() = CC.InferenceCache()
    get_inferred_call_result(result::MethodCallResult) = result.call_result
else
    const LocalInferenceCache = Vector{InferenceResult}
    new_inference_cache() = InferenceResult[]
    get_inferred_call_result(result::MethodCallResult) = result.volatile_inf_result
end

# FIXME do this automatically when loading non-fallback version of the Compiler stdlib
# push_inithook!() do
#     @eval InteractiveUtils.@activate Compiler
# end

# macros
# ------

islnn(@nospecialize(x)) = isa(x, LineNumberNode)

"""
    @withmixedhash (mutable) struct T
        fields ...
    end

Defines struct `T` while automatically defining its `Base.hash(::T, ::UInt)` method which
mixes hashes of all of `T`'s fields (and also corresponding `Base.:(==)(::T, ::T)` method).

This macro is supposed to abstract the following kind of pattern:

> https://github.com/aviatesk/julia/blob/999973df2850d6b2e0bd4bcf03ef90a14217b63c/base/pkgid.jl#L3-L25
```julia
struct PkgId
    uuid::Union{UUID,Nothing}
    name::String
end

==(a::PkgId, b::PkgId) = a.uuid == b.uuid && a.name == b.name

function hash(pkg::PkgId, h::UInt)
    h += 0xc9f248583a0ca36c % UInt
    h = hash(pkg.uuid, h)
    h = hash(pkg.name, h)
    return h
end
```

> with `@withmixedhash`
```julia
@withmixedhash struct PkgId
    uuid::Union{UUID,Nothing}
    name::String
end
```
"""
macro withmixedhash(typedef)
    @assert isexpr(typedef, :struct) "struct definition should be given"
    name = esc(typedef.args[2])
    fld2typs = filter(!isnothing, map(filter(!islnn, typedef.args[3].args)) do x
        if isexpr(x, :(::))
            fld, typex = x.args
            typ = Core.eval(__module__, typex)
            fld, typ
        elseif isa(x, Symbol)
            (x, Any)
        else # constructor etc.
            nothing
        end
    end)
    @assert !isempty(fld2typs) "no fields given, nothing to hash"

    h_init = UInt === UInt64 ? rand(UInt64) : rand(UInt32)
    hash_body = quote h = $h_init end
    for (fld, _typ) in fld2typs
        push!(hash_body.args, :(h = Base.hash(x.$fld, h)::UInt))
    end
    push!(hash_body.args, :(return h))
    hash_func = :(function Base.hash(x::$name, h::UInt); $hash_body; end)
    eq_body = foldr(fld2typs; init = true) do (fld, typ), x
        if (typ in _EGAL_TYPES)::Bool
            eq_ex = :(x1.$fld === x2.$fld)
        else
            eq_ex = :((x1.$fld == x2.$fld)::Bool)
        end
        Expr(:&&, eq_ex, x)
    end
    eq_func = :(function Base.:(==)(x1::$name, x2::$name); $eq_body; end)

    return quote
        Base.@__doc__ $typedef
        $hash_func
        $eq_func
    end
end

# types that should be compared by `===` rather than `==`
const _EGAL_TYPES = Any[Symbol, MethodInstance, Type]

struct JETConfigError <: Exception
    msg::AbstractString
    key::Symbol
    val
    JETConfigError(msg::AbstractString, key::Symbol, val) =
        (@nospecialize msg val; new(msg, key, val))
end
Base.showerror(io::IO, err::JETConfigError) = print(io, "JETConfigError: ", err.msg)

# utils
# -----

# hash

function compute_hash(objs...)
    @assert length(objs) ≠ 0 "given no objects to be hashed"
    return _compute_hash(objs...)
end
_compute_hash(o, objs...) = hash(o, _compute_hash(objs...))
let hash_seed = rand(UInt)
    global _compute_hash() = hash_seed
end

# state

struct OptimizedIRState
    opt::OptimizationState
    ir::CC.IRCode
end

const State     = Union{InferenceState,OptimizedIRState}
const StateAtPC = Tuple{State,Int}
const LineTable = Union{Vector{Any},Vector{LineInfoNode}}

@static if hasfield(InferenceState, :world)
analysis_world(sv::InferenceState) = sv.world.this
else
analysis_world(sv::InferenceState) = CC.get_inference_world(sv.interp)
end
analysis_world(sv::OptimizedIRState) = CC.get_inference_world(sv.opt.inlining.interp)

get_stmt((sv, pc)::Tuple{InferenceState,Int}) = sv.src.code[pc]
get_stmt((sv, pc)::Tuple{OptimizedIRState,Int}) = sv.ir.stmts[pc][:stmt]
get_lin((sv, pc)::StateAtPC) = _get_lin(sv, pc)
_get_lin(sv::InferenceState, pc::Int) = _get_lin(sv.linfo, sv.src, pc)
_get_lin(sv::OptimizedIRState, pc::Int) = _get_lin(sv.opt.linfo, sv.ir, pc)
function _get_lin(mi::MethodInstance, src::Union{CodeInfo,CC.IRCode}, pc::Int)
    # TODO optimize the allocation here for un-optimized debuginfo
    lins = CC.IRShow.buildLineInfoNode(src.debuginfo, mi, pc)
    if isempty(lins)
        return LineInfoNode(mi, src.debuginfo.def::Symbol, mi.def.line)
    end
    return lins[innermost_lin_index(lins)]
end
# Code expanded from a macro call can be nested in "macro expansion" scopes that start at the
# macro call: JuliaLowering nests all such code, and flisp the code from another file than
# the macro call, e.g. the code passed to a macro defined elsewhere. Use the innermost
# location within the file of this frame, where the code is written, but never the location
# of an inlined callee.
function innermost_lin_index(lins::Vector{LineInfoNode})
    idx = 1
    for i = 2:length(lins)
        lin = lins[i]
        lin.method === Symbol("macro expansion") || break
        lin.file === first(lins).file && (idx = i)
    end
    return idx
end

"""
    SourceSpan

The location of code within its source text, which JuliaLowering records in the debug
information of the code it lowers from the text:

- `column::Int32`: the byte column within the line where the code starts
- `first_byte::Int32`, `last_byte::Int32`: the byte range of the code within the file,
  which [`byte_range`](@ref) returns
"""
struct SourceSpan
    column::Int32
    first_byte::Int32
    last_byte::Int32
end

"""
    byte_range(span::SourceSpan) -> UnitRange{Int}

Return the byte range of the code that `span` locates within its file.
"""
byte_range(span::SourceSpan) = Int(span.first_byte):Int(span.last_byte)

"""
    get_lin_span(state::StateAtPC) -> (lin::LineInfoNode, span::Union{Nothing,SourceSpan})

Return the location of the statement at `state` like [`get_lin`](@ref), along with the
[`SourceSpan`](@ref) of the code at that location, or `nothing` when the debug information
only records lines, e.g. for code lowered from `Expr` or within an expansion of a macro that
takes `Expr`s, or when the location is a macro call over multiple lines.
"""
get_lin_span((sv, pc)::StateAtPC) = _get_lin_span(sv, pc)
_get_lin_span(sv::InferenceState, pc::Int) = _get_lin_span(sv.linfo, sv.src, pc)
_get_lin_span(sv::OptimizedIRState, pc::Int) = _get_lin_span(sv.opt.linfo, sv.ir, pc)
function _get_lin_span(mi::MethodInstance, src::Union{CodeInfo,CC.IRCode}, pc::Int)
    lins = CC.IRShow.buildLineInfoNode(src.debuginfo, mi, pc)
    if isempty(lins)
        return LineInfoNode(mi, src.debuginfo.def::Symbol, mi.def.line), nothing
    end
    idx = innermost_lin_index(lins)
    return lins[idx], get_source_span(src.debuginfo, pc, lins, idx)
end

@static if isdefined(CC, :source_location)
const NO_SOURCE_LOCATION = CC.SourceLocation(0, 0, 0, 0, 0, 0)

# Count the scopes that `buildLineInfoNode` collects, in the same order, and find the source
# location of the `idx`-th of them
function count_source_locations(di, pc::Int, idx::Int,
                                n::Int = 0, loc::CC.SourceLocation = NO_SOURCE_LOCATION)
    while di !== nothing && pc > 0
        if CC.has_prev_debuginfo(di, pc)
            di′, pc′ = CC.prev_debuginfo(di, pc)
            n, loc = count_source_locations(di′, pc′, idx, n, loc)
        else
            n += 1
            n == idx && (loc = CC.source_location(di, pc))
        end
        di, pc = CC.edge_debuginfo(di, pc)
    end
    return n, loc
end
function get_source_span(debuginfo, pc::Int, lins::Vector{LineInfoNode}, idx::Int)
    n, loc = count_source_locations(debuginfo, pc, idx)
    n == length(lins) || return nothing
    (loc.col > 0 && loc.line == lins[idx].line) || return nothing
    # The location of the call to a macro whose expansion comes from another file covers
    # the whole call, e.g. a whole `@sync for ... end` block for the code of its first line
    if loc.line_end > loc.line && idx < length(lins) && lins[idx+1].method === Symbol("macro expansion")
        return nothing
    end
    return SourceSpan(loc.col, loc.byte, loc.byte_end)
end
else
get_source_span(@nospecialize(debuginfo), ::Int, ::Vector{LineInfoNode}, ::Int) = nothing
end
# whether the statement at `lins` is code written in the file of its frame, rather than code
# inlined from a callee or generated by a macro defined elsewhere
function is_written_in_frame(lins::Vector{LineInfoNode})
    for i = 2:length(lins)
        lins[i].method === Symbol("macro expansion") || return false
    end
    return last(lins).file === first(lins).file
end
function get_lins((sv, pc)::Tuple{InferenceState,Int})
    return CC.IRShow.buildLineInfoNode(sv.src.debuginfo, sv.linfo, pc)
end
function get_lins((sv, pc)::Tuple{OptimizedIRState,Int})
    return CC.IRShow.buildLineInfoNode(sv.ir.debuginfo, sv.opt.linfo, pc)
end
get_ssavaluetype((sv, pc)::Tuple{InferenceState,Int}) =
    (sv.src.ssavaluetypes::Vector{Any})[pc]
get_ssavaluetype((sv, pc)::Tuple{OptimizedIRState,Int}) = sv.ir.stmts[pc][:type]

get_slottype(s::Union{StateAtPC,State}, slot) = get_slottype(s, slot_id(slot))
get_slottype((sv, _pc)::StateAtPC, slot::Int) = get_slottype(sv, slot)
get_slottype(sv::InferenceState, slot::Int) = sv.slottypes[slot]
get_slottype(sv::OptimizedIRState, slot::Int) = sv.ir.argtypes[slot]

get_slotname(s::Union{StateAtPC,State}, slot) = get_slotname(s, slot_id(slot))
get_slotname((sv, _pc)::StateAtPC, slot::Int) = get_slotname(sv, slot)
get_slotname(sv::InferenceState, slot::Int) = sv.src.slotnames[slot]
get_slotname(sv::OptimizedIRState, slot::Int) = sv.opt.src.slotnames[slot]

get_sparamtype(sv::InferenceState, i::Int) = sv.sptypes[i].typ
get_sparamtype(sv::OptimizedIRState, i::Int) = sv.ir.sptypes[i].typ

# check if we're in a toplevel module
function istoplevelframe(sv::InferenceState)
    return istoplevelframe(CC.frame_instance(sv))
end
istoplevelframe(::OptimizedIRState) =
    error("OptimizedIRState is not supported at top-level")
istoplevelframe(mi::MethodInstance) = isa(mi.def, Module)

# we can retrieve program-counter-level slottype during inference
get_slottype(s::Tuple{InferenceState,Int}, slot::Int) = (get_states(s)[slot]::VarState).typ
get_states((sv, pc)::Tuple{InferenceState,Int}) = stmt_types(sv)[pc]::VarTable
get_currpc(sv::InferenceState) = min(sv.currpc, length(sv.src.code))

struct StmtTypes
    sv::InferenceState
end
stmt_types(sv::InferenceState) = StmtTypes(sv)
function Base.getindex(st::StmtTypes, pc::Int)
    block = CC.block_for_inst(st.sv.cfg, pc)
    @static if hasfield(InferenceState, :bb_states)
        bbstate = st.sv.bb_states[block]::CC.BBEntryState
        return bbstate.vartable
    else
        return st.sv.bb_vartables[block]::VarTable
    end
end

function is_compileable_mi(mi::MethodInstance)
    def = mi.def
    isa(def, Method) || return false
    return CC.get_compileable_sig(def, mi.specTypes, mi.sparam_vals) !== nothing
end

get_linfo(sv::InferenceState) = sv.linfo
get_linfo(sv::OptimizedIRState) = sv.opt.linfo
get_linfo(result::InferenceResult) = result.linfo
get_linfo(linfo::MethodInstance) = linfo

is_constant_propagated(frame::InferenceState) = is_constant_propagated(frame.result)
is_constant_propagated(result::InferenceResult) = result.overridden_by_const !== nothing

struct TypeUnassigned end    # for when inference doesn't bother assigning a type to a slot (e.g. dead code)

# lattice

ignorenotfound(@nospecialize(t)) = t === NOT_FOUND ? Bottom : t
safewidenconst(@nospecialize t) = widenconst(ignorelimited(ignorenotfound(t)))

# logging

const JET_LOGGER_LEVEL = :JET_LOGGER_LEVEL
const JET_LOGGER_LEVEL_INFO = const DEFAULT_LOGGER_LEVEL = 0
const JET_LOGGER_LEVEL_DEBUG = 1
const JET_LOGGER_LEVELS = Dict(JET_LOGGER_LEVEL_INFO  => :info, JET_LOGGER_LEVEL_DEBUG => :debug)
const JET_LOGGER_LEVELS_DESC = let
    descs = map(collect(JET_LOGGER_LEVELS)) do (level, desc)
        if level == DEFAULT_LOGGER_LEVEL
            "`$level` (\"$desc\" level, default)"
        else
            "`$level` (\"$desc\" level)"
        end
    end
    join(descs, ", ")
end
jet_logger_level(@nospecialize io::IO) = get(io, JET_LOGGER_LEVEL, DEFAULT_LOGGER_LEVEL)::Int

# analysis core
# =============

abstract type ConcreteInterpreter <: JuliaInterpreter.Interpreter end

"""
    interpret_world(interp::ConcreteInterpreter) -> world::Union{UInt,Nothing}

Return the world age to use for interpretation performed by the given `interp`,
or `nothing` to use the current world.

When a specific world age is returned, the interpreter will invoke functions
within that fixed world using `Base.invoke_in_world`. This makes the interpretation
implementation more robust against potential invalidations that may be caused
by loading external packages.

The default implementation returns `nothing`, meaning interpretation runs in
the latest world. Specific interpreter implementations may override this to return
a fixed world age for stability.
"""
interpret_world(::ConcreteInterpreter) = nothing

include("abstractinterpret/inferenceerrorreport.jl")
include("abstractinterpret/abstractanalyzer.jl")
include("abstractinterpret/typeinfer.jl")

"""
    print_report(io::IO, report::Union{ToplevelErrorReport,ToplevelWarningReport})

Print a top-level error or warning report to the given `io`.

The message starts with a summary that makes sense on its own, followed by a blank line
and the body if any. Consumers can control the formatting with the following `IO`
properties:
- `:summary_line::Bool`: if `true`, the summary is printed on a single line, so that
  consumers can show the first line on its own; otherwise it is wrapped like the body.
  Error messages from Julia in the summary are not wrapped either way: when such a
  summary does not fit, the error message starts a new line.
- `:displaysize::Tuple{Int,Int}`: the message is wrapped at 90 columns, or at the width
  of the display if it is narrower.
- `:markdown_rendering::Bool`: if `true`, the message is rendered as Markdown, and
  preformatted text such as stacktraces and source excerpts is printed in code blocks.
"""
function print_report end

mutable struct PackageAnalysisProgress
    const reports::Vector{InferenceErrorReport}
    const reports_lock::ReentrantLock
    @atomic done::Int
    @atomic analyzed::Int
    @atomic cached::Int
    const interval::Int
    @atomic next_interval::Int
    function PackageAnalysisProgress(n_sigs::Int)
        interval = max(n_sigs ÷ 25, 1)
        new(InferenceErrorReport[], ReentrantLock(), 0, 0, 0, interval, interval)
    end
end

abstract type AbstractSignatureAnalysisJob end
signature_analysis_completion(job::AbstractSignatureAnalysisJob) =
    getfield(job, :completion)::Base.Event

function signature_analysis_worker(
        queue::Channel{Union{Nothing,AbstractSignatureAnalysisJob}}
    )
    while true
        job = take!(queue)
        job === nothing && break
        try
            job()
        finally
            notify(signature_analysis_completion(job))
        end
        yield()
    end
end

function run_signature_analysis_jobs!(
        jobs::Vector{<:AbstractSignatureAnalysisJob}
    )
    isempty(jobs) && return nothing
    queue = Channel{Union{Nothing,AbstractSignatureAnalysisJob}}(Inf)
    n_workers = min(length(jobs), max(1, Threads.threadpoolsize(:default)))
    worker_tasks = Task[]
    sizehint!(worker_tasks, n_workers)
    for _ = 1:n_workers
        worker = Threads.@spawn :default signature_analysis_worker(queue)
        push!(worker_tasks, worker)
    end
    try
        foreach(job -> put!(queue, job), jobs)
        foreach(job -> wait(signature_analysis_completion(job)), jobs)
    finally
        for _ in worker_tasks
            put!(queue, nothing)
        end
        foreach(wait, worker_tasks)
    end
    return nothing
end

include("toplevel/virtualprocess.jl")
include("toplevel/test-macros.jl")
include("toplevel/distributed-macros.jl")

# results
# =======

"""
    res::JETToplevelResult

Represents the result of analyzing top-level code, including files, packages, and text.

- `res.analyzer::AbstractAnalyzer`: the [`AbstractAnalyzer`](@ref) used for the
  analysis
- `res.res::VirtualProcessResult`: the [`VirtualProcessResult`](@ref) produced
  by the analysis
- `res.source::AbstractString`: a description of the analysis target that also
  serves as the identity key of the analysis; e.g. the VS Code integration uses
  it to replace superseded diagnostics
- `res.jetconfigs`: the configurations associated with the analysis

`JETToplevelResult` implements `Base.show` methods for JET's supported front ends.
Julia's display system selects the appropriate method when rendering the
analysis result.

When top-level processing stops at a fatal error, the displayed result shows only that
error, under a `Top-level analysis failed` heading that asks to fix the error and rerun
the analysis. Otherwise, top-level warnings are shown before inference reports, and the
`No errors detected` message is shown only when there are neither warnings nor
inference reports.
"""
struct JETToplevelResult{Analyzer<:AbstractAnalyzer,JETConfigs}
    analyzer::Analyzer
    res::VirtualProcessResult
    source::AbstractString
    jetconfigs::JETConfigs
end
JETToplevelResult(analyzer::AbstractAnalyzer, res::VirtualProcessResult, source::AbstractString;
                  jetconfigs...) = JETToplevelResult(analyzer, res, source, jetconfigs)
@eval Base.iterate(res::JETToplevelResult, state=1) =
    return state > $(fieldcount(JETToplevelResult)) ? nothing : (getfield(res, state), state+1)

"""
    res::JETCallResult

Represents the result of analyzing a function call.

- `res.result::InferenceResult`: the `InferenceResult` produced by the analysis
- `res.analyzer::AbstractAnalyzer`: the [`AbstractAnalyzer`](@ref) used for the
  analysis
- `res.source::AbstractString`: a description of the analysis target that also
  serves as the identity key of the analysis; e.g. the VS Code integration uses
  it to replace superseded diagnostics
- `res.jetconfigs`: the configurations associated with the analysis

`JETCallResult` implements `Base.show` methods for JET's supported front ends.
Julia's display system selects the appropriate method when rendering the
analysis result.
"""
struct JETCallResult{Analyzer<:AbstractAnalyzer,JETConfigs}
    result::InferenceResult
    analyzer::Analyzer
    source::AbstractString
    jetconfigs::JETConfigs
end
JETCallResult(result::InferenceResult, analyzer::AbstractAnalyzer, source::AbstractString;
              jetconfigs...) = JETCallResult(result, analyzer, source, jetconfigs)
@eval Base.iterate(res::JETCallResult, state=1) =
    return state > $(fieldcount(JETCallResult)) ? nothing : (getfield(res, state), state+1)

function get_result(result::JETCallResult)
    if any(@nospecialize(r::InferenceErrorReport) -> isa(r, GeneratorErrorReport), get_reports(result))
        return Bottom
    else
        return result.result.result
    end
end

"""
    reports = JET.get_reports(result::JETCallResult)
    reports = JET.get_reports(result::JETToplevelResult)

Return the reports represented by `result`, one per detected issue.

For a [`JETCallResult`](@ref), this returns the inference reports after applying
report configuration. For a [`JETToplevelResult`](@ref), a fatal top-level error
stops analysis and takes precedence: this returns a vector containing only that
error, without the warnings or inference reports collected before it. Otherwise,
this returns top-level warning reports followed by the configured inference reports,
so consumers must not assume that every element is an `InferenceErrorReport`.
Report filtering applies only to inference reports; warnings are retained.
Warnings are not also emitted as log messages.

Because the returned reports can include warnings that do not indicate problems in
the analyzed code, use [`has_problems(result)`](@ref has_problems) rather than
checking whether this vector is empty to decide whether `result` has problems.
"""
function get_reports(result::JETCallResult)
    reports = get_reports(result.analyzer, result.result)
    return configured_reports(reports; result.jetconfigs...)
end
function get_reports(result::JETToplevelResult)
    res = result.res
    report = res.toplevel_error_report
    if report !== nothing
        return ToplevelErrorReport[report]
    end
    reports = configured_reports(res.inference_error_reports; result.jetconfigs...)
    warnings = res.toplevel_warning_reports
    isempty(warnings) && return reports
    return Union{ToplevelWarningReport,InferenceErrorReport}[warnings; reports]
end

"""
Configurations for [JET's analysis results](@ref analysis-result).

The `target_modules` and `ignored_modules` values must be `nothing` or an
iterator whose elements are any of the following matchers for a
[`report::InferenceErrorReport`](@ref InferenceErrorReport):

- `m::Module` or `JET.LastFrameModule(m::Module)`: matches when the module of
  the report's innermost stack frame is `m` or one of its submodules
- `name::Symbol` or `JET.LastFrameModule(name::Symbol)`: matches when the
  module of the report's innermost stack frame, or one of that module's
  parents, is named `name`
- `JET.AnyFrameModule(m::Module)`: matches when the module of any stack frame
  is `m` or one of its submodules
- `JET.AnyFrameModule(name::Symbol)`: matches when the module of any stack
  frame, or one of that module's parents, is named `name`
- `JET.LastFrameModuleExact(m::Module)`: matches when the module of the
  innermost stack frame is exactly `m`
- `JET.LastFrameModuleExact(name::Symbol)`: matches when the module of the
  innermost stack frame is named exactly `name`
- `JET.AnyFrameModuleExact(m::Module)`: matches when the module of any stack
  frame is exactly `m`
- `JET.AnyFrameModuleExact(name::Symbol)`: matches when the module of any
  stack frame is named exactly `name`
- `JET.LastFrameMethod(meth)`, where `meth` is a `Function`, `Method`, or
  `Symbol`: matches when the innermost stack frame belongs to the function,
  is the exact method, or has the method name, respectively
- `JET.AnyFrameMethod(meth)`, where `meth` is a `Function`, `Method`, or
  `Symbol`: matches when any stack frame belongs to the function, is the exact
  method, or has the method name, respectively
- a user-defined `T <: JET.ReportMatcher`: matches according to an extension
  of `JET.match_report(::T, report::InferenceErrorReport)`

!!! note "Module containment stops at namespace roots"
    The non-`Exact` matchers accept a module *and its submodules*, where
    containment follows lexical nesting but stops at namespace roots: `Base`,
    `Core`, and package root modules are not considered submodules of `Main`.
    `target_modules = (Main,)` therefore matches only code defined
    interactively in the REPL or in an analyzed script, without also matching
    reports from `Base`.

---
- `target_modules = nothing` \\
  Filters reports by the contexts in which problems should be reported.
  By default, JET retains all detected problems. When an iterator is supplied,
  JET retains a report only when at least one matcher matches it.
---
- `ignored_modules = nothing` \\
  Filters reports by the contexts in which problems should be ignored.
  By default, JET ignores no detected problems. When an iterator is supplied,
  JET removes a report when at least one matcher matches it. This filter is
  applied after `target_modules`.
---
- `report_config = nothing` \\
  Selects the report-filtering strategy. With the default `nothing`, JET builds
  its standard configuration from `target_modules` and `ignored_modules`.
  With any other value, JET instead calls
  `JET.configured_reports(report_config, reports)` directly. This completely
  bypasses `target_modules` and `ignored_modules`, even when they are supplied.
  Custom configuration types must extend
  `JET.configured_reports(::T, ::Vector{InferenceErrorReport})`.
---

# Examples

```julia-repl
julia> function foo(a)
           r1 = sum(a)       # => Base: MethodError(+(::Char, ::Char)), MethodError(zero(::Type{Char}))
           r2 = undefsum(a)  # => Main: UndefVarError(:undefsum)
           return r1, r2
       end;

# By default, JET prints all collected reports:
julia> @report_call foo("julia")
═════ 3 possible errors found ═════
┌ foo(a::String) @ Main ./REPL[14]:2
│┌ sum(a::String) @ Base ./reduce.jl:564
││┌ sum(a::String; kw::@Kwargs{}) @ Base ./reduce.jl:564
│││┌ sum(f::typeof(identity), a::String) @ Base ./reduce.jl:535
││││┌ sum(f::typeof(identity), a::String; kw::@Kwargs{}) @ Base ./reduce.jl:535
│││││┌ mapreduce(f::typeof(identity), op::typeof(Base.add_sum), itr::String) @ Base ./reduce.jl:307
││││││┌ mapreduce(f::typeof(identity), op::typeof(Base.add_sum), itr::String; kw::@Kwargs{}) @ Base ./reduce.jl:307
│││││││┌ mapfoldl(f::typeof(identity), op::typeof(Base.add_sum), itr::String) @ Base ./reduce.jl:175
││││││││┌ mapfoldl(f::typeof(identity), op::typeof(Base.add_sum), itr::String; init::Base._InitialValue) @ Base ./reduce.jl:175
│││││││││┌ mapfoldl_impl(f::typeof(identity), op::typeof(Base.add_sum), nt::Base._InitialValue, itr::String) @ Base ./reduce.jl:44
││││││││││┌ foldl_impl(op::Base.BottomRF{typeof(Base.add_sum)}, nt::Base._InitialValue, itr::String) @ Base ./reduce.jl:48
│││││││││││┌ _foldl_impl(op::Base.BottomRF{typeof(Base.add_sum)}, init::Base._InitialValue, itr::String) @ Base ./reduce.jl:62
││││││││││││┌ (::Base.BottomRF{typeof(Base.add_sum)})(acc::Char, x::Char) @ Base ./reduce.jl:86
│││││││││││││┌ add_sum(x::Char, y::Char) @ Base ./reduce.jl:24
││││││││││││││ no matching method found `+(::Char, ::Char)`: (x::Char + y::Char)
││││││││││└┴┴┴──────────────────────────────────────────────────────────────────
││││││││││┌ foldl_impl(op::Base.BottomRF{typeof(Base.add_sum)}, nt::Base._InitialValue, itr::String) @ Base ./reduce.jl:49
│││││││││││┌ reduce_empty_iter(op::Base.BottomRF{typeof(Base.add_sum)}, itr::String) @ Base ./reduce.jl:383
││││││││││││┌ reduce_empty_iter(op::Base.BottomRF{typeof(Base.add_sum)}, itr::String, ::Base.HasEltype) @ Base ./reduce.jl:384
│││││││││││││┌ reduce_empty(op::Base.BottomRF{typeof(Base.add_sum)}, ::Type{Char}) @ Base ./reduce.jl:360
││││││││││││││┌ reduce_empty(::typeof(Base.add_sum), ::Type{Char}) @ Base ./reduce.jl:352
│││││││││││││││┌ reduce_empty(::typeof(+), ::Type{Char}) @ Base ./reduce.jl:343
││││││││││││││││ no matching method found `zero(::Type{Char})`: zero(T::Type{Char})
└┴┴┴┴┴┴┴┴┴┴┴┴┴┴┴───────────────────────────────────────────────────────────────────
┌ foo(a::String) @ Main ./REPL[14]:3
│ `Main.undefsum` is not defined: undefsum
└─────────────────────────────────────────

# With `target_modules=(Main,)`, JET reports only problems detected in code
# defined interactively in the REPL:
julia> @report_call target_modules=(Main,) foo("julia")
═════ 1 possible error found ═════
┌ foo(a::String) @ Main ./REPL[14]:3
│ `Main.undefsum` is not defined: undefsum
└─────────────────────────────────────────

# With `ignored_modules=(Base,)`, JET ignores errors detected in `Base`:
julia> @report_call ignored_modules=(Base,) foo("julia")
═════ 1 possible error found ═════
┌ foo(a::String) @ Main ./REPL[14]:3
│ `Main.undefsum` is not defined: undefsum
└─────────────────────────────────────────

# Alternatively, use a Symbol to specify the module by name:
julia> @report_call ignored_modules=(:Base,) foo("julia")
═════ 1 possible error found ═════
┌ foo(a::String) @ Main ./REPL[14]:3
│ `Main.undefsum` is not defined: undefsum
└─────────────────────────────────────────
```
---
"""
function configured_reports(reports::Vector{InferenceErrorReport};
                            report_config = nothing, target_modules = nothing, ignored_modules = nothing,
                            __jetconfigs...)
    if report_config === nothing
        report_config = ReportConfig(target_modules, ignored_modules)
    end
    return configured_reports(report_config, reports)
end

struct ReportConfig{S,T}
    target_modules::S
    ignored_modules::T
end

abstract type ReportMatcher end

struct LastFrameModule <: ReportMatcher
    mod::Union{Module,Symbol}
end
struct AnyFrameModule <: ReportMatcher
    mod::Union{Module,Symbol}
end
struct LastFrameModuleExact <: ReportMatcher
    mod::Union{Module,Symbol}
end
struct AnyFrameModuleExact <: ReportMatcher
    mod::Union{Module,Symbol}
end

struct LastFrameMethod <: ReportMatcher
    meth::Union{Function,Method,Symbol}
end
struct AnyFrameMethod <: ReportMatcher
    meth::Union{Function,Method,Symbol}
end

# Module containment follows lexical nesting but stops at namespace roots
# (`Base.moduleroot` semantics): in particular `Base` is not a submodule of `Main`,
# so matchers given `Main` only cover interactively- or script-defined code.
function issubmodule(child::Module, parent::Module)
    child === parent && return true
    Base.is_root_module(child) && return false
    pm = parentmodule(child)
    pm === child && return false
    return issubmodule(pm, parent)
end

function issubmoduleof(mod::Module, name::Symbol)
    nameof(mod) === name && return true
    Base.is_root_module(mod) && return false
    pm = parentmodule(mod)
    pm === mod && return false
    return issubmoduleof(pm, name)
end

function match_report(matcher::LastFrameModule, @nospecialize(report::InferenceErrorReport))
    m = linfomod(last(report.vst).linfo)
    mod = matcher.mod
    return mod isa Module ? issubmodule(m, mod) : issubmoduleof(m, mod)
end
function match_report(matcher::AnyFrameModule, @nospecialize(report::InferenceErrorReport))
    mod = matcher.mod
    if mod isa Module
        return any(report.vst) do vsf
            issubmodule(linfomod(vsf.linfo), mod)
        end
    else
        return any(report.vst) do vsf
            issubmoduleof(linfomod(vsf.linfo), mod)
        end
    end
end
function match_report(matcher::LastFrameModuleExact, @nospecialize(report::InferenceErrorReport))
    m = linfomod(last(report.vst).linfo)
    mod = matcher.mod
    return matcher.mod isa Module ? m === mod : nameof(m) === mod
end
function match_report(matcher::AnyFrameModuleExact, @nospecialize(report::InferenceErrorReport))
    mod = matcher.mod
    if mod isa Module
        return any(report.vst) do vsf
            linfomod(vsf.linfo) === mod
        end
    else
        return any(report.vst) do vsf
            nameof(linfomod(vsf.linfo)) === mod
        end
    end
end
function match_report(matcher::LastFrameMethod, @nospecialize(report::InferenceErrorReport))
    def = last(report.vst).linfo.def
    meth = matcher.meth
    if meth isa Symbol
        return def.name === meth
    elseif meth isa Method
        return def === meth
    else # if meth isa Function
        return def in methods(meth)
    end
end
function match_report(matcher::AnyFrameMethod, @nospecialize(report::InferenceErrorReport))
    # check all VirtualFrames in the VirtualStackTrace for a match to the specified method
    meth = matcher.meth
    if meth isa Symbol
        return any(vsf -> vsf.linfo.def.name === meth, report.vst)
    elseif meth isa Method
        return any(vsf -> vsf.linfo.def === meth, report.vst)
    else # if meth isa Function
        return any(vsf -> vsf.linfo.def in methods(meth), report.vst)
    end
end
@noinline match_report(x::ReportMatcher, @nospecialize(_::InferenceErrorReport)) =
    error(lazy"`JET.match_report(::$(typeof(x)), ::InferenceErrorReport)` is not implemented")

function configured_reports(config::ReportConfig, reports::Vector{InferenceErrorReport})
    if config.target_modules !== nothing
        reports = filter(reports) do @nospecialize report
            return any(config.target_modules) do m
                m isa ReportMatcher || (m = LastFrameModule(m))
                match_report(m,report)
            end
        end
    end
    if config.ignored_modules !== nothing
        reports = filter(reports) do @nospecialize report
            return !any(config.ignored_modules) do m
                m isa ReportMatcher || (m = LastFrameModule(m))
                match_report(m,report)
            end
        end
    end
    return reports
end
@noinline configured_reports(@nospecialize(x::Any), ::Vector{InferenceErrorReport}) =
    error(lazy"`JET.configured_reports(report_config::$(typeof(x)), reports::Vector{InferenceErrorReport})` is not implemented")

linfomod(linfo::MethodInstance) = (def = linfo.def; isa(def, Method) ? def.module : def)

# UIs
# ===

struct PostProcessor
    actual2virtual::Pair{String,String}
    PostProcessor() = new()
    PostProcessor(::Nothing) = new()
    function PostProcessor((actualmod, virtualmod)::Actual2Virtual)
        new(string(actualmod) => string(virtualmod))
    end
end

# when virtualized, fix virtual module printing based on string manipulation;
# the "actual" modules may not be loaded into this process
function (postprocessor::PostProcessor)(s::AbstractString)
    if isdefined(postprocessor, :actual2virtual)
        actual, virtual = postprocessor.actual2virtual
        s = replace(s, virtual => actual)
        if actual == "Main"
            s = replace(s, "Main." => "")
        end
    end
    return s
end

# we may need something like this for stdlibs as well ?

function tofullpath(filename::AbstractString)
    path = abspath(filename)
    return isfile(path) ? path : fullbasepath(filename)
end
fullbasepath(filename) = normpath(JULIA_DIR, "base", filename)

# TODO make this configurable ?
const JULIA_DIR = let
    p1 = normpath(Sys.BINDIR, "..", "..")
    p2 = normpath(Sys.BINDIR, Base.DATAROOTDIR, "julia")
    ispath(normpath(p1, "base")) ? p1 : p2
end

struct LazyPrinter; f::Any; end
Base.show(io::IO, l::LazyPrinter) = l.f(io)

const AnyJETResult = Union{JETCallResult,JETToplevelResult}

# default UI (console)
include("ui/print.jl")
# UI for VSCode
include("ui/vscode.jl")

# generic entries
# ===============

# interactive
# -----------

"""
    analyze_and_report_call!(analyzer::AbstractAnalyzer, f,
                             types = Base.default_tt(f);
                             jetconfigs...) -> JETCallResult
    analyze_and_report_call!(analyzer::AbstractAnalyzer,
                             tt::Type{<:Tuple};
                             jetconfigs...) -> JETCallResult
    analyze_and_report_call!(analyzer::AbstractAnalyzer,
                             mi::MethodInstance;
                             jetconfigs...) -> JETCallResult

Analyze a function call with `analyzer` and return the analysis result as a
[`JETCallResult`](@ref). This generic entry point is intended only for
developers of `AbstractAnalyzer`. General users should use high-level entry
points such as [`report_call`](@ref) and [`report_opt`](@ref).
"""
function analyze_and_report_call!(analyzer::AbstractAnalyzer, @nospecialize(f), @nospecialize(types = Base.default_tt(f));
                                  jetconfigs...)
    if f isa Core.OpaqueClosure
        return analyze_and_report_opaque_closure!(analyzer, f, types; jetconfigs...)
    end
    tt = Base.signature_type(f, types)
    return analyze_and_report_call!(analyzer, tt::Type{<:Tuple}; jetconfigs...)
end
function analyze_and_report_call!(analyzer::AbstractAnalyzer, @nospecialize(tt::Type{<:Tuple});
                                  jetconfigs...)
    validate_configs(analyzer, jetconfigs)
    result = analyze_gf_by_type!(analyzer, tt)
    analyzername = nameof(typeof(analyzer))
    sig = LazyPrinter(io::IO->Base.show_tuple_as_call(io, Symbol(""), tt))
    source = lazy"$analyzername: $sig"
    return JETCallResult(result, analyzer, source; jetconfigs...)
end
function analyze_and_report_call!(analyzer::AbstractAnalyzer, mi::MethodInstance;
                                  jetconfigs...)
    validate_configs(analyzer, jetconfigs)
    result = analyze_method_instance!(analyzer, mi)
    analyzername = nameof(typeof(analyzer))
    sig = LazyPrinter(io::IO->Base.show_tuple_as_call(io, Symbol(""), mi.specTypes))
    source = lazy"$analyzername: $sig"
    return JETCallResult(result, analyzer, source; jetconfigs...)
end

# TODO `analyze_builtin!` ?
function analyze_gf_by_type!(analyzer::AbstractAnalyzer, @nospecialize(tt::Type{<:Tuple}))
    match = find_single_match(tt, analyzer)
    return analyze_method_signature!(analyzer, match.method, match.spec_types, match.sparams)
end

function find_single_match(@nospecialize(tt), analyzer::AbstractAnalyzer)
    match = Base._which(tt; method_table=CC.method_table(analyzer), world=CC.get_inference_world(analyzer), raise=false)
    match === nothing && single_match_error(tt)
    return match
end

@noinline function single_match_error(@nospecialize tt)
    sig = LazyPrinter(io::IO->Base.show_tuple_as_call(io, Symbol(""), tt))
    error(lazy"Could not find single target method for `$sig`")
end

analyze_method!(analyzer::AbstractAnalyzer, m::Method) =
    analyze_method_signature!(analyzer, m, m.sig, method_sparams(m))

function method_sparams(m::Method)
    s = TypeVar[]
    sig = m.sig
    while isa(sig, UnionAll)
        push!(s, sig.var)
        sig = sig.body
    end
    return svec(s...)
end

function analyze_method_signature!(analyzer::AbstractAnalyzer, m::Method, @nospecialize(atype), sparams::SimpleVector)
    mi = specialize_method(m, atype, sparams)::MethodInstance
    return analyze_method_instance!(analyzer, mi)
end

function analyze_and_report_opaque_closure!(analyzer::AbstractAnalyzer, oc::Core.OpaqueClosure, @nospecialize(types);
                                            jetconfigs...)
    validate_configs(analyzer, jetconfigs)
    env = Base.to_tuple_type(Any[Core.Typeof(x) for x in oc.captures])
    tt = Tuple{env, #=sig=#(Base.to_tuple_type(types)::DataType).parameters...}
    mi = specialize_method(oc.source::Method, tt, svec())
    result = analyze_method_instance!(analyzer, mi)
    analyzername = nameof(typeof(analyzer))
    sig = LazyPrinter(io->Base.show_tuple_as_call(io, Symbol(""), tt))
    source = lazy"$analyzername: $sig"
    return JETCallResult(result, analyzer, source; jetconfigs...)
end

function analyze_method_instance!(analyzer::AbstractAnalyzer, mi::MethodInstance)
    result = InferenceResult(mi)
    result.ci = ci = CC.engine_reserve(analyzer, mi)
    frame = InferenceState(result, #=cache_mode=#:global, analyzer)
    if isnothing(frame)
        CC.engine_reject(analyzer, ci)
        return result
    end
    result = analyze_frame!(analyzer, frame)
    CC.engine_reject(analyzer, ci)
    return result
end

function CC.InferenceState(result::InferenceResult, cache_mode::UInt8,  analyzer::AbstractAnalyzer)
    init_result!(analyzer, result)
    return @invoke InferenceState(result::InferenceResult, cache_mode::UInt8, analyzer::AbstractInterpreter)
end

function analyze_frame!(analyzer::AbstractAnalyzer, frame::InferenceState)
    set_entry!(analyzer, frame.linfo)
    tworld = typeinf_world(analyzer)
    if isnothing(tworld) || !USE_FIXED_WORLD
        CC.typeinf(analyzer, frame)
    else
        Base.invoke_in_world(tworld, CC.typeinf, analyzer, frame)
    end
    return frame.result
end

is_entry(analyzer::AbstractAnalyzer, mi::MethodInstance) = get_entry(analyzer) === mi

# top-level
# ---------

"""
    analyze_and_report_file!(interp::ConcreteInterpreter,
                             filename::AbstractString,
                             pkgid::Union{Nothing,PkgId} = nothing;
                             jetconfigs...) -> JETToplevelResult

Analyze a file with `interp` and return the analysis result as a
[`JETToplevelResult`](@ref). This generic entry point is intended only for
developers of `AbstractAnalyzer` and `ConcreteInterpreter`. General users
should use high-level entry points such as [`report_file`](@ref).
"""
function analyze_and_report_file!(interp::ConcreteInterpreter, filename::AbstractString,
                                  pkgid::Union{Nothing,PkgId} = nothing;
                                  jetconfigs...)
    isfile(filename) || throw(ArgumentError("$filename doesn't exist"))
    jetconfigs = set_if_missing(jetconfigs, :toplevel_logger, IOContext(stdout, JET_LOGGER_LEVEL => DEFAULT_LOGGER_LEVEL))
    entrytext = read(filename, String)
    return analyze_and_report_text!(interp, entrytext, filename, pkgid; jetconfigs...)
end

set_if_missing(configs, args...) = (@nospecialize; set_if_missing!(kwargs_dict(configs), args...))

function set_if_missing!(configs::Dict{Symbol,Any}, key::Symbol, @nospecialize(value))
    haskey(configs, key) && return configs
    push!(configs, key => value)
    return configs
end

function kwargs_dict(@nospecialize configs)
    dict = Dict{Symbol,Any}()
    for (key, val) in configs
        dict[Symbol(key)] = val
    end
    return dict
end

struct SigAnalysisResult
    reports::Vector{InferenceErrorReport}
    codeinst::CodeInstance
end

struct SigWorkItem
    siginfo::Revise.SigInfo
    exinfos::Vector{Union{Revise.SigInfo,Revise.TypeInfo}}
    index::Int
end

function cache_sig_analysis!(workitem::SigWorkItem, result::SigAnalysisResult)
    @lock Revise.revise_lock begin
        checkbounds(Bool, workitem.exinfos, workitem.index) || return nothing
        current = workitem.exinfos[workitem.index]
        # Make sure the entry still holds the analyzed signature: attaching the result to a
        # different signature's entry would let it be reused for the wrong signature, which
        # the read-side validation cannot detect. On the other hand a stale result for the
        # same signature is fine since the read-side world range validation rejects it.
        if (current isa Revise.SigInfo &&
            current.mt === workitem.siginfo.mt && current.sig === workitem.siginfo.sig)
            workitem.exinfos[workitem.index] =
                Revise.replace_extended_data(current, :JET, result)
        end
    end
    return nothing
end

struct ReviseSignatureAnalysisJob{Analyzer<:AbstractAnalyzer} <: AbstractSignatureAnalysisJob
    workitem::SigWorkItem
    analyzer::Analyzer
    progress::PackageAnalysisProgress
    inf_world::UInt
    config::ToplevelConfig
    n_sigs::Int
    completion::Base.Event
end

function (job::ReviseSignatureAnalysisJob)()
    (; workitem, analyzer, progress, inf_world, config) = job
    siginfo = workitem.siginfo
    try
        ext = Revise.get_extended_data(siginfo, :JET)
        local reports::Vector{InferenceErrorReport}
        if ext !== nothing && ext.data isa SigAnalysisResult
            prev_result = ext.data::SigAnalysisResult
            if (CC.cache_owner(analyzer) === prev_result.codeinst.owner &&
                prev_result.codeinst.max_world ≥ inf_world ≥ prev_result.codeinst.min_world)
                @atomic progress.cached += 1
                reports = prev_result.reports
                @goto gotreports
            end
        end
        # Create a new analyzer with fresh local caches (`inf_cache` and `analysis_results`)
        # to avoid data races between concurrent signature analysis tasks
        task_analyzer = AbstractAnalyzer(analyzer,
            AnalyzerState(AnalyzerState(analyzer), #=refresh_local_cache=#true))
        match = Base._which(siginfo.sig;
            method_table = CC.method_table(task_analyzer),
            world = inf_world,
            raise = false)
        if match !== nothing
            result = analyze_method_signature!(
                task_analyzer, match.method, match.spec_types, match.sparams)
            @atomic progress.analyzed += 1
            reports = get_reports(task_analyzer, result)
            cache_sig_analysis!(workitem, SigAnalysisResult(reports, result.ci))
        else
            let siginfo=siginfo
                toplevel_logger(config; pre=println) do @nospecialize(io::IO)
                    print(io, "Couldn't find a single matching method for the signature `")
                    Base.show_tuple_as_call(io, Symbol(""), siginfo.sig)
                    println(io, "`")
                end
            end
            reports = InferenceErrorReport[]
        end
        @label gotreports
        isempty(reports) || @lock progress.reports_lock append!(progress.reports, reports)
    catch err
        @error "Error analyzing method signature" siginfo.sig
        Base.showerror(stderr, err, catch_backtrace())
    finally
        done = (@atomic progress.done += 1)
        current_next = @atomic progress.next_interval
        if done >= current_next
            @atomicreplace progress.next_interval current_next => current_next + progress.interval
            toplevel_logger(config; pre=clearline) do @nospecialize(io::IO)
                print(io, "Analyzing top-level definitions (progress: $done/$(job.n_sigs))")
            end
        end
    end
end

"""
    analyze_and_report_package!(analyzer::AbstractAnalyzer, pkgmod::Module;
                                jetconfigs...) -> JETToplevelResult

Analyze the package module `pkgmod` with `analyzer` and return the analysis
result as a [`JETToplevelResult`](@ref). This generic entry point is intended
only for developers of `AbstractAnalyzer`. General users should use high-level
entry points such as [`report_package`](@ref).
"""
function analyze_and_report_package!(analyzer::AbstractAnalyzer, pkgmod::Module; jetconfigs...)
    pkgid = Base.PkgId(pkgmod)
    Revise.getpkgdata(pkgid) === nothing && Revise.watch_package(pkgid)

    local world, workitems
    @lock Revise.revise_lock begin
        pkgdata = @something Revise.getpkgdata(pkgid) error(lazy"Package $pkgmod is not analyzable.")
        # If Revise hasn't instantiated signatures yet, populate that cache here
        for (file, fi) in zip(Revise.srcfiles(pkgdata), pkgdata.fileinfos)
            Revise.maybe_parse_from_cache!(pkgdata, file, fi)
            Revise.maybe_extract_sigs!(fi)
        end
        # Signature extraction may advance the world age, so capture it afterward
        world = Base.get_world_counter()

        workitems = SigWorkItem[]
        for fi in pkgdata.fileinfos
            for (_, exs_infos) in fi.mod_exs_infos, (_, exinfos) in exs_infos
                isnothing(exinfos) && continue
                for (i, exinfo) in enumerate(exinfos)
                    if exinfo isa Revise.SigInfo
                        push!(workitems, SigWorkItem(exinfo, exinfos, i))
                    end
                end
            end
        end
    end

    start = time()
    res = VirtualProcessResult(nothing)
    jetconfigs = set_if_missing(jetconfigs, :toplevel_logger, IOContext(stdout, JET_LOGGER_LEVEL => DEFAULT_LOGGER_LEVEL))
    config = ToplevelConfig(; jetconfigs...)

    newstate = AnalyzerState(AnalyzerState(analyzer); world)
    analyzer = AbstractAnalyzer(analyzer, newstate)

    n_sigs = length(workitems)
    progress = PackageAnalysisProgress(n_sigs)
    inf_world = CC.get_inference_world(analyzer)

    toplevel_logger(config) do @nospecialize(io::IO)
        print(io, "Analyzing top-level definitions (progress: 0/$n_sigs | interval: $(progress.interval))")
    end

    jobs = ReviseSignatureAnalysisJob[]
    sizehint!(jobs, n_sigs)
    for workitem in workitems
        push!(jobs, ReviseSignatureAnalysisJob(
            workitem, analyzer, progress, inf_world, config, n_sigs, Base.Event()))
    end
    run_signature_analysis_jobs!(jobs)

    append!(res.inference_error_reports, progress.reports)

    toplevel_logger(config; pre=clearline) do @nospecialize(io::IO)
        done = @atomic progress.done
        print(io, "Analyzing top-level definitions (progress: $done/$n_sigs)")
    end
    toplevel_logger(config; pre=println) do @nospecialize(io::IO)
        sec = round(time() - start; digits = 3)
        analyzed = @atomic progress.analyzed
        cached = @atomic progress.cached
        println(io, "Analyzed all top-level definitions (all: $n_sigs | analyzed: $analyzed | cached: $cached | took: $sec sec)")
    end

    unique!(aggregation_policy(analyzer), res.inference_error_reports)

    analyzername = nameof(typeof(analyzer))
    pkgname = String(nameof(pkgmod))
    source = lazy"$analyzername: $pkgname"
    return JETToplevelResult(analyzer, res, source; jetconfigs...)
end

"""
    analyze_and_report_text!(interp::ConcreteInterpreter,
                             text::AbstractString,
                             filename::AbstractString = "top-level",
                             pkgid::Union{Nothing,PkgId} = nothing;
                             jetconfigs...) -> JETToplevelResult

Analyze top-level `text` with `interp` and return the analysis result as a
[`JETToplevelResult`](@ref). This generic entry point is intended only for
developers of `AbstractAnalyzer` and `ConcreteInterpreter`. General users
should use high-level entry points such as [`report_text`](@ref).
"""
function analyze_and_report_text!(interp::ConcreteInterpreter, text::AbstractString,
                                  filename::AbstractString = "top-level",
                                  pkgid::Union{Nothing,PkgId} = nothing;
                                  jetconfigs...)
    analyzer = ToplevelAbstractAnalyzer(interp)
    validate_configs(analyzer, jetconfigs)
    config = ToplevelConfig(pkgid; jetconfigs...)
    iworld = interpret_world(interp)
    if isnothing(iworld) || !USE_FIXED_WORLD
        res = virtual_process(interp, text, filename, config)
    else
        res = Base.invoke_in_world(iworld, virtual_process, interp, text, filename, config)
    end
    analyzername = nameof(typeof(analyzer))
    source = lazy"$analyzername: \"$filename\""
    return JETToplevelResult(analyzer, res, source; jetconfigs...)
end

function analyze_and_report_expr!(interp::ConcreteInterpreter, x::Union{JS.SyntaxNode,Expr},
                                  filename::AbstractString = "top-level",
                                  pkgid::Union{Nothing,PkgId} = nothing;
                                  jetconfigs...)
    analyzer = ToplevelAbstractAnalyzer(interp)
    validate_configs(analyzer, jetconfigs)
    config = ToplevelConfig(pkgid; jetconfigs...)
    if x isa Expr
        # HACK build a dummy `SyntaxNode` while passing `overrideex`
        toplevelnode = JS.build_tree(JS.SyntaxNode, JS.parse!(JS.ParseStream(""); rule=:all); filename)
        overrideex = x
    else
        toplevelnode = x
        overrideex = nothing
    end
    iworld = interpret_world(interp)
    if isnothing(iworld) || !USE_FIXED_WORLD
        res = virtual_process(interp, toplevelnode, filename, config; overrideex)
    else
        res = Base.invoke_in_world(iworld, virtual_process, interp, toplevelnode, filename, config; overrideex)
    end
    analyzername = nameof(typeof(analyzer))
    source = lazy"$analyzername: \"$filename\""
    return JETToplevelResult(analyzer, res, source; jetconfigs...)
end

# Test.jl integration
# -------------------

"""
    call_test_ex(funcname::Symbol, testname::Symbol, ex0, __module__, __source__)

An internal utility function to implement a `@test_call`-like macro.
See the implementation of [`@test_call`](@ref).
"""
function call_test_ex(funcname::Symbol, testname::Symbol, ex0, __module__, __source__)
    ex0 = collect(ex0)

    local broken = nothing
    local skip   = nothing
    idx = Int[]
    for (i,x) in enumerate(ex0)
        if isexpr(x, :(=))
            key, val = x.args
            if key === :broken
                if !isnothing(broken)
                    error("invalid test macro call: cannot set `broken` keyword multiple times")
                end
                broken = esc(val)
                push!(idx, i)
            elseif key === :skip
                if !isnothing(skip)
                    error("invalid test macro call: cannot set `skip` keyword multiple times")
                end
                skip = esc(val)
                push!(idx, i)
            end
        end
    end
    if !isnothing(broken) && !isnothing(skip)
        error("invalid test macro call: cannot set both `skip` and `broken` keywords")
    end
    deleteat!(ex0, idx)

    testres, orig_expr = _call_test_ex(funcname, testname, ex0, __module__, __source__)
    isskip, isbroken = (!isnothing(skip) && skip), (!isnothing(broken) && broken)

    return quote
        if $isskip
            Test.record(get_testset(), Broken(:skipped, $orig_expr))
        else
            testres = $testres
            if $isbroken
                if isa(testres, JETTestFailure)
                    testres = Broken($(QuoteNode(testname)), $orig_expr)
                elseif isa(testres, Pass)
                    testres = Error(:test_unbroken, $orig_expr, nothing, nothing, $(QuoteNode(__source__)))
                end
            else
                isa(testres, Pass) || Test.trigger_test_failure_break(testres)
            end
            Test.record(get_testset(), testres)
        end
    end
end

"""
    has_problems(result::Union{JETCallResult,JETToplevelResult}) -> Bool

Returns whether `result` reports problems in the analyzed code. Tests implemented with
[`call_test_ex`](@ref) or [`func_test`](@ref) fail exactly when this returns `true`.
[`UnsupportedFeatureReport`](@ref)s are not counted, since they describe JET's own
limitations rather than problems in the analyzed code. All other reports are counted,
including top-level warnings such as [`ParseWarningReport`](@ref)s.
"""
has_problems(result::Union{JETCallResult,JETToplevelResult}) =
    !all(@nospecialize(report) -> report isa UnsupportedFeatureReport, get_reports(result))

function _call_test_ex(funcname::Symbol, testname::Symbol, ex0, __module__, __source__)
    analysis = InteractiveUtils.gen_call_with_extracted_types_and_kwargs(__module__, funcname, ex0)
    orig_expr = QuoteNode(Expr(:macrocall, GlobalRef(@__MODULE__, testname), __source__, ex0...))
    source = QuoteNode(__source__)
    testres = :(try
        result = $analysis
        if !has_problems(result)
            Pass($(QuoteNode(testname)), $orig_expr, nothing, nothing, $source)
        else
            JETTestFailure($orig_expr, $source, result)
        end
    catch err
        isa(err, InterruptException) && rethrow()
        Error(:test_error, $orig_expr, err, Base.current_exceptions(), $source)
    end) |> Base.remove_linenums!
    return testres, orig_expr
end

"""
    func_test(func, testname::Symbol, args...; broken::Bool = false, skip::Bool = false, jetconfigs...)

An internal utility for implementing functions similar to [`test_call`](@ref).
"""
function func_test(func, testname::Symbol, @nospecialize(args...);
    broken::Bool = false, skip::Bool = false,
    jetconfigs...)
    source = LineNumberNode(@__LINE__, @__FILE__)
    if isempty(jetconfigs)
        orig_expr = :($func($(args...)))
    else
        kwargs = map(((k,v),)->Expr(:kw, k, v), collect(jetconfigs))
        orig_expr = :($func($(args...); $(kwargs...)))
    end

    if skip
        Test.record(get_testset(), Broken(:skipped, orig_expr))
    else
        testres = try
            result = func(args...; jetconfigs...)
            if !has_problems(result)
                Pass(testname, orig_expr, nothing, nothing, source)
            else
                JETTestFailure(orig_expr, source, result)
            end
        catch err
            isa(err, InterruptException) && rethrow()
            Error(:test_error, orig_expr, err, Base.current_exceptions(), source)
        end

        if broken
            if isa(testres, JETTestFailure)
                testres = Broken(testname, orig_expr)
            elseif isa(testres, Pass)
                testres = Error(:test_unbroken, orig_expr, nothing, nothing, source)
            end
        else
            isa(testres, Pass) || Test.trigger_test_failure_break(testres)
        end
        Test.record(get_testset(), testres)
    end
end

# NOTE we will just show abstract call stack, and won't show backtrace of actual test executions

struct JETTestFailure <: Result
    orig_expr::Expr
    source::LineNumberNode
    result::Union{JETCallResult,JETToplevelResult}
end

const TEST_INDENTS = "  "

function Base.show(io::IO, t::JETTestFailure)
    printstyled(io, "JET-test failed"; bold=true, color=Base.error_color())
    print(io, " at ")
    printstyled(io, something(t.source.file, :none), ":", t.source.line, "\n"; bold=true, color=:default)
    println(io, TEST_INDENTS, "Expression: ", t.orig_expr)
    # print abstract call stack, with appropriate indents
    result = repr(t.result, context=io)
    lines = replace(result, '\n'=>string('\n', TEST_INDENTS))
    print(io, TEST_INDENTS, lines)
end

function Test.record(::FallbackTestSet, t::JETTestFailure)
    println(t)
    throw(FallbackTestSetException("There was an error during testing"))
end

function Test.record(ts::DefaultTestSet, t::JETTestFailure)
    if TESTSET_PRINT_ENABLE[]
        printstyled(ts.description, ": ", color=:white)
        print(t)
        println()
    end
    # HACK convert to `Fail` so that test summarization works correctly
    fail = Fail(:test_call, t.orig_expr, nothing, nothing, nothing, t.source, false)
    Test.record(ts, fail; print_result=false)
    return t
end

# validation
# ==========

const GENERAL_CONFIGURATIONS = Set{Symbol}((
    # general
    :report_config, :target_modules, :ignored_modules,
    # toplevel
    :context, :analyze_from_definitions, :concretization_patterns,
    :concretization_timeout, :testset_failfast, :virtualize, :toplevel_logger,
    # ui
    :print_toplevel_success, :print_inference_success, :sourceinfo, :stacktrace_types_limit,
    :vscode_console_output))

# interface
# =========

@eval JETInterface const DOCUMENTED_NAMES = Symbol[] # will be used in docs/make.jl

function reexport_as_api!(xs...)
    for x in xs
        canonicalname = string(parentmodule(x), '.', nameof(x))
        canonicalpath = let pat = r"var\"(.+)\""=>s"\1" # necessary for successful package analysis
            Symbol.(replace.(split(canonicalname, '.'), Ref(pat)))
        end
        modpath = Expr(:., canonicalpath[1:end-1]...)
        symname = last(canonicalpath)
        sympath = Expr(:., symname)
        importex = Expr(:import, Expr(:(:), modpath, sympath))
        exportex = Expr(:export, symname)
        ex = Expr(:block)
        push!(ex.args, importex, exportex)
        Core.eval(JETInterface, ex)
        push!(JETInterface.DOCUMENTED_NAMES, symname)
    end
end

reexport_as_api!(JETInterface,
    # AbstractAnalyzer API
    AbstractAnalyzer, AnalyzerState, AnalysisToken, ToplevelAbstractAnalyzer,
    valid_configurations, aggregation_policy, typeinf_world, VSCode.vscode_diagnostics_order,
    # ErrorReport API
    InferenceErrorReport, ToplevelErrorReport, ToplevelWarningReport, copy_report, print_report,
    print_report_message, print_signature, report_color,
    # generic entry points,
    analyze_and_report_call!, call_test_ex, func_test, has_problems,
    analyze_and_report_file!, analyze_and_report_package!, analyze_and_report_text!,
    # development utilities
    add_new_report!, var"@jetreport")

# builtin analyzers
# =================

include("analyzers/jetanalyzer.jl")
include("analyzers/optanalyzer.jl")
include("analyzers/trimanalyzer.jl")

# NOTE Use the fixed world here to make `JETAnalyzer`/`OptAnalyzer` robust against potential invalidations
const JET_TYPEINF_WORLD = Ref{UInt}(typemax(UInt))

# NOTE Use the fixed world here to make `JETConcreteInterpreter` robust against potential invalidations
const JET_INTERPRET_WORLD = Ref{UInt}(typemax(UInt))

# Initialize `JET_TYPEINF_WORLD[]` and `JET_INTERPRET_WORLD[]` within `__init__`:
# Note that precompilation below will use the current world age rather than `typemax(UInt)`,
# since `Base.invoke_in_world` uses the current world age when the given world age is higher than the current one.
push_inithook!() do
    world = Base.get_world_counter()
    JET_TYPEINF_WORLD[] = world
    JET_INTERPRET_WORLD[] = world
end

module __demo__ end

using PrecompileTools
@setup_workload let
    @compile_workload let
        result = @report_call sum("julia")
        show(IOContext(devnull, :color=>true), result)
        result = @report_call rand(String)
        show(IOContext(devnull, :color=>true), result)
        result = @report_opt sum("julia")
        show(IOContext(devnull, :color=>true), result)
        result = @report_opt rand(String)
        show(IOContext(devnull, :color=>true), result)
        report_file(normpath(pkgdir(JET), "demo.jl");
            virtualize=false,
            context=__demo__,
            toplevel_logger=nothing)
    end
    # Since JuliaLang/julia#62724 (v1.14), inference taints `:effect_free` of every method
    # while generating an image instrumented for code coverage. Drop the analysis tokens
    # so that analyzers created at runtime don't reuse the results cached above, which
    # would prevent concrete evaluation.
    if Base.JLOptions().code_coverage != 0
        @lock JET_ANALYZER_CACHE_LOCK empty!(JET_ANALYZER_CACHE)
        @lock OPT_ANALYZER_CACHE_LOCK empty!(OPT_ANALYZER_CACHE)
    end
end
