# AbstractAnalyzer
# ================

"""
    abstract type AbstractAnalyzer <: AbstractInterpreter end

An interface type for analyzers built on
[JET's `AbstractAnalyzer` framework](@ref AbstractAnalyzer-framework).

To implement the `AbstractAnalyzer` interface, declare `NewAnalyzer` as a
subtype of `AbstractAnalyzer` and implement the following methods:

## Required interfaces

1. **`JETInterface.AnalyzerState(::NewAnalyzer) -> AnalyzerState`**

   Return the [`AnalyzerState`](@ref) associated with the analyzer.

2. **`JETInterface.AbstractAnalyzer(::NewAnalyzer, ::AnalyzerState) -> NewAnalyzer`**

   Construct a new `NewAnalyzer` from an existing analyzer and a replacement
   state. JET calls this method when it recreates an analyzer during
   [top-level analysis](@ref toplevel) or
   [abstract interpretation](@ref abstractinterpret).

3. **`JETInterface.AnalysisToken(::NewAnalyzer) -> AnalysisToken`**

   Return the [`AnalysisToken`](@ref) that identifies analyzer instances whose
   cached analysis results may be shared.

See also [`AnalyzerState`](@ref) and [`AnalysisToken`](@ref).

# Example

JET.jl's default error analyzer, `BasicJETAnalyzer <: AbstractAnalyzer`, can be
represented by the following simplified definition:
```julia
# the default error analyzer for JET.jl
struct BasicJETAnalyzer <: AbstractAnalyzer
    state::AnalyzerState
    analysis_token::AnalysisToken
    # ... other fields
end

# AbstractAnalyzer API requirements
JETInterface.AnalyzerState(analyzer::BasicJETAnalyzer) = analyzer.state
JETInterface.AbstractAnalyzer(
    analyzer::BasicJETAnalyzer, state::AnalyzerState) =
        BasicJETAnalyzer(state, analyzer.analysis_token, ...)
JETInterface.AnalysisToken(analyzer::BasicJETAnalyzer) = analyzer.analysis_token
```
"""
abstract type AbstractAnalyzer <: AbstractInterpreter end

# interface 1
# -----------
# 1. `AnalyzerState(analyzer::NewAnalyzer) -> AnalyzerState`

"""
    AnalysisResult

Container for error reports collected during analysis of a specific `InferenceResult`.

[`AbstractAnalyzer`](@ref) manages [`InferenceErrorReport`](@ref) instances by
associating them with their corresponding `InferenceResult`. Reports found
during the analysis of `result::InferenceResult` can be accessed via
`get_reports(analyzer, result)`.
"""
struct AnalysisResult
    reports::Vector{InferenceErrorReport}
end

"""
    CachedAnalysisResult

A cached collection of reports associated with an [`AnalysisResult`](@ref).

JET copies reports into this container and stacks it directly on the
corresponding `InferenceResult` with `CC.stack_analysis_result!`. When that
inference result is cached as a `CodeInstance`, the metadata is retained.
Global cache lookup recovers the reports by traversing the `CodeInstance` with
`CC.traverse_analysis_results`; local cache lookup can traverse the
`InferenceResult` directly.
"""
struct CachedAnalysisResult
    reports::Vector{InferenceErrorReport}
end

"""
Records the top-level statement that gives a global binding its value, together with a
ready-to-use `concretization_patterns` entry matching it when one can be derived (see
`concretization_pattern`).

`pattern` is `nothing` when no entry could be derived, e.g. when the assignment is nested
within a `let` block; `file` and `line` still point at the statement, which is what the
user needs in order to write the entry by hand.

Only the reduced pattern is kept, not the statement it was derived from: right-hand sides
can be arbitrarily large, and `AbstractBindingState` (which embeds this) is evaluated as a
constant into the analyzed module, so it stays alive for that module's lifetime.
"""
struct ToplevelAssignment
    pattern::Union{Nothing,Expr}
    file::String
    line::Int
end

struct AbstractBindingState
    isconst::Bool
    maybeundef::Bool
    assignment::Union{Nothing,ToplevelAssignment}
    typ
    function AbstractBindingState(
            isconst::Bool, maybeundef::Bool, @nospecialize(typ);
            assignment::Union{Nothing,ToplevelAssignment} = nothing
        )
        return new(isconst, maybeundef, assignment, typ)
    end
    function AbstractBindingState(
            isconst::Bool, maybeundef::Bool;
            assignment::Union{Nothing,ToplevelAssignment} = nothing
        )
        return new(isconst, maybeundef, assignment)
    end
end

# `report_package` analyzes signatures concurrently while all task analyzers share a single
# `binding_states::AbstractBindings` (see `AnalyzerState`). Guard the underlying `IdDict` with
# a lock so concurrent `setindex!`/rehash cannot corrupt it; the accesses are infrequent
# (only on global binding assignments and binding-partition lookups), so the uncontended lock
# cost is negligible.
# The lock is taken during inference, while Compiler engine reservations owned by the current
# OS thread may be held. Waiting on a `ReentrantLock` may yield and resume the task on another
# thread, so use a non-yielding `SpinLock` instead. Critical sections must stay short and free
# of yield points, and must not re-acquire the lock since `SpinLock` is not reentrant
# (access `b.bindings` directly instead).
struct AbstractBindings
    bindings::IdDict{Core.BindingPartition,AbstractBindingState}
    lock::Threads.SpinLock
    AbstractBindings() = new(IdDict{Core.BindingPartition,AbstractBindingState}(), Threads.SpinLock())
end
@inline function Base.getindex(b::AbstractBindings, partition::Core.BindingPartition)
    binding_state = @lock b.lock find_binding_state(b.bindings, partition)
    binding_state === nothing && throw(KeyError(partition))
    return binding_state
end
@inline Base.setindex!(b::AbstractBindings, binding_state::AbstractBindingState, partition::Core.BindingPartition) =
    (@lock b.lock b.bindings[partition] = binding_state; return b)
@inline Base.haskey(b::AbstractBindings, partition::Core.BindingPartition) =
    @lock(b.lock, find_binding_state(b.bindings, partition)) !== nothing
@inline Base.get(b::AbstractBindings, partition::Core.BindingPartition, @nospecialize(default)) =
    @something(@lock(b.lock, find_binding_state(b.bindings, partition)), Some(default))

"""
The statements of a top-level frame that assign to a global binding abstractly, i.e. without
being concretized, together with the partition that the state of the binding is recorded for.
"""
struct AbstractAssignmentSites
    partition::Core.BindingPartition
    pcs::BitSet
end

# `export` and `Base.deprecate` replace a partition with one that differs only in its flags,
# for which the state recorded for the replaced partition still holds
function find_binding_state(
        bindings::IdDict{Core.BindingPartition,AbstractBindingState},
        partition::Core.BindingPartition
    )
    while true
        binding_state = get(bindings, partition, nothing)
        binding_state === nothing || return binding_state
        isdefined(partition, :next, :acquire) || return nothing
        prev = @atomic :acquire partition.next
        # The oldest partition links back to its binding on Julia 1.14 and later
        prev isa Core.BindingPartition || return nothing
        CC.binding_kind(prev) == CC.binding_kind(partition) || return nothing
        has_restriction = isdefined(partition, :restriction)
        has_restriction === isdefined(prev, :restriction) || return nothing
        has_restriction && prev.restriction !== partition.restriction && return nothing
        partition = prev
    end
end

"""
    mutable struct AnalyzerState
        ...
    end

Mutable storage for the state used by an [`AbstractAnalyzer`](@ref).

---

    JETInterface.AnalyzerState(analyzer::AbstractAnalyzer) -> AnalyzerState

Every `NewAnalyzer` subtype must implement this method to return its
`AnalyzerState`.

A new `AnalyzerState` is normally constructed by the
[`NewAnalyzer(; jetconfigs...)`](@ref AbstractAnalyzer) constructor and stored
in the analyzer itself:
```julia
function NewAnalyzer(world::UInt = Base.get_world_counter(); jetconfigs...)
    ...
    state = AnalyzerState(world; jetconfigs...)
    return NewAnalyzer(..., state)
end
JETInterface.AnalyzerState(analyzer::NewAnalyzer) = analyzer.state
```
"""
mutable struct AnalyzerState
    ## AbstractInterpreter ##

    world::UInt
    inf_cache::LocalInferenceCache
    const inf_params::InferenceParams
    const opt_params::OptimizationParams

    ## AbstractAnalyzer ##

    const analysis_results::IdDict{InferenceResult,AnalysisResult}

    # the temporal stash to keep reports that are collected within the currently-analyzed frame:
    # they will be appended to the caller when returning back to the caller inference/optimization
    const report_stash::Vector{InferenceErrorReport}

    # the temporal stash to keep track of the context of caller inference/optimization and
    # the caller itself, to which reconstructed cached reports will be appended
    cache_target::Union{Nothing,Pair{Symbol,InferenceState}}

    ## abstract toplevel execution ##

    # will be used in toplevel analysis (skip inference on actually interpreted statements)
    const concretized::BitVector

    const current_toplevel_assignment::Union{Nothing,ToplevelAssignment}
    const binding_states::AbstractBindings # TODO Make this globally maintained?

    # the abstract global assignments of the top-level frame under analysis
    const assignment_sites::IdDict{Core.Binding,AbstractAssignmentSites}

    # some `AbstractAnalyzer` may want to use this
    entry::Union{Nothing,MethodInstance}

    # the method table for `world`, once `advance_inference_world!` has moved `world` on
    # from the one the analyzer was created with (see `current_method_table`)
    advanced_method_table::Union{Nothing,CachedMethodTable{OverlayMethodTable}}
end

# define shortcut getter/setter methods for `AbstractAnalyzer`s
for fld in fieldnames(AnalyzerState)
    getter = Symbol("get_", fld)
    @eval (@__MODULE__) @inline $getter(analyzer::AbstractAnalyzer) = getfield(AnalyzerState(analyzer), $(QuoteNode(fld)))
end
set_cache_target!(analyzer::AbstractAnalyzer, target::Union{Nothing,Pair{Symbol,InferenceState}}) = setfield!(AnalyzerState(analyzer), :cache_target, target)
set_entry!(analyzer::AbstractAnalyzer, entry::Union{Nothing,MethodInstance}) = setfield!(AnalyzerState(analyzer), :entry, entry)

# The main constructor used at analysis entries
function AnalyzerState(world::UInt = get_world_counter();
                       inf_params::InferenceParams = InferenceParams(),
                       opt_params::OptimizationParams = OptimizationParams(),
                       jetconfigs...)
    reject_abstract_interpretation_configs(jetconfigs)
    return AnalyzerState(#=world::UInt=# world,
                         #=inf_cache::LocalInferenceCache=# new_inference_cache(),
                         #=inf_params::InferenceParams=# inf_params,
                         #=opt_params::OptimizationParams=# opt_params,
                         #=analysis_results::IdDict{InferenceResult,AnalysisResult}=# IdDict{InferenceResult,AnalysisResult}(),
                         #=report_stash::Vector{InferenceErrorReport}=# InferenceErrorReport[],
                         #=cache_target::Union{Nothing,Pair{Symbol,InferenceState}}=# nothing,
                         #=concretized::BitVector=# non_toplevel_concretized,
                         #=current_toplevel_assignment=# nothing,
                         #=binding_states::AbstractBindings=# AbstractBindings(),
                         #=assignment_sites=# IdDict{Core.Binding,AbstractAssignmentSites}(),
                         #=entry::Union{Nothing,MethodInstance}=# nothing,
                         #=advanced_method_table=# nothing)
end

# The constructor that inherits from existing `state::AnalyzerState`
function AnalyzerState(state::AnalyzerState, refresh_local_cache::Bool=true;
                       world::UInt = state.world,
                       inf_params::InferenceParams = state.inf_params,
                       opt_params::OptimizationParams = state.opt_params,
                       concretized::BitVector = state.concretized,
                       current_toplevel_assignment::Union{Nothing,ToplevelAssignment} = state.current_toplevel_assignment,
                       binding_states::AbstractBindings = state.binding_states,
                       assignment_sites::IdDict{Core.Binding,AbstractAssignmentSites} = state.assignment_sites,
                       entry::Union{Nothing,MethodInstance} = state.entry)
    if refresh_local_cache
        inf_cache = new_inference_cache()
        analysis_results = IdDict{InferenceResult,AnalysisResult}()
    else
        (; inf_cache, analysis_results) = state
    end
    return AnalyzerState(world,
                         inf_cache,
                         inf_params,
                         opt_params,
                         analysis_results,
                         #=report_stash=# InferenceErrorReport[],
                         #=cache_target=# nothing,
                         concretized,
                         current_toplevel_assignment,
                         binding_states,
                         assignment_sites,
                         entry,
                         #=advanced_method_table=# nothing)
end

# dummies for non-toplevel analysis
const non_toplevel_concretized  = BitVector()

const ABSTRACT_INTERPRETATION_CONFIGURATIONS = Set{Symbol}((
    fieldnames(InferenceParams)...,
    fieldnames(OptimizationParams)...))

function reject_abstract_interpretation_configs(jetconfigs)
    for (key, val) in jetconfigs
        if key in ABSTRACT_INTERPRETATION_CONFIGURATIONS
            valrepr = LazyPrinter(io::IO->show(io, val))
            throw(JETConfigError(
                lazy"Given unexpected configuration: `$key = $valrepr`", key, val))
        end
    end
    return nothing
end

Base.show(io::IO, state::AnalyzerState) = print(io, typeof(state), "(...)")

@noinline function AnalyzerState(analyzer::AbstractAnalyzer)
    AnalyzerType = nameof(typeof(analyzer))
    error(lazy"""
    Missing `$AbstractAnalyzer` API:
    `$AnalyzerType` is required to implement the `$AnalyzerState(analyzer::$AnalyzerType) -> $AnalyzerState` interface.
    See the documentation of `$AbstractAnalyzer` and `$AnalyzerState`.
    """)
end

# interface 2
# -----------
# 2. `AbstractAnalyzer(analyzer::NewAnalyzer, state::AnalyzerState) -> NewAnalyzer`

@noinline function AbstractAnalyzer(analyzer::AbstractAnalyzer, ::AnalyzerState)
    AnalyzerType = nameof(typeof(analyzer))
    error(lazy"""
    Missing `$AbstractAnalyzer` API:
    `$AnalyzerType` is required to implement the `$AbstractAnalyzer(analyzer::$AnalyzerType, state::$AnalyzerState) -> $AnalyzerType` interface.
    See the documentation of `$AbstractAnalyzer`.
    """)
end

# constructor for additional JET analysis in the middle of parent (non top-level) abstractinterpret
function AbstractAnalyzer(analyzer::T) where {T<:AbstractAnalyzer}
    state = AnalyzerState(analyzer)
    newstate = AnalyzerState(state, #=refresh_local_cache=#false)
    return AbstractAnalyzer(analyzer, newstate)
end

# interface 3
# -----------
# 3. `JETInterface.AnalysisToken(analyzer::NewAnalyzer) -> AnalysisToken`

"""
    mutable struct AnalysisToken
        AnalysisToken() = new()
    end

An identity token used as the compiler cache owner for an [`AbstractAnalyzer`](@ref).

The token's object identity determines which analyzer instances can reuse
cached inference and report results. Reuse the same token object only for
analyzers with cache-compatible behavior; use distinct objects otherwise.
"""
mutable struct AnalysisToken
    AnalysisToken() = new()
end

"""
    JETInterface.AnalysisToken(analyzer::AbstractAnalyzer) -> AnalysisToken

Return the [`AnalysisToken`](@ref) used as the cache owner for `analyzer`.

Every `NewAnalyzer` subtype must implement this method. Instances that can
safely reuse cached inference and report results must return the same token
object. Instances whose analysis behavior or configuration can produce
incompatible results must return distinct token objects.
"""
@noinline function AnalysisToken(analyzer::AbstractAnalyzer)
    AnalyzerType = nameof(typeof(analyzer))
    error(lazy"""
    Missing `$AbstractAnalyzer` API:
    `$AnalyzerType` is required to implement the `JETInterface.AnalysisToken(analyzer::$AnalyzerType) -> AnalysisToken` interface.
    See the documentation of `$AbstractAnalyzer` and `JETInterface.AnalysisToken`.
    """)
end

# optional API
# ------------

"""
    typeinf_world(analyzer::AbstractAnalyzer) -> world::Union{UInt,Nothing}

Return the world age to use for type inference performed by the given `analyzer`,
or `nothing` to use the current world.

When a specific world age is returned, the analyzer will invoke type inference
within that fixed world using `Base.invoke_in_world`. This makes the analysis
implementation more robust against potential invalidations that may be caused
by loading external packages.

The default implementation returns `nothing`, meaning type inference runs in
the latest world. Specific analyzer implementations may override this to return
a fixed world age for stability.
"""
typeinf_world(::AbstractAnalyzer) = nothing

"""
    JETInterface.valid_configurations(analyzer::AbstractAnalyzer) -> names or nothing

Return an iterable of `Symbol`s naming the configurations accepted by
`analyzer`. Return `nothing` to skip configuration-name validation.
"""
valid_configurations(::AbstractAnalyzer) = nothing

function validate_configs(analyzer::AbstractAnalyzer, jetconfigs)
    return validate_configs(valid_configurations(analyzer), jetconfigs)
end

function validate_configs(valid_keys, jetconfigs)
    isnothing(valid_keys) && return nothing
    for (key, val) in jetconfigs
        if key ∉ valid_keys
            valrepr = LazyPrinter(io::IO->show(io,val))
            throw(JETConfigError(
                lazy"Given unexpected configuration: `$key = $valrepr`", key, val))
        end
    end
    return nothing
end

"""
    JETInterface.aggregation_policy(analyzer::AbstractAnalyzer) -> key_function

Return a callable that maps each [`InferenceErrorReport`](@ref) to the key used
to deduplicate reports. The default is `default_aggregation_policy`.

---

    default_aggregation_policy(report::InferenceErrorReport) -> DefaultReportIdentity

Return the default deduplication key for a report. Two reports have the same
key when they have:

1. The same concrete report type
2. Equal expression [`Signature`](@ref)s
3. The same file, line, and byte range in their final [`VirtualFrame`](@ref)s

`Signature` equality compares only the `_sig` elements, using `===`, and ignores
`tt`. The stack-trace component uses only the final frame's file, line, and byte
range; it omits that frame's `MethodInstance` and all preceding frames.
"""
aggregation_policy(::AbstractAnalyzer) = default_aggregation_policy
const default_aggregation_policy = function (report::InferenceErrorReport)
    @nospecialize report
    return DefaultReportIdentity(
        typeof(Base.inferencebarrier(report)),
        report.sig,
        # VirtualFrameNoLinfo(first(report.vst)),
        VirtualFrameNoLinfo(last(report.vst)))
end
@withmixedhash struct VirtualFrameNoLinfo
    file::Symbol
    line::Int
    span::Union{Nothing,SourceSpan}
    # linfo::MethodInstance # ignore the identity of `MethodInstance`
    VirtualFrameNoLinfo(vf::VirtualFrame) = new(vf.file, vf.line, vf.span)
end
@withmixedhash struct DefaultReportIdentity
    T::DataType
    sig::Signature
    # entry_frame::VirtualFrameNoLinfo
    error_frame::VirtualFrameNoLinfo
end

# InferenceResult
# ===============
# define how AbstractAnalyzer manages `InferenceResult`

Base.getindex(analyzer::AbstractAnalyzer, result::InferenceResult) = get_analysis_results(analyzer)[result]
Base.setindex!(analyzer::AbstractAnalyzer, analysis_result::AnalysisResult, result::InferenceResult) = get_analysis_results(analyzer)[result] = analysis_result

function init_result!(analyzer::AbstractAnalyzer, result::InferenceResult)
    analyzer[result] = AnalysisResult(InferenceErrorReport[])
    return nothing
end

get_reports(analyzer::AbstractAnalyzer, result::InferenceResult) = (analyzer[result]::AnalysisResult).reports

"""
    add_new_report!(analyzer::AbstractAnalyzer, result::InferenceResult, report::InferenceErrorReport)

Append `report` to the reports associated with `result` in `analyzer`, then
return `report`. Retrieve the collection with `get_reports(analyzer, result)`.
Reports remain in insertion order.
"""
function add_new_report!(analyzer::AbstractAnalyzer, result::InferenceResult, @nospecialize(report::InferenceErrorReport))
    push!(get_reports(analyzer, result), report)
    return report
end

stash_report!(analyzer::AbstractAnalyzer, @nospecialize(report::InferenceErrorReport)) = push!(get_report_stash(analyzer), report)
stash_reports!(analyzer::AbstractAnalyzer, reports::Vector{InferenceErrorReport}) = append!(get_report_stash(analyzer), reports)

# AbstractInterpreter
# ===================
# provide default implementations for the API requirements

CC.InferenceParams(analyzer::AbstractAnalyzer) = get_inf_params(analyzer)
CC.OptimizationParams(analyzer::AbstractAnalyzer) = get_opt_params(analyzer)
CC.get_inference_world(analyzer::AbstractAnalyzer) = get_world(analyzer)

# allow compression during precompilation only
CC.may_compress(::AbstractAnalyzer) = generating_output()

# this overload is necessary to avoid caching with the const ABI
CC.may_discard_trees(::AbstractAnalyzer) = false

# ToplevelAbstractAnalyzer
# ========================

"""
    abstract type ToplevelAbstractAnalyzer <: AbstractAnalyzer end

An interface type for analyzers that support top-level analysis of Julia code.

`ToplevelAbstractAnalyzer` is a subtype of [`AbstractAnalyzer`](@ref).
Methods specialized for this type provide top-level-specific inference behavior
and distinguish these analyzers from analyzers such as `OptAnalyzer`, which do
not support top-level analysis.

## Top-level analysis capabilities

Together with a [`ConcreteInterpreter`](@ref), a `ToplevelAbstractAnalyzer`
supports analysis of top-level constructs such as:

- Global variable assignments
- Constant declarations (`const` statements)
- Module definitions and imports
- Method definitions at the top level
- Package-level code execution

The [`virtual_process`](@ref) system uses the concrete interpreter and analyzer
to process Julia code as it would execute at the top level. Some statements are
interpreted concretely, while others are analyzed abstractly.

## Usage

`ToplevelAbstractAnalyzer` is typically used through JET's virtual process system:

```julia
# Create a concrete interpreter with a top-level analyzer
interp = JETConcreteInterpreter(JETAnalyzer())
analyzer = ToplevelAbstractAnalyzer(interp)

# Analyze top-level code
result = analyze_and_report_text!(interp, "x = 1; y = x + 1")
```

## Implementation requirements

Concrete subtypes of `ToplevelAbstractAnalyzer` must implement all interfaces
required by [`AbstractAnalyzer`](@ref). Methods specialized for this interface
then provide the top-level-specific abstract interpretation behavior.

Top-level analysis moves the inference world of the analyzer on at each
`:latestworld` of a top-level frame. A subtype that overloads
`Compiler.method_table` therefore has to return a method table for the world
that `Compiler.get_inference_world(analyzer)` returns at that time, e.g. by
passing the `CachedMethodTable{OverlayMethodTable}` it was created with through
`JET.current_method_table(analyzer, method_table)`.

## See also

- [`AbstractAnalyzer`](@ref): the base analyzer interface
- [`JETAnalyzer`](@ref): JET's default error analyzer for this interface
- [`virtual_process`](@ref): the top-level processing entry point
- [`ConcreteInterpreter`](@ref): the corresponding concrete interpreter
"""
abstract type ToplevelAbstractAnalyzer <: AbstractAnalyzer end

# constructor for sequential toplevel JET analysis
function ToplevelAbstractAnalyzer(
        interp::ConcreteInterpreter, concretized::BitVector;
        current_toplevel_assignment::Union{Nothing,ToplevelAssignment} = nothing
    )
    # use the latest world age to take in newly added methods defined by `ConcreteInterpreter`
    world = get_world_counter()
    analyzer = ToplevelAbstractAnalyzer(interp)
    state = AnalyzerState(analyzer)
    assignment_sites = IdDict{Core.Binding,AbstractAssignmentSites}()
    newstate = AnalyzerState(state;
        world, concretized, current_toplevel_assignment, assignment_sites)
    return AbstractAnalyzer(analyzer, newstate)
end
