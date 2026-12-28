
"""
Every [entry point of error analysis](@ref jetanalysis-entry) accepts any of
[the general configurations](@ref general-configurations), together with the
following configurations specific to error analysis.

---
- `mode::Symbol = :basic`:\\
  Selects the error-analysis mode. Each mode reports problems according to its
  own definition of an error. JET provides the following modes:
  - `mode = :basic`: the default error-analysis mode.
    This mode reports common problems and is tuned for general Julia development,
    but it is not strict enough to guarantee error-free execution.
  - `mode = :sound`: the sound error-analysis mode.
    If this mode reports no errors, the analyzed code is guaranteed not to encounter
    a runtime error covered by JET's error model, assuming that the model and
    implementation are actually sound.
  - `mode = :typo`: the typo-detection mode.
    This mode is a subset of the default basic mode and reports a focused set of
    likely typo-related errors. These include undefined global, local, and
    static-parameter references; incompatible global assignments; and invalid
    field accesses or assignments. It can be useful for large or complex
    codebases where even the basic mode produces too many reports.

  !!! note
      You can also set up your own analysis using JET's
      [`AbstractAnalyzer` framework](@ref AbstractAnalyzer-framework).
---
- `ignore_missing_comparison::Bool = false`:\\
  If `true`, JET widens any inferred call result that is exactly
  `Union{Bool,Missing}` to `Any`. This suppresses reports caused by branching on
  a possible `missing` result from a poorly inferred comparison operator such
  as `==`. This is disabled by default because `Union{Bool,Missing}` can indicate
  imprecise inference or a case where `missing` should be handled explicitly.
  It can nevertheless reduce noise when precise input argument types are
  unavailable at the analysis entry point, as with [`report_package`](@ref).
---
- `ignore_throws::Bool = false`:\\
  If `true`, JET does not report errors from `throw` calls or exceptions that
  may propagate to callers. This is disabled by default, but is useful when
  analyzing package-level definitions where `throw` calls are often
  intentional, such as interface functions that throw errors by default.
  [`report_package`](@ref) enables this configuration by default to reduce
  noise from such intentional throws.
---
"""
struct JETAnalyzerConfig
    ignore_missing_comparison::Bool
    ignore_throws::Bool
    function JETAnalyzerConfig(;
        ignore_missing_comparison::Bool=false,
        ignore_throws::Bool=false,
        __jetconfigs...)
        return new(
            ignore_missing_comparison,
            ignore_throws)
    end
end

"""
    abstract type JETAnalyzer <: ToplevelAbstractAnalyzer end

JET's default error analyzer, which powers the
[error analysis](@ref jetanalysis) entry points such as [`report_call`](@ref)
and [`report_file`](@ref). The analyzer runs Julia's type inference on the
given code and, while walking the inferred call graph, collects places that
may raise runtime errors, such as `MethodError`s and undefined name
references.

There is no single correct definition of what should count as an "error" in
this kind of static analysis: a stricter definition catches more potential
problems, but also produces more false positives. `JETAnalyzer` therefore
offers multiple analysis modes, each with its own error definition.
`JETAnalyzer` itself is an abstract type; each mode is implemented as a
concrete subtype, and the `JETAnalyzer(; jetconfigs...)` constructor selects
one according to [the `mode` configuration](@ref jetanalysis-config):

- `mode = :basic` (default) constructs `BasicJETAnalyzer`, which reports
  problems that are likely to be actual errors, and is tuned to be useful for
  general Julia development. It is not strict enough to guarantee that the
  analyzed code is free from runtime errors.
- `mode = :sound` constructs `SoundJETAnalyzer`, which reports any possibility
  of a runtime error covered by JET's error model, at the cost of more false
  positives. If it reports no errors, the analyzed code should not raise a
  runtime error covered by the model.
- `mode = :typo` constructs `TypoJETAnalyzer`, which reports only a focused
  subset of likely typos, such as undefined name references and invalid field
  accesses. It is useful for large codebases where even the basic mode is too
  noisy.

Each subtype implements its own definition of an "error" by overloading the
report hooks (`report_method_error!`, `report_undef_global_var!`, and so on),
while sharing the traversal implemented for `JETAnalyzer`. `JETAnalyzer` is
built on JET's [`AbstractAnalyzer` framework](@ref AbstractAnalyzer-framework),
which third-party analyzers can also use to implement different analyses on
the same infrastructure.
"""
abstract type JETAnalyzer <: ToplevelAbstractAnalyzer end

struct BasicJETAnalyzer <: JETAnalyzer
    state::AnalyzerState
    analysis_token::AnalysisToken
    method_table::CachedMethodTable{OverlayMethodTable}
    config::JETAnalyzerConfig
end

struct SoundJETAnalyzer <: JETAnalyzer
    state::AnalyzerState
    analysis_token::AnalysisToken
    method_table::CachedMethodTable{OverlayMethodTable}
    config::JETAnalyzerConfig
end

struct TypoJETAnalyzer <: JETAnalyzer
    state::AnalyzerState
    analysis_token::AnalysisToken
    method_table::CachedMethodTable{OverlayMethodTable}
    config::JETAnalyzerConfig
end

# JETAnalyzer does not need any sources, so discard them always
CC.maybe_compress_codeinfo(::JETAnalyzer, ::MethodInstance, ::CodeInfo) = nothing

# JETAnalyzer hooks on abstract interpretation only,
# and so the cost of running the optimization passes is just unnecessary
CC.may_optimize(::JETAnalyzer) = false

CC.method_table(analyzer::JETAnalyzer) = current_method_table(analyzer, analyzer.method_table)

"""
    IntrinsicErrorCheckLattice <: AbstractLattice

This lattice is used to check if an intrinsic function call is erroneous.
It is not adjointing any lattice elements and is merely used to overload `tfunc`s for
intrinsic calls that return `IntrinsicError` when the call is erroneous.
"""
struct IntrinsicErrorCheckLattice{𝕃<:AbstractLattice} <: AbstractLattice
    inner::𝕃
end
CC.widenlattice(𝕃::IntrinsicErrorCheckLattice) = 𝕃.inner
CC.is_valid_lattice_norec(::IntrinsicErrorCheckLattice, @nospecialize(_elem)) = false
@nospecs CC.:⊑(𝕃::IntrinsicErrorCheckLattice, x, y) = ⊑(widenlattice(𝕃), x, y)
@nospecs CC.tmerge(𝕃::IntrinsicErrorCheckLattice, x, y) = tmerge(widenlattice(𝕃), x, y)
@nospecs CC.tmeet(𝕃::IntrinsicErrorCheckLattice, x, t::Type) = tmeet(widenlattice(𝕃), x, t)
@nospecs CC._getfield_tfunc(𝕃::IntrinsicErrorCheckLattice, xs...) = CC._getfield_tfunc(widenlattice(𝕃), xs...)
# The base lattices include `MustAliasesLattice` since JuliaLang/julia#47574 (v1.14), where
# wrapping them again would only slow down inference
@static if CC.BaseInferenceLattice.instance isa CC.MustAliasesLattice
CC.typeinf_lattice(::JETAnalyzer) = CC.InferenceLattice(IntrinsicErrorCheckLattice(CC.BaseInferenceLattice.instance))
CC.ipo_lattice(::JETAnalyzer) = CC.InferenceLattice(IntrinsicErrorCheckLattice(CC.IPOResultLattice.instance))
else
CC.typeinf_lattice(::JETAnalyzer) = CC.InferenceLattice(IntrinsicErrorCheckLattice(CC.MustAliasesLattice(CC.BaseInferenceLattice.instance)))
CC.ipo_lattice(::JETAnalyzer) = CC.InferenceLattice(IntrinsicErrorCheckLattice(CC.InterMustAliasesLattice(CC.IPOResultLattice.instance)))
# `abstract_throw` returns the thrown value's type as is, so a `MustAlias` would otherwise
# reach the IPO lattice, which cannot merge it (backport of JuliaLang/julia#61048)
function CC.update_exc_bestguess!(analyzer::JETAnalyzer, @nospecialize(exct), frame::InferenceState)
    return @invoke CC.update_exc_bestguess!(analyzer::ToplevelAbstractAnalyzer,
        CC.widenslotwrapper(exct)::Any, frame::InferenceState)
end
end

# AbstractAnalyzer API
# ====================

JETInterface.AnalyzerState(analyzer::JETAnalyzer) = analyzer.state
function JETInterface.AbstractAnalyzer(analyzer::T, state::AnalyzerState) where T<:JETAnalyzer
    method_table = CachedMethodTable(OverlayMethodTable(state.world, JET_METHOD_TABLE))
    return T(state, analyzer.analysis_token, method_table, analyzer.config)
end
JETInterface.AnalysisToken(analyzer::JETAnalyzer) = analyzer.analysis_token
JETInterface.typeinf_world(::BasicJETAnalyzer) = JET_TYPEINF_WORLD[]
JETInterface.typeinf_world(::SoundJETAnalyzer) = JET_TYPEINF_WORLD[]
JETInterface.typeinf_world(::TypoJETAnalyzer) = JET_TYPEINF_WORLD[]

const JET_ANALYZER_CACHE = Dict{UInt,AnalysisToken}()
const JET_ANALYZER_CACHE_LOCK = ReentrantLock()

JETAnalyzerConfig(analyzer::JETAnalyzer) = analyzer.config

# Analyzer-specific filters
# =========================

function basic_filter(analyzer::BasicJETAnalyzer, sv::InferenceState)
    mi = sv.linfo
    is_compileable_mi(mi) && return true
    return is_entry(analyzer, mi) # `report_call` may start analysis with abstract signature
end

# For sound analyzer, we use the same filter as basic for now
const SoundBasicAnalyzer = Union{SoundJETAnalyzer,BasicJETAnalyzer}

# overlay method table
# ====================

"""
    JET_METHOD_TABLE

This JET-specific method table keeps method definition overrides, that allow us to cut off
false positive errors, while simulating the original semantics reasonably.
This works as a temporal patch, and ideally we want to port it back to the Julia base or
a package, or improve the accuracy of base abstract interpretation analysis.
"""
@MethodTable JET_METHOD_TABLE

# https://github.com/aviatesk/JET.jl/issues/404
# this definition makes it impossible to dispatch to `Base.iterate(()::Tuple, i::Int)`,
# getting rid of the false positive error from `getindex((), i)`.
@overlay JET_METHOD_TABLE Base.iterate(::Tuple{}, ::Int) = nothing

# `include` is concretely handled by `ConcreteInterpreter`; analyzing Base's file-loading
# machinery only adds noise. Keep its unmodeled return value abstract.
@overlay JET_METHOD_TABLE Base.include(::Module, ::AbstractString) = Base.inferencebarrier(nothing)
@overlay JET_METHOD_TABLE Base.include(::Function, ::Module, ::AbstractString) = Base.inferencebarrier(nothing)

# Early take-in of JuliaLang/julia#63338. Keep the variadic signatures for bottom-type
# lookup pruning, but do not let invalid arities contribute successful return types.
@static if VERSION < v"1.14.0-DEV.3358"
for (f, result) in (
        (:(Base.complex), :(Union{})),
        (:(Base.real), :(Union{})),
        (:(Base.float), :(Union{})),
        (:(Base.IndexStyle), :(Base.IndexLinear())),
        (:(Base.BroadcastStyle), :(Base.Broadcast.Unknown())),
        (:(Base.OrderStyle), :(Base.Ordered())),
        (:(Base.ArithmeticStyle), :(Base.ArithmeticUnknown())),
        (:(Base.RangeStepStyle), :(Base.RangeStepIrregular())),
        (:(Base.elsize), 0),
        (:(Base.typeinfo_eltype), nothing),
    )
    @eval begin
        @overlay JET_METHOD_TABLE $f(::Type{Union{}}) = $result
        @overlay JET_METHOD_TABLE $f(::Type{Union{}}, slurp...) = throw(MethodError($f, (Union{}, slurp...)))
    end
end

@overlay JET_METHOD_TABLE Base.Iterators.flatten_iteratorsize(::Union{Base.HasShape,Base.HasLength}, ::Type{Union{}}) = Base.HasLength()
@overlay JET_METHOD_TABLE Base.Iterators.flatten_iteratorsize(sz::Union{Base.HasShape,Base.HasLength}, ::Type{Union{}}, slurp...) = throw(MethodError(Base.Iterators.flatten_iteratorsize, (sz, Union{}, slurp...)))
@overlay JET_METHOD_TABLE Base.Iterators.flatten_length(f, ::Type{Union{}}) = 0
@overlay JET_METHOD_TABLE Base.Iterators.flatten_length(f, ::Type{Union{}}, slurp...) = throw(MethodError(Base.Iterators.flatten_length, (f, Union{}, slurp...)))
end # @static if VERSION < v"1.14.0-DEV.3358"

# Early take-in of JuliaLang/julia#63332. The C call already throws on failure when
# throw_error=true, but inference needs the redundant Julia-side check to exclude nothing.
@static if VERSION < v"1.14.0-DEV.3357"
@overlay JET_METHOD_TABLE function Libdl.dlsym(
        hnd::Ptr, s::Union{Symbol,AbstractString}; throw_error::Bool = true
    )
    hnd == C_NULL && throw(ArgumentError("NULL library handle"))
    val = Ref(Ptr{Cvoid}(0))
    symbol_found = @static if VERSION < v"1.13.0-DEV.1119" # JuliaLang/julia#58815
        @ccall jl_dlsym(hnd::Ptr{Cvoid}, s::Cstring, val::Ref{Ptr{Cvoid}}, throw_error::Cint)::Cint
    else
        @ccall jl_dlsym(hnd::Ptr{Cvoid}, s::Cstring, val::Ref{Ptr{Cvoid}}, throw_error::Cint, 1::Cint)::Cint
    end
    if symbol_found == 0 && !throw_error
        return nothing
    end
    return val[]
end
end

@static if VERSION < v"1.14.0-DEV.2024"
# Backport JuliaLang/julia#61526
@overlay JET_METHOD_TABLE Base.in(x, itr::Tuple) = _in_tuple(x, itr)
function _in_tuple(x, @nospecialize(itr::Tuple), result = false)
    @inline
    isempty(itr) && return result
    v = (itr[1] == x)
    if v === true
        return true
    end
    return _in_tuple(x, Base.tail(itr), result | v)
end
end

# Early take-in of JuliaLang/julia#63353. Unlike its other methods, the `SkipMissing` methods
# of `mapreduce_impl` return `nothing` or `Some(x)`, which calls with an array argument
# inferred as `Any` would otherwise include in their results. Base only calls this method
# from `_mapreduce`, which unwraps its result with `something` and ensures it isn't `nothing`.
@static if !isdefined(Base, :_mapreduce_impl_skipmissing)
@overlay JET_METHOD_TABLE Base.mapreduce_impl(f, op, A::Base.SkipMissing, ifirst::Integer, ilast::Integer) =
    something(Base.mapreduce_impl(f, op, A, ifirst, ilast, Base.pairwise_blocksize(f, op)))
end

# Early take-in of JuliaLang/julia#63999. The generic method decides between the plain and
# annotated code paths by `@default_eltype`, which cannot be folded for a tuple of unknown
# length, e.g. `(xs...,)`, so `join` on it is inferred to return `AnnotatedString` as well.
# Unlike the upstream method, fall back to the generic one for annotated arguments, since
# without that change, joining them with plain strings may return a `String` at runtime.
@static if VERSION < v"1.15.0-DEV.63"
@overlay JET_METHOD_TABLE function Base._join_preserve_annotations(iterator::Tuple, args...)
    if !any(Base._isannotated, iterator) && !any(Base._isannotated, args)
        sprint(join, iterator, args...)
    else
        @invoke Base._join_preserve_annotations(iterator::Any, args...)
    end
end
end

# analysis injections
# ===================

function CC.InferenceState(result::InferenceResult, cache_mode::UInt8, analyzer::JETAnalyzer)
    frame = @invoke CC.InferenceState(result::InferenceResult, cache_mode::UInt8, analyzer::ToplevelAbstractAnalyzer)
    if isnothing(frame) # indicates something bad happened within `retrieve_code_info`
        report_generator_error!(analyzer, result)
    end
    return frame
end

let base_ntuple_int_method = which(Base.ntuple, Tuple{Any,Int})
    ntuple_with_unknown_length(f::F, n::Int) where F = Base._ntuple(f, n)
    ntuple_with_unknown_length_source = only(code_lowered(ntuple_with_unknown_length, Tuple{Any,Int}))

    global function CC.InferenceState(
            result::InferenceResult, src::CodeInfo, cache_mode::UInt8,
            analyzer::JETAnalyzer
        )
        # Base's small-n unrolling produces false positives when n is unknown (aviatesk/JET.jl#678).
        # Keep the original source for constant n, preserving tuple lengths and callback
        # indices, and retain the original MI so constprop replaces the generic reports.
        if result.linfo.def === base_ntuple_int_method && !(result.argtypes[3] isa Const)
            inlining = src.inlining
            src = copy(ntuple_with_unknown_length_source)
            src.parent = result.linfo
            src.inlining = inlining
            CC.maybe_validate_code(result.linfo, src, "lowered")
        end
        return @invoke CC.InferenceState(
            result::InferenceResult, src::CodeInfo, cache_mode::UInt8,
            analyzer::AbstractInterpreter)
    end
end

function CC.finish!(analyzer::JETAnalyzer, caller::InferenceState, validation_world::UInt, time_before::UInt64)
    src = caller.result.src

    if isnothing(src)
        # caught in cycle, similar error should have been reported where the source is available
    elseif src isa CodeInfo
        if !JETAnalyzerConfig(analyzer).ignore_throws
            # report pass for uncaught `throw` calls
            report_uncaught_exception!(analyzer, caller, src.code)
        end
    else
        # NOTE `src` never be `OptpimizationState` since `CC.may_optimize(::JETAnalyzer) === false`
        Core.eval(@__MODULE__, :(src = $src))
        throw("unexpected state happened, inspect `$(@__MODULE__).src`")
    end

    discard_assigned_global_reports!(analyzer, caller)

    return @invoke CC.finish!(analyzer::ToplevelAbstractAnalyzer, caller::InferenceState, validation_world::UInt, time_before::UInt64)
end

@static if ABSTRACT_CALL_USES_VTYPES
function CC.abstract_call_gf_by_type(analyzer::JETAnalyzer,
    @nospecialize(func), arginfo::ArgInfo, si::StmtInfo, @nospecialize(atype),
    vtypes::Union{VarTable,Nothing}, sv::InferenceState, max_methods::Int)
    ret = @invoke CC.abstract_call_gf_by_type(analyzer::ToplevelAbstractAnalyzer,
        func::Any, arginfo::ArgInfo, si::StmtInfo, atype::Any,
        vtypes::Union{VarTable,Nothing}, sv::InferenceState, max_methods::Int)
    return postprocess_abstract_call_gf_by_type!(analyzer, ret, func, arginfo, atype, sv)
end
else
function CC.abstract_call_gf_by_type(analyzer::JETAnalyzer,
    @nospecialize(func), arginfo::ArgInfo, si::StmtInfo, @nospecialize(atype),
    sv::InferenceState, max_methods::Int)
    ret = @invoke CC.abstract_call_gf_by_type(analyzer::ToplevelAbstractAnalyzer,
        func::Any, arginfo::ArgInfo, si::StmtInfo, atype::Any, sv::InferenceState,
        max_methods::Int)
    return postprocess_abstract_call_gf_by_type!(analyzer, ret, func, arginfo, atype, sv)
end
end

function postprocess_abstract_call_gf_by_type!(analyzer::JETAnalyzer, ret::Future,
    @nospecialize(func), arginfo::ArgInfo, @nospecialize(atype), sv::InferenceState)
    if func === check_test_value
        report_failing_test!(analyzer, sv, arginfo.argtypes)
    elseif func === check_test_exception
        report_failing_test_exception!(analyzer, sv, arginfo.argtypes)
    end
    atype′ = Ref{Any}(atype)
    function after_abstract_call_gf_by_type(analyzer′::JETAnalyzer, sv′::InferenceState)
        ret′ = ret[]
        report_method_error!(analyzer′, sv′, ret′, arginfo.argtypes, atype′[])
        report_unanalyzed_call!(analyzer′, sv′, ret′, atype′[])
        return true
    end
    if isready(ret)
        after_abstract_call_gf_by_type(analyzer, sv)
    else
        push!(sv.tasks, after_abstract_call_gf_by_type)
    end
    return ret
end

@static if ABSTRACT_CALL_USES_VTYPES
function CC.from_interprocedural!(analyzer::JETAnalyzer,
    @nospecialize(rt), sv::InferenceState, arginfo::ArgInfo,
    @nospecialize(maybecondinfo), vtypes::Union{VarTable,Nothing})
    ret = @invoke CC.from_interprocedural!(analyzer::ToplevelAbstractAnalyzer,
        rt::Any, sv::InferenceState, arginfo::ArgInfo, maybecondinfo::Any,
        vtypes::Union{VarTable,Nothing})
    return postprocess_from_interprocedural(analyzer, ret)
end
else
function CC.from_interprocedural!(analyzer::JETAnalyzer,
    @nospecialize(rt), sv::InferenceState, arginfo::ArgInfo, @nospecialize(maybecondinfo))
    ret = @invoke CC.from_interprocedural!(analyzer::ToplevelAbstractAnalyzer,
        rt::Any, sv::InferenceState, arginfo::ArgInfo, maybecondinfo::Any)
    return postprocess_from_interprocedural(analyzer, ret)
end
end

function postprocess_from_interprocedural(analyzer::JETAnalyzer, @nospecialize(ret))
    if JETAnalyzerConfig(analyzer).ignore_missing_comparison
        # Widen the return type of comparison operator calls to ignore the possibility of
        # they returning `missing` when analyzing from top-level.
        # Otherwise we will see frustrating false positive errors from branching on the
        # return value (aviatesk/JET.jl#542), since the analysis often uses loose
        # top-level argument types as input.
        if ret === Union{Bool,Missing}
            ret = Any
        end
    end
    return ret
end

"""
    $CC.bail_out_call(analyzer::JETAnalyzer, ...)

This overload makes call inference performed by `JETAnalyzer` not bail out even when
inferred return type grows up to `Any` to collect as much error reports as possible.
That potentially slows down inference performance, but it would stay to be practical
given that the number of matching methods are limited beforehand.
"""
CC.bail_out_call(::JETAnalyzer, ::CC.InferenceLoopState, ::InferenceState) = false

@static if VERSION ≥ v"1.13.0-DEV.1352" || VERSION ≥ v"1.12.2"
function CC.concrete_eval_eligible(analyzer::JETAnalyzer,
    @nospecialize(f), result::MethodCallResult, arginfo::ArgInfo, sv::InferenceState)
    # `JETAnalyzer` uses an overlay method table, but those overlay definitions are
    # concrete evaluation safe, so we can completely ignore the `nonoverlayed` bit to achieve maximum precision through concrete-evaluation
    neweffects = CC.Effects(result.effects; nonoverlayed=CC.ALWAYS_TRUE)
    result = MethodCallResult(result.rt, result.exct, neweffects, result.edge,
                              result.edgecycle, result.edgelimited,
                              get_inferred_call_result(result))
    res = @invoke CC.concrete_eval_eligible(analyzer::ToplevelAbstractAnalyzer,
        f::Any, result::MethodCallResult, arginfo::ArgInfo, sv::InferenceState)
    # Ensure that semi-concrete interpretation is definitely disabled to prevent it from occurring
    return res === :concrete_eval ? res : :none
end
# This overload disables concrete evaluation ad-hoc when concrete evaluation returns `Bottom`
# (i.e., when an error occurs during concrete evaluation) and falls back to constant propagation
# to enable error reporting
function CC.concrete_eval_call(analyzer::JETAnalyzer,
    @nospecialize(f), result::MethodCallResult, arginfo::ArgInfo, sv::InferenceState,
    invokecall::Union{CC.InvokeCall,Nothing})
    res = @invoke CC.concrete_eval_call(analyzer::ToplevelAbstractAnalyzer,
        f::Any, result::MethodCallResult, arginfo::ArgInfo, sv::InferenceState,
        invokecall::Union{CC.InvokeCall,Nothing})
    return res.rt === Bottom ? nothing : res
end
@static if isdefinedglobal(CC, :use_concrete_eval_result)
# Constant propagation can also lead to concrete evaluation (JuliaLang/julia#61677)
# without going through the `concrete_eval_call` overload above
function CC.use_concrete_eval_result(analyzer::JETAnalyzer, result::ConstCallResult)
    result.rt === Bottom && return false
    return @invoke CC.use_concrete_eval_result(analyzer::AbstractInterpreter, result::ConstCallResult)
end
end

else # @static if VERSION ≥ v"1.13.0-DEV.1350" || VERSION ≥ v"1.12.2"
# For now JETAnalyzer allows the regular constant-prop' only,
# unless the analyzed effects are proven to be `:nothrow`.
function CC.concrete_eval_eligible(analyzer::JETAnalyzer,
    @nospecialize(f), result::MethodCallResult, arginfo::ArgInfo, sv::InferenceState)
    if CC.is_nothrow(result.effects)
        neweffects = CC.Effects(result.effects; nonoverlayed=CC.ALWAYS_TRUE)
        newresult = MethodCallResult(result.rt, result.exct, neweffects, result.edge,
                                     result.edgecycle, result.edgelimited,
                                     get_inferred_call_result(result))
        res = @invoke CC.concrete_eval_eligible(analyzer::ToplevelAbstractAnalyzer,
            f::Any, newresult::MethodCallResult, arginfo::ArgInfo, sv::InferenceState)
        if res === :concrete_eval
            return :concrete_eval
        end
    else
        if (f === Base.fieldcount || f === Base.fieldindex ||
            f === Base.typejoin || f === Base.typejoin_union_tuple)
            if concrete_eval_eligible_ignoring_overlay(result, arginfo)
                return :concrete_eval
            end
        else
            edge = result.edge
            if edge !== nothing
                m = edge.def.def
                if m isa Method && m.file === Symbol("runtime_internals.jl")
                    if concrete_eval_eligible_ignoring_overlay(result, arginfo)
                        return :concrete_eval
                    end
                end
            end
        end
    end
    # disables both concrete evaluation and semi-concrete interpretation
    return :none
end
function concrete_eval_eligible_ignoring_overlay(result::MethodCallResult, arginfo::ArgInfo)
    result.edge !== nothing || return false
    return CC.is_foldable(result.effects) && CC.is_all_const_arg(arginfo, #=start=#2)
end
end # @static if VERSION ≥ v"1.13.0-DEV.1350" || VERSION ≥ v"1.12.2"

@static if ABSTRACT_CALL_USES_VTYPES
function CC.abstract_invoke(analyzer::JETAnalyzer, arginfo::ArgInfo, si::StmtInfo,
    vtypes::Union{VarTable,Nothing}, sv::InferenceState)
    ret = @invoke CC.abstract_invoke(analyzer::ToplevelAbstractAnalyzer,
        arginfo::ArgInfo, si::StmtInfo, vtypes::Union{VarTable,Nothing}, sv::InferenceState)
    return postprocess_abstract_invoke!(analyzer, ret, arginfo, sv)
end
else
function CC.abstract_invoke(analyzer::JETAnalyzer, arginfo::ArgInfo, si::StmtInfo,
    sv::InferenceState)
    ret = @invoke CC.abstract_invoke(analyzer::ToplevelAbstractAnalyzer,
        arginfo::ArgInfo, si::StmtInfo, sv::InferenceState)
    return postprocess_abstract_invoke!(analyzer, ret, arginfo, sv)
end
end

function postprocess_abstract_invoke!(analyzer::JETAnalyzer, ret::Future{CallMeta},
    arginfo::ArgInfo, sv::InferenceState)
    function after_abstract_invoke(call::CallMeta, analyzer′::JETAnalyzer, sv′::InferenceState)
        report_invalid_invoke!(analyzer′, sv′, call, arginfo.argtypes)
        lookupsig = @something report_invoke_method_error!(
            analyzer′, sv′, call, arginfo.argtypes) return call
        return CallMeta(call.rt, call.exct, call.effects, InvokeMethodErrorInfo(lookupsig),
            call.refinements)
    end
    return Future{CallMeta}(after_abstract_invoke, ret, analyzer, sv)
end

# inject report pass for undefined static parameter
function CC.abstract_eval_statement_expr(analyzer::JETAnalyzer, e::Expr, sstate::StatementState, sv::InferenceState)
    ret = @invoke CC.abstract_eval_statement_expr(analyzer::ToplevelAbstractAnalyzer, e::Expr, sstate::StatementState, sv::InferenceState)
    if e.head === :static_parameter
        function after_abstract_eval_statement_expr(analyzer′::JETAnalyzer, sv′::InferenceState)
            report_undef_static_param!(analyzer′, sv′, e.args[1]::Int)
            return true
        end
        if isready(ret)
            after_abstract_eval_statement_expr(analyzer, sv)
        else
            push!(sv.tasks, after_abstract_eval_statement_expr)
        end
    end
    return ret
end

# inject report pass for undefined local variables
function CC.abstract_eval_special_value(analyzer::JETAnalyzer, @nospecialize(e), sstate::StatementState, sv::InferenceState)
    if e isa SlotNumber
        vtypes = sstate.vtypes
        if vtypes !== nothing
            report_undef_local_var!(analyzer, sv, e, vtypes)
        end
    end
    return @invoke CC.abstract_eval_special_value(analyzer::ToplevelAbstractAnalyzer, e::Any, sstate::StatementState, sv::InferenceState)
end

@static if isdefinedglobal(CC, :LeafAccess)
function CC.abstract_eval_globalref(analyzer::JETAnalyzer, g::GlobalRef, saw_latestworld::Bool, sv::InferenceState)
    if !saw_latestworld
        # `binding_access_range` may return a partition from another world with the same
        # access behavior, but binding states are tracked per partition of this world.
        world = CC.get_inference_world(analyzer)
        binding = convert(Core.Binding, g)
        leaf = CC.walk_binding_partition(binding,
            Base.lookup_binding_partition(world, binding), world, #=write=#false).second
        report_undef_global_var!(analyzer, sv, leaf.binding, leaf.partition)
    end
    return @invoke CC.abstract_eval_globalref(analyzer::AbstractInterpreter, g::GlobalRef,
        saw_latestworld::Bool, sv::InferenceState)
end
else
function CC.abstract_eval_globalref(analyzer::JETAnalyzer, g::GlobalRef, saw_latestworld::Bool, sv::InferenceState)
    if saw_latestworld
        return CC.RTEffects(Any, Any, CC.generic_getglobal_effects)
    end
    (valid_worlds, ret) = CC.scan_leaf_partitions(analyzer, g, sv.world) do analyzer::JETAnalyzer, binding::Core.Binding, partition::Core.BindingPartition
        if partition.min_world ≤ sv.world.this ≤ partition.max_world # XXX This should probably be fixed on the Julia side
            report_undef_global_var!(analyzer, sv, binding, partition)
        end
        CC.abstract_eval_partition_load(analyzer, binding, partition)
    end
    CC.update_valid_age!(sv, valid_worlds)
    return ret
end
end

function CC.abstract_eval_setglobal!(analyzer::JETAnalyzer, sv::InferenceState, saw_latestworld::Bool,
                                     @nospecialize(M), @nospecialize(s), @nospecialize(v))
    ret = @invoke CC.abstract_eval_setglobal!(analyzer::AbstractInterpreter, sv::InferenceState, saw_latestworld::Bool,
                                              M::Any, s::Any, v::Any)
    report_global_assignment!(analyzer, sv, ret, M, s, v)
    return ret
end

function const_assignment_rt_exct(
        analyzer::SoundBasicAnalyzer, sv::InferenceState, saw_latestworld::Bool,
        gr::GlobalRef, @nospecialize(new_binding_typ)
    )
    ret, isimported = @invoke const_assignment_rt_exct(
        analyzer::ToplevelAbstractAnalyzer, sv::InferenceState,
        saw_latestworld::Bool, gr::GlobalRef, new_binding_typ::Any)
    if first(ret) === Bottom
        add_new_report!(analyzer, sv.result, InvalidConstantDeclarationReport(sv, gr, isimported))
    end
    return ret, isimported
end

function CC.abstract_eval_value(analyzer::JETAnalyzer, @nospecialize(e), sstate::StatementState, sv::InferenceState)
    ret = @invoke CC.abstract_eval_value(analyzer::ToplevelAbstractAnalyzer, e::Any, sstate::StatementState, sv::InferenceState)

    # report non-boolean condition error
    stmt = get_stmt((sv, get_currpc(sv)))
    if isa(stmt, GotoIfNot)
        t = widenconst(ret)
        if t !== Bottom
            report_non_boolean_cond!(analyzer, sv, t)
        end
    end

    return ret
end

function CC.abstract_throw(analyzer::JETAnalyzer, argtypes::Vector{Any}, sv::InferenceState)
    if !JETAnalyzerConfig(analyzer).ignore_throws
        ft = popfirst!(argtypes)
        report_serious_exception!(analyzer, sv, argtypes)
        pushfirst!(argtypes, ft)
    end
    return @invoke CC.abstract_throw(analyzer::ToplevelAbstractAnalyzer, argtypes::Vector{Any}, sv::InferenceState)
end

function CC.builtin_tfunction(analyzer::JETAnalyzer,
    @nospecialize(f), argtypes::Vector{Any}, sv::InferenceState) # `AbstractAnalyzer` isn't overloaded on `return_type`
    ret = @invoke CC.builtin_tfunction(analyzer::ToplevelAbstractAnalyzer,
        f::Any, argtypes::Vector{Any}, sv::InferenceState)

    if f === fieldtype
        # the valid widest possible return type of `fieldtype_tfunc` is `Union{Type,TypeVar}`
        # because fields of unwrapped `DataType`s can legally be `TypeVar`s,
        # but this will lead to lots of false positive `MethodErrorReport`s for inference
        # with accessing to abstract fields since most methods don't expect `TypeVar`
        # (e.g. `@report_call readuntil(stdin, 'c')`)
        # JET.jl further widens this case to `Any` and give up further analysis rather than
        # trying hard to do sound and noisy analysis
        # xref: https://github.com/JuliaLang/julia/pull/38148
        if ret === Union{Type, TypeVar}
            ret = Any
        end
    elseif f === isa && ret === Bool && is_disjoint_kind_check(argtypes)
        ret = Const(false)
    end

    report_builtin_error!(analyzer, sv, f, argtypes, ret)

    # `IntrinsicError` is a special marker object that JET uses to indicate an erroneous
    # intrinsic function call, so fix it up here to `Bottom`
    if ret isa IntrinsicError
        ret = Bottom
    end

    return ret
end

# Native inference doesn't fold `T isa Union` for `T::DataType`, since it doesn't trust type
# intersection when the value is of a kind. A value of one concrete kind is never of another,
# though, so without this, errors are reported in branches that can't be reached, as in
# `T isa Union ? T.a : T`. The abstract kind `Core.AnyType` includes all the others.
function is_disjoint_kind_check(argtypes::Argtypes)
    length(argtypes) == 2 || return false
    obj, typ = argtypes
    typ isa Const || return false
    kind = widenconst(obj)
    return is_concrete_kind(kind) && is_concrete_kind(typ.val) && kind !== typ.val
end
is_concrete_kind(@nospecialize t) = CC.iskindtype(t) && isconcretetype(t)

"""
    bail_out_toplevel_call(analyzer::JETAnalyzer, ...)

This overload allows JET to keep inference performed by `JETAnalyzer` going on
non-concrete call sites in a toplevel frame created by [`virtual_process`](@ref).
"""
CC.bail_out_toplevel_call(::JETAnalyzer, ::InferenceState) = false

# analysis
# ========

@jetreport struct GeneratorErrorReport <: InferenceErrorReport
    @nospecialize err # actual error wrapped
end
JETInterface.print_report_message(io::IO, rep::GeneratorErrorReport) = showerror(io, rep.err)

# XXX what's the "soundness" of a `@generated` function ?
# adapted from https://github.com/JuliaLang/julia/blob/f806df603489cfca558f6284d52a38f523b81881/base/compiler/utilities.jl#L107-L137
report_generator_error!(::JETAnalyzer, ::InferenceResult) = nothing
report_generator_error!(analyzer::BasicJETAnalyzer, result::InferenceResult) = _report_generator_error!(analyzer, result)
report_generator_error!(analyzer::SoundJETAnalyzer, result::InferenceResult) = _report_generator_error!(analyzer, result)
function _report_generator_error!(analyzer::JETAnalyzer, result::InferenceResult)
    mi = result.linfo
    m = mi.def::Method
    if isdefined(m, :generator)
        # analyze_method_instance!(analyzer, linfo) XXX doesn't work
        CC.may_invoke_generator(mi) || return false
        world = CC.get_inference_world(analyzer)
        try
            @ccall jl_code_for_staged(mi::Any, world::UInt, C_NULL::Ptr{Cvoid})::Any
        catch err
            # if user code throws error, wrap and report it
            report = add_new_report!(analyzer, result, GeneratorErrorReport(mi, err))
            # we will return back to the caller immediately
            stash_report!(analyzer, report)
            return true
        end
    end
    return false
end

"""
    UncaughtExceptionReport <: InferenceErrorReport

Represents general `throw` calls traced during inference.
This is reported only when it's not caught by control flow.
"""
@jetreport struct UncaughtExceptionReport <: InferenceErrorReport
    single_error::Bool
end
function UncaughtExceptionReport(sv::InferenceState, throw_calls::Vector{Tuple{Int,Expr}})
    vf = get_virtual_frame(sv.linfo)
    vst = VirtualFrame[vf]
    sigs = Any[]
    tt = Union{}
    ncalls = length(throw_calls)
    for (i, (pc, call)) in enumerate(throw_calls)
        call_sig, call_tt = get_sig_nowrap((sv, pc), call)
        append!(sigs, call_sig)
        tt = Union{tt, call_tt}
        i ≠ ncalls && push!(sigs, ", ")
    end
    sig = Signature(sigs, tt)
    single_error = ncalls == 1
    return UncaughtExceptionReport(vst, sig, single_error)
end
function JETInterface.print_report_message(io::IO, r::UncaughtExceptionReport)
    msg = r.single_error ? "may throw" : "may throw either of"
    print(io, msg)
end

# report `throw` calls "appropriately"
# this analysis pass is very special, since
# 1.) it's tightly bound to the report pass of `SeriousExceptionReport` and
# 2.) it involves "report filtering" on its own
report_uncaught_exception!(::JETAnalyzer, ::InferenceState, ::Vector{Any}) = nothing
report_uncaught_exception!(analyzer::BasicJETAnalyzer, frame::InferenceState, stmts::Vector{Any}) =
    _report_uncaught_exception_maybe!(analyzer, frame, stmts)
report_uncaught_exception!(analyzer::SoundJETAnalyzer, frame::InferenceState, stmts::Vector{Any}) =
    _report_uncaught_exception!(analyzer, frame, stmts)

function _report_uncaught_exception_maybe!(analyzer::JETAnalyzer, frame::InferenceState, stmts::Vector{Any})
    if frame.bestguess === Bottom
        _report_uncaught_exception!(analyzer, frame, stmts)
    else
        ignore_uncaught_exceptions!(analyzer, frame)
    end
end
function ignore_uncaught_exceptions!(analyzer::JETAnalyzer, frame::InferenceState)
    # the non-`Bottom` result may mean `throw` calls from the children frames
    # (if exists) are caught and not propagated here
    # we don't want to cache the caught `UncaughtExceptionReport`s for this frame and
    # its parents, and just filter them away now
    filter!(get_reports(analyzer, frame.result)) do @nospecialize(report::InferenceErrorReport)
        return !isa(report, UncaughtExceptionReport)
    end
end
function _report_uncaught_exception!(analyzer::JETAnalyzer, frame::InferenceState, stmts::Vector{Any})
    # if the return type here is `Bottom` annotated, this _may_ mean there're uncaught
    # `throw` calls
    # XXX it's possible that the `throw` calls within them are all caught but the other
    # critical errors still make the return type `Bottom`
    # NOTE to reduce the false positive cases described above, we count `throw` calls
    # after optimization, since it may have eliminated "unreachable" `throw` calls
    reported_locs = nothing
    for report in get_reports(analyzer, frame.result)
        if isa(report, SeriousExceptionReport)
            reported_locs = @something reported_locs LineInfoNode[]
            push!(reported_locs, report.loc)
        end
    end
    throw_calls = nothing
    for (pc, stmt) in enumerate(stmts)
        isexpr(stmt, :call) || continue
        isempty(stmt.args) && continue
        f = stmt.args[1]
        if f isa SSAValue
            f = stmts[f.id]
        end
        (f isa GlobalRef && f.name === :throw) || continue
        # the test expression of `@test_throws` is expected to throw
        is_test_exception_statement(frame, pc) && continue
        # if this `throw` is already reported, don't duplicate
        if !isnothing(reported_locs) && get_lin((frame, pc)) in reported_locs
            continue
        end
        # `@test` in a fail-fast test set throws `Test.FailFastError` when it fails, and
        # `FailingTestReport` reports the test instead if it always fails
        if (length(stmt.args) == 2 && widenconst(CC.argextype(stmt.args[2], frame.src, frame.sptypes)) === Test.FailFastError)
            continue
        end
        throw_calls = @something throw_calls Tuple{Int,Expr}[]
        push!(throw_calls, (pc, stmt))
    end
    if !isnothing(throw_calls) && !isempty(throw_calls)
        add_new_report!(analyzer, frame.result, UncaughtExceptionReport(frame, throw_calls))
        return true
    end
    return false
end

@jetreport struct MethodErrorReport <: InferenceErrorReport
    @nospecialize t # ::Union{Type,Vector{Any}}
    union_split::Int
    uncovered::Bool
end
function JETInterface.print_report_message(io::IO, report::MethodErrorReport)
    (; t, union_split, uncovered) = report
    if uncovered
        print(io, "uncovered method match found ")
    else
        print(io, "no matching method found ")
    end
    print_callsigs(io, t, union_split)
end
function print_callsigs(io, @nospecialize(t), union_split::Int)
    if union_split == 0
        print_callsig(io, t)
    else
        ts = t::Vector{Any}
        nts = length(ts)
        for i = 1:nts
            print_callsig(io, ts[i])
            i == nts || print(io, ", ")
        end
        print(io, " (", nts, '/', union_split, " union split)")
    end
end
function print_callsig(io, @nospecialize(t))
    print(io, '`')
    Base.show_tuple_as_call(io, Symbol(""), t)
    print(io, '`')
end

@jetreport struct AmbiguousMethodErrorReport <: InferenceErrorReport
    @nospecialize t # ::Union{Type,Vector{Any}}
    union_split::Int
end
function JETInterface.print_report_message(io::IO, report::AmbiguousMethodErrorReport)
    print(io, "ambiguous method match found ")
    print_callsigs(io, report.t, report.union_split)
end

# `CC.findall` drops ambiguous matches, so look them up as `Base.methods_including_ambiguous`
# does
function methods_including_ambiguous(@nospecialize(sig::Type), world::UInt)
    matches = Base._methods_by_ftype(sig, nothing, -1, world, #=ambig=#true,
        Ref(typemin(UInt)), Ref(typemax(UInt)), Ptr{Int32}(C_NULL))
    return matches isa Vector{Any} ? matches : Any[]
end

# Given that the native method lookup finds no method for `atype`, checks if the call throws
# `MethodError` because of ambiguity rather than missing methods. The matches found here are
# all ambiguous, but for abstract `atype` they may cover only a part of it.
function is_ambiguous_call(@nospecialize(atype::Type), world::UInt)
    matches = methods_including_ambiguous(atype, world)
    isempty(matches) && return false
    coverage = Union{}
    maxlen = 0
    for match in matches
        spec_types = (match::Core.MethodMatch).spec_types
        coverage = Union{coverage, spec_types}
        unwrapped = Base.unwrap_unionall(spec_types)
        if unwrapped isa DataType
            maxlen = max(maxlen, length(unwrapped.parameters))
        end
    end
    return is_covered(atype, coverage, maxlen)
end

# `<:` doesn't split a `Vararg` tuple type by length, e.g.
# `Tuple{Int,Vararg{Any}} <: Union{Tuple{Int}, Tuple{Int,Any,Vararg{Any}}}` is `false`.
# So split `atype` into the tuple types of each length up to `maxlen`, the maximum length of
# the tuple types in `coverage`, and the rest with `Vararg`.
function is_covered(@nospecialize(atype::Type), @nospecialize(coverage::Type), maxlen::Int)
    atype <: coverage && return true
    unwrapped = Base.unwrap_unionall(atype)
    unwrapped isa DataType || return false
    params = unwrapped.parameters
    isempty(params) && return false
    va = params[end]
    (Base.isvarargtype(va) && !isdefined(va, :N)) || return false
    fixed = Any[params[i] for i = 1:length(params)-1]
    T = Base.unwrapva(va)
    for _ = length(fixed):maxlen
        Base.rewrap_unionall(Tuple{fixed...}, atype) <: coverage || return false
        push!(fixed, T)
    end
    return Base.rewrap_unionall(Tuple{fixed..., Vararg{T}}, atype) <: coverage
end

report_method_error!(::JETAnalyzer, ::InferenceState, ::CallMeta, ::Argtypes, @nospecialize(_atype)) = nothing
report_method_error!(analyzer::BasicJETAnalyzer, sv::InferenceState, call::CallMeta, argtypes::Argtypes, @nospecialize(atype)) =
    report_method_error!(analyzer, sv, call, argtypes, atype, #=sound=#false)
report_method_error!(analyzer::SoundJETAnalyzer, sv::InferenceState, call::CallMeta, argtypes::Argtypes, @nospecialize(atype)) =
    report_method_error!(analyzer, sv, call, argtypes, atype, #=sound=#true)

function report_method_error!(analyzer::JETAnalyzer,
    sv::InferenceState, call::CallMeta, argtypes::Argtypes, @nospecialize(atype), sound::Bool)
    info = call.info
    @static if isdefinedglobal(CC, :ConstCallInfo)
        if isa(info, CC.ConstCallInfo)
            info = info.call
        end
    end
    if !sound
        if isa(info, MethodMatchInfo) || isa(info, UnionSplitInfo)
            basic_filter(analyzer, sv) || return false
        end
    end
    if isa(info, MethodMatchInfo)
        return report_method_error!(analyzer, sv, info, atype, argtypes, call.rt, sound)
    elseif isa(info, UnionSplitInfo)
        return report_method_error_for_union_split!(analyzer, sv, info, call.rt, sound)
    end
    return false
end

const REDUCE_EMPTY_REPORT_SIG = let
    sig = Any["MethodError: reducing over an empty collection is not allowed; consider supplying `init` to the reducer"]
    Signature(sig, nothing)
end

# special case `reduce_empty` and `mapreduce_empty`:
# In the `:basic` mode, downgrade `MethodErrorReport` on call of `reduce_empty` or `mapreduce_empty`
# to `UncaughtExceptionReport` so that it can be filtered out in common cases.
# xref: https://github.com/JuliaLang/julia/pull/41885/
function report_reduce_empty_error!(analyzer::JETAnalyzer, sv::InferenceState, @nospecialize(ft))
    f = singleton_type(ft)
    if f !== nothing
        if f === Base.reduce_empty || f === Base.mapreduce_empty
            vf = get_virtual_frame(sv)
            report = UncaughtExceptionReport([vf], REDUCE_EMPTY_REPORT_SIG, #=single_error=#true)
            add_new_report!(analyzer, sv.result, report)
            return true
        end
    end
    return false
end

function report_method_error!(analyzer::JETAnalyzer,
    sv::InferenceState, info::MethodMatchInfo, @nospecialize(atype), argtypes::Vector{Any},
    @nospecialize(rt), sound::Bool)
    if CC.isempty(info.results)
        if !sound && report_reduce_empty_error!(analyzer, sv, argtypes[1])
            return true
        end
        if is_ambiguous_call(atype, CC.get_inference_world(analyzer))
            report = AmbiguousMethodErrorReport(sv, atype, 0)
        else
            report = MethodErrorReport(sv, atype, 0, #=uncovered=#false)
        end
        add_new_report!(analyzer, sv.result, report)
        return true
    elseif sound && !CC.all(m->m.fully_covers, info.results)
        report = MethodErrorReport(sv, atype, 0, #=uncovered=#true)
        report.sig[end] = widenconst(ignorelimited(rt))
        add_new_report!(analyzer, sv.result, report)
        return true
    end
    return false
end

function report_method_error_for_union_split!(analyzer::JETAnalyzer,
    sv::InferenceState, info::UnionSplitInfo, @nospecialize(rt), sound::Bool)
    # check each match for union-split signature
    # Take the split signatures from `info.split` rather than splitting `argtypes` again: the
    # native splitting skips `Union{}` signatures, and Julia 1.14 and later splits identical
    # arguments together (JuliaLang/julia#61041).
    empty_matches = ambiguous_matches = uncovered_matches = nothing
    reported = false
    for matchinfo in info.split
        sig_n = matchinfo.atype::Type
        if CC.isempty(matchinfo.results)
            ft = (Base.unwrap_unionall(sig_n)::DataType).parameters[1]
            if !sound && report_reduce_empty_error!(analyzer, sv, ft)
                reported |= true
                continue
            end
            if is_ambiguous_call(sig_n, CC.get_inference_world(analyzer))
                ambiguous_matches = @something ambiguous_matches (Any[], length(info.split))
                push!(ambiguous_matches[1], sig_n)
                continue
            end
            empty_matches = @something empty_matches (Any[], length(info.split))
            push!(empty_matches[1], sig_n)
        elseif sound && !CC.all(m->m.fully_covers, matchinfo.results)
            uncovered_matches = @something uncovered_matches (Any[], length(info.split))
            push!(uncovered_matches[1], sig_n)
        end
    end
    if empty_matches !== nothing
        add_new_report!(analyzer, sv.result, MethodErrorReport(sv, empty_matches..., #=reason=#false))
        reported |= true
    end
    if ambiguous_matches !== nothing
        add_new_report!(analyzer, sv.result, AmbiguousMethodErrorReport(sv, ambiguous_matches...))
        reported |= true
    end
    if uncovered_matches !== nothing
        report = MethodErrorReport(sv, uncovered_matches..., #=uncovered=#true)
        add_new_report!(analyzer, sv.result, report)
        report.sig[end] = widenconst(ignorelimited(rt))
        reported |= true
    end
    return reported
end

@jetreport struct UnanalyzedCallReport <: InferenceErrorReport
    @nospecialize type
end
function JETInterface.print_report_message(io::IO, report::UnanalyzedCallReport)
    print(io, "unanalyzed method call ")
    print_callsig(io, report.type)
end

report_unanalyzed_call!(::JETAnalyzer, ::InferenceState, ::CallMeta, @nospecialize(_atype)) = nothing
function report_unanalyzed_call!(analyzer::SoundJETAnalyzer,
    sv::InferenceState, call::CallMeta, @nospecialize(atype))
    # JuliaLang/julia#66054 uses `FailedMethodMatch` when too many methods match
    if call.info === CC.NoCallInfo() || isa(call.info, CC.FailedMethodMatch)
        @assert call.rt === Any "unexpected call info"
        report = UnanalyzedCallReport(sv, atype)
        add_new_report!(analyzer, sv.result, report)
        report.sig[end] = Any
        return true
    end
    return false
end

@jetreport struct InvalidInvokeErrorReport <: InferenceErrorReport
    argtypes::Argtypes
end
function JETInterface.print_report_message(io::IO, (; argtypes)::InvalidInvokeErrorReport)
    ft = widenconst(argtype_by_index(argtypes, 2))
    if ft === Bottom
        print(io, "invalid invoke") # mostly because of runtime unreachable
        return
    end

    t = argtype_by_index(argtypes, 3)
    (types, _isexact, _isconcrete, _istype) = instanceof_tfunc(t)
    if types === Bottom
        if isa(t, Const)
            type = typeof(t.val)
            print(io, "argument type should be `Type`-object (given `", type, "`)")
        else
            print(io, "invalid invoke") # mostly because of runtime unreachable
        end
        return
    end

    argtype = argtypes_to_type(CC.argtype_tail(argtypes, 4))
    nargtype = typeintersect(types, argtype)
    @assert nargtype === Bottom
    print(io, "actual argument type `", argtype, "` doesn't intersect with specified argument type `", types, '`')
    return
end

report_invalid_invoke!(::JETAnalyzer, ::InferenceState, ::CallMeta, ::Argtypes) = nothing
report_invalid_invoke!(analyzer::BasicJETAnalyzer, sv::InferenceState, ret::CallMeta, argtypes::Argtypes) =
    _report_invalid_invoke!(analyzer, sv, ret, argtypes)
report_invalid_invoke!(analyzer::SoundJETAnalyzer, sv::InferenceState, ret::CallMeta, argtypes::Argtypes) =
    _report_invalid_invoke!(analyzer, sv, ret, argtypes)

function _report_invalid_invoke!(analyzer::JETAnalyzer, sv::InferenceState, ret::CallMeta, argtypes::Argtypes)
    if ret.rt === Bottom
        # Only report failures of `invoke` itself, not errors from a resolved callee.
        # Direct CI calls bypass callee analysis, so their callee diagnostics are
        # currently unavailable.
        if !isa(ret.info, Union{InvokeCallInfo,CC.InvokeCICallInfo})
            add_new_report!(analyzer, sv.result, InvalidInvokeErrorReport(sv, argtypes))
            return true
        end
    end
    return false
end

# The native `abstract_invoke` returns `NoCallInfo` without any edge when the lookup finds no
# method. This info adds a method table backedge for the lookup signature so that the report
# is invalidated once a matching method is defined.
struct InvokeMethodErrorInfo <: CC.CallInfo
    lookupsig::Type
    InvokeMethodErrorInfo(@nospecialize lookupsig::Type) = new(lookupsig)
end
CC.add_edges_impl(edges::Vector{Any}, info::InvokeMethodErrorInfo) =
    push!(edges, info.lookupsig, Core.methodtable)

report_invoke_method_error!(::JETAnalyzer, ::InferenceState, ::CallMeta, ::Argtypes) = nothing

# Unlike `report_method_error!`, this doesn't use `basic_filter`: the lookup signature is
# exactly known even in a frame with abstract signature, so the error is certain once reached.
function report_invoke_method_error!(analyzer::SoundBasicAnalyzer, sv::InferenceState,
    call::CallMeta, argtypes::Argtypes)
    call.info === CC.NoCallInfo() || return nothing
    lookupsig = @something invoke_lookupsig(argtypes) return nothing
    match, valid_worlds = CC.findsup(lookupsig, CC.method_table(analyzer))
    match === nothing || return nothing
    @static if hasmethod(CC.update_valid_age!, Tuple{CC.AbsIntState,UInt,CC.WorldRange})
        CC.update_valid_age!(sv, CC.get_inference_world(analyzer), valid_worlds)
    else
        CC.update_valid_age!(sv, valid_worlds)
    end
    if is_ambiguous_lookup(lookupsig, CC.get_inference_world(analyzer))
        report = AmbiguousMethodErrorReport(sv, lookupsig, 0)
    else
        report = MethodErrorReport(sv, lookupsig, 0, #=uncovered=#false)
    end
    add_new_report!(analyzer, sv.result, report)
    return lookupsig
end

# Computes the signature that `invoke` looks up at runtime, or `nothing` if it is not exactly
# known or `invoke` throws `TypeError` before the lookup. Unlike the native `abstract_invoke`,
# this doesn't give up when the intersection with the argument types isn't a `DataType`.
function invoke_lookupsig(argtypes::Argtypes)
    ft = widenconst(argtype_by_index(argtypes, 2))
    ft === Bottom && return nothing
    CC.isdispatchelem(ft) || return nothing
    types = argtype_by_index(argtypes, 3)
    hasintersect(widenconst(types), Union{Method,CodeInstance}) && return nothing
    types, isexact, _, _ = instanceof_tfunc(types, false)
    isexact || return nothing
    types === Bottom && return nothing
    unwrapped = Base.unwrap_unionall(types)
    (unwrapped isa DataType && unwrapped.name === Tuple.name) || return nothing
    hasintersect(types, argtypes_to_type(CC.argtype_tail(argtypes, 4))) || return nothing
    return Base.rewrap_unionall(Tuple{ft, unwrapped.parameters...}, types)::Type
end

# `findsup` also finds nothing when the most specific methods covering the signature are
# ambiguous, which is the case if any method covers it. Methods that only intersect with the
# signature are irrelevant to `invoke`.
is_ambiguous_lookup(@nospecialize(lookupsig::Type), world::UInt) =
    any(m::Core.MethodMatch->m.fully_covers, methods_including_ambiguous(lookupsig, world))

@jetreport struct UndefVarErrorReport <: InferenceErrorReport
    var::Union{GlobalRef,TypeVar,Symbol}
    maybeundef::Bool
end
function JETInterface.print_report_message(io::IO, r::UndefVarErrorReport)
    var = r.var
    if isa(var, TypeVar) # TODO show "maybe undefined" case nicely?
        print(io, "`", var.name, "` not defined in static parameter matching")
    else
        if isa(var, GlobalRef)
            print(io, "`", var.mod, '.', var.name, "`")
        else
            print(io, "local variable `", var, "`")
        end
        if r.maybeundef
            print(io, " may be undefined")
        else
            print(io, " is not defined")
        end
    end
end

# global variable
# ---------------

report_undef_global_var!(::JETAnalyzer, ::InferenceState, ::Core.Binding, ::Core.BindingPartition) = nothing
report_undef_global_var!(analyzer::BasicJETAnalyzer, sv::InferenceState, binding::Core.Binding, partition::Core.BindingPartition) =
    _report_undef_global_var!(analyzer, sv, binding, partition, false)
report_undef_global_var!(analyzer::SoundJETAnalyzer, sv::InferenceState, binding::Core.Binding, partition::Core.BindingPartition) =
    _report_undef_global_var!(analyzer, sv, binding, partition, true)
report_undef_global_var!(analyzer::TypoJETAnalyzer, sv::InferenceState, binding::Core.Binding, partition::Core.BindingPartition) =
    _report_undef_global_var!(analyzer, sv, binding, partition, false)

function _report_undef_global_var!(analyzer::JETAnalyzer, sv::InferenceState, binding::Core.Binding, partition::Core.BindingPartition, _sound::Bool)
    gr = binding.globalref
    # Read constants from `partition` itself: `const_assignment_rt_exct` defines constants
    # in a world newer than the inference world, and `getglobal` warns about such
    # backdated constants.
    if CC.is_defined_const_binding(CC.binding_kind(partition))
        x = CC.partition_restriction(partition)
        x isa AbstractBindingState || return false
        binding_state = x
    elseif Base.invoke_in_world(CC.get_inference_world(analyzer), isdefinedglobal, gr.mod, gr.name)
        return false
    else
        binding_states = get_binding_states(analyzer)
        binding_state = get(binding_states, partition, nothing)
    end
    maybeundef = false
    if binding_state !== nothing
        if !binding_state.maybeundef
            return false
        end
        maybeundef = true
    end
    add_new_report!(analyzer, sv.result, UndefVarErrorReport(sv, gr, maybeundef))
    return true
end

# Discard the reports for the global bindings that the top-level `frame` certainly assigns
# before it reads them, which is not known yet when `_report_undef_global_var!` sees a read.
# The first frame of a report of `frame` points to the statement of `frame` that reads the
# binding or that calls the code reading it.
function discard_assigned_global_reports!(analyzer::JETAnalyzer, frame::InferenceState)
    istoplevelframe(frame) || return nothing
    isempty(get_assignment_sites(analyzer)) && return nothing
    filter!(get_reports(analyzer, frame.result)) do @nospecialize(report::InferenceErrorReport)
        report isa UndefVarErrorReport || return true
        var = report.var
        var isa GlobalRef || return true
        vf = first(report.vst)
        vf.linfo === frame.linfo || return true
        return !is_assigned_at(analyzer, frame, convert(Core.Binding, var), vf.pc)
    end
    return nothing
end

# static parameter
# ----------------

report_undef_static_param!(::JETAnalyzer, ::InferenceState, ::Int) = nothing
report_undef_static_param!(analyzer::BasicJETAnalyzer, sv::InferenceState, n::Int) =
    _report_undef_static_param!(analyzer, sv, n, false)
report_undef_static_param!(analyzer::SoundJETAnalyzer, sv::InferenceState, n::Int) =
    _report_undef_static_param!(analyzer, sv, n, true)
report_undef_static_param!(analyzer::TypoJETAnalyzer, sv::InferenceState, n::Int) =
    _report_undef_static_param!(analyzer, sv, n, false)

function _report_undef_static_param!(analyzer::JETAnalyzer, sv::InferenceState, n::Int, sound::Bool)
    if !(1 ≤ n ≤ length(sv.sptypes))
        add_new_report!(analyzer, sv.result, UndefVarErrorReport(sv, TypeVar(:unknown), false))
        return true
    end
    mi = sv.linfo
    if sv.sptypes[n].undef && (sound || is_compileable_mi(mi))
        tv = sparam_typevar((mi.def::Method).sig::UnionAll, n)
        add_new_report!(analyzer, sv.result, UndefVarErrorReport(sv, tv, false))
        return true
    end
    return false
end

# local variable
# --------------

# TODO implement `sound` mode?
report_undef_local_var!(::JETAnalyzer, ::InferenceState, ::SlotNumber, ::VarTable) = nothing
report_undef_local_var!(analyzer::BasicJETAnalyzer, sv::InferenceState, var::SlotNumber, vtypes::VarTable) =
    _report_undef_local_var!(analyzer, sv, var, vtypes, false)
report_undef_local_var!(analyzer::SoundJETAnalyzer, sv::InferenceState, var::SlotNumber, vtypes::VarTable) =
    _report_undef_local_var!(analyzer, sv, var, vtypes, true)
report_undef_local_var!(analyzer::TypoJETAnalyzer, sv::InferenceState, var::SlotNumber, vtypes::VarTable) =
    _report_undef_local_var!(analyzer, sv, var, vtypes, false)

function _report_undef_local_var!(analyzer::JETAnalyzer, sv::CC.InferenceState, var::SlotNumber, vtypes::VarTable, _sound::Bool)
    if isconcretized(analyzer, sv)
        return false # no need to be analyzed
    end
    vtype = vtypes[slot_id(var)]
    vtype.undef || return false
    if !is_constant_propagated(sv)
        if isempty(sv.ssavalue_uses[sv.currpc])
            # This case is when an undefined local variable is just declared,
            # but such cases can become reachable when constant propagation
            # for capturing closures doesn't occur.
            # In the future, improvements to the compiler should make such cases
            # unreachable in the first place, but for now we completely ignore
            # such cases to suppress false positives.
            return false
        end
    end
    name = get_slotname(sv, var)
    if name === Symbol("")
        # Such unnamed local variables are mainly introduced by `try/catch/finally` clauses.
        # Due to insufficient liveness analysis of the current compiler for such code,
        # the isdefined-ness of such variables may not be properly determined.
        # For the time being, until the compiler implementation is improved,
        # we ignore this case to suppress false positives.
        return false
    end
    maybeundef = vtype.typ !== Union{}
    add_new_report!(analyzer, sv.result, UndefVarErrorReport(sv, name, maybeundef))
    return true
end

@jetreport struct InvalidConstantDeclarationReport <: InferenceErrorReport
    var::GlobalRef
    isimported::Bool
end
function JETInterface.print_report_message(io::IO, report::InvalidConstantDeclarationReport)
    (; var, isimported) = report
    print(io, "cannot declare `", var.mod, '.', var.name, "` constant; ")
    if isimported
        print(io, "it was already declared as an import")
    else
        print(io, "it was already declared global")
    end
end

@jetreport struct IncompatibleGlobalAssignmentError <: InferenceErrorReport
    mod::Module
    name::Symbol
end
JETInterface.print_report_message(io::IO, report::IncompatibleGlobalAssignmentError) =
    print(io, "cannot assign an incompatible value to the global ", report.mod, '.', report.name, '.')

report_global_assignment!(::JETAnalyzer, ::InferenceState, ::CallMeta, @nospecialize(_M), @nospecialize(_s), @nospecialize(_v)) = nothing
report_global_assignment!(analyzer::BasicJETAnalyzer, sv::InferenceState, ret::CallMeta, @nospecialize(M), @nospecialize(s), @nospecialize(v)) =
    _report_global_assignment!(analyzer, sv, ret, M, s, v, false)
report_global_assignment!(analyzer::SoundJETAnalyzer, sv::InferenceState, ret::CallMeta, @nospecialize(M), @nospecialize(s), @nospecialize(v)) =
    _report_global_assignment!(analyzer, sv, ret, M, s, v, true)

function _report_global_assignment!(analyzer::JETAnalyzer, sv::InferenceState, ret::CallMeta,
                                    @nospecialize(M), @nospecialize(s), @nospecialize(_v),
                                    sound::Bool)
    if sound
        if ret.exct !== Union{}
            @goto report
        end
    elseif ret.rt === Bottom && ret.exct === TypeError
        @label report
        mod = name = nothing
        if M isa Const
            mod′ = M.val
            if mod′ isa Module
                mod = mod′
            end
        end
        if s isa Const
            name′ = s.val
            if name′ isa Symbol
                name = name′
            end
        end
        add_new_report!(analyzer, sv.result,
            IncompatibleGlobalAssignmentError(sv, @something(mod, Module(:Unknown)), @something(name, :unknown)))
    end
end

@jetreport struct NonBooleanCondErrorReport <: InferenceErrorReport
    @nospecialize t # ::Union{Type,Vector{Any}}
    union_split::Int
    uncovered::Bool
end
function JETInterface.print_report_message(io::IO, report::NonBooleanCondErrorReport)
    (; t, union_split, uncovered) = report
    if union_split == 0
        print(io, "non-boolean `", t, "`")
        if uncovered
            print(io, " may be used in boolean context")
        else
            print(io, " found in boolean context")
        end
    else
        ts = t::Vector{Any}
        nts = length(ts)
        print(io, "non-boolean ")
        for i = 1:nts
            print(io, '`', ts[i], '`')
            i == nts || print(io, ", ")
        end
        if uncovered
            print(io, " may be used in boolean context")
        else
            print(io, " found in boolean context")
        end
        print(io, " (", nts, '/', union_split, " union split)")
    end
end

report_non_boolean_cond!(::JETAnalyzer, ::InferenceState, @nospecialize(_t)) = nothing
report_non_boolean_cond!(analyzer::BasicJETAnalyzer, sv::InferenceState, @nospecialize(t)) =
    _report_non_boolean_cond!(analyzer, sv, t, false)
report_non_boolean_cond!(analyzer::SoundJETAnalyzer, sv::InferenceState, @nospecialize(t)) =
    _report_non_boolean_cond!(analyzer, sv, t, true)

function _report_non_boolean_cond!(analyzer::JETAnalyzer, sv::InferenceState, @nospecialize(t), sound::Bool)
    if !sound
        basic_filter(analyzer, sv) || return nothing
    end
    check_uncovered = sound
    if isa(t, Union)
        info = nothing
        uts = Base.uniontypes(t)
        for t in uts
            if !(check_uncovered ? t ⊑ Bool : hasintersect(t, Bool))
                info = @something info Any[], length(uts)
                push!(info[1], t)
            end
        end
        if info !== nothing
            add_new_report!(analyzer, sv.result, NonBooleanCondErrorReport(sv, info..., #=uncovered=#check_uncovered))
        end
    else
        if !(check_uncovered ? t ⊑ Bool : hasintersect(t, Bool))
            add_new_report!(analyzer, sv.result, NonBooleanCondErrorReport(sv, t, 0, #=uncovered=#check_uncovered))
        end
    end
end

"""
    FailingTestReport <: InferenceErrorReport

Represents a test in top-level code that always fails: a `@test` whose expression is
inferred to evaluate to `false` or to a non-boolean value, or a `@test_throws` whose
expression is inferred to throw only exceptions that do not match the expected one.
Top-level analysis replaces `@test` with code that passes the value of the test expression
to `check_test_value`, and `@test_throws` with code that passes the exception caught from
the test expression to `check_test_exception`, whose calls are checked by this report pass.
"""
@jetreport struct FailingTestReport <: InferenceErrorReport
    @nospecialize t # `Bool` for an expression that always evaluates to `false`
    @nospecialize expected # the expected exception of `@test_throws`, `nothing` for `@test`
end
function JETInterface.print_report_message(io::IO, (; t, expected)::FailingTestReport)
    print(io, "this test always fails since its expression ")
    if expected !== nothing
        print(io, "throws `", t, "`, not `", expected, "`")
    elseif t === Bool
        print(io, "evaluates to `false`")
    else
        print(io, "evaluates to non-boolean `", t, "`")
    end
end
JETInterface.print_signature(::FailingTestReport) = false

report_failing_test!(::JETAnalyzer, ::InferenceState, ::Argtypes) = nothing
function report_failing_test!(analyzer::SoundBasicAnalyzer, sv::InferenceState, argtypes::Argtypes)
    # A test in a function body is inferred for each specialization, e.g. for each member of
    # a union split at the call site, where a failure for some argument types does not mean
    # that the test always fails. So report only the tests in top-level code.
    sv.linfo.def isa Module || return nothing
    length(argtypes) == 2 || return nothing
    # e.g. `x isa Int` for a local `x::Nothing` is a `Conditional` that is never true
    value = CC.widenconditional(argtypes[2])
    if value isa Const && value.val === false
        add_new_report!(analyzer, sv.result, FailingTestReport(sv, Bool, nothing))
    else
        t = widenconst(value)
        if t !== Union{} && !hasintersect(t, Bool)
            add_new_report!(analyzer, sv.result, FailingTestReport(sv, t, nothing))
        end
    end
end

report_failing_test_exception!(::JETAnalyzer, ::InferenceState, ::Argtypes) = nothing
function report_failing_test_exception!(analyzer::SoundBasicAnalyzer, sv::InferenceState,
                                        argtypes::Argtypes)
    sv.linfo.def isa Module || return nothing # see `report_failing_test!`
    length(argtypes) ≥ 3 || return nothing
    expected = @something matching_test_exception_type(argtypes[3]) return nothing
    # The caught exception is inferred from the exceptions that the test expression may
    # throw. An expression inferred not to throw is not reported for now, as inference may
    # miss the exceptions thrown by it.
    exct = CC.typesubtract(widenconst(argtypes[2]), NoTestException,
        CC.InferenceParams(analyzer).max_union_splitting)
    (exct === Union{} || hasintersect(exct, expected)) && return nothing
    add_new_report!(analyzer, sv.result,
        FailingTestReport(sv, exct, (argtypes[3]::Const).val))
end

"""
    SeriousExceptionReport <: InferenceErrorReport

Represents a "serious" error that is manually thrown by a `throw` call.
This is reported regardless of whether it's caught by control flow or not, as opposed to
[`UncaughtExceptionReport`](@ref).
"""
@jetreport struct SeriousExceptionReport <: InferenceErrorReport
    @nospecialize err
    # keeps the location where this exception is raised
    # this information will be used later when collecting `UncaughtExceptionReport`s
    # in order to avoid duplicated reports from the same `throw` call
    loc::LineInfoNode
end
function JETInterface.print_report_message(io::IO, (; err)::SeriousExceptionReport)
    s = with_bufferring(io->showerror(io, err))
    print(io, first(split(s, '\n')))
end

report_serious_exception!(::JETAnalyzer, ::InferenceState, ::Argtypes) = nothing
report_serious_exception!(analyzer::BasicJETAnalyzer, sv::InferenceState, argtypes::Argtypes) =
    _report_serious_exception!(analyzer, sv, argtypes, false)
report_serious_exception!(analyzer::SoundJETAnalyzer, sv::InferenceState, argtypes::Argtypes) =
    _report_serious_exception!(analyzer, sv, argtypes, true)

function _report_serious_exception!(analyzer::JETAnalyzer, sv::InferenceState, argtypes::Argtypes, sound::Bool)
    if !sound
        basic_filter(analyzer, sv) || return nothing
    end
    if length(argtypes) ≥ 1
        a = first(argtypes)
        if isa(a, Const)
            err = a.val
            if isa(err, UndefKeywordError)
                add_new_report!(analyzer, sv.result, SeriousExceptionReport(sv, err, get_lin((sv, get_currpc(sv)))))
            elseif isa(err, MethodError)
                # ignore https://github.com/JuliaLang/julia/blob/7409a1c007b7773544223f0e0a2d8aaee4a45172/base/boot.jl#L261
                if err.f !== Bottom
                    add_new_report!(analyzer, sv.result, SeriousExceptionReport(sv, err, get_lin((sv, get_currpc(sv)))))
                end
            end
        elseif widenconst(CC.unwrapva(a)) <: ArgumentError
            # promote `ArgumentError` thrown by `to_index` method
            # so that we get reports from dangerous indexing (aviatesk/JET.jl#581)
            def = sv.linfo.def
            if isa(def, Method) && def.name === :to_index
                add_new_report!(analyzer, sv.result, SeriousExceptionReport(sv, ArgumentError("invalid index"), get_lin((sv, get_currpc(sv)))))
            end
        end
    end
end

@jetreport struct BuiltinErrorReport <: InferenceErrorReport
    @nospecialize f
    msg::AbstractString
end
JETInterface.print_report_message(io::IO, r::BuiltinErrorReport) = print(io, r.msg)
const GENERAL_BUILTIN_ERROR_MSG = "invalid builtin function call"

@jetreport struct UnsoundBuiltinErrorReport <: InferenceErrorReport
    @nospecialize(f)
    argtypes::Argtypes
    msg::String = "this builtin function call may throw"
end
JETInterface.print_report_message(io::IO, r::UnsoundBuiltinErrorReport) = print(io, r.msg)

"""
    IntrinsicError(reason::String)

A special lattice element that represents an erroneous intrinsic function call.
`IntrinsicError` is essentially equivalent to `Bottom` but isn't fully integrated with the
`AbstractLattice` system. It is a special marker object that is merely returned by `tfunc`s
for intrinsic calls that are overloaded with `IntrinsicErrorCheckLattice` to generate
`BuiltinErrorReport` with an appropriate error message, and it should be replaced with
`Bottom` before it is propagated to other abstract interpretation routines.
"""
struct IntrinsicError
    reason::String
end

@nospecs function with_conversion_errorcheck(t, x, bitshift::Bool=false)
    ty, _, isconcrete = instanceof_tfunc(t)
    # `instanceof_tfunc` considers a `Union` of concrete types to be concrete, but the
    # target type is then only one of its members, which this check cannot tell
    isconcrete = isconcrete && !isa(ty, Union)
    if isconcrete
        if !isprimitivetype(ty)
            if bitshift
                return IntrinsicError("target type not a leaf primitive type")
            else
                return IntrinsicError("type is not a primitive type")
            end
        end
    end
    xty = widenconst(x)
    if isconcretetype(xty)
        if !isprimitivetype(xty)
            return IntrinsicError("value is not a primitive type")
        end
        if bitshift && isconcrete
            @static if isdefinedglobal(Core, :bitsizeof) # JuliaLang/julia#61359
                if Core.bitsizeof(Base.unwrap_unionall(ty)) !== Core.bitsizeof(xty)
                    return IntrinsicError("argument bitsize does not match bitsize of target type")
                end
            else
                if Core.sizeof(ty) !== Core.sizeof(xty)
                    return IntrinsicError("argument size does not match size of target type")
                end
            end
        end
    end
    return ty
end
@nospecs function with_intrinsic_errorcheck(ok, a)
    aty = widenconst(a)
    if isconcretetype(aty)
        isprimitivetype(aty) || return IntrinsicError("value is not a primitive type")
    end
    return ok
end
@nospecs function with_intrinsic_errorcheck(ok, a, b, shift::Bool=false)
    aty = widenconst(a)
    if isconcretetype(aty)
        isprimitivetype(aty) || return IntrinsicError("a is not a primitive type")
    end
    bty = widenconst(b)
    if isconcretetype(bty)
        isprimitivetype(bty) || return IntrinsicError("b is not a primitive type")
    end
    shift || hasintersect(aty, bty) || return IntrinsicError("types of a and b must match")
    return ok
end
@nospecs function with_intrinsic_errorcheck(ok, a, b, c)
    aty = widenconst(a)
    if isconcretetype(aty)
        isprimitivetype(aty) || return IntrinsicError("a is not a primitive type")
    end
    bty = widenconst(b)
    if isconcretetype(bty)
        isprimitivetype(bty) || return IntrinsicError("b is not a primitive type")
    end
    cty = widenconst(c)
    if isconcretetype(cty)
        isprimitivetype(cty) || return IntrinsicError("c is not a primitive type")
    end
    hasintersect(aty, bty) || return IntrinsicError("types of a and b must match")
    hasintersect(bty, cty) || return IntrinsicError("types of b and c must match")
    return ok
end

@nospecs CC.bitcast_tfunc(::IntrinsicErrorCheckLattice, t, x) = with_conversion_errorcheck(t, x, #=bitshift=#true)
@nospecs CC.conversion_tfunc(::IntrinsicErrorCheckLattice, t, x) = with_conversion_errorcheck(t, x)
@nospecs CC.math_tfunc(::IntrinsicErrorCheckLattice, a, bs...) = with_intrinsic_errorcheck(widenconst(a), a, bs...)
@nospecs CC.shift_tfunc(::IntrinsicErrorCheckLattice, a, b) = with_intrinsic_errorcheck(widenconst(a), a, b, #=shift=#true)
@nospecs CC.cmp_tfunc(::IntrinsicErrorCheckLattice, a, b) = with_intrinsic_errorcheck(Bool, a, b, #=shift=#true)
@nospecs CC.chk_tfunc(::IntrinsicErrorCheckLattice, a, b) = with_intrinsic_errorcheck(Tuple{widenconst(a),Bool}, a, b, #=shift=#true)

report_builtin_error!(analyzer::BasicJETAnalyzer, sv::InferenceState, @nospecialize(f), argtypes::Argtypes, @nospecialize(ret)) =
    _report_builtin_error_basic!(analyzer, sv, f, argtypes, ret)
report_builtin_error!(analyzer::SoundJETAnalyzer, sv::InferenceState, @nospecialize(f), argtypes::Argtypes, @nospecialize(ret)) =
    _report_builtin_error_sound!(analyzer, sv, f, argtypes, ret)
report_builtin_error!(analyzer::TypoJETAnalyzer, sv::InferenceState, @nospecialize(f), argtypes::Argtypes, @nospecialize(ret)) =
    _report_builtin_error_typo!(analyzer, sv, f, argtypes, ret)

function _report_builtin_error_basic!(analyzer::JETAnalyzer, sv::InferenceState, @nospecialize(f), argtypes::Argtypes, @nospecialize(ret))
    if f === getfield
        report_getfield!(analyzer, sv, argtypes, ret) && return true
    elseif f === getglobal
        report_getglobal!(analyzer, sv, argtypes, ret) && return true
    elseif f === setfield!
        report_setfield!!(analyzer, sv, argtypes, ret) && return true
    elseif f === fieldtype
        report_fieldtype!(analyzer, sv, argtypes, ret) && return true
    # elseif f === setglobal!
    #     report_setglobal!!(analyzer, sv, argtypes, ret) && return true
    elseif length(argtypes) == 2 && is_division_func(f)
        report_divide_error!(analyzer, sv, f, argtypes) && return true
    end
    if ret isa IntrinsicError
        msg = LazyString(f, ": ", ret.reason)
        report = BuiltinErrorReport(sv, f, msg)
        add_new_report!(analyzer, sv.result, report)
        return true
    end
    return handle_invalid_builtins!(analyzer, sv, f, argtypes, ret)
end

function _report_builtin_error_typo!(analyzer::JETAnalyzer, sv::InferenceState, @nospecialize(f), argtypes::Argtypes, @nospecialize(ret))
    if f === getfield
        report_getfield!(analyzer, sv, argtypes, ret) && return true
    elseif f === getglobal
        report_getglobal!(analyzer, sv, argtypes, ret) && return true
    elseif f === setfield!
        report_setfield!!(analyzer, sv, argtypes, ret) && return true
    # elseif f === setglobal!
    #     report_setglobal!!(analyzer, sv, argtypes, ret) && return true
    end
    return false
end

function report_getfield!(analyzer::JETAnalyzer, sv::InferenceState, argtypes::Argtypes, @nospecialize(ret))
    if ret === Any
        report_getglobal!(analyzer, sv, argtypes) && return true
    elseif ret === Bottom
        @static if isdefinedglobal(Core, :TypeEgal)
            is_type_kind_getproperty_fallback(sv, argtypes) && return true
        end
        report_fieldaccess!(analyzer, sv, getfield, argtypes) && return true
    end
    return false
end

@static if isdefinedglobal(Core, :TypeEgal)
# `Type{T}` types are kinds of their own since Julia 1.14, on which Base keeps property
# access working with `getproperty` methods that fall back to `getfield`. These methods also
# match a receiver that is only known to be some type object, as in `T.a` guarded by
# `T isa Union`, for which the fallback is unreachable, which inference cannot prove.
# The method for `Type` likewise matches a receiver of an unknown type, as in `@atomic x.a`,
# and since JuliaLang/julia#66060 its fallback is inferred to throw if no type object has the
# field.
function is_type_kind_getproperty_fallback(sv::InferenceState, argtypes::Argtypes)
    def = sv.linfo.def
    def isa Method && def.name === :getproperty && def.module === Base || return false
    isempty(argtypes) && return false
    obj = argtypes[1]
    obj isa Const && return false
    typ = widenconst(obj)
    return typ === Core.TypeEq || typ === Core.TypeEgal || typ === Type
end
end

report_getglobal!(analyzer::JETAnalyzer, sv::InferenceState, argtypes::Argtypes, @nospecialize(ret)) =
    ret === Any && report_getglobal!(analyzer, sv, argtypes)
function report_getglobal!(analyzer::JETAnalyzer, sv::InferenceState, argtypes::Argtypes)
    2 ≤ length(argtypes) ≤ 3 || return false
    gr = @something constant_globalref(argtypes) return false
    if Base.invoke_in_world(CC.get_inference_world(analyzer), isdefinedglobal, gr.mod, gr.name)
        return false
    end
    add_new_report!(analyzer, sv.result, UndefVarErrorReport(sv, gr, false))
    return true
end

function constant_globalref(argtypes::Vector{Any})
    length(argtypes) ≥ 2 || return nothing
    mod = argtypes[1]
    isa(mod, Const) || return nothing
    mod = mod.val
    isa(mod, Module) || return nothing
    sym = argtypes[2]
    isa(sym, Const) || return nothing
    sym = sym.val
    isa(sym, Symbol) || return nothing
    return GlobalRef(mod, sym)
end

function report_setfield!!(analyzer::JETAnalyzer, sv::InferenceState, argtypes::Argtypes, @nospecialize(ret))
    if ret === Bottom
        report_fieldaccess!(analyzer, sv, setfield!, argtypes) && return true
    end
    return false
end

function report_fieldtype!(analyzer::JETAnalyzer, sv::InferenceState, argtypes::Argtypes, @nospecialize(ret))
    ret === Bottom || return false
    2 ≤ length(argtypes) ≤ 3 || return false
    length(argtypes) == 3 && widenconst(argtypes[3]) !== Bool && return false
    typ, _, _, istype = instanceof_tfunc(argtypes[1], false)
    istype || return false
    typ = Base.unwrap_unionall(typ)
    typ isa DataType && !isabstracttype(typ) || return false
    return report_missing_field!(analyzer, sv, fieldtype, typ, argtypes[2])
end

@static if isdefinedglobal(CC, :type_parameter) # JuliaLang/julia#61915
using .CC: type_parameter
else
type_parameter(@nospecialize t) = (t::DataType).parameters[1]
end

const MODULE_SETFIELD_MSG = "cannot assign variables in other modules"
const DIVIDE_ERROR_MSG = sprint(showerror, DivideError())
@nospecs type_error_msg(f, expected, actual) =
    lazy"TypeError: in $f, expected $expected, got a value of type $actual"
function field_error_msg(@nospecialize(typ), name::Symbol)
    typ = typ::Union{UnionAll,DataType}
    flds = join(map(n->"`$n`", fieldnames(typ)), ", ")
    if typ <: Tuple
        typ = Tuple # reproduce base error message
    end
    typ = Base.unwrap_unionall(typ)::DataType
    tname = string(typ.name.wrapper)
    if isempty(flds)
        return lazy"FieldError: type $tname has no field `$name`; $tname has no fields at all."
    end
    return lazy"FieldError: type $tname has no field `$name`, available fields: $flds"
end
function bounds_error_msg(@nospecialize(typ), name::Int)
    return lazy"BoundsError: attempt to access $typ at index [$name]"
end

function fieldaccess_object_type(@nospecialize obj)
    if obj isa Const
        typ = typeof(obj.val)
    else
        typ = Base.unwrap_unionall(widenconst(obj))
        if CC.isType(typ)
            # Unless `typ` pins down the type object (`isconstType`), its value may be another
            # representation of the same type, e.g. a `UnionAll` equal to a `DataType` on
            # Julia 1.14+, so the fields of the value are unknown.
            CC.isconstType(typ) || return nothing
            typ = typeof(type_parameter(typ))
        end
    end
    typ isa DataType && !isabstracttype(typ) || return nothing
    return typ
end

function valid_field_order(@nospecialize(order), loading::Bool)
    order isa Const && order.val isa Symbol || return false
    return CC.get_atomic_order(order.val, loading, !loading) !== CC.MEMORY_ORDER_INVALID
end

maybe_checked_load(@nospecialize boundscheck) =
    widenconst(boundscheck) === Bool && boundscheck !== Const(false)

function report_fieldaccess!(analyzer::JETAnalyzer, sv::InferenceState, @nospecialize(f), argtypes::Argtypes)
    issetfield! = f === setfield!
    nargs = length(argtypes)
    # Invalid or unknown ordering can fail before field lookup. An unchecked load
    # (`boundscheck=false`) also cannot be diagnosed, even when native inference returns
    # `Bottom`: the compiler assumes it does not throw, even for a missing field name, so it
    # is undefined behavior rather than a `FieldError` or `BoundsError`. A non-constant
    # `boundscheck`, as passed by `getindex(::Tuple, ::Int)`, is checked by default.
    if issetfield!
        3 ≤ nargs ≤ 4 || return false
        nargs == 4 && !valid_field_order(argtypes[4], #=loading=#false) && return false
    else
        2 ≤ nargs ≤ 4 || return false
        if nargs == 3
            (valid_field_order(argtypes[3], #=loading=#true) || maybe_checked_load(argtypes[3])) || return false
        elseif nargs == 4
            (valid_field_order(argtypes[3], #=loading=#true) && maybe_checked_load(argtypes[4])) || return false
        end
    end

    obj, name = argtypes[1], argtypes[2]
    typ = @something fieldaccess_object_type(obj) return false
    if issetfield! && !ismutabletype(typ)
        msg = lazy"setfield!: immutable struct of type $typ cannot be changed"
        add_new_report!(analyzer, sv.result, BuiltinErrorReport(sv, setfield!, msg))
        return true
    end
    if typ === Module
        if issetfield!
            report = BuiltinErrorReport(sv, setfield!, MODULE_SETFIELD_MSG)
            add_new_report!(analyzer, sv.result, report)
            return true
        end
        nametyp = widenconst(name)
        if !hasintersect(nametyp, Symbol)
            msg = type_error_msg(getglobal, Symbol, nametyp)
            add_new_report!(analyzer, sv.result, BuiltinErrorReport(sv, getglobal, msg))
            return true
        end
        return false
    end
    return report_missing_field!(analyzer, sv, f, typ, name)
end

function report_missing_field!(analyzer::JETAnalyzer, sv::InferenceState,
    @nospecialize(f), @nospecialize(typ::DataType), @nospecialize(name))
    name isa Const || return false
    namev = name.val
    namev isa Union{Symbol,Int} || return false
    nf = @something CC.fieldcount_noerror(typ) return false
    if namev isa Symbol
        # A NamedTuple can have a known field count without known field names.
        typ <: NamedTuple && !(typ.parameters[1] isa Tuple) && return false
        fidx = @something CC._getfield_fieldindex(typ, name) return false
        1 ≤ fidx ≤ nf && return false
        msg = field_error_msg(typ, namev)
    else
        1 ≤ namev ≤ nf && return false
        msg = bounds_error_msg(typ, namev)
    end
    add_new_report!(analyzer, sv.result, BuiltinErrorReport(sv, f, msg))
    return true
end

function is_division_func(@nospecialize f)
    return (f === Intrinsics.checked_sdiv_int ||
            f === Intrinsics.checked_srem_int ||
            f === Intrinsics.checked_udiv_int ||
            f === Intrinsics.checked_urem_int ||
            f === Intrinsics.sdiv_int ||
            f === Intrinsics.srem_int ||
            f === Intrinsics.udiv_int ||
            f === Intrinsics.urem_int)
end

# TODO this check might be better in its own report pass, say `NumericalPass`
function report_divide_error!(analyzer::JETAnalyzer, sv::InferenceState, @nospecialize(f), argtypes::Argtypes)
    a = argtypes[2]
    t = widenconst(a)
    if isprimitivetype(t) && t <: Number
        if isa(a, Const) && a.val === zero(t)
            report = BuiltinErrorReport(sv, f, DIVIDE_ERROR_MSG)
            add_new_report!(analyzer, sv.result, report)
            return true
        end
    end
    return false
end

@static if isdefinedglobal(Core, :task_result_type)
const TASK_FETCH_BODY_METHOD = let method = which(fetch, Tuple{Task})
    # With keyword arguments, the assertion lives in the generated body method.
    isempty(Base.kwarg_decl(method)) ? method : only(methods(Base.bodyfunction(method)))
end

# `fetch(t::Task)` asserts the task result against `Core.task_result_type(t)`, which is
# `Union{}` when the task body always throws. The failed task makes the preceding `wait(t)`
# throw, so the assertion is unreachable, which inference cannot prove.
function is_bottom_task_result_assertion(sv::InferenceState, @nospecialize(f), argtypes::Argtypes)
    f === typeassert && length(argtypes) == 2 || return false
    CC.singleton_type(argtypes[2]) === Bottom || return false
    sv.linfo.def === TASK_FETCH_BODY_METHOD || return false
    stmt = sv.src.code[sv.currpc]
    isexpr(stmt, :(=)) && (stmt = stmt.args[2])
    isexpr(stmt, :call) && length(stmt.args) == 3 || return false
    typ = stmt.args[3]
    typ isa SSAValue || return false
    typdef = sv.src.code[typ.id]
    isexpr(typdef, :call) || return false
    callee = CC.argextype(typdef.args[1], sv.src, sv.sptypes)
    return CC.singleton_type(callee) === Core.task_result_type
end
end

function handle_invalid_builtins!(analyzer::JETAnalyzer, sv::InferenceState,
    @nospecialize(f), argtypes::Argtypes, @nospecialize(ret))
    @static if isdefinedglobal(Core, :task_result_type)
        ret === Bottom && is_bottom_task_result_assertion(sv, f, argtypes) && return false
    end
    # we don't bail out using `basic_filter` here because the native tfuncs are already very permissive
    if ret === Bottom
        msg = GENERAL_BUILTIN_ERROR_MSG
        report = BuiltinErrorReport(sv, f, msg)
        add_new_report!(analyzer, sv.result, report)
        return true
    end
    return false
end

function _report_builtin_error_sound!(analyzer::JETAnalyzer, sv::InferenceState, @nospecialize(f), argtypes::Argtypes, @nospecialize(rt))
    @static if isdefinedglobal(Core, :declare_global)
        # `Core.declare_global` is either concretely executed, in which case any failure has
        # already been reported by `ConcreteInterpreter`, or materialized as a weak
        # declaration, which cannot fail.
        f === Core.declare_global && isconcretized(analyzer, sv) && return false
    end
    @static if isdefinedglobal(Core, :define_method)
        # Method definitions are always concretized, and `ConcreteInterpreter` has already
        # reported any failure.
        f === Core.define_method && isconcretized(analyzer, sv) && return false
    end
    if isa(f, IntrinsicFunction)
        nothrow = CC.intrinsic_nothrow(f, argtypes)
    else
        nothrow = CC.builtin_nothrow(CC.typeinf_lattice(analyzer), f, argtypes, rt)
    end
    nothrow && return false
    add_new_report!(analyzer, sv.result, UnsoundBuiltinErrorReport(sv, f, argtypes))
    return true
end

# entries
# =======

# the entry constructor
function JETAnalyzer(world::UInt = Base.get_world_counter();
                     mode::Symbol = :basic,
                     __cache_hash__::Any = nothing,
                     jetconfigs...)
    jetconfigs = kwargs_dict(jetconfigs)
    validate_configs(JET_ANALYZER_VALID_CONFIGURATIONS, jetconfigs)
    # Enable the `assume_bindings_static` option to terminate analysis a bit earlier when
    # there are undefined bindings detected. Note that this option will cause inference
    # cache inconsistency until JuliaLang/julia#40399 is merged. But the analysis cache of
    # JETAnalyzer has the same problem already anyway, so enabling this option does not
    # make the situation worse.
    inf_params = InferenceParams(;
        aggressive_constant_propagation = true,
        assume_bindings_static = true)
    state = AnalyzerState(world; inf_params)
    config = JETAnalyzerConfig(; jetconfigs...)
    method_table = CachedMethodTable(OverlayMethodTable(state.world, JET_METHOD_TABLE))

    # Create the appropriate analyzer type based on mode
    if mode === :basic
        cache_key = compute_hash(state.inf_params, BasicJETAnalyzer, config, __cache_hash__)
        analysis_token = @lock JET_ANALYZER_CACHE_LOCK get!(AnalysisToken, JET_ANALYZER_CACHE, cache_key)
        return BasicJETAnalyzer(state, analysis_token, method_table, config)
    elseif mode === :sound
        cache_key = compute_hash(state.inf_params, SoundJETAnalyzer, config, __cache_hash__)
        analysis_token = @lock JET_ANALYZER_CACHE_LOCK get!(AnalysisToken, JET_ANALYZER_CACHE, cache_key)
        return SoundJETAnalyzer(state, analysis_token, method_table, config)
    elseif mode === :typo
        cache_key = compute_hash(state.inf_params, TypoJETAnalyzer, config, __cache_hash__)
        analysis_token = @lock JET_ANALYZER_CACHE_LOCK get!(AnalysisToken, JET_ANALYZER_CACHE, cache_key)
        return TypoJETAnalyzer(state, analysis_token, method_table, config)
    else
        throw(JETConfigError("`mode` configuration should be either of `:basic`, `:sound` or `:typo`", :mode, mode))
    end
end

const JET_ANALYZER_CONFIGURATIONS = Set{Symbol}((
    :mode, :ignore_missing_comparison, :ignore_throws, :__cache_hash__))
const JET_ANALYZER_VALID_CONFIGURATIONS =
    GENERAL_CONFIGURATIONS ∪ JET_ANALYZER_CONFIGURATIONS

JETInterface.valid_configurations(::JETAnalyzer) = JET_ANALYZER_VALID_CONFIGURATIONS

# interactive
# -----------

"""
    report_call(f, [types]; jetconfigs...) -> JETCallResult
    report_call(tt::Type{<:Tuple}; jetconfigs...) -> JETCallResult
    report_call(mi::Core.MethodInstance; jetconfigs...) -> JETCallResult

Analyzes a function call with the given type signature and returns a
[`JETCallResult`](@ref) containing the detected type-level problems.

The [general configurations](@ref general-configurations) and
[error-analysis-specific configurations](@ref jetanalysis-config) can be
supplied as keyword arguments.

See [the documentation of the error analysis](@ref jetanalysis) for details.
"""
function report_call(args...; jetconfigs...)
    analyzer = JETAnalyzer(; jetconfigs...)
    return analyze_and_report_call!(analyzer, args...; jetconfigs...)
end

"""
    @report_call [jetconfigs...] f(args...)

Evaluates the function and its arguments, determines their types, and calls
[`report_call`](@ref) with the resulting function and argument-type signature.
This macro works similarly to the `@code_typed` macro.

The [general configurations](@ref general-configurations) and
[error-analysis-specific configurations](@ref jetanalysis-config) can be
supplied as optional leading configuration arguments.
"""
macro report_call(ex0...)
    return InteractiveUtils.gen_call_with_extracted_types_and_kwargs(__module__, :report_call, ex0)
end

# Test.jl integration
# -------------------

"""
    @test_call [jetconfigs...] [broken=false] [skip=false] f(args...)

Runs [`@report_call jetconfigs... f(args...)`](@ref @report_call) and records
its result in the current test set. It records a `Test.Pass` when the call is
free from detectable problems, a `JET.JETTestFailure` (a `Test.Result` that is
tallied as a failure) when problems are detected, and a `Test.Error` when
analysis throws an unexpected error. A `JETTestFailure` displays an abstract
call stack for each reported problem.
```julia-repl
julia> @test_call sincos(10)
Test Passed
  Expression: #= none:1 =# JET.@test_call sincos(10)
```

As with [`@report_call`](@ref), the [general configurations](@ref general-configurations)
and [error-analysis-specific configurations](@ref jetanalysis-config) can be
supplied as optional leading configuration arguments:
```julia-repl
julia> cond = false

julia> function f(n)
           # `cond` is untyped, and will be reported by the sound analysis pass,
           # while JET's default analysis pass will ignore it
           if cond
               return n
           else
               return -n
           end
       end;

julia> @test_call f(10)
Test Passed
  Expression: #= none:1 =# JET.@test_call f(10)

julia> @test_call mode=:sound f(10)
JET-test failed at none:1
  Expression: #= none:1 =# JET.@test_call mode = :sound f(10)
  ═════ 1 possible error found ═════
  ┌ f(n::Int64) @ Main ./none:2
  │ non-boolean `Any` may be used in boolean context: goto %5 if not cond
  └──────────────────────────────────────────────────────────────────────

ERROR: There was an error during testing
```

`@test_call` integrates with the unit-testing infrastructure of the
[`Test` standard library](https://docs.julialang.org/en/v1/stdlib/Test/).
Its result is included in the enclosing `@testset` summary, and it supports
`skip` and `broken` annotations like the `@test` macro:
```julia-repl
julia> using JET, Test

# Julia can't propagate the type constraint `ref[]::Number` to `sin(ref[])`,
# so JET reports a possible `MethodError`.
julia> f(ref) = isa(ref[], Number) ? sin(ref[]) : nothing;

# Extracting `ref[]` into a local variable `x` makes the call type-stable.
julia> g(ref) = (x = ref[]; isa(x, Number) ? sin(x) : nothing);

julia> @testset "check errors" begin
           ref = Ref{Union{Nothing,Int}}(0)
           @test_call f(ref)             # fail
           @test_call g(ref)             # pass
           @test_call broken=true f(ref) # broken; does not fail the test set
       end
check errors: JET-test failed at REPL[21]:3
  Expression: #= REPL[21]:3 =# JET.@test_call f(ref)
  ═════ 1 possible error found ═════
  ┌ f(ref::Base.RefValue{Union{Nothing, Int64}}) @ Main ./REPL[19]:1
  │ no matching method found `sin(::Nothing)` (1/2 union split): sin((ref::Base.RefValue{Union{Nothing, Int64}})[]::Union{Nothing, Int64})
  └───────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────────

Test Summary: | Pass  Fail  Broken  Total  Time
check errors  |    1     1       1      3  0.2s
ERROR: Some tests did not pass: 1 passed, 1 failed, 0 errored, 1 broken.
```
"""
macro test_call(ex0...)
    return call_test_ex(:report_call, Symbol("@test_call"), ex0, __module__, __source__)
end

"""
    test_call(f, [types]; broken::Bool = false, skip::Bool = false, jetconfigs...)
    test_call(tt::Type{<:Tuple}; broken::Bool = false, skip::Bool = false, jetconfigs...)

Runs [`report_call`](@ref) on a function call with the given type signature and
tests that it is free from problems that `report_call` can detect. It behaves
like [`@test_call`](@ref), but accepts a type signature rather than a call
expression.
"""
function test_call(args...; jetconfigs...)
    return func_test(report_call, :test_call, args...; jetconfigs...)
end

# top-level
# ---------

"""
    report_file(file::AbstractString; jetconfigs...) -> JETToplevelResult

Analyzes `file` and returns a [`JETToplevelResult`](@ref) containing the
detected type-level problems.

The [general configurations](@ref general-configurations) and
[error-analysis-specific configurations](@ref jetanalysis-config) can be
supplied as keyword arguments.

!!! tip
    When no files that call your package's functions are available,
    [the `analyze_from_definitions` option](@ref toplevel-config) can be useful
    because it lets JET analyze methods from their declared signatures.
    For example, JET can analyze itself this way:
    ```julia-repl
    # From the root directory of JET.jl
    julia> report_file("src/JET.jl";
                       analyze_from_definitions = true)
    ```
    See also [`report_package`](@ref).

!!! note
    This function enables `toplevel_logger` at the default logging level.
    You can override or disable it explicitly:
    ```julia
    report_file(args...;
                toplevel_logger = nothing, # suppress the toplevel logger
                jetconfigs...) # other configurations
    ```
    See [JET's top-level analysis configurations](@ref toplevel-config) for more details.
"""
function report_file(args...; jetconfigs...)
    interp = JETConcreteInterpreter(JETAnalyzer(; jetconfigs...))
    return analyze_and_report_file!(interp, args...; jetconfigs...)
end

"""
    test_file(file::AbstractString; broken::Bool = false, skip::Bool = false, jetconfigs...)

Runs [`report_file`](@ref) and tests that there are no problems detected.

As with [`report_file`](@ref), the [general configurations](@ref general-configurations)
and [error-analysis-specific configurations](@ref jetanalysis-config) can be supplied as
keyword arguments.

Like [`@test_call`](@ref), `test_file` integrates with the
[`Test` standard library](https://docs.julialang.org/en/v1/stdlib/Test/).
See [`@test_call`](@ref) for details.
"""
function test_file(args...; jetconfigs...)
    return func_test(report_file, :test_file, args...; jetconfigs...)
end

"""
    report_package(package::Module; jetconfigs...) -> JETToplevelResult

Analyzes `package` and returns a [`JETToplevelResult`](@ref) containing the
detected type-level problems.

This function uses [Revise.jl](https://github.com/timholy/Revise.jl) to collect method
signatures defined in the package and analyzes each method from its signature. This
allows JET to analyze a package without requiring top-level call sites or usage examples.

The analysis is incremental. When the same package is analyzed multiple times,
changes that Revise can handle are reflected in the results, while unaffected
results from the initial analysis are reused. Subsequent analyses therefore
often finish quickly, depending on the extent of invalidation.

The [general configurations](@ref general-configurations) and
[`JETAnalyzer`-specific configurations](@ref jetanalysis-config) can be
supplied as keyword arguments. Supplied values override the defaults below:
- `ignore_missing_comparison = true`: JET widens any inferred call result that
  is exactly `Union{Bool,Missing}` to `Any`. This reduces noise because
  `report_package` often begins analysis with imprecise argument types. Disable
  this configuration when the package intentionally handles `missing`, because
  it can hide errors that may occur at runtime.
- `ignore_throws = true`: JET does not report errors from `throw` calls or
  exceptions that may propagate to callers. Package-level definitions often
  include intentional error-throwing interface functions, such as
  `@noinline interface_func(::T) = error("Interface not implemented")`, that do
  not indicate actual problems. Disable this configuration to analyze exception
  handling in the package.

!!! tip "About `target_modules` configuration"
    One of the most common issues of this analysis is that the results of `report_package(pkg)`
    can be overwhelmed by errors within `pkg`'s dependency packages.
    In such cases, use the [`target_modules` configuration](@ref result-config)
    to retain errors occurring in `pkg` or its submodules. Specifying the
    parent module includes its submodules automatically:
    ```julia
    julia> report_package(JET)
    [toplevel-info] Analyzing top-level definition (progress: 815/815)
    [toplevel-info] Analyzed all top-level definitions (all: 815 | analyzed: 815 | cached: 0 | took: 49.129 sec)
    ═════ 104 possible errors found ═════
    ... # Many type instabilities in Base Compiler are reported

    julia> report_package(JET; target_modules=(JET,))
    [toplevel-info] Skipped analysis for cached definition (815/815)
    [toplevel-info] Analyzed all top-level definitions (all: 815 | analyzed: 0 | cached: 815 | took: 0.119 sec)
    ═════ 2 possible errors found ═════
    ...
    ```
"""
function report_package(pkgmod::Module;
                        ignore_missing_comparison::Bool=true,
                        ignore_throws::Bool=true,
                        jetconfigs...)
    analyzer = JETAnalyzer(; ignore_missing_comparison, ignore_throws, jetconfigs...)
    return analyze_and_report_package!(analyzer, pkgmod; jetconfigs...)
end

"""
    test_package(package::Module;
                 broken::Bool = false, skip::Bool = false,
                 toplevel_logger = nothing, jetconfigs...)

Runs [`report_package`](@ref) and tests that there are no problems detected.

As with [`report_package`](@ref), the [general configurations](@ref general-configurations)
and [error-analysis-specific configurations](@ref jetanalysis-config) can be supplied as
keyword arguments.

Like [`@test_call`](@ref), `test_package` integrates with the
[`Test` standard library](https://docs.julialang.org/en/v1/stdlib/Test/).
See [`@test_call`](@ref) for details.

```julia-repl
julia> using Example

julia> @testset "test_package" begin
           test_package(Example; toplevel_logger=nothing)
       end;
Test Summary: | Pass  Total  Time
test_package  |    1      1  0.0s
```
"""
function test_package(args...; toplevel_logger=nothing, jetconfigs...)
    return func_test(report_package, :test_package, args...; toplevel_logger, jetconfigs...)
end

"""
    report_text(text::AbstractString; jetconfigs...) -> JETToplevelResult
    report_text(text::AbstractString, filename::AbstractString;
                jetconfigs...) -> JETToplevelResult

Analyzes the top-level code in `text` and returns a
[`JETToplevelResult`](@ref) containing the detected type-level problems.
"""
function report_text(args...; jetconfigs...)
    interp = JETConcreteInterpreter(JETAnalyzer(; jetconfigs...))
    return analyze_and_report_text!(interp, args...; jetconfigs...)
end

"""
    test_text(text::AbstractString;
              broken::Bool = false, skip::Bool = false, jetconfigs...)
    test_text(text::AbstractString, filename::AbstractString;
              broken::Bool = false, skip::Bool = false, jetconfigs...)

Runs [`report_text`](@ref) and tests that there are no problems detected.

As with [`report_text`](@ref), the [general configurations](@ref general-configurations) and
[error-analysis-specific configurations](@ref jetanalysis-config) can be supplied as
keyword arguments.

Like [`@test_call`](@ref), `test_text` integrates with the
[`Test` standard library](https://docs.julialang.org/en/v1/stdlib/Test/).
See [`@test_call`](@ref) for details.
"""
function test_text(args...; jetconfigs...)
    return func_test(report_text, :test_text, args...; jetconfigs...)
end
