# InferenceErrorReport
# ====================

# abstract stack trace
# --------------------

"""
    Signature

Represents the expression signature associated with an error point.

- `_sig::Vector{Any}`: components used to render the expression
- `tt::Union{Type,Nothing}`: the call tuple type, when available

Equality compares only the elements of `_sig`, using `===`, and ignores `tt`.
Hashing likewise uses only `_sig`. [`print_signature`](@ref) renders a
`Signature` for display.
"""
struct Signature
    _sig::Vector{Any}
    tt::Union{Type,Nothing}
end

# define equality functions that avoid dynamic dispatches
function Base.:(==)(sig1::Signature, sig2::Signature)
    sig1 = sig1._sig
    sig2 = sig2._sig
    length(sig1) == length(sig2) || return false
    for (a1, a2) in zip(sig1, sig2)
        a1 === a2 || return false
    end
    return true
end
function Base.hash(sig::Signature, h::UInt)
    for a in sig._sig
        h = @invoke hash(a::Any, h::UInt)
    end
    return h
end
Base.iterate(sig::Signature, state...) = iterate(sig._sig, state...)
Base.getindex(sig::Signature, args...) = getindex(sig._sig, args...)
Base.setindex!(sig::Signature, args...) = setindex!(sig._sig, args...)
Base.lastindex(sig::Signature, args...) = lastindex(sig._sig, args...)

"""
    VirtualFrame

Stack information representing a virtual execution context:

- `file::Symbol`: the source file containing the execution context
- `line::Int`: the source line containing the execution context
- `span::Union{Nothing,SourceSpan}`: the byte column and the byte range of the code of the
  context (see [`SourceSpan`](@ref)), or `nothing` if unavailable
- `linfo::MethodInstance`: the `MethodInstance` containing the context
- `pc::Int`: the index of the statement containing the context in the code analyzed for
  `linfo`, or `0` if the context is not a statement, e.g. the definition of `linfo`

`span` is available for code lowered by JuliaLowering from source text,
which Julia 1.14 and later do, except within the expansion of a macro that takes `Expr`s.

This type is similar to `Base.StackTraces.StackFrame`, but its context is
collected during abstract interpretation rather than runtime execution.
"""
@withmixedhash struct VirtualFrame
    file::Symbol
    line::Int
    span::Union{Nothing,SourceSpan}
    linfo::MethodInstance
    pc::Int
end
VirtualFrame(file::Symbol, line::Integer, linfo::MethodInstance, pc::Integer) =
    VirtualFrame(file, line, nothing, linfo, pc)

"""
    VirtualStackTrace

A vector of [`VirtualFrame`](@ref)s ordered from the analysis entry point to the
error point. The first element represents the entry frame, and the last element
represents the frame where the error was detected.
"""
const VirtualStackTrace = Vector{VirtualFrame}

const INFERENCE_ERROR_REPORT_FIELD_DECLS = [
    :(vst::VirtualStackTrace),
    :(sig::Signature),
]

# get location information at the given program counter (or a current counter if not specified)
function get_virtual_frame(state::StateAtPC)
    lin, span = get_lin_span(state)
    return VirtualFrame(lin.file, lin.line, span, get_linfo(first(state)), last(state))
end
get_virtual_frame(sv::InferenceState) = get_virtual_frame((sv, get_currpc(sv)))
get_virtual_frame(caller::InferenceResult) = get_virtual_frame(get_linfo(caller))
function get_virtual_frame(linfo::MethodInstance)
    file, line = get_file_line(linfo)
    return VirtualFrame(file, line, linfo, 0)
end

function get_file_line(linfo::MethodInstance)
    def = linfo.def
    isa(def, Method) && return def.file, Int(def.line)
    # top-level
    # XXX this is very hacky, remove me
    src = linfo.cache.inferred::CodeInfo
    lin = _get_lin(linfo, src, 1)
    return lin.file, Int(lin.line)
end

# signature
# ---------

@inline get_sig(s::StateAtPC, @nospecialize(x=get_stmt(s))) = Signature(get_sig_nowrap(s, x)...)
get_sig(sv::InferenceState) = get_sig((sv, get_currpc(sv)))

get_sig(mi::MethodInstance) = Signature(Any[mi], mi.specTypes::Type)
get_sig(caller::InferenceResult) = get_sig(get_linfo(caller))

const HandleSigRT = Tuple{Vector{Any}, Union{Type,Nothing}}   # the return type of `handle_sig!`
get_sig_nowrap(s::StateAtPC, @nospecialize(stmt)) = handle_sig!([], s, stmt)::HandleSigRT

# Optimized IR refers to a global by the `Core.BindingPartition` it reads
@static if isdefined(Base, :partition_owner) # JuliaLang/julia#62452
    partition_globalref(@nospecialize x) = x isa Core.BindingPartition ? Base.partition_owner(x).globalref : x
else
    partition_globalref(@nospecialize x) = x
end

function handle_sig!(sig::Vector{Any}, s::StateAtPC, expr::Expr)
    head = expr.head
    sig, tt = if head === :call
        handle_sig_call!(sig, s, expr)
    elseif head === :invoke
        handle_sig_invoke!(sig, s, expr)
    elseif head === :(=)
        handle_sig_assignment!(sig, s, expr)
    elseif head === :static_parameter
        handle_sig_static_parameter!(sig, s, expr)
    else
        push!(sig, expr)
        sig, nothing
    end
    return sig, tt
end

function handle_sig_call!(sig::Vector{Any}, s::StateAtPC, expr::Expr)
    function splitlast!(list::Vector{Any})
        last = pop!(list)
        return list, last
    end

    f_ssa = f = partition_globalref(first(expr.args))
    if f isa SSAValue
        f_ssa = partition_globalref(get_stmt((s[1], f.id)))
    end
    args = Any[partition_globalref(expr.args[i]) for i = 2:length(expr.args)]
    splat = false
    if isa(f_ssa, GlobalRef)
        handle_sig_binop!(sig, s, f_ssa, args) && return splitlast!(sig)
        handle_sig_getproperty!(sig, s, f_ssa, args) && return splitlast!(sig)
        handle_sig_setproperty!!(sig, s, f_ssa, args) && return splitlast!(sig)
        handle_sig_getindex!(sig, s, f_ssa, args) && return splitlast!(sig)
        handle_sig_setindex!!(sig, s, f_ssa, args) && return splitlast!(sig)
        handle_sig_const_apply_type!(sig, s, f_ssa, args) && return splitlast!(sig)
        if issplat(f_ssa, args)
            f = args[2]
            args = args[3:end]
            splat = true
        end
    end
    sig, tt = handle_sig_call!(sig, s, f, args, #=splat=#splat)
    return sig, tt
end

# create a type-annotated signature for `([sig of ex]::T)`
macro annotate_if_active(sig, ex)
    sig, ex = esc(sig), esc(ex)
    return quote
        push!($sig, IgnoreMarker())
        i = length($sig)
        $ex
        if last($sig) !== Union{}
            $sig[i] = AnnotationMaker(true)
            push!($sig, AnnotationMaker(false))
        else
            push!($sig, IgnoreMarker())
        end
        $sig
    end
end

function handle_sig_binop!(sig::Vector{Any}, s::StateAtPC, f::GlobalRef, args::Vector{Any})
    (Base.isbinaryoperator(f.name) && length(args) == 2) || return false
    @annotate_if_active sig begin
        handle_sig!(sig, s, args[1])
        t1 = typeof_arg(s, args[1])
        push!(sig, ' ', String(f.name), ' ')
        handle_sig!(sig, s, args[2])
        t2 = typeof_arg(s, args[2])
    end
    push!(sig, safewidenconst(get_ssavaluetype(s)))
    push!(sig, Tuple{typeof_arg(s, f), t1, t2})
    return true
end

function handle_sig_getproperty!(sig::Vector{Any}, s::StateAtPC, f::GlobalRef, args::Vector{Any})
    f.name === :getproperty || return false
    length(args) == 2 || return false
    sym = args[2]
    isa(sym, QuoteNode) || return false
    val = sym.value
    isa(val, Symbol) || return false
    @annotate_if_active sig handle_sig!(sig, s, args[1])
    push!(sig, '.')
    push!(sig, String(val))
    push!(sig, safewidenconst(get_ssavaluetype(s)))
    push!(sig, Tuple{typeof_arg(s, f), typeof_arg(s, args[1]), Symbol})
    return true
end

function handle_sig_setproperty!!(sig::Vector{Any}, s::StateAtPC, f::GlobalRef, args::Vector{Any})
    f.name === :setproperty! || return false
    length(args) == 3 || return false
    sym = args[2]
    isa(sym, QuoteNode) || return false
    val = sym.value
    isa(val, Symbol) || return false
    @annotate_if_active sig begin
        @annotate_if_active sig handle_sig!(sig, s, args[1])
        push!(sig, '.')
        push!(sig, String(val))
        push!(sig, " = ")
        handle_sig!(sig, s, args[3])
        push!(sig, safewidenconst(get_ssavaluetype(s)))
    end
    push!(sig, Tuple{typeof_arg(s, f), typeof_arg(s, args[1]), Symbol, typeof_arg(s, args[3])})
    return true
end

function handle_sig_getindex!(sig::Vector{Any}, s::StateAtPC, f::GlobalRef, args::Vector{Any})
    f.name === :getindex || return false
    length(args) ≥ 1 || return false
    @annotate_if_active sig handle_sig!(sig, s, args[1])
    push!(sig, '[')
    na = length(args)
    for i = 2:na
        handle_sig!(sig, s, args[i])
        i == na || push!(sig, ", ")
    end
    push!(sig, ']')
    push!(sig, safewidenconst(get_ssavaluetype(s)))
    push!(sig, Tuple{typeof_arg(s, f), [typeof_arg(s, arg) for arg in args]...})
    return true
end

function handle_sig_setindex!!(sig::Vector{Any}, s::StateAtPC, f::GlobalRef, args::Vector{Any})
    f.name === :setindex! || return false
    length(args) ≥ 2 || return false
    @annotate_if_active sig begin
        @annotate_if_active sig handle_sig!(sig, s, args[1])
        push!(sig, '[')
        na = length(args)
        for i = 3:na
            handle_sig!(sig, s, args[i])
            i == na || push!(sig, ", ")
        end
        push!(sig, ']')
        push!(sig, " = ")
        handle_sig!(sig, s, args[2])
        push!(sig, safewidenconst(get_ssavaluetype(s)))
    end
    push!(sig, Tuple{typeof_arg(s, f), [typeof_arg(s, arg) for arg in args]...})
    return true
end

function handle_sig_const_apply_type!(sig::Vector{Any}, s::StateAtPC, f::GlobalRef, args::Vector{Any})
    f.name === :apply_type || return false
    typ = get_ssavaluetype(s)
    isa(typ, Const) || return false
    push!(sig, ApplyTypeResult(typ.val))
    push!(sig, Tuple{typeof_arg(s, f), [typeof_arg(s, arg) for arg in args]...})
    return true
end

function issplat(f::GlobalRef, args::Vector{Any})
    f.name === :_apply_iterate || return false
    itf = first(args)
    isa(itf, GlobalRef) || return false
    return itf.name === :iterate
end

function handle_sig_call!(sig::Vector{Any}, s::StateAtPC, @nospecialize(f), args::Vector{Any},
    splat::Bool = false)
    handle_sig!(sig, s, f)
    push!(sig, '(')
    typs = Any[typeof_arg(s, f)]
    nargs = length(args)
    for (i, arg) in enumerate(args)
        push!(typs, typeof_arg(s, arg))
        handle_sig!(sig, s, arg)
        if i ≠ nargs
            push!(sig, ", ")
        else
            splat && push!(sig, "...")
        end

    end
    push!(sig, ')')
    push!(sig, safewidenconst(get_ssavaluetype(s)))
    return sig, Tuple{typs...}
end

function handle_sig_invoke!(sig::Vector{Any}, s::StateAtPC, expr::Expr)
    f = partition_globalref(expr.args[2])
    args = Any[partition_globalref(expr.args[i]) for i = 3:length(expr.args)]
    sig, tt = handle_sig_call!(sig, s, f, args)
    return sig, tt
end

function handle_sig_assignment!(sig::Vector{Any}, s::StateAtPC, expr::Expr)
    sv = first(s)
    if isa(sv, InferenceState)
        lhs = first(expr.args)
        if isa(lhs, SlotNumber)
            name = get_slotname(sv, lhs)
            if name === Symbol("")
                pushfirst!(sig, "@_", lhs.id, " = ")
            else
                pushfirst!(sig, String(name), " = ")
            end
        end
    end
    return handle_sig!(sig, s, last(expr.args))::HandleSigRT
end

function handle_sig_static_parameter!(sig::Vector{Any}, s::StateAtPC, expr::Expr)
    i = first(expr.args)::Int
    sv = first(s)
    tv = sparam_typevar((get_linfo(sv).def::Method).sig::UnionAll, i)
    typ = widenconst(get_sparamtype(sv, i))
    push!(sig, String(tv.name), typ)
    return sig, nothing
end

function sparam_typevar(u::UnionAll, i::Int)
    while true
        i == 1 && break
        u = u.body::UnionAll
        i -= 1
    end
    return u.var
end

function handle_sig!(sig::Vector{Any}, (sv, _)::StateAtPC, ssa::SSAValue)
    newstate = (sv, ssa.id)
    if !(sv isa InferenceState)
        # when working on optimized IR, the SSA traverse could be really long because
        # of inlining, so just give up for such a case
        typ = safewidenconst(get_ssavaluetype(newstate))
        push!(sig, ssa, typ)
    else
        # XXX the same problem may happen for `InferenceState` too ?
        handle_sig!(sig, newstate, get_stmt(newstate))
    end
    return sig, nothing
end

function handle_sig!(sig::Vector{Any}, s::StateAtPC, slot::SlotNumber)
    sv = first(s)
    name = get_slotname(sv, slot)
    if istoplevelframe(sv)
        # this is a abstract global variable, form the global reference
        handle_sig!(sig, s, GlobalRef(sv.linfo.def::Module, name))
        return sig, nothing
    end
    if name === Symbol("")
        repr = slot # fallback if no explicit slotname
    else
        repr = String(name)
    end
    # we can use per-program counter type after inference
    typ = safewidenconst((sv isa InferenceState && CC.is_inferred(sv)) ?
        get_slottype(sv, slot) : get_slottype(s, slot))
    push!(sig, repr, typ)
    return sig, nothing
end

# NOTE `Argument` is introduced by optimization, and so we don't need to handle abstract global variable here
function handle_sig!(sig::Vector{Any}, (sv, _)::StateAtPC, arg::Argument)
    name = get_slotname(sv, arg.n)
    if name === Symbol("")
        repr = SlotNumber(arg.n) # fallback if no explicit slotname
    else
        repr = String(name)
    end
    typ = safewidenconst(get_slottype(sv, arg)) # after optimization we shouldn't use `get_slottype(::StateAtPC, ::Any)`
    push!(sig, repr, typ)
    return sig, nothing
end

function handle_sig!(sig::Vector{Any}, s::StateAtPC, gotoifnot::GotoIfNot)
    push!(sig, "goto ", SSAValue(gotoifnot.dest), " if not ")
    handle_sig!(sig, s, gotoifnot.cond)
    return sig, nothing
end

function handle_sig!(sig::Vector{Any}, s::StateAtPC, rn::ReturnNode)
    if is_unreachable(rn)
        push!(sig, "unreachable")
    else
        push!(sig, "return ")
        handle_sig!(sig, s, rn.val)
    end
    return sig, nothing
end
is_unreachable(@nospecialize(x)) = isa(x, ReturnNode) && !isdefined(x, :val)

function handle_sig!(sig::Vector{Any}, ::StateAtPC, qn::QuoteNode)
    v = qn.value
    if isa(v, Symbol)
        push!(sig, Repr(v))
        return sig, nothing
    end
    typ = typeof(v)
    push!(sig, qn, typ)
    return sig, nothing
end

# reprs
handle_sig!(sig::Vector{Any}, ::StateAtPC, x::Symbol) = (push!(sig, Repr(x)); return sig, nothing)
handle_sig!(sig::Vector{Any}, ::StateAtPC, x::String) = (push!(sig, Repr(x)); return sig, nothing)

# fallback: GlobalRef, literals...
handle_sig!(sig::Vector{Any}, ::StateAtPC, @nospecialize(x)) = (push!(sig, x); return sig, nothing)

function typeof_arg(s::State, @nospecialize(f))
    if isa(f, GlobalRef)
        # the analysis runs in JET's own world, which may predate the binding's definition
        world = analysis_world(s)
        Base.invoke_in_world(world, isdefinedglobal, f.mod, f.name) || return Any
        return Core.Typeof(Base.invoke_in_world(world, getglobal, f.mod, f.name))
    end
    isa(f, SSAValue) && return safewidenconst(get_ssavaluetype((s, f.id)))
    isa(f, QuoteNode) && return Core.Typeof(f.value)
    isexpr(f, :static_parameter) &&
        return Core.Typeof(get_sparamtype(s, first(f.args)::Int))
    # Any other literal value embedded in the IR: functions, types, and arbitrary
    # (possibly callable) objects such as `Base.BottomRF`, which Julia ≥ 1.13
    # embeds directly without wrapping in `QuoteNode`.
    return Core.Typeof(f)
end
function typeof_arg(s::StateAtPC, @nospecialize(f))
    if isa(f, SlotNumber)
        ret = safewidenconst(get_slottype(s, f))
        ret === Union{} || return ret
        # "broken" calls end up here, e.g., one where an argument (not necessarily this one) is undefined and inference doesn't bother assigning types
        # for the other args
        return TypeUnassigned  # One can't create Tuple{typeof(f), Union{}} so we use a placeholder
    end
    isa(f, Core.Argument) && return safewidenconst(get_slottype(s, f))
    return typeof_arg(first(s), f)
end

# new report
# ----------

"""
    abstract type InferenceErrorReport end

An interface type for error reports collected during JET's abstract interpretation.

Every concrete subtype provides the following fields:

- [`vst::VirtualStackTrace`](@ref VirtualStackTrace): the virtual stack trace
  from the analysis entry point to the error point
- [`sig::Signature`](@ref Signature): the expression signature at the error
  point

A subtype may provide additional fields to explain why the error was reported.
"""
abstract type InferenceErrorReport end

"""
    InferenceErrorReport()

A concrete `Report <: InferenceErrorReport` must satisfy the following
requirements.

## Required fields

- `vst::VirtualStackTrace`: the virtual stack trace from the analysis entry
  point to the error point
- [`sig::Signature`](@ref Signature): the expression signature at the error point

A report may have additional fields used by
[`print_report_message`](@ref) to explain why it was emitted.

## Required methods

- [`JETInterface.copy_report(report::Report) -> new::Report`](@ref copy_report)
- [`JETInterface.print_report_message(io::IO, report::Report)`](@ref print_report_message)

## Optional methods

- [`JETInterface.print_signature(report::Report) -> Bool`](@ref print_signature)
- [`JETInterface.report_color(report::Report) -> Symbol`](@ref report_color)

## Construction

JET provides the following generic constructor:

    Report(state, spec_args...) -> Report

`state` may be any of:

- `state::StateAtPC`: a state with an explicitly specified program counter
- `state::InferenceState`: a state using `state.currpc` as the program counter
- `state::InferenceResult`: a state whose program counter is unknown
- `state::MethodInstance`: a state whose program counter is unknown

The generic constructor derives `vst` and `sig`, then calls this storage
constructor:

    Report(vst::VirtualStackTrace, sig::Signature, spec_args...) -> Report

A manually defined report type must provide the storage constructor.
[`@jetreport`](@ref) generates it automatically.

See also [`VirtualStackTrace`](@ref) and [`VirtualFrame`](@ref).
"""
function InferenceErrorReport() end

# interfaces
# ----------

"""
    JETInterface.copy_report(orig::Report) where Report<:InferenceErrorReport -> new::Report

Return a new `Report` equivalent to `orig`. Preserve every field except `vst`,
which must contain the same frames as `orig.vst` in a distinct vector. Mutating
either stack trace must not affect the other report.
"""
@noinline copy_report(report::InferenceErrorReport) = (@nospecialize;
    error(lazy"`copy_report(::$(typeof(report)))` is not implemented"))

"""
    JETInterface.print_report_message(io::IO, report::Report) where Report<:InferenceErrorReport

Print to `io` a message explaining why `report` was emitted.
"""
@noinline print_report_message(::IO, report::InferenceErrorReport) = (@nospecialize;
    error(lazy"`print_report_message(::IO, ::$(typeof(report)))` is not implemented"))

"""
    JETInterface.print_signature(::Report) where Report<:InferenceErrorReport -> Bool

Return whether to print the report's signature. The default is `true`.
"""
print_signature(::InferenceErrorReport) = true

"""
    JETInterface.report_color(::Report) where Report<:InferenceErrorReport -> Symbol

Return the color used to print the report. The default is `ERROR_COLOR` (`:light_red`).
"""
report_color(::InferenceErrorReport) = ERROR_COLOR

# common
# ------

# to help inference
@inline function Base.getproperty(@nospecialize(er::InferenceErrorReport), sym::Symbol)
    return if sym === :vst
        getfield(er, sym)::VirtualStackTrace
    elseif sym === :sig
        getfield(er, sym)::Signature
    else
        getfield(er, sym) # fallback
    end
end

# type stable version (assuming all reports satisfy the interface requirements)
function copy_report_stable(@nospecialize report::InferenceErrorReport)
    @static if JET_DEV_MODE
        new = copy_report(report)
        Report = typeof(report)
        if !(new isa Report)
            error(lazy"""
            bad `$InferenceErrorReport` interface:
            `$copy_report(::$Report)` should return new `$Report`.
            See the documentation of `$InferenceErrorReport` and `$copy_report`
            """)
        end
        new = new::InferenceErrorReport
        if report.vst === new.vst
            error(lazy"""
            bad `$InferenceErrorReport` interface:
            `$copy_report(report::$Report).vst` should be a copy of `report.vst`.
            See the documentation of `$InferenceErrorReport` and `$copy_report`
            """)
        end
        return new
    else
        return copy_report(report)::InferenceErrorReport
    end
end

function Base.show(io::IO, report::InferenceErrorReport)
    print(io, typeof(report).name.name, '(')
    print_report(io, report)
    print(io, ')')
end

# the default constructor to create a report from abstract interpretation
function (Report::Type{<:InferenceErrorReport})(state, @nospecialize(spec_args...))
    vf = get_virtual_frame(state)
    vst = VirtualFrame[vf]
    sig = get_sig(state)
    return Report(vst, sig, spec_args...)
end

# utility
# -------

"""
    reportkey(report::InferenceErrorReport)

Return `(report.sig.tt, last(report.vst).linfo)`. The first component is the
reported call tuple type, or `nothing` when no call tuple type is available. The
second component is the `MethodInstance` of the final virtual frame.

For a collection of reports, `unique(reportkey, reports)` deduplicates reports
with the same two components, even when they were reached from different
analysis entry points.
"""
reportkey(report::InferenceErrorReport) = (report.sig.tt, report.vst[end].linfo)

# TODO parametric definition?

"""
    @jetreport struct NewReport <: InferenceErrorReport
        ...
    end

Define an [`InferenceErrorReport`](@ref) subtype from its report-specific fields.
The macro adds:

- the required `vst::VirtualStackTrace` and `sig::Signature` fields
- a storage constructor accepting `vst`, `sig`, and the report-specific fields
- a [`copy_report`](@ref) method that copies `vst` and preserves the other fields

The generic `NewReport(state, spec_args...)` constructor initializes `vst` and `sig`.
A report defined with `@jetreport` only needs to implement the
[`print_report_message`](@ref) interface; it may also override the optional report interfaces.

The following is a simplified version of [`JETAnalyzer`](@ref)'s `MethodErrorReport`;
the actual definition has additional behavior:
```julia
@jetreport struct MethodErrorReport <: InferenceErrorReport
    @nospecialize t # ::Union{Type,Vector{Any}}
    union_split::Int
end
function print_report_message(io::IO, (; t, union_split)::MethodErrorReport)
    print(io, "no matching method found ")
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
```

Given `sv::InferenceState` and `atype`, construct this simplified report with
`MethodErrorReport(sv, atype, 0)`.
"""
macro jetreport(ex)
    isexpected = @capture(ex, struct NewReport_ <: Super_; spec_sigs__; end)
    @assert isexpected "Unexpected form"
    @assert Core.eval(__module__, Super) <: InferenceErrorReport "Unexpected super type"

    spec_decls = Any[]
    for i in 1:length(spec_sigs)
        x = spec_sigs[i]
        if isexpr(x, :macrocall) && x.args[1] === Symbol("@nospecialize")
            push!(spec_decls, x.args[3])
        elseif isexpr(x, :(=))
            push!(spec_decls, x.args[1])
            spec_sigs[i] = Expr(:kw, x.args[1], x.args[2])
        else
            push!(spec_decls, x)
        end
    end
    spec_names = extract_decl_name.(spec_decls)

    NewReport, Super = esc(NewReport), esc(Super)

    # copy_report
    copy_report = let
        sig = :($(GlobalRef(JETInterface, :copy_report))(report::$NewReport))
        call = :($NewReport(copy(report.vst), report.sig))
        for name in spec_names
            push!(call.args, :(getproperty(report, $(QuoteNode(name)))))
        end
        Expr(:function, sig, Expr(:block, __source__, call))
    end

    return quote
        Base.@__doc__ struct $NewReport <: $Super
            $(INFERENCE_ERROR_REPORT_FIELD_DECLS...)
            $(map(esc, spec_decls)...)
            # esc is needed here since signanture might be `@nospecialize`d
            function $NewReport($(INFERENCE_ERROR_REPORT_FIELD_DECLS...), $(map(esc, spec_sigs)...))
                new($(extract_decl_name.(INFERENCE_ERROR_REPORT_FIELD_DECLS)...), $(map(esc, spec_names)...))
            end
        end

        $copy_report
    end
end

extract_decl_name(@nospecialize(x)) = (isexpr(x, :(::)) ? first(x.args) : x)::Symbol
extract_decl_type(@nospecialize(x)) = isexpr(x, :(::)) ? last(x.args) : GlobalRef(Core, :Any)
