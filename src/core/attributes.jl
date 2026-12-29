# Attributes that can be associated with parameters, function results, or the function
# itself.

@vocabulary IR Attribute,
               EnumAttribute, StringAttribute, TypeAttribute,
               ConstantRangeAttribute, ConstantRangeListAttribute

"""
    Attribute

An attribute of a function, of its return value or one of its parameters, or of a call
site. Attributes are immutable, and are created using one of the constructors of its
subtypes: [`EnumAttribute`](@ref), [`TypeAttribute`](@ref), [`StringAttribute`](@ref), or
`ConstantRangeAttribute` (LLVM 19+).

# Properties

    attr.kind

The kind of the attribute: a `Symbol` naming one of LLVM's attribute kinds (like
`:nounwind` or `:align`) for enum, type and constant range attributes, or the `String` name
of a string attribute. Attribute sets can be indexed by this kind, e.g.,
`f.function_attributes[attr.kind]`.

    attr.value

The value of the attribute: an integer for enum attributes (0 if the attribute has no
value), a string for string attributes, a type for type attributes, and a
[`ConstantRange`](@ref) for constant range attributes (LLVM 19+).
"""
abstract type Attribute end
@properties Attribute

# subtypes must be immutable structs with a single `ref::API.LLVMAttributeRef` field (see
# `check_layout`), so that attributes whose kind is only known at run time (e.g., those of a
# function) are converted without dynamic dispatch, as values are
@inline function Base.unsafe_convert(::Type{API.LLVMAttributeRef},
                                      @nospecialize(attr::Attribute))
    typecheck_enabled && check_layout(typeof(attr), API.LLVMAttributeRef)
    unsafe_load_ref(API.LLVMAttributeRef, attr)
end

@inline propref(@nospecialize(x::Attribute)) = Base.unsafe_convert(API.LLVMAttributeRef, x)
field_prop(@nospecialize(x::Attribute), ::Val{S}) where {S} = property_error(x, S)

Base.cconvert(::Type{API.LLVMAttributeRef}, @nospecialize(obj::Attribute)) = obj

@checked struct EnumAttribute <: Attribute
    ref::API.LLVMAttributeRef
end

@checked struct StringAttribute <: Attribute
    ref::API.LLVMAttributeRef
end

@checked struct TypeAttribute <: Attribute
    ref::API.LLVMAttributeRef
end

"""
    ConstantRangeAttribute <: Attribute
    ConstantRangeAttribute(kind, range::ConstantRange)
    ConstantRangeAttribute(kind, nbits::Integer, lower::AbstractVector{UInt64},
                           upper::AbstractVector{UInt64})

An attribute whose value is a range of integers, like `range`: a non-full
[`ConstantRange`](@ref), or the range of integers of `nbits` bits from `lower` (inclusive)
to `upper` (exclusive), given as the 64-bit words of the bounds (least significant first).
Creating one requires LLVM 19+.
"""
@checked struct ConstantRangeAttribute <: Attribute
    ref::API.LLVMAttributeRef
end

"""
    ConstantRangeListAttribute <: Attribute

An attribute whose value is a list of ranges of integers, like `initializes` (LLVM 20+).
They can't be created using LLVM's C API.
"""
@checked struct ConstantRangeListAttribute <: Attribute
    ref::API.LLVMAttributeRef
end

foreach(T -> check_layout(T, API.LLVMAttributeRef),
        (EnumAttribute, StringAttribute, TypeAttribute, ConstantRangeAttribute,
         ConstantRangeListAttribute))

# TODO: make the identify mechanism flexible enough to cover cases like this one,
#       and not only Value and Type

function Attribute(ref::API.LLVMAttributeRef)
    ref == C_NULL && throw(UndefRefError())
    if Bool(API.LLVMIsEnumAttribute(ref))
        return EnumAttribute(ref)
    elseif Bool(API.LLVMIsStringAttribute(ref))
        return StringAttribute(ref)
    elseif Bool(API.LLVMIsTypeAttribute(ref))
        return TypeAttribute(ref)
    else
        if atleast(19)
            Bool(API.LLVMIsConstantRangeAttribute(ref)) && return ConstantRangeAttribute(ref)
        end
        if atleast(20)
            Bool(API.LLVMIsConstantRangeListAttribute(ref)) && return ConstantRangeListAttribute(ref)
        end
        error("unknown attribute kind")
    end
end

# display attributes as the call that creates them (eliding the values that can't be read)
function Base.show(io::IO, attr::Attribute)
    print(io, nameof(typeof(attr)), "(")
    show(io, kind(attr))
    if attr isa ConstantRangeAttribute && atleast(19)
        print(io, ", ")
        show(io, value(attr))
    elseif attr isa Union{EnumAttribute,StringAttribute,TypeAttribute}
        val = value(attr)
        if !(attr isa EnumAttribute && val == 0) && !(attr isa StringAttribute && isempty(val))
            print(io, ", ")
            val isa Integer ? print(io, val) : show(io, val)
        end
    else
        print(io, ", ...")
    end
    print(io, ")")
end

# LLVM's attribute kinds are an enum that is not part of the C API, so we identify them by
# their name, as used in textual IR. these are the integer IDs that the C API works with.
# looking up a kind by name is a string switch in LLVM, and getting its name back requires
# a string, so all kinds are tabulated when a library is loaded, in its `attribute_kinds`.
function init_attribute_kinds!(lib::Library)
    kinds = lib.attribute_kinds
    empty!(kinds.names)
    empty!(kinds.categories)
    empty!(kinds.ids)
    len = Ref{Csize_t}()
    for id in Cuint(1):(API.LLVMGetLastEnumAttributeKind(lib) - Cuint(1))
        data = API.LLVMExtraGetAttributeKindName(lib, id, len)
        name = data == C_NULL ? Symbol() :
                                Symbol(unsafe_string(convert(Ptr{UInt8}, data), len[]))
        push!(kinds.names, name)
        push!(kinds.categories, lookup_attribute_kind_category(lib, id))
        name == Symbol() || (kinds.ids[name] = id)
    end
end

# the attribute kinds of the current library, which are tabulated when it is brought up
function attribute_kinds()
    lib = library()
    check_loaded(lib)
    return lib.attribute_kinds
end

attribute_kind_id(attr::Attribute) = API.LLVMGetEnumAttributeKind(attr)
attribute_kind_id(name::Symbol) = get(attribute_kinds().ids, name, Cuint(0))
function attribute_kind_id(name::AbstractString)
    name = String(name)
    API.LLVMGetEnumAttributeKindForName(name, ncodeunits(name))
end

# the category of an attribute kind, which determines the kind of attribute it is used for
function attribute_kind_category(id::Integer)
    categories = attribute_kinds().categories
    1 <= id <= length(categories) || return :other
    return @inbounds categories[id]
end
function lookup_attribute_kind_category(lib::Library, id::Integer)
    Bool(API.LLVMExtraIsEnumAttributeKind(lib, id)) && return :enum
    Bool(API.LLVMExtraIsIntAttributeKind(lib, id)) && return :int
    Bool(API.LLVMExtraIsTypeAttributeKind(lib, id)) && return :type
    if atleast(19, lib)
        Bool(API.LLVMExtraIsConstantRangeAttributeKind(lib, id)) && return :range
    end
    return :other
end

# look up the ID of an attribute kind, checking that it can be used for a certain kind of
# attribute, as LLVM does not check this (except for an assertion)
function checked_attribute_kind_id(name::Union{Symbol,AbstractString},
                                   categories::Symbol...)
    id = attribute_kind_id(name)
    id == 0 && throw(ArgumentError("Unknown attribute kind: $name"))
    category = attribute_kind_category(id)
    if !(category in categories)
        constructor = category in (:enum, :int) ? "EnumAttribute" :
                      category == :type ? "TypeAttribute" :
                      category == :range ? "ConstantRangeAttribute" : nothing
        msg = "Attribute kind $name cannot be used for this kind of attribute"
        constructor === nothing || (msg *= "; use $constructor instead")
        throw(ArgumentError(msg))
    end
    return id
end

function attribute_kind_name(id::Integer)
    names = attribute_kinds().names
    name = 1 <= id <= length(names) ? @inbounds(names[id]) : Symbol()
    name == Symbol() && error("Unknown attribute kind ID $id")
    return name
end


## enum attribute

"""
    EnumAttribute(kind::Symbol, value::Integer=0)

Create an attribute of one of LLVM's attribute kinds, e.g., `EnumAttribute(:nounwind)` or
`EnumAttribute(:align, 16)`. Only kinds that take an integer, like `align`, can have a
value. Attributes that carry a type, like `sret`, are created using [`TypeAttribute`](@ref)
instead. The kind can also be passed as a `String`.
"""
function EnumAttribute(kind::Union{Symbol,AbstractString}, value::Integer)
    enum_kind = checked_attribute_kind_id(kind, :enum, :int)
    if attribute_kind_category(enum_kind) == :int
        # before LLVM 16, a zero value selects the representation of a valueless attribute
        version() < v"16" && value == 0 &&
            throw(ArgumentError("Attribute kind $kind requires a value"))
    else
        value == 0 || throw(ArgumentError("Attribute kind $kind does not take a value"))
    end
    return EnumAttribute(API.LLVMCreateEnumAttribute(context(), enum_kind, UInt64(value)))
end

EnumAttribute(kind::Union{Symbol,AbstractString}) = EnumAttribute(kind, 0)

kind(attr::EnumAttribute) = attribute_kind_name(attribute_kind_id(attr))

value(attr::EnumAttribute) = API.LLVMGetEnumAttributeValue(attr)


## string attribute

"""
    StringAttribute(kind::AbstractString, value::AbstractString="")

Create a string attribute, identified by an arbitrary name, and optionally carrying a
string value. These are used for target-specific attributes like `"target-cpu"`, or for
information that a compiler wants to attach to IR.
"""
function StringAttribute(kind::AbstractString, value::AbstractString="")
    kind = String(kind)
    value = String(value)
    StringAttribute(API.LLVMCreateStringAttribute(context(), kind, ncodeunits(kind),
                                                  value, ncodeunits(value)))
end

function kind(attr::StringAttribute)
    len = Ref{Cuint}()
    data = API.LLVMGetStringAttributeKind(attr, len)
    return unsafe_string(convert(Ptr{Int8}, data), len[])
end

function value(attr::StringAttribute)
    len = Ref{Cuint}()
    data = API.LLVMGetStringAttributeValue(attr, len)
    return unsafe_string(convert(Ptr{Int8}, data), len[])
end

## type attribute

"""
    TypeAttribute(kind::Symbol, value::LLVMType)

Create an attribute of one of LLVM's attribute kinds that carries a type, e.g.,
`TypeAttribute(:sret, T)` or `TypeAttribute(:byval, T)`. The kind can also be passed as a
`String`.
"""
function TypeAttribute(kind::Union{Symbol,AbstractString}, value::LLVMType)
    enum_kind = checked_attribute_kind_id(kind, :type)
    return TypeAttribute(API.LLVMCreateTypeAttribute(context(), enum_kind, value))
end

kind(attr::TypeAttribute) = attribute_kind_name(attribute_kind_id(attr))

function value(attr::TypeAttribute)
    return LLVMType(API.LLVMGetTypeAttributeValue(attr))
end

## constant range attribute

function ConstantRangeAttribute(kind::Union{Symbol,AbstractString}, nbits::Integer,
                                lower::AbstractVector{UInt64},
                                upper::AbstractVector{UInt64})
    enum_kind = checked_attribute_kind_id(kind, :range)
    # LLVM reads the words of both bounds, cld(nbits, 64) each (ignoring bits beyond
    # nbits), and asserts that the range is valid and not the full range
    0 < nbits <= typemax(Cuint) ||
        throw(ArgumentError("Invalid number of bits for a range: $nbits"))
    nwords = cld(nbits, 64)
    length(lower) == length(upper) == nwords ||
        throw(ArgumentError("The bounds of a $nbits-bit range need $nwords words each, got $(length(lower)) and $(length(upper))"))
    bound(words) = foldl((x, (i, w)) -> x | big(w) << (64*(i-1)), enumerate(words);
                         init=big(0)) & (big(1) << nbits - 1)
    lo, hi = bound(lower), bound(upper)
    if lo == hi
        lo == 0 || lo == big(1) << nbits - 1 ||
            throw(ArgumentError("The bounds of a range can only be equal to denote the empty range (0, 0)"))
        lo == 0 || throw(ArgumentError("A range attribute cannot be the full range"))
    end
    return ConstantRangeAttribute(
        API.LLVMCreateConstantRangeAttribute(context(), enum_kind, Cuint(nbits),
                                             convert(Vector{UInt64}, lower),
                                             convert(Vector{UInt64}, upper)))
end

function ConstantRangeAttribute(kind::Union{Symbol,AbstractString}, r::ConstantRange)
    isfullset(r) && throw(ArgumentError("A range attribute cannot be the full range"))
    return ConstantRangeAttribute(kind, bitwidth(r), collect(getfield(r, :lower)),
                                  collect(getfield(r, :upper)))
end

function value(attr::ConstantRangeAttribute)
    nbits = API.LLVMExtraGetConstantRangeAttributeValue(attr, C_NULL, C_NULL)
    compute_range(nbits) do lo, hi
        API.LLVMExtraGetConstantRangeAttributeValue(attr, lo, hi)
    end::ConstantRange
end

kind(attr::ConstantRangeAttribute) = attribute_kind_name(attribute_kind_id(attr))

## constant range list attribute

kind(attr::ConstantRangeListAttribute) = attribute_kind_name(attribute_kind_id(attr))



## attribute sets

# the attributes of a function or call site, at a specific index (the function itself, its
# return value, or one of its parameters). subtypes implement `attribute_ref(set, kind)`,
# returning the attribute of the given kind (an attribute kind ID, or the name of a string
# attribute) or `C_NULL`, and `remove_attribute!(set, kind)`.
abstract type AttributeSet end

Base.eltype(::Type{<:AttributeSet}) = Attribute

# LLVM only supports fetching all attributes at once
function Base.iterate(iter::AttributeSet, (attrs, i)=(collect(iter), 1))
    i > length(attrs) ? nothing : (attrs[i], (attrs, i+1))
end

function Base.append!(iter::AttributeSet, attrs)
    for attr in attrs
        push!(iter, attr)
    end
    return iter
end

function Base.show(io::IO, iter::AttributeSet)
    print(io, nameof(typeof(iter)), "(")
    join(io, collect(iter), ", ")
    print(io, ")")
end

# look up attributes by their kind: a `Symbol` for LLVM's attribute kinds, and a string for
# string attributes. unknown kinds cannot be present.
function attribute_ref(iter::AttributeSet, kind::Symbol)
    id = attribute_kind_id(kind)
    id == 0 ? API.LLVMAttributeRef(C_NULL) : attribute_ref(iter, id)
end

Base.haskey(iter::AttributeSet, kind::Union{Symbol,AbstractString}) =
    attribute_ref(iter, kind) != C_NULL

function Base.get(iter::AttributeSet, kind::Union{Symbol,AbstractString}, default)
    ref = attribute_ref(iter, kind)
    ref == C_NULL ? default : Attribute(ref)
end

# attributes are uniqued, so an attribute is in a set if the set's attribute of that kind
# is the same object
function Base.in(attr::Attribute, iter::AttributeSet)
    key = attr isa StringAttribute ? kind(attr) : attribute_kind_id(attr)
    return attribute_ref(iter, key) == propref(attr)
end

function Base.getindex(iter::AttributeSet, kind::Union{Symbol,AbstractString})
    ref = attribute_ref(iter, kind)
    ref == C_NULL && throw(KeyError(kind))
    return Attribute(ref)
end

function Base.delete!(iter::AttributeSet, kind::Symbol)
    id = attribute_kind_id(kind)
    id == 0 || remove_attribute!(iter, id)
    return iter
end

function Base.delete!(iter::AttributeSet, kind::AbstractString)
    remove_attribute!(iter, kind)
    return iter
end

function Base.delete!(iter::AttributeSet,
                      attr::Union{EnumAttribute,TypeAttribute,ConstantRangeAttribute,
                                  ConstantRangeListAttribute})
    remove_attribute!(iter, attribute_kind_id(attr))
    return iter
end

Base.delete!(iter::AttributeSet, attr::StringAttribute) = delete!(iter, kind(attr))


## memory effects

@vocabulary IR MemoryEffects

"""
    MemoryEffects(default::Symbol=:none; argmem, inaccessiblemem, errnomem, other, ...)

The memory effects of a function or call, i.e., the kind of access that may happen to each
location of memory. These effects are encoded in the `memory` attribute, which since LLVM 16
replaces the `readnone`, `readonly`, `writeonly`, `argmemonly`, `inaccessiblememonly` and
`inaccessiblemem_or_argmemonly` function attributes. Use `EnumAttribute(effects)` to create
that attribute and `MemoryEffects(attrs)` to decode it from a set of function or call
attributes, or the [`memory_effects`](@ref LLVM.Function) property of a function to
get and set it directly. That property returns a [`FunctionMemoryEffects`](@ref) view,
which `MemoryEffects(effects)` converts to a value.

The access kind of every location is one of `:none`, `:read`, `:write` or `:readwrite`, and
defaults to `default`. The locations are:

- `argmem`: memory accessed through pointer arguments;
- `inaccessiblemem`: memory that is not accessible by the current module;
- `errnomem`: the `errno` variable (LLVM 21 and later, before that part of `other`);
- `target_mem0`, `target_mem1`: target-specific state (LLVM 22 and later, experimental);
- `other`: any other memory.

These effects are an upper bound: an access kind like `:read` does not guarantee that a
read happens. The access kind of a single location can be queried by indexing, e.g.,
`effects[:argmem]`, while the [`access`](@ref LLVM.MemoryEffects) property returns the access kind
for all locations combined. Effects can be combined with `|` (union) and `&`
(intersection).

# Examples

```julia
MemoryEffects(:none)                    # memory(none), formerly `readnone`
MemoryEffects(:read)                    # memory(read), formerly `readonly`
MemoryEffects(argmem=:readwrite)        # memory(argmem: readwrite), formerly `argmemonly`
MemoryEffects(:read; argmem=:readwrite) # memory(read, argmem: readwrite)
```

!!! note
    The `memory` attribute requires LLVM 16 or later. On LLVM 15, the `memory_effects`
    properties of functions and calls use the attributes that it replaced instead, which
    can only represent effects that are the same for all locations they apply to: all
    locations, `argmem`, `inaccessiblemem`, or both of those. Assigning other effects
    throws an `ArgumentError`, while `EnumAttribute(effects)` always does. Assignment
    replaces all of these attributes, like it replaces the `memory` attribute on later
    versions: e.g., assigning `MemoryEffects(:none)` to a call with the `argmemonly` and
    `readonly` attributes leaves it with just `readnone`.

# Properties

    effects.access

The kind of memory access that is possible for any location: `:none` if no memory may be
accessed, `:read` if it may only be read, `:write` if it may only be written, and
`:readwrite` otherwise.
"""
struct MemoryEffects
    # LLVM's encoding (`MemoryEffects::toIntValue`): two bits per location, holding the
    # `ModRefInfo` in the position of the location in `memory_locations()`
    data::UInt32
    MemoryEffects(data::UInt32) = new(data)
end
@properties MemoryEffects

MemoryEffects(effects::MemoryEffects) = effects

# The memory locations of the LLVM version in use, in the order of LLVM's `IRMemLocation`.
# This needs to be kept in sync with `llvm/Support/ModRef.h` when adding a new LLVM version.
# LLVM 15 has no `memory` attribute, but its attributes can describe effects on the
# locations of LLVM 16 (see `legacy_memory_attributes`).
function memory_locations()
    if version() >= v"22"
        (:argmem, :inaccessiblemem, :errnomem, :other, :target_mem0, :target_mem1)
    elseif version() >= v"21"
        (:argmem, :inaccessiblemem, :errnomem, :other)
    else
        (:argmem, :inaccessiblemem, :other)
    end
end

check_memory_attribute() =
    version() >= v"16" ||
        throw(ArgumentError("The memory attribute requires LLVM 16 or later"))
const all_memory_locations =
    (:argmem, :inaccessiblemem, :errnomem, :other, :target_mem0, :target_mem1)

# The access kinds, in the order of LLVM's `ModRefInfo`.
const memory_access_kinds = (:none, :read, :write, :readwrite)

# the errors below don't use `repr(::Symbol)`, or show objects that do. on Julia 1.12, that can
# get invalidated by new methods of `>`, and with it every function that can throw the error.

function memory_location_pos(loc::Symbol)
    pos = findfirst(==(loc), memory_locations())
    if pos === nothing
        if loc in all_memory_locations
            throw(ArgumentError(lazy"Memory location :$loc is not supported by LLVM $(version())"))
        else
            expected = join(memory_locations(), ", :")
            throw(ArgumentError(lazy"Unknown memory location :$loc; expected one of :$expected"))
        end
    end
    return 2 * (pos - 1)
end

function memory_access_value(kind::Symbol)
    val = findfirst(==(kind), memory_access_kinds)
    if val === nothing
        expected = join(memory_access_kinds, ", :")
        throw(ArgumentError(lazy"Unknown memory access kind :$kind; expected one of :$expected"))
    end
    return UInt32(val - 1)
end

function MemoryEffects(default::Symbol=:none; kwargs...)
    # reject invalid arguments, even if they aren't used
    memory_access_value(default)
    for loc in keys(kwargs)
        memory_location_pos(loc)
    end
    data = UInt32(0)
    for loc in memory_locations()
        data |= memory_access_value(get(kwargs, loc, default)) << memory_location_pos(loc)
    end
    return MemoryEffects(data)
end

function Base.getindex(effects::MemoryEffects, loc::Symbol)
    memory_access_kinds[((effects.data >> memory_location_pos(loc)) & 0x3) + 1]
end

function access(effects::MemoryEffects)
    val = UInt32(0)
    for loc in memory_locations()
        val |= (effects.data >> memory_location_pos(loc)) & 0x3
    end
    return memory_access_kinds[val + 1]
end

@property MemoryEffects access

Base.:(|)(a::MemoryEffects, b::MemoryEffects) = MemoryEffects(a.data | b.data)
Base.:(&)(a::MemoryEffects, b::MemoryEffects) = MemoryEffects(a.data & b.data)

# print like LLVM does, with the access kind for `other` as the default
function Base.show(io::IO, effects::MemoryEffects)
    default = effects[:other]
    print(io, "MemoryEffects(")
    show_default = default != :none || access(effects) == default
    show_default && show(io, default)
    first = true
    for loc in memory_locations()
        kind = effects[loc]
        (loc == :other || kind == default) && continue
        print(io, first ? (show_default ? "; " : "") : ", ", loc, "=")
        show(io, kind)
        first = false
    end
    print(io, ")")
end

memory_kind() = attribute_kind_id(:memory)

"""
    EnumAttribute(effects::MemoryEffects)

Create a `memory` attribute describing the given memory effects.
"""
function EnumAttribute(effects::MemoryEffects)
    check_memory_attribute()
    return EnumAttribute(API.LLVMCreateEnumAttribute(context(), memory_kind(), effects.data))
end

"""
    MemoryEffects(attr::EnumAttribute)

Get the memory effects described by a `memory` attribute.
"""
function MemoryEffects(attr::EnumAttribute)
    check_memory_attribute()
    attribute_kind_id(attr) == memory_kind() ||
        throw(ArgumentError(lazy"Expected a memory attribute, got `$(kind(attr))`"))
    return MemoryEffects(UInt32(value(attr)))
end


# before LLVM 16, memory effects were described by these function attributes, each of which
# restricts the possible effects. like LLVM 16's bitcode reader, combine all of them.
legacy_memory_effects() = (
    :readnone => MemoryEffects(:none),
    :readonly => MemoryEffects(:read),
    :writeonly => MemoryEffects(:write),
    :argmemonly => MemoryEffects(argmem=:readwrite),
    :inaccessiblememonly => MemoryEffects(inaccessiblemem=:readwrite),
    :inaccessiblemem_or_argmemonly =>
        MemoryEffects(argmem=:readwrite, inaccessiblemem=:readwrite))

function legacy_memory_effects_of(attrs::AttributeSet)
    effects = MemoryEffects(:readwrite)
    for (kind, restriction) in legacy_memory_effects()
        haskey(attrs, kind) && (effects &= restriction)
    end
    return effects
end

# the attributes that describe the given effects before LLVM 16, if they can
function legacy_memory_attributes(effects::MemoryEffects)
    accessed = filter(loc -> effects[loc] != :none, memory_locations())
    isempty(accessed) && return [EnumAttribute(:readnone)]
    kind = effects[first(accessed)]
    unrepresentable() = throw(ArgumentError("These memory effects cannot be represented before LLVM 16, which only supports the same kind of access to all memory, argument memory, inaccessible memory, or both of those"))
    all(loc -> effects[loc] == kind, accessed) || unrepresentable()
    attrs = EnumAttribute[]
    kind == :read && push!(attrs, EnumAttribute(:readonly))
    kind == :write && push!(attrs, EnumAttribute(:writeonly))
    if :other in accessed
        length(accessed) == length(memory_locations()) || unrepresentable()
    elseif accessed == (:argmem,)
        push!(attrs, EnumAttribute(:argmemonly))
    elseif accessed == (:inaccessiblemem,)
        push!(attrs, EnumAttribute(:inaccessiblememonly))
    else
        push!(attrs, EnumAttribute(:inaccessiblemem_or_argmemonly))
    end
    return attrs
end

# set the memory effects of the function attributes of a function or call
function memory_effects!(attrs::AttributeSet, effects::MemoryEffects)
    if version() >= v"16"
        push!(attrs, EnumAttribute(effects))
    else
        # check that the effects can be represented before changing anything
        new = legacy_memory_attributes(effects)
        for (kind, _) in legacy_memory_effects()
            delete!(attrs, kind)
        end
        append!(attrs, new)
    end
    return
end


## capture information

@vocabulary IR CaptureInfo

"""
    CaptureInfo(components::Symbol...; ret=components)

The components of a pointer that a function or call may capture, i.e., that may outlive the
call in some form. This is what the `captures` attribute of a pointer parameter describes,
which replaces the `nocapture` attribute in LLVM 21. `EnumAttribute(info)` creates the
attribute that the LLVM version in use supports, and `CaptureInfo(attr)` or
`CaptureInfo(attrs)` decodes either. To check whether an argument is captured at all, also
taking the attributes of the called function into account, use [`does_not_capture`](@ref).

The components are:

- `:address_is_null`: whether the address is null;
- `:address`: the address, which includes `:address_is_null`;
- `:read_provenance`: the ability to read memory through the pointer;
- `:provenance`: the ability to access memory through the pointer, which includes
  `:read_provenance`.

`:none` stands for no component, and `:all` for all of them. `components` are the ones that
may be captured other than through the return value, and `ret` (a component, or a
collection of them) the ones that may be captured through the return value, by default
the same. `info[:other]` and `info[:ret]` return these as tuples, leaving out components
that others imply, like LLVM prints them. Capture information can be combined with `|`
(union) and `&` (intersection).

# Examples

```julia
CaptureInfo(:none)                   # captures(none), formerly `nocapture`
CaptureInfo(:all)                    # captures(address, provenance), as without attribute
CaptureInfo(:address)                # captures(address)
CaptureInfo(:none; ret=:all)         # captures(ret: address, provenance)
CaptureInfo(:address_is_null; ret=(:address, :read_provenance))
```

!!! note
    Before LLVM 21, `nocapture` is the only capture information an attribute can express,
    so `EnumAttribute(info)` throws an `ArgumentError` for anything but
    `CaptureInfo(:none)`. LLVM 20 parses the `captures` attribute, which `CaptureInfo(attr)`
    decodes, but its analyses only use `nocapture`.
"""
struct CaptureInfo
    # LLVM's encoding (`CaptureInfo::toIntValue`): the `CaptureComponents` of other
    # captures in bits 4-7, and of captures through the return value in bits 0-3
    data::UInt32
    CaptureInfo(data::UInt32) = new(data)
end

# LLVM's `CaptureComponents` bits of each component, in the order LLVM prints them. A
# component that implies others includes their bits.
const capture_components = (
    :address_is_null => 0x1,
    :address => 0x3,
    :read_provenance => 0x4,
    :provenance => 0xc)

function capture_components_value(c::Symbol)
    c === :none && return UInt32(0)
    c === :all && return UInt32(0xf)
    for (name, bits) in capture_components
        name === c && return UInt32(bits)
    end
    expected = join(map(first, capture_components), ", :")
    throw(ArgumentError(lazy"Unknown capture component :$c; expected one of :none, :all, :$expected"))
end
capture_components_value(cs) =
    reduce(|, (capture_components_value(c) for c in cs); init=UInt32(0))

function CaptureInfo(components::Symbol...; ret=components)
    other = capture_components_value(components)
    ret = capture_components_value(ret isa Symbol ? (ret,) : ret)
    return CaptureInfo(other << 4 | ret)
end

CaptureInfo(info::CaptureInfo) = info

# the components that a set of `CaptureComponents` bits captures, without the components
# that are implied by others (like LLVM prints them)
function capture_components_names(bits::UInt32)
    names = Symbol[]
    for (name, mask) in capture_components
        bits & mask == mask || continue
        # skip a component if a larger one that includes it is captured too
        any(((n, m),) -> m != mask && m & mask == mask && bits & m == m,
            capture_components) && continue
        push!(names, name)
    end
    return Tuple(names)
end

function Base.getindex(info::CaptureInfo, kind::Symbol)
    if kind === :other
        capture_components_names(info.data >> 4)
    elseif kind === :ret
        capture_components_names(info.data & 0xf)
    else
        throw(ArgumentError(lazy"Unknown kind of capture :$kind; expected :other or :ret"))
    end
end

Base.:(|)(a::CaptureInfo, b::CaptureInfo) = CaptureInfo(a.data | b.data)
Base.:(&)(a::CaptureInfo, b::CaptureInfo) = CaptureInfo(a.data & b.data)

# print like LLVM does, with the components captured through the return value only shown if
# they differ from the others
function Base.show(io::IO, info::CaptureInfo)
    other, ret = info[:other], info[:ret]
    print(io, "CaptureInfo(")
    isempty(other) ? show(io, :none) : join(io, map(repr, other), ", ")
    if ret != other
        print(io, "; ret=")
        isempty(ret) ? show(io, :none) :
        length(ret) == 1 ? show(io, only(ret)) : show(io, ret)
    end
    print(io, ")")
end

# the kind of attribute that describes capture information when creating one
capture_kind() = attribute_kind_id(version() >= v"21" ? :captures : :nocapture)

"""
    EnumAttribute(info::CaptureInfo)

Create the attribute that describes the given capture information: `captures` on LLVM 21
and later, and `nocapture` before that, which can only describe `CaptureInfo(:none)`.
Pushing it to the attributes of a parameter replaces any existing attribute of that kind,
e.g., `push!(f.parameter_attributes[1], EnumAttribute(CaptureInfo(:none)))` marks the first
parameter of `f` as not captured.
"""
function EnumAttribute(info::CaptureInfo)
    if version() < v"21"
        info == CaptureInfo(:none) ||
            throw(ArgumentError(lazy"$info cannot be represented before LLVM 21, which only supports `nocapture` (CaptureInfo(:none))"))
    end
    return EnumAttribute(API.LLVMCreateEnumAttribute(context(), capture_kind(),
                                                     version() < v"21" ? 0 : info.data))
end

"""
    CaptureInfo(attr::EnumAttribute)

Get the capture information described by a `captures` attribute, or by a `nocapture`
attribute (before LLVM 21), which is `CaptureInfo(:none)`.
"""
function CaptureInfo(attr::EnumAttribute)
    kind = attribute_kind_id(attr)
    if kind == attribute_kind_id(:captures)
        return CaptureInfo(UInt32(value(attr)))
    elseif kind == attribute_kind_id(:nocapture)
        return CaptureInfo(:none)
    else
        throw(ArgumentError(lazy"Expected a captures or nocapture attribute, got `$(attribute_kind_name(kind))`"))
    end
end

# the capture information of the attributes of a parameter or call argument. kinds that the
# library doesn't know about are never present.
function capture_info_of(attrs::AttributeSet)
    haskey(attrs, :nocapture) && return CaptureInfo(:none)
    attr = get(attrs, :captures, nothing)
    attr === nothing && return CaptureInfo(:all)
    return CaptureInfo(attr::EnumAttribute)
end


## properties

@property Attribute kind
@property Union{EnumAttribute,StringAttribute,TypeAttribute} value
@property ConstantRangeAttribute value since=19
