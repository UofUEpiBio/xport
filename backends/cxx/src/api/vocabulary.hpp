#ifndef XPORT_API_VOCABULARY_HPP
#define XPORT_API_VOCABULARY_HPP

#include "api/model.hpp"
#include "contracts/typed.hpp"

namespace xport::contracts {

template <> struct Vocabulary<FunctionKind> {
    static constexpr FunctionKind last = FunctionKind::Setter;
    static constexpr Named<FunctionKind> names[] = {
        {FunctionKind::Free, "free"},     {FunctionKind::Ctor, "ctor"},
        {FunctionKind::Method, "method"}, {FunctionKind::Getter, "getter"},
        {FunctionKind::Setter, "setter"},
    };
};

template <> struct Vocabulary<Form> {
    static constexpr Form last = Form::WeakPtr;
    static constexpr Named<Form> names[] = {
        {Form::Value, "value"},
        {Form::LRef, "lvalue_ref"},
        {Form::ConstLRef, "const_lvalue_ref"},
        {Form::Pointer, "pointer"},
        {Form::ConstPointer, "const_pointer"},
        {Form::UniquePtr, "unique_ptr"},
        {Form::SharedPtr, "shared_ptr"},
        {Form::WeakPtr, "weak_ptr"},
    };
};

template <> struct Vocabulary<Own> {
    static constexpr Own last = Own::Weak;
    static constexpr Named<Own> names[] = {
        {Own::Owned, "owned"},
        {Own::Borrowed, "borrowed"},
        {Own::Shared, "shared"},
        {Own::Weak, "weak"},
    };
};

template <> struct Vocabulary<Dir> {
    static constexpr Dir last = Dir::InOut;
    static constexpr Named<Dir> names[] = {
        {Dir::In, "in"},
        {Dir::Out, "out"},
        {Dir::InOut, "inout"},
    };
};

template <> struct Vocabulary<Lifetime> {
    static constexpr Lifetime last = Lifetime::Program;
    static constexpr Named<Lifetime> names[] = {
        {Lifetime::Call, "call"},
        {Lifetime::Object, "object"},
        {Lifetime::Program, "program"},
    };
};

template <> struct Vocabulary<Aliasing> {
    static constexpr Aliasing last = Aliasing::Identity;
    static constexpr Named<Aliasing> names[] = {
        {Aliasing::Unique, "unique"},
        {Aliasing::Identity, "identity"},
    };
};

template <> struct Vocabulary<Invocation> {
    static constexpr Invocation last = Invocation::AnyThread;
    static constexpr Named<Invocation> names[] = {
        {Invocation::CallingThread, "calling_thread"},
        {Invocation::AnyThread, "any_thread"},
    };
};

} // namespace xport::contracts

#endif
