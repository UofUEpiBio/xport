#ifndef XPORT_API_FORM_HPP
#define XPORT_API_FORM_HPP

#include "api/model.hpp"

namespace xport {

struct FormTraits {
    Own own;	   // who owns what the form passes, as far as the form says
    bool read_only;	   // `const T&` or `const T*` (const intent)
    bool pointer;	   // `T*` or `const T*`
    bool reference;	   // `T&` or `const T&`
    bool null_in_type; // the form can hold null (a raw or smart pointer other than weak_ptr)
};

constexpr FormTraits traits_of(Form form) {
    switch (form) {
    case Form::Value:
        return {Own::Owned, false, false, false, false};
    case Form::LRef:
        return {Own::Borrowed, false, false, true, false};
    case Form::ConstLRef:
        return {Own::Borrowed, true, false, true, false};
    case Form::Pointer:
        return {Own::Borrowed, false, true, false, true};
    case Form::ConstPointer:
        return {Own::Borrowed, true, true, false, true};
    case Form::UniquePtr:
        return {Own::Owned, false, false, false, true};
    case Form::SharedPtr:
        return {Own::Shared, false, false, false, true};
    case Form::WeakPtr:
        return {Own::Weak, false, false, false, false};
    }

    return {Own::Owned, false, false, false, false};
}

} // namespace xport

#endif
