#include "emission/symbol.hpp"

#include <cstdint>
#include <cstdio>

namespace xport {

const char *dtype_name(Dtype d) {
    switch (d) {
    case Dtype::Bool:
        return "bool";
    case Dtype::I8:
        return "i8";
    case Dtype::I16:
        return "i16";
    case Dtype::I32:
        return "i32";
    case Dtype::I64:
        return "i64";
    case Dtype::U8:
        return "u8";
    case Dtype::U16:
        return "u16";
    case Dtype::U32:
        return "u32";
    case Dtype::U64:
        return "u64";
    case Dtype::F32:
        return "f32";
    case Dtype::F64:
        return "f64";
    }

    return "?";
}

namespace {

std::string spelling(const Extraction &model, const TypeUse &use) {
    const Type &type = model.types[static_cast<size_t>(use.type)];
    std::string base = type.kind == Kind::Scalar ? dtype_name(type.dtype) : type.cxx;
    switch (use.form) {
    case Form::Value:
        return base;
    case Form::LRef:
        return base + "&";
    case Form::ConstLRef:
        return "const " + base + "&";
    case Form::Pointer:
        return base + "*";
    case Form::ConstPointer:
        return "const " + base + "*";
    case Form::UniquePtr:
        return "unique_ptr<" + base + ">";
    case Form::SharedPtr:
        return "shared_ptr<" + base + ">";
    case Form::WeakPtr:
        return "weak_ptr<" + base + ">";
    }

    return base;
}

const char *kind_prefix(FunctionKind kind) {
    switch (kind) {
    case FunctionKind::Free:
        return "";
    case FunctionKind::Ctor:
        return "new:";
    case FunctionKind::Method:
        return "method:";
    case FunctionKind::Getter:
        return "get:";
    case FunctionKind::Setter:
        return "set:";
    }

    return "";
}

std::string flatten(const std::vector<std::string> &scope) {
    std::string out;
    for (const std::string &s : scope) {
        out += s + "_";
    }

    return out;
}

} // namespace

std::string canonical_signature(const Extraction &model, const Function &f) {
    std::string out = std::string(kind_prefix(f.kind)) + f.qualified_name() +
              (f.const_method ? " const" : "") + "(";
    for (size_t i = 0; i < f.params.size(); i++) {
        out += (i > 0 ? "," : "") + spelling(model, f.params[i].use);
    }

    return out + ")->" + spelling(model, f.ret);
}

std::string shim_symbol(const std::string &library, const Extraction &model, const Function &f,
            bool disambiguate) {
    uint32_t hash = 2166136261u; // FNV-1a
    std::string signature = canonical_signature(model, f);
    if (disambiguate) {
        signature += "/" + f.native_name + ":" + f.pointer_type;
        for (const auto &p : f.params) {
            signature += ";" + model.types[static_cast<size_t>(p.use.type)].cxx;
        }
    }

    for (unsigned char c : signature) {
        hash = (hash ^ c) * 16777619u;
    }

    std::string name = flatten(f.scope);
    if (f.kind == FunctionKind::Getter) {
        name += "get_";
    } else if (f.kind == FunctionKind::Setter) {
        name += "set_";
    }

    name += f.name;
    char hex[16];
    std::snprintf(hex, sizeof hex, "%08x", hash);
    return "xp_" + library + "__" + name + "__" + hex;
}

std::string type_symbol(const std::string &library, const ClassDecl &c) {
    return "xp_" + library + "__type_" + flatten(c.scope) + c.name;
}

std::string struct_c_name(const std::string &library, const StructDecl &s) {
    return "xp_" + library + "__" + flatten(s.scope) + s.name;
}

} // namespace xport
