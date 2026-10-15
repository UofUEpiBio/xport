#ifndef XPORT_PLAN_HPP
#define XPORT_PLAN_HPP

#include <expected>
#include <optional>
#include <string>
#include <vector>

#include "api/select.hpp"
#include "config/options.hpp"

namespace xport {

struct GadType {
    std::optional<size_t> extent;
    Kind kind = Kind::Unit;
    Dtype dtype = Dtype::I32;
    std::string display;
    std::string c_name; // the C type the layer-2 header declares
    int decl = -1;	    // Enum, Struct, Class: index into the model's enums, structs, classes
    std::vector<int> args;				 // GAD type ids: elements or pointee
    Indirection indirection;			 // Pointer
    std::vector<std::pair<std::string, int>> fields; // Struct: name and GAD type id
};

struct Plan {
    enum class ConversionKind { Extract, Reconstruct };
    struct Conversion {
        size_t owner;
        ConversionKind kind;
    };
    const Options *options = nullptr;
    const Selection *selection = nullptr;
    std::vector<GadType> types; // in creation order: a type comes after the types it contains
    std::vector<int> gad_of;    // model type id -> GAD type id (-1: not used)
    std::vector<int> class_gad_type;  // class index -> GAD type id
    int unit_gad = -1;		  // the GAD's Unit type (a release function returns it)
    std::vector<std::string> symbols; // per model function
    std::vector<std::string> type_symbols;		    // per class: its xp_type_info
    std::vector<std::string> release_symbols;	    // per class: its release function
    std::vector<std::optional<Conversion>> conversions; // per model function

    const Extraction &model() const { return selection->model; }
    const GadType &gad_type(int model_type) const {
        return types[static_cast<size_t>(gad_of[static_cast<size_t>(model_type)])];
    }
};

std::expected<Plan, std::string> make_plan(const Options &options, const Selection &selection);

std::string shim_header_name(const std::string &library); // "xp_<lib>.h"

bool needs_release(Kind kind);

} // namespace xport

#endif
