#ifndef XPORT_SELECT_HPP
#define XPORT_SELECT_HPP

#include <string>
#include <vector>

#include "api/model.hpp"
#include "config/options.hpp"

namespace xport {

struct Selection {
    Extraction model;
    std::vector<std::string> includes;
};

Selection select(const Options &options, Extraction extraction);

} // namespace xport

#endif
