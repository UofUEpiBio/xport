#ifndef XPORT_CONTAINERS_HPP
#define XPORT_CONTAINERS_HPP

#include "api/model.hpp"

namespace xport {

// For every function the library mutates a standard container through, or returns a
// reference to one from, adds a `<name>_ref` sibling that takes or returns a handle.
void add_container_handles(Extraction &model);

} // namespace xport

#endif
