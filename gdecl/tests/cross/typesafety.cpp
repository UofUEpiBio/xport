#include "toy.hpp"

using namespace toy;

int
main()
{
    Builder b;
    auto [c, c_t] = b.declare_class();
    auto [f, f_t] = b.declare_func();
    Meta meta { std::nullopt, 0.0, {}, { 0, "" }, { 0, false } };
#if CASE == 0
    b.define_class(std::move(c_t), Class { "A", {}, {}, meta });
    b.define_func(std::move(f_t),
        Func { .name = "f", .owner = c, .ret = std::nullopt, .shape = Shape { Shape::Scalar {} }, .arity = 0 });
#elif CASE == 1	 // forging a ref
    gdecl::Ref<Class> forged { 5, 1 };
#elif CASE == 2	 // an uninitialised ref
    gdecl::Ref<Class> blank;
#elif CASE == 3	 // a body that leaves out a ref field
    Func no_owner { .name = "f", .ret = std::nullopt, .shape = Shape { Shape::Scalar {} }, .arity = 0 };
#elif CASE == 4	 // defining without giving the ticket up
    b.define_class(c_t, Class { "A", {}, {}, meta });
#elif CASE == 5	 // the ticket of one node type for another
    b.define_func(std::move(c_t),
        Func { .name = "f", .owner = c, .ret = std::nullopt, .shape = Shape { Shape::Scalar {} }, .arity = 0 });
#elif CASE == 6	 // a ref of one node type where another is expected
    Class wrong { "A", { f }, {}, meta }; // a Func where a Class is expected
#elif CASE == 7	 // ignoring what declare returns
    b.declare_class();
#elif CASE == 9	 // a type with no to_value
    struct Unrelated { };
    static_assert(gdecl::is_serializable<Unrelated>::value);
#elif CASE == 10 // ...is caught even inside containers (the container overloads accept anything)
    struct Unrelated { };
    static_assert(gdecl::is_serializable<std::vector<std::optional<Unrelated>>>::value);
#elif CASE == 8	 // an unsigned 64-bit integer does not fit an Int
    gdecl::Canon canon;
    (void)gdecl::to_value(canon, uint64_t(1));
#endif
    return 0;
}
