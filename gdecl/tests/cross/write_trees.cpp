#include <cstdio>

#include "trees.hpp"

int
main()
{
    using namespace trees;
    static_assert(std::is_enum_v<Color>);
    Tree leaf { Tree::Leaf {} };
    Tree branch { Tree::Branch { leaf, Tree { Tree::Branch { leaf, leaf } } } };
    Tree tagged { Tree::Tagged { Pair<gdecl::Box<Tree>, int64_t> { branch, 7 } } };
    Chain chain { 2, Chain { 1, std::nullopt } };
    Bag bag { { Bag { {} }, Bag { { Bag { {} } } } } };

    static_assert(std::three_way_comparable<Tree>);
    static_assert(std::three_way_comparable<Chain>);
    static_assert(std::equality_comparable<Bag> && !std::three_way_comparable<Bag>); // recurses through a List
    static_assert(std::three_way_comparable<Color>);
    Tree tagged_copy = tagged;
    Tree moved_from_source = branch;
    Tree moved_to = std::move(moved_from_source);
    if (!(tagged == tagged_copy) || tagged == branch || !(leaf < branch) || !(chain < Chain { 3, std::nullopt }) ||
        !(Color::Red < Color::Blue) || !(bag == Bag { { Bag { {} }, Bag { { Bag { {} } } } } }) ||
        !(moved_to == branch)) {
        return 2;
    }

    gdecl::Box<Tree> boxed { leaf };
    gdecl::Box<Tree> taken { std::move(boxed) };
    gdecl::Box<Tree> copy_of_empty { boxed };
    (void)taken;
    (void)copy_of_empty;

    Builder b;
    auto [r, r_t] = b.declare_forest();
    b.define_forest(std::move(r_t), Forest { tagged, chain, bag, Color::Green, { Color::Red, Color::Blue } });
    auto out = b.finish_cbor(r);
    if (!out) {
        return 1;
    }

    fwrite(out->data(), 1, out->size(), stdout);
    return 0;
}
