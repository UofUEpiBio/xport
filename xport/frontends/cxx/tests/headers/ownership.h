#pragma once
namespace o {
class Node {
public:
	int value() const { return 1; }
};

class Owner {
public:
	Node &first();
	Node *take();
};

Node &global_node();
Node &pick(Node &a);
} // namespace o
