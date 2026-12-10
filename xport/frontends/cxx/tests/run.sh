#!/bin/sh
set -eu
update=
if [ "${1:-}" = --update ]; then
	update=1
	shift
fi
build=${1:-_build/cxx}
here=$(dirname "$0")
tool=$build/xport-frontend-cxx
xport=${XPORT:-_build/default/xport/bin/xport.exe}
work=$(mktemp -d "${TMPDIR:-/tmp}/xport-frontend-cxx-test.XXXXXX")
trap 'rm -rf "$work"' EXIT

"$build/xport-frontend-cxx-tests"

expect() {
	if [ -n "$update" ]; then
		cp "$1" "$here/expected/$2"
	else
		diff "$1" "$here/expected/$2" || { echo "FAIL: $2 differs"; exit 1; }
	fi
}

"$tool" --help > "$work/help"
grep -Fq -- '--gad-out' "$work/help"
if "$tool" --header "$here/headers/toy.h" --library toy --gad-out "$work/invalid.gad" \
    --bad-frontend-option > /dev/null 2> "$work/invalid.err"; then
    echo "FAIL: accepted an unknown frontend option"
    exit 1
fi
grep -Fq -- '--bad-frontend-option' "$work/invalid.err"
[ ! -e "$work/invalid.gad" ]

if "$tool" --header "$here/headers/toy.h" --library toy --gad-out "$work/invalid.gad" \
    --profile sloppy > /dev/null 2> "$work/invalid.err"; then
    echo "FAIL: accepted an unknown pointer profile"
    exit 1
fi
grep -Fq -- '--profile' "$work/invalid.err"
[ ! -e "$work/invalid.gad" ]

"$tool" --header "$here/headers/toy.h" --library toy --gad-out "$work/toy.gad" > "$work/toy.tar" 2> "$work/toy.err"
[ ! -s "$work/toy.err" ] || { echo "FAIL: toy.h should parse without a diagnostic"; cat "$work/toy.err"; exit 1; }
"$xport" dump-gad "$work/toy.gad" > "$work/toy.sexp"
expect "$work/toy.sexp" toy.gad.sexp

cat > "$work/strict_enum.hpp" <<'EOF'
enum class Large : unsigned long long { value = ~0ULL };
EOF
if "$tool" --header "$work/strict_enum.hpp" --library strict --gad-out "$work/strict.gad" \
	> "$work/strict.tar" 2> "$work/strict.err"; then
	echo "FAIL: a standalone unsupported enum must fail generation"
	exit 1
fi
grep -Fq 'cannot bind Large: enum Large: enumerator value' "$work/strict.err"
test ! -s "$work/strict.tar"
test ! -e "$work/strict.gad"
cat > "$work/strict_enum.toml" <<'EOF'
[library]
name = "strict"
[input]
header = "strict_enum.hpp"
[[rule]]
select = "Large"
set = { ignore = true }
EOF
"$xport" gen --config "$work/strict_enum.toml" --set frontend.exe="$tool" > "$work/ignored.tar"
tar -tf "$work/ignored.tar" > /dev/null

cat > "$work/strict_r.hpp" <<'EOF'
class Layer {
public:
	int clone() const { return 1; }
};
EOF
if "$xport" gen --set library.name=strict --set input.header="$work/strict_r.hpp" \
	--set frontend.exe="$tool" > "$work/strict_r.tar" 2> "$work/strict_r.err"; then
	echo "FAIL: an unsupported R method must fail generation"
	exit 1
fi
grep -Fq 'skipped Layer::clone: clone is a name R6 reserves' "$work/strict_r.err"
test ! -s "$work/strict_r.tar"
"$xport" gen --set library.name=strict --set input.header="$work/strict_r.hpp" \
	--set frontend.exe="$tool" --set output.allow_partial=true \
	> "$work/strict_r.tar" 2> "$work/strict_r.err"
grep -Fq 'warning: r backend: skipped Layer::clone' "$work/strict_r.err"
tar -tf "$work/strict_r.tar" > /dev/null

"$tool" --allow-partial --header "$here/headers/mixed.h" --library mixed --gad-out "$work/mixed.gad" > /dev/null 2> "$work/mixed.err"
sed "s|$(cd "$here" && pwd)/headers/||" "$work/mixed.err" > "$work/mixed.warnings"
expect "$work/mixed.warnings" mixed.warnings
"$xport" dump-gad "$work/mixed.gad" > "$work/mixed.sexp"
expect "$work/mixed.sexp" mixed.gad.sexp

"$tool" --allow-partial --header "$here/headers/features.h" --library features --gad-out "$work/features.gad" > "$work/features.tar" 2> /dev/null
: > "$work/features.explain"
for symbol in f::shout f::next f::mid f::retag f::half f::pick f::split f::two f::fail f::Color f::Point f::Tagged \
	f::Counter f::Counter::new f::Counter::add f::Counter::self f::Counter::name f::Counter::zero f::Counter::count \
	f::Counter::label f::make; do
	"$xport" explain --gad "$work/features.gad" "$symbol" >> "$work/features.explain"
done
expect "$work/features.explain" features.explain

"$tool" --allow-partial --header "$here/headers/infer.h" --library infer --gad-out "$work/infer.gad" > /dev/null 2> "$work/infer.err"
sed "s|$(cd "$here" && pwd)/headers/||" "$work/infer.err" > "$work/infer.warnings"
expect "$work/infer.warnings" infer.warnings
: > "$work/infer.explain"
for symbol in by_value by_const_ref by_ref by_const_ptr by_ptr take_unique take_shared take_weak ret_value ret_unique \
	ret_shared ret_weak ret_const_ref ret_ptr text_in text_const_ref text_inout text_out int_inout int_read_first \
	int_pointer int_pointer_out int_pointer_read_first int_pointer_in int_pointer_result; do
	"$xport" explain --gad "$work/infer.gad" "t::$symbol" | awk 'NR == 1 || NR > 6' >> "$work/infer.explain"
done
expect "$work/infer.explain" infer.explain
"$xport" explain --gad "$work/infer.gad" t::int_pointer_in | grep -q 'declared non-throwing'

cat > "$work/record.h" <<'HEADER'
#include <xport.h>
namespace t {
struct XPORT_ANNO("xport:representation = identity") Record;
#ifdef XPORT_TEST_CONFLICT
struct XPORT_ANNO("xport:representation=value") Record;
#endif
struct Record { int value; };
}
HEADER
"$tool" --header "$work/record.h" --library records --gad-out "$work/records.gad" > /dev/null
"$xport" explain --gad "$work/records.gad" t::Record | grep -Fq 'decided by: inline (annotated as an identity type)'
"$xport" gen --set library.name=records --set input.header="$work/record.h" --set frontend.exe="$tool" \
	--set frontend.cxx.value_types=t::Record --set output.emit_gad=true > "$work/records.tar"
tar -xOf "$work/records.tar" gad.cbor > "$work/records.gad"
"$xport" explain --gad "$work/records.gad" t::Record | grep -Fq 'decided by: config (configured as a value aggregate)'
if "$tool" --header "$work/record.h" --library records --gad-out "$work/records.gad" -- -DXPORT_TEST_CONFLICT \
	> /dev/null 2> "$work/records.err"; then
	echo "FAIL: conflicting record annotations must fail"
	exit 1
fi
grep -Fq 'conflicting xport representation directives' "$work/records.err"

"$tool" --allow-partial --header "$here/headers/pointers.h" --library p --gad-out "$work/p.gad" > "$work/p.tar" 2> "$work/p.err"
sed "s|$(cd "$here" && pwd)/headers/||" "$work/p.err" > "$work/p.warnings"
expect "$work/p.warnings" pointers.warnings
: > "$work/p.explain"
for symbol in read_one update_one sum_fixed sum_counted scale_counted length_nul bump_all sum_all each Store::new \
	Store::adopt peek references_are_calls conv_free Evidence::new Evidence::read Evidence::captured nonnull_one \
	handle_ref handle_ptr_free Holder::hold_stated Holder::hold_retained Observer::new handle_forever RefKeeper::new Copier::new; do
	"$xport" explain --gad "$work/p.gad" "p::$symbol" | awk 'NR == 1 || NR > 6' >> "$work/p.explain"
done
expect "$work/p.explain" pointers.explain
"$xport" gen --set library.name=p --set input.header="$here/headers/pointers.h" --set frontend.exe="$tool" \
	--set output.allow_partial=true --set output.emit_gad=true \
	--set 'frontend.cxx.pointer_facts+=p::no_extent#x=extent:one,lifetime:call' \
	--set 'frontend.cxx.pointer_facts+=p::read_one#x=lifetime:program' \
	--set 'frontend.cxx.pointer_facts+=p::nowhere#x=extent:one' > "$work/p2.tar" 2> "$work/p2.err"
tar -xOf "$work/p2.tar" gad.cbor > "$work/p2.gad"
"$xport" explain --gad "$work/p2.gad" p::no_extent | grep -Fq '(config: pointee writable'
"$xport" explain --gad "$work/p2.gad" p::read_one | grep -Fq 'lifetime call'
grep -Fq "pointer fact for 'p::nowhere' parameter 'x' matched no pointer" "$work/p2.err"
"$xport" gen --set library.name=p --set input.header="$here/headers/pointers.h" --set frontend.exe="$tool" \
	--set output.allow_partial=true --set output.emit_gad=true \
	--set "frontend.cxx.pointer_rules+=mine/const-methods: in_namespace('p') and function.kind == 'method' and param.const and param.pointee != 'class' => lifetime:call" \
	--set "frontend.cxx.pointer_rules+=mine/idle: param.form == 'reference' and param.nested => nullable:true" \
	> "$work/p3.tar" 2> "$work/p3.err"
tar -xOf "$work/p3.tar" gad.cbor > "$work/p3.gad"
"$xport" explain --gad "$work/p3.gad" p::Sink::feed | grep -Fq 'lifetime from rule mine/const-methods'
grep -Fq "pointer rule 'mine/idle' answered no question" "$work/p3.err"
if "$xport" gen --set library.name=p --set input.header="$here/headers/pointers.h" --set frontend.exe="$tool" \
	> /dev/null 2> "$work/p4.err"; then
	echo "FAIL: an open pointer fact must fail generation by default"
	exit 1
fi
grep -Fq "p::Sink::feed" "$work/p4.err"
"$xport" gen --set library.name=p --set input.header="$here/headers/pointers.h" --set frontend.exe="$tool" \
	--set output.allow_partial=true > /dev/null 2> "$work/p4.err"
grep -Fq "p::Sink::feed" "$work/p4.err"
if "$xport" gen --set library.name=p --set input.header="$here/headers/pointers.h" --set frontend.exe="$tool" \
	--set frontend.cxx.profile=strict > /dev/null 2> "$work/p4.err"; then
	echo "FAIL: the strict profile no longer exists"
	exit 1
fi
if "$xport" gen --set library.name=p --set input.header="$here/headers/pointers.h" --set frontend.exe="$tool" \
	--set "frontend.cxx.pointer_rules+=bad: param.name == 'n' => extent:one" > /dev/null 2> "$work/p5.err"; then
	echo "FAIL: a rule on a name must be refused"
	exit 1
fi
grep -Fq "unknown field 'param.name'" "$work/p5.err"

cb_gen() {
	"$xport" gen --set library.name=cb --set input.header="$here/headers/callbacks.h" --set frontend.exe="$tool" \
		--set output.emit_gad=true \
		--set 'frontend.cxx.callback_facts+=cb::each_configured#visit=invocation:any_thread' \
		--set 'frontend.cxx.callback_facts+=cb::each_later#visit=invocation:calling_thread' \
		--set 'frontend.cxx.callback_facts+=cb::nowhere#visit=invocation:any_thread' "$@"
}
if cb_gen > "$work/c0.tar" 2> "$work/c0.err"; then
	echo "FAIL: an off-thread callable must not bind to an R closure by default"
	exit 1
fi
grep -Fq "cb::each_later: parameter 'visit': the provider may call it from another thread (stated by annotation)" "$work/c0.err"
grep -Fq "cb::each_configured: parameter 'visit': the provider may call it from another thread (stated by config)" "$work/c0.err"
test ! -s "$work/c0.tar"
cb_gen --set output.allow_partial=true > "$work/c.tar" 2> "$work/c.err"
grep -Fq "callback fact for 'cb::nowhere' parameter 'visit' matched no callback" "$work/c.err"
tar -xOf "$work/c.tar" gad.cbor > "$work/c.gad"
tar -xOf "$work/c.tar" r/R/cb.R > "$work/c.R"
grep -Fq 'each_now' "$work/c.R"
grep -Fq 'each_unspecified' "$work/c.R"
if grep -Fq 'each_later' "$work/c.R" || grep -Fq 'each_configured' "$work/c.R"; then
	echo "FAIL: an off-thread callable must be skipped"
	exit 1
fi
: > "$work/c.explain"
for symbol in each_now each_later each_configured each_unspecified; do
	"$xport" explain --gad "$work/c.gad" "cb::$symbol" | awk 'NR == 1 || /invocation:/ || /^  visit/' >> "$work/c.explain"
done
expect "$work/c.explain" callbacks.explain
if "$xport" gen --set library.name=cb --set input.header="$here/headers/callbacks.h" --set frontend.exe="$tool" \
	--set 'frontend.cxx.callback_facts+=cb::each_configured#visit=invocation:sometimes' \
	> /dev/null 2> "$work/c1.err"; then
	echo "FAIL: an unknown invocation context must be refused"
	exit 1
fi
grep -Fq "callback fact 'invocation' is 'sometimes', expected calling_thread or any_thread" "$work/c1.err"

own_gen() {
	"$xport" gen --set library.name=o --set input.header="$here/headers/ownership.h" --set frontend.exe="$tool" \
		--set output.allow_partial=true --set output.emit_gad=true "$@"
}
own_gen > "$work/o0.tar" 2> "$work/o0.err"
grep -Fq 'o::global_node: returns a borrowed handle with no known lifetime' "$work/o0.err"
tar -xOf "$work/o0.tar" gad.cbor > "$work/o0.gad"
own_gen --set 'frontend.cxx.ownership_facts+=o::global_node#return=parent:static' \
	--set 'frontend.cxx.ownership_facts+=o::pick#return=parent:param:a' \
	--set 'frontend.cxx.ownership_facts+=o::Owner::take#return=ownership:owned' \
	--set 'frontend.cxx.ownership_facts+=o::nowhere#return=parent:static' \
	--set "frontend.cxx.ownership_rules+=mine/idle: function.kind == 'setter' => parent:static" \
	> "$work/o1.tar" 2> "$work/o1.err"
tar -xOf "$work/o1.tar" gad.cbor > "$work/o1.gad"
if grep -Fq 'no known lifetime' "$work/o1.err"; then
	echo "FAIL: a stated parent must silence the unknown-lifetime warning"
	exit 1
fi
grep -Fq "ownership fact for 'o::nowhere' parameter 'return' matched no ownership" "$work/o1.err"
grep -Fq "ownership rule 'mine/idle' answered no question" "$work/o1.err"
: > "$work/o.explain"
for g in o0 o1; do
	echo "== $g" >> "$work/o.explain"
	for symbol in Owner::first Owner::take global_node pick; do
		"$xport" explain --gad "$work/$g.gad" "o::$symbol" | awk 'NR == 1 || /^  result:/' >> "$work/o.explain"
	done
done
expect "$work/o.explain" ownership.explain
if own_gen --set 'frontend.cxx.ownership_facts+=o::global_node#return=parent:self' > /dev/null 2> "$work/o2.err"; then
	echo "FAIL: parent self needs a receiver"
	exit 1
fi
grep -Fq 'parent:self needs a member function' "$work/o2.err"
if own_gen --set 'frontend.cxx.ownership_facts+=o::Owner::first#return=ownership:owned' > /dev/null 2> "$work/o3.err"; then
	echo "FAIL: ownership cannot contradict the native type"
	exit 1
fi
grep -Fq 'ownership:owned contradicts the result type, which is borrowed' "$work/o3.err"

par_gen() {
	"$xport" gen --set library.name=d --set input.header="$here/headers/params.h" --set frontend.exe="$tool" \
		--set output.allow_partial=true --set output.emit_gad=true "$@"
}
par_explain() {
	for symbol in fill_first fill take take_ref fail; do
		"$xport" explain --gad "$1" "d::$symbol" | awk 'NR == 1 || /^  (x|t):/ || /decided by/ || /^      (inferred|config):.*(T\*|T&|non-const|reporting|direction)/' >> "$2"
	done
}
par_gen > "$work/d0.tar" 2> "$work/d0.err"
tar -xOf "$work/d0.tar" gad.cbor > "$work/d0.gad"
par_gen --set 'frontend.cxx.direction_facts+=d::fill#x=direction:out' \
	--set "frontend.cxx.consume_rules+=mine/nonnull: param.form == 'pointer' => nullable:false" \
	--set 'frontend.cxx.exception_facts+=d::fail#function=reporting:status' \
	--set 'frontend.cxx.direction_facts+=d::nowhere#x=direction:in' > "$work/d1.tar" 2> "$work/d1.err"
tar -xOf "$work/d1.tar" gad.cbor > "$work/d1.gad"
grep -Fq "direction fact for 'd::nowhere' parameter 'x' matched no direction" "$work/d1.err"
: > "$work/d.explain"
echo "== default" >> "$work/d.explain"
par_explain "$work/d0.gad" "$work/d.explain"
echo "== stated" >> "$work/d.explain"
par_explain "$work/d1.gad" "$work/d.explain"
expect "$work/d.explain" params.explain
refuse() {
	if par_gen "$@" > /dev/null 2> "$work/d2.err"; then
		echo "FAIL: this contract must be refused: $*"
		exit 1
	fi
}
refuse --set frontend.cxx.profile=none
grep -Fq "d::fill: parameter 'x': missing direction fact" "$work/d2.err"
refuse --set 'frontend.cxx.consume_rules+=-modern/pointer-like-argument-nullable'
grep -Fq "missing consume fact 'nullable'" "$work/d2.err"
refuse --set 'frontend.cxx.consume_rules+=-modern/no-such-rule'
grep -Fq "no built-in consume rule named 'modern/no-such-rule'" "$work/d2.err"
par_gen --set frontend.cxx.profile=none \
	--set 'frontend.cxx.direction_facts+=d::fill#x=direction:inout' \
	--set 'frontend.cxx.direction_facts+=d::fill_first#x=direction:out' \
	--set 'frontend.cxx.consume_facts+=d::take#t=nullable:true' > /dev/null 2> "$work/d3.err"
refuse --set 'frontend.cxx.direction_facts+=d::read#x=direction:out'
grep -Fq "direction:out needs a parameter the callee can write, but this one is read-only" "$work/d2.err"
refuse --set 'frontend.cxx.consume_facts+=d::take_ref#t=nullable:true'
grep -Fq "nullable:true contradicts the parameter type" "$work/d2.err"
refuse --set 'frontend.cxx.exception_facts+=d::fail#function=reporting:sometimes'
grep -Fq "exception fact 'reporting' is 'sometimes', expected exceptions or status" "$work/d2.err"

"$tool" --allow-partial --header "$here/headers/stdlib.hpp" --library std --gad-out "$work/std.gad" > /dev/null 2>&1 || { echo "FAIL: stdlib.hpp should parse"; exit 1; }
if "$tool" --header "$here/headers/broken.hpp" --library broken --gad-out "$work/b.gad" > /dev/null 2>&1; then
	echo "FAIL: broken.hpp should not parse"
	exit 1
fi

# The runtime headers come from the driver's archive; here they are taken from the source tree.
abi=$here/../../../abi
runtime=$here/../runtime
llvm=$("$here/../../../../scripts/llvm_prefix.sh")
sdk=${SDKROOT:-$(xcrun --show-sdk-path 2> /dev/null || true)}
cxx() { # cxx DIR PROVIDERDIR FLAGS...
	dir=$1 provider=$2
	shift 2
	"$llvm/bin/clang++" "$@" -fsyntax-only -Wall -Wextra -Werror -nostdinc++ -isystem "$llvm/include/c++/v1" \
		${sdk:+-isysroot "$sdk"} -I"$dir" -I"$abi" -I"$runtime" -I"$provider" "$dir"/xp_*.cpp
}
for lib in toy features infer p; do
	mkdir "$work/shim_$lib"
	case $lib in
	toy) tar -xf "$work/toy.tar" -C "$work/shim_toy" ;;
	features) tar -xf "$work/features.tar" -C "$work/shim_features" ;;
	infer) "$tool" --allow-partial --header "$here/headers/infer.h" --library infer --gad-out "$work/i.gad" 2> /dev/null | tar -xf - -C "$work/shim_infer" ;;
	p) tar -xf "$work/p.tar" -C "$work/shim_p" ;;
	esac
	printf '#include "xp_%s.h"\nint main(void) { return 0; }\n' "$lib" > "$work/shim_$lib/h.c"
	cc -std=c99 -pedantic -Wall -Wextra -Werror -fsyntax-only -I"$work/shim_$lib" -I"$abi" "$work/shim_$lib/h.c"
	cxx "$work/shim_$lib" "$here/headers" -std=c++17
	cxx "$work/shim_$lib" "$here/headers" -std=c++23
done
for mode in hardcoded prefer-hardcoded prefer-rtti rtti; do
	mkdir "$work/mode_$mode"
	"$tool" --allow-partial --header "$here/headers/features.h" --library features --exception-names $mode --gad-out "$work/m.gad" 2> /dev/null | tar -xf - -C "$work/mode_$mode"
	cxx "$work/mode_$mode" "$here/headers" -std=c++17
	if [ $mode = rtti ]; then
		if cxx "$work/mode_$mode" "$here/headers" -std=c++17 -fno-rtti > "$work/rtti.out" 2>&1; then
			echo "FAIL: exception_names = rtti must not compile without RTTI"
			exit 1
		fi
		grep -q 'needs a shim compiled with RTTI' "$work/rtti.out" || { echo "FAIL: rtti mode's error is not the explained one"; cat "$work/rtti.out"; exit 1; }
	else
		cxx "$work/mode_$mode" "$here/headers" -std=c++17 -fno-rtti
	fi
done
cat > "$work/directives.template" <<'HEADER'
#include <xport.h>
namespace d {
DIRECTIVE(rename=renamed)
DIRECTIVE(min.i=1)
DIRECTIVE(max.i=10)
inline int original(int i) { return i; }
DIRECTIVE(dir.x=out)
inline void put(int& x) { x = 1; }
IGNORE_ATTR
inline int hidden() { return 0; } IGNORE_COMMENT
RECORD_DIRECTIVE
struct RECORD_ATTR Thing {
	int value;
	static int count() { return 1; }
	int sum(int self, int self_arg) const { return self + self_arg; }
};
DIRECTIVE(parent=owner)
DIRECTIVE(nullable=false)
inline const Thing* borrow(const Thing& owner) { return &owner; }
}
HEADER
for syntax in comment attr; do
	case $syntax in
	comment) sed -E -e 's@DIRECTIVE\(([^)]*)\)@// xport: \1@' \
		-e 's@RECORD_DIRECTIVE@// xport: representation=identity@' -e 's/RECORD_ATTR / /' \
		-e 's/IGNORE_ATTR//' -e 's@IGNORE_COMMENT@// xport: ignore=true@' "$work/directives.template" ;;
	attr) sed -E -e 's/DIRECTIVE\(([^)]*)\)/XPORT_ANNO("xport:\1")/' \
		-e 's/RECORD_DIRECTIVE//' -e 's/RECORD_ATTR/XPORT_ANNO("xport:representation=identity")/' \
		-e 's/IGNORE_ATTR/XPORT_ANNO("xport:ignore=true")/' -e 's/IGNORE_COMMENT//' "$work/directives.template" ;;
	esac > "$work/directives.hpp"
	"$tool" --header "$work/directives.hpp" --library directives --gad-out "$work/$syntax.gad" > /dev/null
done
cmp "$work/comment.gad" "$work/attr.gad"
"$xport" explain --gad "$work/attr.gad" d::Thing::sum > "$work/self.explain"
grep -Fq '  self_arg_: i32' "$work/self.explain"
grep -Fq '  self_arg: i32' "$work/self.explain"

echo "ok: cxx frontend"
