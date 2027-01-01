#ifndef XPORT_AST_LOWERING_HPP
#define XPORT_AST_LOWERING_HPP

#include <clang/AST/ASTContext.h>
#include <clang/AST/DeclCXX.h>
#include <clang/AST/DeclTemplate.h>
#include <clang/Basic/SourceManager.h>
#include <clang/Sema/Sema.h>

#include <expected>
#include <optional>
#include <set>
#include <string>
#include <string_view>
#include <unordered_map>
#include <utility>
#include <vector>

#include "api/infer.hpp"
#include "api/model.hpp"
#include "config/options.hpp"
#include "contracts/callback.hpp"
#include "contracts/consume.hpp"
#include "contracts/direction.hpp"
#include "contracts/exception.hpp"
#include "contracts/ownership.hpp"
#include "contracts/pointer.hpp"
#include "contracts/pointer_resolver.hpp"

namespace xport::ast {

using namespace clang;

class Lowering {
	const Options &options_;
	Extraction &out_;
	ASTContext *context_ = nullptr;
	Sema *sema_ = nullptr;
	std::unordered_map<std::string, int> type_ids_;
	std::unordered_map<std::string, std::string> failed_;
	ClassTemplateDecl *adapt_template_ = nullptr;
	std::set<const clang::Type *> adapting_;
	std::set<std::string> seen_functions_;
	std::vector<std::pair<const CXXRecordDecl *, int>> pending_;
	std::vector<int> class_types_;

	std::unordered_map<const CXXRecordDecl *, Instantiation> specializations_;
	std::set<const FunctionTemplateDecl *> configured_functions_;

	struct SignatureContext {
		bool active = false;
		std::string declaration;
		std::vector<std::string> parameters;
		std::string parameter;
		int self_index = -1;
		std::unordered_map<std::string, PointerFacts> inline_facts;
		std::unordered_map<std::string, contracts::FactSet> inline_callbacks;
		std::vector<std::string> path;
		bool input = true;
		bool has_object = false;
		FunctionClass function = FunctionClass::Free;
		std::string instance;
		std::vector<std::string> scope;
		const Directives *directives = nullptr;
		std::vector<Evidence> evidence;
		std::vector<bool> next_is_integer;
	};

	SignatureContext context_signature_;
	PointerContractResolver pointer_contracts_;
	CallbackContractResolver callback_contracts_;
	OwnershipResolver ownership_;
	DirectionResolver direction_;
	ConsumeResolver consume_;
	ExceptionResolver exception_;
	InferContracts infer_contracts_{ownership_, direction_, consume_};

	struct Suspended {
		SignatureContext &slot;
		SignatureContext saved;
		explicit Suspended(SignatureContext &s) : slot(s), saved(s) { slot = {}; }
		~Suspended() { slot = std::move(saved); }
	};

	struct PathStep {
		SignatureContext &slot;
		bool saved_input;
		PathStep(SignatureContext &s, std::string segment, std::optional<bool> input = std::nullopt)
		    : slot(s), saved_input(s.input) {
			slot.path.push_back(std::move(segment));
			if (input) {
				slot.input = *input;
			}
		}

		~PathStep() {
			slot.path.pop_back();
			slot.input = saved_input;
		}
	};

	const SourceManager &sm() const { return context_->getSourceManager(); }
	const PrintingPolicy &policy() const { return context_->getPrintingPolicy(); }

	int intern(Type type);
	bool is_adapted(const CXXRecordDecl *rd);

	// The xport::adapt specialization for a class, or null if it has none.
	std::expected<const ClassTemplateSpecializationDecl *, std::string> adapter_for(QualType type);

	Location locate(const Decl *decl) const;

	void directive_error(const Decl *decl, const std::string &name, const std::string &message) const;

	std::optional<Directives> directives_for(const Decl *decl, const std::string &name,
						 std::string_view configured_representation = {}) const;

	static ExportName exported_name(const Directives &directives);

	static bool ignored(const Directives &directives);

	bool apply(const Decl *decl, Function &f, const Directives &directives);

	std::optional<std::string> refuse(const NamedDecl *decl, const Location &where) const;

	std::expected<int, std::string> register_enum(const clang::EnumDecl *decl);

	bool is_struct_like(const CXXRecordDecl *rd, bool explicit_value) const;

	std::expected<int, std::string> register_struct(const CXXRecordDecl *rd, const std::string &cxx,
							const std::vector<std::string> &parts, const Location &where,
							RepresentationSource source);

	std::expected<int, std::string> register_class(const CXXRecordDecl *rd, const std::string &cxx,
						       const std::vector<std::string> &parts, const Location &where,
						       RepresentationSource source);

public:
	std::expected<int, std::string> register_record(const CXXRecordDecl *record, bool classes_only = false);

private:
	std::expected<int, std::string> unit();

	static bool is_char(QualType t);

	static std::vector<QualType> template_types(const ClassTemplateSpecializationDecl *spec);

	std::expected<int, std::string> lower_collection_element(QualType element);

	std::string where_now() const;

	std::expected<void, std::string> resolve_callable_use(TypeUse &use);

	PointerSite site_here(const std::string &path) const;

	std::expected<int, std::string> lower_pointer(QualType pointer);

	enum class HandleVector { Unsupported, SharedOnly, Snapshot, Borrowed };

	std::expected<int, std::string> lower_adapted(QualType type, const std::string &written,
						      const ClassTemplateSpecializationDecl *adapter,
						      HandleVector handle_vector);

	// A type an adapter names, and how it was spelled once lowered.
	struct Part {
		QualType type;
		std::string cxx;
	};

	std::expected<std::string, std::string> spelling(QualType type, const std::vector<Part> &parts) const;

	std::expected<void, std::string> lower_parts(Type &made, const std::vector<QualType> &parts,
						     const std::string &written, std::vector<Part> &spelled);

	std::expected<void, std::string> lower_items(Type &made, const std::vector<QualType> &parts, bool data,
						     const std::string &written, HandleVector handle_vector,
						     std::vector<Part> &spelled);

	void add_adapter_file(const ClassTemplateSpecializationDecl *adapter);

	std::expected<int, std::string> lower_handle_element(Type &sequence, QualType item_type,
							     HandleVector handle_vector);

	bool callback_result_has_view(int id) const;

	static void collect_pointers(const std::vector<Type> &types, int id, std::vector<const Type *> &out);

	std::optional<std::expected<int, std::string>> lower_callback_handle(QualType param);

	std::optional<std::expected<int, std::string>>
	lower_callback_borrowed_result(QualType result, const FunctionProtoType *signature);

	std::optional<std::expected<int, std::string>> lower_callback_class_result(QualType result);

	int shared_handle_value(int pointee, const std::string &holder);

	std::expected<int, std::string> lower_callback_inout(QualType param);

	// `declared` is the library's own callable type; an override's callback has none, and is a std::function.
	std::expected<int, std::string> lower_callback(const FunctionProtoType *signature, const std::string &display,
						       QualType declared = {});

	std::expected<int, std::string> lower_value_inner(QualType t,
							  HandleVector handle_vector = HandleVector::Unsupported);

	std::expected<int, std::string> lower_value(QualType t);

	// A type whose adapter has one of the ownership shapes.
	struct SmartPointer {
		Form form;
		QualType pointee;
		QualType type;
		const ClassTemplateSpecializationDecl *adapter;
	};

	std::optional<SmartPointer> smart_pointer(QualType t);

	bool has_member(const ClassTemplateSpecializationDecl *adapter, std::string_view name) const;

	std::expected<void, std::string> check_members(const ClassTemplateSpecializationDecl *adapter,
						       std::string_view shape, const std::string &written) const;

	// How the library spells the pointer, given how its pointee was lowered.
	std::expected<std::string, std::string> holder_of(const SmartPointer &pointer, const std::string &pointee);

public:
	std::expected<TypeUse, std::string> lower_use(QualType t, bool result = false);

	std::expected<TypeUse, std::string> lower_result(QualType t);

private:
	bool is_nothrow(const FunctionDecl *fd);

	std::vector<Thrown> thrown_types(const FunctionDecl *fd);

	std::expected<void, std::string> lower_signature(const FunctionDecl *fd, Function &f,
							 const Directives &directives);

	void skip(const std::string &name, const Location &where, std::string reason, bool quiet = false);

	void unsupported_function(const FunctionDecl *fd, const std::string &name, std::string reason);

	std::string constructor_signature(const Function &f) const;

	bool first_sighting(const Function &f);

	void add_member(const FunctionDecl *fd, Function f, std::optional<TypeUse> result = std::nullopt);

	void add_getter_and_setter(const FieldDecl *field, int class_index, const std::vector<std::string> &scope);

	bool contains_pointer(int type) const;

	bool contains_view(int type) const;
	bool holds_class(int type) const;

	static std::string operator_name(const FunctionDecl *fn);

	std::vector<VirtualOverride> virtual_overrides(const CXXRecordDecl *rd);

	void collect_bases(const CXXRecordDecl *record, int index);

	void extract_members(const CXXRecordDecl *rd, int class_index);

public:
	Lowering(const Options &options, Extraction &out, PointerContractResolver pointer_contracts,
		 CallbackContractResolver callback_contracts, OwnershipResolver ownership, DirectionResolver direction,
		 ConsumeResolver consume, ExceptionResolver exception)
	    : options_(options), out_(out), pointer_contracts_(std::move(pointer_contracts)),
	      callback_contracts_(std::move(callback_contracts)), ownership_(std::move(ownership)),
	      direction_(std::move(direction)), consume_(std::move(consume)), exception_(std::move(exception)) {}

	const PointerContractResolver &pointer_contracts() const { return pointer_contracts_; }
	const CallbackContractResolver &callback_contracts() const { return callback_contracts_; }
	const OwnershipResolver &ownership() const { return ownership_; }
	const DirectionResolver &direction() const { return direction_; }
	const ConsumeResolver &consume() const { return consume_; }
	const ExceptionResolver &exception() const { return exception_; }

	void begin(ASTContext &context, Sema &sema);

	void drain_classes();

	static std::string template_suffix(const std::string &concrete);

	void add_function_instance(const FunctionDecl *fd, const Instantiation &entry);

	void configure_templates(TranslationUnitDecl *unit);

	const SourceManager &source_manager() const { return sm(); }

	void add_free_function(const FunctionDecl *fd, const Instantiation *instantiation = nullptr);

	void note_enum(const clang::EnumDecl *decl);

	void note_class(const CXXRecordDecl *rd);
};

} // namespace xport::ast

#endif
