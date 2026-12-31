#include "evidence.hpp"

#include <clang/AST/Attr.h>
#include <clang/AST/DeclCXX.h>
#include <clang/AST/ExprCXX.h>
#include <clang/AST/ParentMapContext.h>
#include <clang/AST/RecursiveASTVisitor.h>
#include <clang/Basic/SourceManager.h>

namespace xport::ast {

using namespace clang;

namespace {

class ReferenceFinder : public RecursiveASTVisitor<ReferenceFinder> {
	const ParmVarDecl *param_;

public:
	bool found = false;
	explicit ReferenceFinder(const ParmVarDecl *param) : param_(param) {}
	bool VisitDeclRefExpr(DeclRefExpr *ref) {
		if (ref->getDecl() == param_) {
			found = true;
		}

		return !found;
	}
};

bool mentions(const Stmt *stmt, const ParmVarDecl *param) {
	ReferenceFinder finder(param);
	finder.TraverseStmt(const_cast<Stmt *>(stmt));
	return finder.found;
}

bool assigns_without_reading(const Stmt *stmt, const ParmVarDecl *param, bool pointer) {
	if (const auto *cleanups = dyn_cast<ExprWithCleanups>(stmt)) {
		stmt = cleanups->getSubExpr();
	}

	const Expr *lhs = nullptr;
	const Expr *rhs = nullptr;
	if (const auto *op = dyn_cast<BinaryOperator>(stmt); op != nullptr && op->getOpcode() == BO_Assign) {
		lhs = op->getLHS();
		rhs = op->getRHS();
	} else if (const auto *call = dyn_cast<CXXOperatorCallExpr>(stmt);
		   call != nullptr && call->getOperator() == OO_Equal && call->getNumArgs() == 2) {
		lhs = call->getArg(0);
		rhs = call->getArg(1);
	}

	if (lhs == nullptr) {
		return false;
	}

	lhs = lhs->IgnoreParenImpCasts();
	if (pointer) {
		const auto *deref = dyn_cast<UnaryOperator>(lhs);
		if (deref == nullptr || deref->getOpcode() != UO_Deref) {
			return false;
		}

		lhs = deref->getSubExpr()->IgnoreParenImpCasts();
	}

	const auto *ref = dyn_cast<DeclRefExpr>(lhs);
	return ref != nullptr && ref->getDecl() == param && !mentions(rhs, param);
}

class ParameterUses : public RecursiveASTVisitor<ParameterUses> {
	ASTContext &context_;
	const ParmVarDecl *param_;

	struct Use {
		const Expr *expr;
		bool place; // an lvalue for the parameter's pointee or referent
		bool through_pointee = false;
		bool address_taken = false;
	};

public:
	bool stored_into_member = false, stored_by_address = false, escapes = false;

	ParameterUses(ASTContext &context, const ParmVarDecl *param) : context_(context), param_(param) {}

	static bool is_this_member(const Expr *e) {
		const auto *member = dyn_cast<MemberExpr>(e->IgnoreParenImpCasts());
		return member != nullptr && isa<CXXThisExpr>(member->getBase()->IgnoreParenImpCasts());
	}

	bool VisitDeclRefExpr(DeclRefExpr *ref) {
		if (ref->getDecl() != param_) {
			return true;
		}

		Use use{ref, param_->getType()->isReferenceType()};
		while (follow(use)) {
		}

		return true;
	}

private:
	bool follow(Use &use) {
		const auto parents = context_.getParents(*use.expr);
		const Stmt *parent = parents.empty() ? nullptr : parents[0].get<Stmt>();
		if (parent == nullptr) {
			return use.place && copied_by_range_for(parents) ? false : lose();
		}

		if (discards(parent)) {
			return false;
		}

		if (const auto *cast = dyn_cast<CastExpr>(parent)) {
			return follow_cast(use, cast);
		}

		if (isa<ParenExpr>(parent) || isa<ExprWithCleanups>(parent)) {
			use.expr = cast<Expr>(parent);
			return true;
		}

		if (const auto *unary = dyn_cast<UnaryOperator>(parent)) {
			return follow_unary(use, unary);
		}

		if (const auto *subscript = dyn_cast<ArraySubscriptExpr>(parent)) {
			return subscript->getBase() == use.expr && dereference(use, subscript);
		}

		if (const auto *member = dyn_cast<MemberExpr>(parent)) {
			return follow_member(use, member);
		}

		if (const auto *conditional = dyn_cast<ConditionalOperator>(parent)) {
			if (conditional->getCond() == use.expr) {
				return false;
			}

			use.expr = conditional;
			return true;
		}

		if (const auto *binary = dyn_cast<BinaryOperator>(parent)) {
			return follow_binary(use, binary);
		}

		if (const auto *construct = dyn_cast<CXXConstructExpr>(parent)) {
			const CXXConstructorDecl *ctor = construct->getConstructor();
			return use.place && ctor->isCopyOrMoveConstructor() ? false : lose();
		}

		if (const auto *call = dyn_cast<CallExpr>(parent)) {
			return follow_call(use, call);
		}

		return lose();
	}

	bool copied_by_range_for(const DynTypedNodeList &parents) const {
		const auto *range = parents.empty() ? nullptr : parents[0].get<VarDecl>();
		if (range == nullptr || !range->isImplicit()) {
			return false;
		}

		const auto declarations = context_.getParents(*range);
		const auto *declaration = declarations.empty() ? nullptr : declarations[0].get<DeclStmt>();
		if (declaration == nullptr) {
			return false;
		}

		const auto loops = context_.getParents(*declaration);
		const auto *loop = loops.empty() ? nullptr : loops[0].get<CXXForRangeStmt>();
		return loop != nullptr && loop->getRangeStmt() == declaration &&
		       !loop->getLoopVariable()->getType()->isReferenceType();
	}

	bool lose() {
		escapes = true;
		return false;
	}

	static bool discards(const Stmt *parent) {
		return isa<CompoundStmt>(parent) || isa<IfStmt>(parent) || isa<WhileStmt>(parent) ||
		       isa<DoStmt>(parent) || isa<ForStmt>(parent) || isa<SwitchStmt>(parent) ||
		       isa<SwitchCase>(parent) || isa<UnaryExprOrTypeTraitExpr>(parent);
	}

	static bool dereference(Use &use, const Expr *result) {
		use.expr = result;
		use.place = true;
		use.through_pointee = true;
		return true;
	}

	bool follow_cast(Use &use, const CastExpr *cast) {
		const CastKind kind = cast->getCastKind();
		if (kind == CK_PointerToBoolean || kind == CK_ToVoid || (kind == CK_LValueToRValue && use.place)) {
			return false;
		}

		if (!isa<ImplicitCastExpr>(cast) && kind != CK_NoOp) {
			return lose();
		}

		use.place &= kind != CK_ArrayToPointerDecay;
		use.expr = cast;
		return true;
	}

	bool follow_unary(Use &use, const UnaryOperator *unary) {
		switch (unary->getOpcode()) {
		case UO_Deref:
			return dereference(use, unary);
		case UO_AddrOf:
			use.address_taken |= !use.through_pointee;
			use.place = false;
			use.expr = unary;
			return true;
		case UO_LNot:
			return false;
		default:
			break;
		}

		if (!use.place || !unary->isIncrementDecrementOp()) {
			return lose();
		}

		use.expr = unary;
		return unary->isPrefix();
	}

	bool follow_member(Use &use, const MemberExpr *member) {
		if (!isa<FieldDecl>(member->getMemberDecl())) {
			// A method is assumed not to hand out the object it was called on through a pointer.
			return use.through_pointee || member->isArrow() ? false : lose();
		}

		if (member->isArrow()) {
			return dereference(use, member);
		}

		if (!use.place) {
			return lose();
		}

		use.expr = member;
		return true;
	}

	bool follow_binary(Use &use, const BinaryOperator *binary) {
		if (binary->isComparisonOp()) {
			return false;
		}

		if (binary->isAssignmentOp() && binary->getLHS() == use.expr && use.place) {
			use.expr = binary;
			return true;
		}

		if (binary->getOpcode() != BO_Assign || use.place ||
		    binary->getRHS()->IgnoreParenImpCasts() != use.expr->IgnoreParenImpCasts()) {
			return lose();
		}

		if (!is_this_member(binary->getLHS())) {
			return lose();
		}

		stored_into_member = true;
		stored_by_address |= use.address_taken;
		return false;
	}

	bool follow_call(Use &use, const CallExpr *call) {
		const auto *method = dyn_cast_or_null<CXXMethodDecl>(call->getDirectCallee());
		if (method == nullptr) {
			return lose();
		}

		const bool assigns = method->isCopyAssignmentOperator() || method->isMoveAssignmentOperator();
		if (const auto *op = dyn_cast<CXXOperatorCallExpr>(call)) {
			if (op->getNumArgs() > 0 && op->getArg(0) == use.expr) {
				if (assigns) {
					use.expr = op;
					return true;
				}

				return use.through_pointee ? false : lose();
			}

			return use.place && assigns ? false : lose();
		}

		return follow_method_argument(use, call, method);
	}

	bool follow_method_argument(const Use &use, const CallExpr *call, const CXXMethodDecl *method) {
		const auto *member_call = dyn_cast<CXXMemberCallExpr>(call);
		const Expr *object = member_call != nullptr ? member_call->getImplicitObjectArgument() : nullptr;
		if (object == nullptr || !is_this_member(object) || method->getIdentifier() == nullptr ||
		    !context_.getSourceManager().isInSystemHeader(method->getLocation())) {
			return lose();
		}

		const llvm::StringRef name = method->getName();
		const bool copies = name == "push_back" || name == "insert" || name == "assign";
		if (use.place) {
			return copies ? false : lose();
		}

		if (!copies && name != "emplace_back" && name != "emplace") {
			return lose();
		}

		stored_into_member = true;
		stored_by_address |= use.address_taken;
		return false;
	}
};

} // namespace

bool written_before_read(const FunctionDecl *fd, unsigned index, bool pointer) {
	const FunctionDecl *definition = nullptr;
	if (!fd->hasBody(definition) || definition == nullptr) {
		return false;
	}

	const auto *body = dyn_cast_or_null<CompoundStmt>(definition->getBody());
	if (body == nullptr) {
		return false;
	}

	const ParmVarDecl *param = definition->getParamDecl(index);
	// A preceding statement may return early or hide control flow. Only an
	// unconditional leading assignment proves Out.
	return !body->body_empty() && assigns_without_reading(*body->body_begin(), param, pointer);
}

Evidence evidence_of(ASTContext &context, const FunctionDecl *fd, unsigned index) {
	Evidence out;
	for (const FunctionDecl *redecl : fd->redecls()) {
		const ParmVarDecl *p = redecl->getParamDecl(index);
		if (p->hasAttr<NonNullAttr>() ||
		    p->getType()->getNullability() == std::optional<NullabilityKind>(NullabilityKind::NonNull)) {
			out.nonnull = true;
		}

		if (const auto *capture = p->getAttr<LifetimeCaptureByAttr>()) {
			for (int target : capture->params()) {
				if (target == LifetimeCaptureByAttr::This) {
					out.captured = Lifetime::Object;
				} else if (target == LifetimeCaptureByAttr::Global) {
					out.captured = Lifetime::Program;
				}
			}
		}
	}

	const FunctionDecl *definition = nullptr;
	if (!fd->hasBody(definition) || definition == nullptr || definition->getBody() == nullptr) {
		return out;
	}

	out.body_visible = true;
	const ParmVarDecl *param = definition->getParamDecl(index);
	ParameterUses uses(context, param);
	uses.TraverseStmt(definition->getBody());
	if (const auto *ctor = dyn_cast<CXXConstructorDecl>(definition)) {
		for (const CXXCtorInitializer *init : ctor->inits()) {
			if (!init->isWritten()) {
				continue;
			}

			ParameterUses in_init(context, param);
			in_init.TraverseStmt(init->getInit());
			if (init->isMemberInitializer()) {
				const bool mentions = [&] {
					struct Finder : RecursiveASTVisitor<Finder> {
						const ParmVarDecl *p;
						bool found = false;
						bool VisitDeclRefExpr(DeclRefExpr *r) {
							found |= r->getDecl() == p;
							return true;
						}
					} finder;

					finder.p = param;
					finder.TraverseStmt(init->getInit());
					return finder.found;
				}();

				uses.stored_into_member |= mentions;
				const QualType member_type = init->getMember()->getType();
				uses.stored_by_address |=
				    mentions && (member_type->isReferenceType() || member_type->isPointerType());
			} else {
				uses.escapes |= in_init.escapes || in_init.stored_into_member;
			}
		}
	}

	out.stored_into_member = uses.stored_into_member;
	out.stored_by_address = uses.stored_by_address;
	out.escapes = uses.escapes;
	out.only_read = !uses.stored_into_member && !uses.escapes;
	return out;
}

} // namespace xport::ast
