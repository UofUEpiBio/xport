#include "extract.hpp"

#include <clang/AST/ASTConsumer.h>
#include <clang/AST/ASTContext.h>
#include <clang/AST/Attr.h>
#include <clang/AST/CXXInheritance.h>
#include <clang/AST/Decl.h>
#include <clang/AST/DeclCXX.h>
#include <clang/AST/DeclTemplate.h>
#include <clang/AST/ExprCXX.h>
#include <clang/AST/ParentMapContext.h>
#include <clang/AST/RawCommentList.h>
#include <clang/AST/RecursiveASTVisitor.h>
#include <clang/Basic/Diagnostic.h>
#include <clang/Frontend/CompilerInstance.h>
#include <clang/Frontend/FrontendAction.h>
#include <clang/Lex/Lexer.h>
#include <clang/Sema/Sema.h>
#include <clang/Tooling/ArgumentsAdjusters.h>
#include <clang/Tooling/CompilationDatabase.h>
#include <clang/Tooling/JSONCompilationDatabase.h>
#include <clang/Tooling/Tooling.h>
#include <llvm/Support/FileSystem.h>

#include <algorithm>
#include <cstdio>
#include <cstdlib>
#include <set>
#include <unordered_map>

#include "callback/contract.hpp"
#include "consume/contract.hpp"
#include "direction/contract.hpp"
#include "exception/contract.hpp"
#include "ownership/contract.hpp"
#include "paths.hpp"
#include "pointer/contract.hpp"
#include "pointer/resolver.hpp"
#include "provider_header.hpp"

namespace xport::ast {

namespace {

using namespace clang;

std::optional<llvm::StringRef> comment_directive(llvm::StringRef line) {
    line = line.trim();
    if (line.consume_front("//")) {
        line = line.ltrim("/!< \t");
        if (line.starts_with("xport:")) {
            return line;
        }
    }

    return std::nullopt;
}

std::vector<std::string> annotation_texts(const Decl *decl, const ASTContext &context) {
    std::vector<std::string> texts;
    for (const auto *attr : decl->specific_attrs<AnnotateAttr>()) {
        texts.push_back(attr->getAnnotation().str());
    }

    const auto &sm = context.getSourceManager();
    if (const RawComment *comment = context.getRawCommentForDeclNoCache(decl)) {
        auto remaining = comment->getRawText(sm);
        while (!remaining.empty()) {
            auto [line, rest] = remaining.split('\n');
            if (auto directive = comment_directive(line)) {
                texts.push_back(directive->str());
            }

            remaining = rest;
        }
    }

    // Clang only associates certain documentation comment markers after
    // declarations. An ordinary xport comment can also follow the declaration on
    // the same line!
    const auto end = Lexer::getLocForEndOfToken(sm.getExpansionLoc(decl->getEndLoc()), 0, sm,
                            context.getLangOpts());

    if (end.isValid()) {
        const auto [file, offset] = sm.getDecomposedLoc(end);
        auto suffix = sm.getBufferData(file).substr(offset).split('\n').first.ltrim(" \t");
        if (suffix.consume_front(";") || suffix.consume_front(",")) {
            suffix = suffix.ltrim(" \t");
        }

        if (auto directive = comment_directive(suffix)) {
            texts.push_back(directive->str());
        }
    }

    return texts;
}

bool contract_annotation(llvm::StringRef key) {
    for (const llvm::StringRef kind : {"pointer", "callback"}) {
        if (key == kind || key.starts_with((kind + ".").str())) {
            return true;
        }
    }

    return false;
}

struct ContractAnnotation {
    std::string key, annotation, facts;
};

std::expected<std::vector<ContractAnnotation>, std::string>
contract_annotations(const Decl *decl, bool on_function, const ASTContext &context,
             llvm::StringRef kind) {
    std::vector<ContractAnnotation> out;
    for (const auto *redecl : decl->redecls()) {
        for (const std::string &annotation : annotation_texts(redecl, context)) {
            llvm::StringRef text = annotation;
            if (!text.consume_front("xport:")) {
                continue;
            }

            const auto [key, value] = text.split('=');
            llvm::StringRef path = key.trim();
            if (!path.consume_front(kind)) {
                continue;
            }

            if (!path.empty() && !path.consume_front(".")) {
                continue;
            }

            std::string parameter;
            if (on_function) {
                const auto [first, rest] = path.split('.');
                if (first.empty()) {
                    return std::unexpected(
                        "xport:" + kind.str() +
                        " on a function needs PARAMETER[.PATH]");
                }

                parameter = first.str();
                path = rest;
            }

            out.push_back({parameter + "#" + path.str(), annotation, value.str()});
        }
    }

    return out;
}

std::expected<std::unordered_map<std::string, PointerFacts>, std::string>
pointer_annotations(const Decl *decl, bool on_function, const ASTContext &context) {
    auto stated = contract_annotations(decl, on_function, context, "pointer");
    if (!stated) {
        return std::unexpected(stated.error());
    }

    std::unordered_map<std::string, PointerFacts> out;
    for (const ContractAnnotation &item : *stated) {
        auto facts = parse_pointer_facts(item.facts);
        if (!facts) {
            return std::unexpected("annotation '" + item.annotation +
                           "': " + facts.error());
        }

        out[item.key].overlay(*facts);
    }

    return out;
}

std::expected<std::unordered_map<std::string, contracts::FactSet>, std::string>
callback_annotations(const Decl *decl, bool on_function, const ASTContext &context) {
    auto stated = contract_annotations(decl, on_function, context, "callback");
    if (!stated) {
        return std::unexpected(stated.error());
    }

    std::unordered_map<std::string, contracts::FactSet> out;
    for (const ContractAnnotation &item : *stated) {
        auto facts = parse_callback_facts(item.facts);
        if (!facts) {
            return std::unexpected("annotation '" + item.annotation +
                           "': " + facts.error());
        }

        contracts::overlay(out[item.key], *facts);
    }

    return out;
}

std::expected<std::vector<std::string>, std::string> name_parts(const NamedDecl *decl) {
    std::vector<std::string> parts{decl->getNameAsString()};
    for (const DeclContext *dc = decl->getDeclContext(); dc != nullptr; dc = dc->getParent()) {
        if (const auto *ns = dyn_cast<NamespaceDecl>(dc)) {
            if (ns->isAnonymousNamespace()) {
                return std::unexpected("it is in an anonymous namespace");
            }

            if (!ns->isInline()) {
                parts.insert(parts.begin(), ns->getNameAsString());
            }
        } else if (const auto *rd = dyn_cast<CXXRecordDecl>(dc)) {
            if (rd->getName().empty()) {
                return std::unexpected("it is in an unnamed class");
            }

            parts.insert(parts.begin(), rd->getNameAsString());
        } else if (isa<LinkageSpecDecl>(dc) || isa<TranslationUnitDecl>(dc)) {
            continue;
        } else {
            return std::unexpected("it is declared inside a function");
        }
    }

    return parts;
}

std::string join(const std::vector<std::string> &parts, const std::string &separator) {
    std::string out;
    for (size_t i = 0; i < parts.size(); i++) {
        out += (i > 0 ? separator : "") + parts[i];
    }

    return out;
}

std::string std_name(const NamedDecl *decl) {
    auto parts = name_parts(decl);
    return parts ? join(*parts, "::") : decl->getNameAsString();
}

struct Lowered {
    Dtype dtype;
    std::string cxx;
};

std::expected<Lowered, std::string> lower_scalar(QualType type, const ASTContext &context) {
    const PrintingPolicy &policy = context.getPrintingPolicy();
    const QualType canonical = type.getCanonicalType().getUnqualifiedType();
    const std::string spelling = canonical.getAsString(policy);
    const auto *builtin = canonical->getAs<BuiltinType>();
    if (builtin == nullptr) {
        return std::unexpected("'" + type.getAsString(policy) + "' is not a scalar type");
    }

    switch (builtin->getKind()) {
    case BuiltinType::Char_S:
    case BuiltinType::Char_U:
    case BuiltinType::WChar_S:
    case BuiltinType::WChar_U:
    case BuiltinType::Char8:
    case BuiltinType::Char16:
    case BuiltinType::Char32:
        return std::unexpected("'" + type.getAsString(policy) +
                       "' is a character type, which is text and not a "
                       "number (use int8_t or uint8_t)");

    case BuiltinType::Bool:
        return Lowered{Dtype::Bool, spelling};

    default:
        break;
    }

    if (builtin->isInteger()) {
        const unsigned bits = static_cast<unsigned>(context.getTypeSize(canonical));
        const bool is_signed = canonical->isSignedIntegerType();
        switch (bits) {
        case 8:
            return Lowered{is_signed ? Dtype::I8 : Dtype::U8, spelling};
        case 16:
            return Lowered{is_signed ? Dtype::I16 : Dtype::U16, spelling};
        case 32:
            return Lowered{is_signed ? Dtype::I32 : Dtype::U32, spelling};
        case 64:
            return Lowered{is_signed ? Dtype::I64 : Dtype::U64, spelling};
        default:
            return std::unexpected("'" + type.getAsString(policy) + "' has no " +
                           std::to_string(bits) + "-bit scalar");
        }
    }

    if (builtin->isFloatingPoint()) {
        if (builtin->getKind() == BuiltinType::Float) {
            return Lowered{Dtype::F32, spelling};
        }

        if (builtin->getKind() == BuiltinType::Double) {
            return Lowered{Dtype::F64, spelling};
        }

        return std::unexpected("'" + type.getAsString(policy) +
                       "' is not supported (its width differs between platforms)");
    }

    return std::unexpected("'" + type.getAsString(policy) + "' is not a scalar type");
}

class ThrowFinder : public RecursiveASTVisitor<ThrowFinder> {
public:
    std::vector<QualType> thrown;
    bool VisitCXXThrowExpr(CXXThrowExpr *expr) {
        if (const Expr *sub =
            expr->getSubExpr()) { // `throw;` rethrows something already caught
            thrown.push_back(sub->getType().getNonReferenceType().getUnqualifiedType());
        }

        return true;
    }
};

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
    } else if (const auto *call = dyn_cast<CXXOperatorCallExpr>(stmt); call != nullptr && call->getOperator() == OO_Equal && call->getNumArgs() == 2) {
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

unsigned depth(const CXXRecordDecl *rd) {
    unsigned out = 0;
    if (rd->hasDefinition()) {
        for (const CXXBaseSpecifier &base : rd->bases()) {
            if (const CXXRecordDecl *b = base.getType()->getAsCXXRecordDecl()) {
                out = std::max(out, depth(b) + 1);
            }
        }
    }

    return out;
}

bool is_standard_exception(const CXXRecordDecl *rd) {
    if (std_name(rd) == "std::exception") {
        return true;
    }

    return rd->hasDefinition() &&
           std::ranges::any_of(rd->bases(), [](const CXXBaseSpecifier &base) {
               const auto *parent = base.getType()->getAsCXXRecordDecl();
               return base.getAccessSpecifier() == AS_public && parent != nullptr &&
                  is_standard_exception(parent);
           });
}

bool has_public_access(const NamedDecl *decl) {
    if (decl->getAccess() == AS_private || decl->getAccess() == AS_protected) {
        return false;
    }

    for (const DeclContext *dc = decl->getDeclContext();
         const auto *record = dyn_cast<CXXRecordDecl>(dc); dc = dc->getParent()) {
        if (record->getAccess() == AS_private || record->getAccess() == AS_protected) {
            return false;
        }
    }

    return true;
}

bool externally_nameable(const CXXRecordDecl *rd) {
    for (const DeclContext *dc = rd; const auto *record = dyn_cast<CXXRecordDecl>(dc); dc = dc->getParent()) {
        if (record->getAccess() == AS_private || record->getAccess() == AS_protected ||
            isa<ClassTemplateSpecializationDecl>(record)) {
            return false;
        }
    }

    return true;
}

class ParameterUses : public RecursiveASTVisitor<ParameterUses> {
    ASTContext &context_;
    const ParmVarDecl *param_;

public:
    bool stored_into_member = false, stored_by_address = false, escapes = false;

    ParameterUses(ASTContext &context, const ParmVarDecl *param)
        : context_(context), param_(param) {}

    static bool is_this_member(const Expr *e) {
        const auto *member = dyn_cast<MemberExpr>(e->IgnoreParenImpCasts());
        return member != nullptr &&
               isa<CXXThisExpr>(member->getBase()->IgnoreParenImpCasts());
    }

    bool VisitDeclRefExpr(DeclRefExpr *ref) {
        if (ref->getDecl() != param_) {
            return true;
        }

        const Expr *child = ref;
        for (;;) {
            const auto parents = context_.getParents(*child);
            if (parents.empty()) {
                escapes = true;
                return true;
            }

            const Stmt *parent = parents[0].get<Stmt>();
            if (parent == nullptr) {
                escapes = true; // a declaration initialised from it
                return true;
            }

            if (isa<ImplicitCastExpr>(parent) || isa<ParenExpr>(parent) ||
                isa<ExprWithCleanups>(parent)) {
                if (const auto *cast = dyn_cast<ImplicitCastExpr>(parent);
                    cast != nullptr &&
                    (cast->getCastKind() == CK_PointerToBoolean)) {
                    return true; // a null test
                }

                child = cast<Expr>(parent);
                continue;
            }

            if (const auto *unary = dyn_cast<UnaryOperator>(parent)) {
                if (unary->getOpcode() == UO_Deref ||
                    unary->getOpcode() == UO_LNot) {
                    return true;
                }

                if (unary->getOpcode() == UO_AddrOf) {
                    address_taken = true; // follow the address wherever it goes
                    child = unary;
                    continue;
                }
            } else if (const auto *subscript = dyn_cast<ArraySubscriptExpr>(parent)) {
                if (subscript->getBase()->IgnoreParenImpCasts() ==
                    child->IgnoreParenImpCasts() ||
                    subscript->getBase() == child) {
                    return true;
                }
            } else if (const auto *member = dyn_cast<MemberExpr>(parent)) {
                if (member->isArrow()) {
                    return true;
                }
            } else if (isa<IfStmt>(parent) || isa<WhileStmt>(parent) ||
                   isa<ConditionalOperator>(parent)) {
                return true;
            } else if (const auto *binary = dyn_cast<BinaryOperator>(parent)) {
                if (binary->isComparisonOp()) {
                    return true;
                }

                if (binary->getOpcode() == BO_Assign && binary->getRHS()->IgnoreParenImpCasts() == child->IgnoreParenImpCasts()) {
                    (is_this_member(binary->getLHS()) ? stored_into_member : escapes) = true;
                    stored_by_address |= address_taken && is_this_member(binary->getLHS());
                    return true;
                }
            } else if (const auto *call = dyn_cast<CXXMemberCallExpr>(parent)) {
                const CXXMethodDecl *method = call->getMethodDecl();
                const Expr *object = call->getImplicitObjectArgument();
                if (method != nullptr && object != nullptr &&
                    is_this_member(object) && method->getIdentifier() != nullptr &&
                    sm_in_std(method) &&
                    (method->getName() == "push_back" ||
                     method->getName() == "emplace_back" ||
                     method->getName() == "insert" ||
                     method->getName() == "assign" ||
                     method->getName() == "emplace")) {
                    stored_into_member = true;
                    stored_by_address |= address_taken;
                    return true;
                }
            }

            escapes = true;
            return true;
        }
    }

private:
    bool address_taken = false;
    bool sm_in_std(const CXXMethodDecl *method) const {
        return context_.getSourceManager().isInSystemHeader(method->getLocation());
    }
};

Evidence evidence_of(ASTContext &context, const FunctionDecl *fd, unsigned index) {
    Evidence out;
    for (const FunctionDecl *redecl : fd->redecls()) {
        const ParmVarDecl *p = redecl->getParamDecl(index);
        if (p->hasAttr<NonNullAttr>() ||
            p->getType()->getNullability() ==
            std::optional<NullabilityKind>(NullabilityKind::NonNull)) {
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
                    mentions && (member_type->isReferenceType() ||
                         member_type->isPointerType());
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

class Lowering {
    const Options &options_;
    Extraction &out_;
    ASTContext *context_ = nullptr;
    Sema *sema_ = nullptr;
    std::unordered_map<std::string, int> type_ids_;
    std::unordered_map<std::string, std::string> failed_;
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
        PathStep(SignatureContext &s, std::string segment,
             std::optional<bool> input = std::nullopt)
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

    int intern(Type type) {
        auto [it, inserted] = type_ids_.emplace(type.cxx + '\x1f' + type.contract_key,
                            static_cast<int>(out_.types.size()));
        if (inserted) {
            out_.types.push_back(std::move(type));
        }

        return it->second;
    }

    Location locate(const Decl *decl) const {
        const SourceLocation loc = sm().getSpellingLoc(decl->getLocation());
        llvm::SmallString<256> real;
        const llvm::StringRef filename = sm().getFilename(loc);
        if (llvm::sys::fs::real_path(filename, real)) {
            real = filename;
        }

        Location out{std::string(real), static_cast<int>(sm().getSpellingLineNumber(loc)), ""};
        if (const RawComment *comment = context_->getRawCommentForAnyRedecl(decl);
            comment != nullptr && comment->isDocumentation()) {
            auto remaining = comment->getRawText(sm());
            while (!remaining.empty()) {
                auto [line, rest] = remaining.split('\n');
                if (!comment_directive(line)) {
                    if (!out.doc.empty()) {
                        out.doc += '\n';
                    }

                    out.doc += line.str();
                }

                remaining = rest;
            }
        }

        return out;
    }

    void directive_error(const Decl *decl, const std::string &name,
                 const std::string &message) const {
        auto &diagnostics = context_->getDiagnostics();
        diagnostics.Report(decl->getLocation(),
                   diagnostics.getCustomDiagID(DiagnosticsEngine::Error, "%0"))
            << (name + ": " + message);
    }

    std::optional<Directives>
    directives_for(const Decl *decl, const std::string &name, std::string_view configured_representation = {}) const {
        std::vector<Directive> inlines;
        auto read = [&](const Decl *at, const std::string &target) {
            for (const std::string &annotation : annotation_texts(at, *context_)) {
                llvm::StringRef text = annotation;
                if (!text.consume_front("xport:") ||
                    contract_annotation(text.split('=').first.trim())) {
                    continue;
                }

                auto parsed = parse_directive(text.str());
                if (parsed && !target.empty()) {
                    if (!parsed->target.empty()) {
                        parsed = std::unexpected(
                            "a parameter annotation already has a target");
                    } else {
                        parsed->target = target;
                        if (auto valid = validate_directive(*parsed);
                            !valid) {
                            parsed = std::unexpected(valid.error());
                        }
                    }
                }

                if (!parsed) {
                    directive_error(at, name, parsed.error());
                    return false;
                }

                inlines.push_back(std::move(*parsed));
            }

            return true;
        };

        for (const Decl *redecl : decl->redecls()) {
            if (!read(redecl, "")) {
                return std::nullopt;
            }

            if (const auto *signature = dyn_cast<FunctionDecl>(decl)) {
                if (const auto *function = dyn_cast<FunctionDecl>(redecl)) {
                    for (unsigned i = 0; i < function->getNumParams(); ++i) {
                        auto target =
                            signature->getParamDecl(i)->getNameAsString();
                        if (!read(function->getParamDecl(i),
                              target.empty() ? "arg" + std::to_string(i)
                                     : target)) {
                            return std::nullopt;
                        }
                    }
                }
            }
        }

        std::string direction_target;
        if (const auto *function = dyn_cast<FunctionDecl>(decl);
            function && function->getNumParams() == 1) {
            direction_target = function->getParamDecl(0)->getNameAsString();
            if (direction_target.empty()) {
                direction_target = "arg0";
            }
        }

        auto resolve = [&]() {
            if (configured_representation.empty()) {
                return resolve_directives(name, inlines, options_.directives,
                              direction_target);
            }

            auto rules = options_.directives;
            rules.push_back({name,
                     {{DirectiveKey::Representation, "",
                       std::string(configured_representation)}},
                     "frontend.cxx record options"});

            return resolve_directives(name, inlines, rules, direction_target);
        };

        auto resolved = resolve();
        if (!resolved) {
            directive_error(decl, name, resolved.error());
            return std::nullopt;
        }

        return *resolved;
    }

    static ExportName exported_name(const Directives &directives) {
        const auto at = directives.find({DirectiveKey::Rename, ""});
        if (at == directives.end()) {
            return {};
        }

        return {at->second.value, at->second.by};
    }

    static bool ignored(const Directives &directives) {
        auto at = directives.find({DirectiveKey::Ignore, ""});
        return at != directives.end() && at->second.value == "true";
    }

    bool apply(const Decl *decl, Function &f, const Directives &directives) {
        auto applied = apply_directives(out_, f, directives, infer_contracts_, exception_);
        if (!applied) {
            directive_error(decl, f.qualified_name(), applied.error());
        }

        return applied.has_value();
    }

    std::optional<std::string> refuse(const NamedDecl *decl, const Location &where) const {
        if (sm().isInSystemHeader(decl->getLocation())) {
            return "it is declared in a system header";
        }

        if (!relative_to_roots(where.file, options_.include_roots)) {
            return "it is declared outside the include roots (" + where.file + ")";
        }

        auto parts = name_parts(decl);
        if (!parts) {
            return parts.error();
        }

        for (size_t i = 0; i + 1 < parts->size(); i++) {
            if (std::ranges::contains(options_.exclude_namespaces, (*parts)[i])) {
                return "it is in the excluded namespace " + (*parts)[i];
            }
        }

        return std::nullopt;
    }

    std::expected<int, std::string> register_enum(const clang::EnumDecl *decl) {
        if (!has_public_access(decl)) {
            return std::unexpected("type is inaccessible outside its enclosing class");
        }

        auto parts = name_parts(decl);
        if (!parts || decl->getName().empty()) {
            return std::unexpected("an unnamed enum cannot be named by consumers");
        }

        const std::string cxx = "::" + join(*parts, "::");
        if (auto it = type_ids_.find(cxx + '\x1f'); it != type_ids_.end()) {
            return it->second;
        }

        if (auto it = failed_.find(cxx); it != failed_.end()) {
            return std::unexpected(it->second);
        }

        auto fail = [&](std::string why) -> std::expected<int, std::string> {
            why = "enum " + cxx.substr(2) + ": " + why;
            failed_[cxx] = why;
            return std::unexpected(why);
        };

        const clang::EnumDecl *definition = decl->getDefinition();
        if (definition == nullptr) {
            return fail("it has no definition here");
        }

        const Location where = locate(definition);
        if (auto why = refuse(definition, where)) {
            return fail(*why);
        }

        auto directives = directives_for(definition, cxx.substr(2));
        if (!directives || ignored(*directives)) {
            return fail("excluded by xport directives");
        }

        for (const auto &[site, directive] : *directives) {
            if (site.first != DirectiveKey::Rename &&
                site.first != DirectiveKey::Ignore) {
                directive_error(definition, cxx.substr(2),
                        std::string(directive_name(site.first)) +
                            " does not apply to an enum");
                return fail("invalid enum directive");
            }
        }

        xport::EnumDecl record;
        record.exported_as = exported_name(*directives);
        record.name = parts->back();
        record.scope.assign(parts->begin(), parts->end() - 1);
        record.cxx = cxx;
        record.where = where;

        for (const EnumConstantDecl *constant : definition->enumerators()) {
            const llvm::APSInt &value = constant->getInitVal();
            constexpr int64_t exact_limit = INT64_C(1) << 53;
            const bool out_of_range =
                value.isUnsigned()
                ? value.getActiveBits() > 54 ||
                      value.getZExtValue() > static_cast<uint64_t>(exact_limit)
                : value.getSignificantBits() > 55 ||
                      value.getSExtValue() < -exact_limit ||
                      value.getSExtValue() > exact_limit;
            if (out_of_range) {
                return fail("enumerator " + constant->getNameAsString() +
                        " is beyond +-2^53");
            }

            record.enumerators.emplace_back(constant->getNameAsString(), value.getExtValue());
        }

        Type type;
        type.kind = Kind::Enum;
        type.cxx = cxx;
        type.display = cxx.substr(2);
        type.decl = static_cast<int>(out_.enums.size());
        out_.enums.push_back(std::move(record));

        return intern(std::move(type));
    }

    bool is_struct_like(const CXXRecordDecl *rd, bool explicit_value) const {
        if (!rd->isAggregate() || rd->isPolymorphic() || rd->getNumBases() != 0 ||
            rd->getNumVBases() != 0) {
            return false;
        }

        if (!explicit_value) {
            for (const CXXMethodDecl *method : rd->methods()) {
                if (!method->isImplicit() && !method->isStatic()) {
                    return false;
                }
            }
        }

        return std::ranges::distance(rd->fields()) > 0;
    }

    std::expected<int, std::string> register_struct(const CXXRecordDecl *rd,
                            const std::string &cxx,
                            const std::vector<std::string> &parts,
                            const Location &where,
                            RepresentationSource source) {
        StructDecl record;
        record.name = parts.back();
        record.scope.assign(parts.begin(), parts.end() - 1);
        record.cxx = cxx;
        record.where = where;
        record.representation_source = source;
        Suspended no_contracts(context_signature_);

        for (const FieldDecl *field : rd->fields()) {
            if (field->isBitField()) {
                return std::unexpected("field " + field->getNameAsString() +
                               " is a bit-field");
            }

            auto type = lower_value(field->getType());
            if (!type) {
                return std::unexpected("field " + field->getNameAsString() + ": " +
                               type.error());
            }

            record.fields.push_back({field->getNameAsString(), *type});
        }

        Type type;
        type.kind = Kind::Struct;
        type.cxx = cxx;
        type.display = cxx.substr(2);
        for (const auto &field : record.fields) {
            const auto &field_type = out_.types[static_cast<size_t>(field.type)];
            type.view |= field_type.view;
        }

        type.decl = static_cast<int>(out_.structs.size());
        out_.structs.push_back(std::move(record));
        return intern(std::move(type));
    }

    std::expected<int, std::string> register_class(const CXXRecordDecl *rd,
                               const std::string &cxx,
                               const std::vector<std::string> &parts,
                               const Location &where,
                               RepresentationSource source) {
        sema_->ForceDeclarationOfImplicitMembers(const_cast<CXXRecordDecl *>(rd));
        const CXXDestructorDecl *dtor = rd->getDestructor();
        if (dtor == nullptr || dtor->isDeleted() || dtor->getAccess() != AS_public) {
            return std::unexpected("its destructor is not public");
        }

        ClassDecl record;
        record.name = parts.back();
        record.scope.assign(parts.begin(), parts.end() - 1);
        record.cxx = cxx;
        record.where = where;
        record.representation_source = source;
        for (const CXXConstructorDecl *ctor : rd->ctors()) {
            if (ctor->isCopyConstructor()) {
                record.copyable =
                    !ctor->isDeleted() && ctor->getAccess() == AS_public;
            }
        }

        Type type;
        type.kind = Kind::Class;
        type.cxx = cxx;
        type.display = cxx.substr(2);
        type.decl = static_cast<int>(out_.classes.size());
        const int class_index = type.decl;
        out_.classes.push_back(std::move(record));
        pending_.emplace_back(rd, class_index);
        class_types_.push_back(intern(std::move(type)));

        return class_types_.back();
    }

public:
    std::expected<int, std::string> register_record(const CXXRecordDecl *record,
                            bool classes_only = false) {
        if (!has_public_access(record)) {
            return std::unexpected("type is inaccessible outside its enclosing class");
        }

        const CXXRecordDecl *rd = record->getDefinition();
        auto parts = name_parts(record);
        if (!parts || record->getName().empty()) {
            return std::unexpected("an unnamed class cannot be named by consumers");
        }

        std::string cxx = "::" + join(*parts, "::");
        const auto *spec = dyn_cast<ClassTemplateSpecializationDecl>(record);
        if (spec != nullptr) {
            auto configured = specializations_.find(spec->getCanonicalDecl());
            if (configured == specializations_.end()) {
                return std::unexpected("template specialization is not configured");
            }

            cxx = configured->second.concrete;
            if (!cxx.starts_with("::")) {
                cxx.insert(0, "::");
            }

            parts->back() = configured->second.name;
        }

        if (auto it = type_ids_.find(cxx + '\x1f'); it != type_ids_.end()) {
            return it->second;
        }

        if (auto it = failed_.find(cxx); it != failed_.end()) {
            return std::unexpected(it->second);
        }

        auto fail = [&](std::string why) -> std::expected<int, std::string> {
            why = "class " + cxx.substr(2) + ": " + why;
            failed_[cxx] = why;
            return std::unexpected(why);
        };

        if (rd == nullptr) {
            return fail("it has no definition here");
        }

        const CXXRecordDecl *source_decl =
            spec != nullptr ? spec->getSpecializedTemplate()->getTemplatedDecl() : rd;
        const Location where = locate(source_decl);

        if (auto why = refuse(source_decl, where)) {
            return fail(*why);
        }

        const std::string name = cxx.substr(2);
        const bool configured_value =
            std::ranges::find(options_.value_types, name) != options_.value_types.end();
        const bool configured_identity = std::ranges::find(options_.identity_types, name) !=
                         options_.identity_types.end();
        if (configured_value && configured_identity) {
            return fail("configured as both a value and an identity type");
        }

        auto annotation_error = [&](const std::string &why) {
            DiagnosticsEngine &diagnostics = context_->getDiagnostics();
            diagnostics.Report(rd->getLocation(), diagnostics.getCustomDiagID(
                                  DiagnosticsEngine::Error, "%0"))
                << ("class " + name + ": " + why);
            return fail(why);
        };

        const std::string_view configured = configured_value	  ? "value"
                            : configured_identity ? "identity"
                                      : "";
        auto directives = directives_for(rd, name, configured);
        if (!directives || ignored(*directives)) {
            return fail("excluded by xport directives");
        }

        const auto representation = directives->find({DirectiveKey::Representation, ""});
        for (const auto &[site, directive] : *directives) {
            if (site.first != DirectiveKey::Representation &&
                site.first != DirectiveKey::Ignore &&
                site.first != DirectiveKey::Rename) {
                return annotation_error(std::string(directive_name(site.first)) +
                            " does not apply to a record");
            }
        }

        const bool annotated = representation != directives->end();
        const bool explicit_value = annotated && representation->second.value == "value";
        const bool explicit_identity =
            spec != nullptr || (annotated && representation->second.value == "identity");
        const auto source = annotated	      ? representation->second.by
                    : spec != nullptr ? RepresentationSource::Config
                              : RepresentationSource::Inferred;
        auto reject_representation = [&](const std::string &why) {
            return source != RepresentationSource::Inferred ? annotation_error(why)
                                    : fail(why);
        };

        if (rd->isUnion()) {
            return reject_representation("unions are not supported");
        }

        if (rd->getDescribedClassTemplate() != nullptr) {
            return reject_representation(
                "template requires a configured instantiation");
        }

        if (spec == nullptr && !explicit_identity && is_struct_like(rd, explicit_value)) {
            if (classes_only && !explicit_value) {
                return std::unexpected("a struct");
            }

            auto id = register_struct(rd, cxx, *parts, where, source);
            if (id) {
                out_.structs[static_cast<size_t>(
                         out_.types[static_cast<size_t>(*id)].decl)]
                    .exported_as = exported_name(*directives);
                return id;
            }

            if (explicit_value) {
                return reject_representation(id.error());
            }
        }

        if (explicit_value) {
            return reject_representation("a value type needs a nonempty aggregate "
                             "with public value fields and no bases");
        }

        auto id = register_class(rd, cxx, *parts, where, source);
        if (!id) {
            return reject_representation(id.error());
        }

        out_.classes[static_cast<size_t>(out_.types[static_cast<size_t>(*id)].decl)]
            .exported_as = exported_name(*directives);

        return id;
    }

private:
    std::expected<int, std::string> unit() {
        Type type;
        type.kind = Kind::Unit;
        type.cxx = "void";
        type.display = "void";
        return intern(std::move(type));
    }

    static bool is_char(QualType t) {
        const auto *builtin = t.getCanonicalType()->getAs<BuiltinType>();
        return builtin != nullptr && (builtin->getKind() == BuiltinType::Char_S ||
                          builtin->getKind() == BuiltinType::Char_U);
    }

    static std::vector<QualType> template_types(const ClassTemplateSpecializationDecl *spec) {
        std::vector<QualType> out;
        for (const TemplateArgument &arg : spec->getTemplateArgs().asArray()) {
            if (arg.getKind() == TemplateArgument::Type) {
                out.push_back(arg.getAsType());
            } else if (arg.getKind() == TemplateArgument::Pack) {
                for (const TemplateArgument &inner : arg.pack_elements()) {
                    if (inner.getKind() == TemplateArgument::Type) {
                        out.push_back(inner.getAsType());
                    }
                }
            }
        }

        return out;
    }

    std::expected<int, std::string> lower_composite(const std::string &name,
                            const std::vector<QualType> &elements,
                            const std::string &display) {
        Type type;
        type.display = display;
        std::vector<std::string> spellings;
        for (const QualType &element : elements) {
            if (element.isConstQualified() || element.isVolatileQualified()) {
                return std::unexpected("'" + display +
                               "': a const element type is not supported");
            }

            auto id = lower_value(element);
            if (!id && (name == "pair" || name == "tuple") && element->isRecordType()) {
                auto candidate = lower_value_inner(element);
                if (candidate) {
                    Type item = out_.types[static_cast<size_t>(*candidate)];
                    if (item.kind == Kind::Class &&
                        out_.classes[static_cast<size_t>(item.decl)].copyable) {
                        item.value_handle = true;
                        item.contract_key = "value-handle";
                        id = intern(std::move(item));
                    }
                }
            }

            if (!id) {
                return std::unexpected(id.error());
            }

            type.args.push_back(*id);
            type.view |= out_.types[static_cast<size_t>(*id)].view;
            spellings.push_back(out_.types[static_cast<size_t>(*id)].cxx);
        }

        if (name == "optional") {
            type.kind = Kind::Optional;
        } else if (name == "variant") {
            type.kind = Kind::Variant;
        } else {
            type.kind = Kind::Tuple;
            type.pair = name == "pair";
        }

        type.cxx = "std::" + name + "<" + join(spellings, ", ") + ">";
        return intern(std::move(type));
    }

    bool has_policy(QualType actual, const char *name, QualType element,
            QualType mapped = {}) const {
        const auto *policy = dyn_cast_or_null<ClassTemplateSpecializationDecl>(
            actual.getCanonicalType()->getAsCXXRecordDecl());
        if (policy == nullptr || std_name(policy->getSpecializedTemplate()) != name) {
            return false;
        }

        const auto arguments = template_types(policy);
        if (arguments.size() != 1) {
            return false;
        }

        if (mapped.isNull()) {
            return context_->hasSameType(arguments[0], element);
        }

        const auto *pair = dyn_cast_or_null<ClassTemplateSpecializationDecl>(
            arguments[0].getCanonicalType()->getAsCXXRecordDecl());
        if (pair == nullptr || std_name(pair->getSpecializedTemplate()) != "std::pair") {
            return false;
        }

        const auto fields = template_types(pair);
        return fields.size() == 2 &&
               context_->hasSameType(fields[0], element.withConst()) &&
               context_->hasSameType(fields[1], mapped);
    }

    std::expected<int, std::string> lower_collection_element(QualType element) {
        PathStep step(context_signature_, "elem");
        return element->isPointerType() ? lower_pointer(element) : lower_value(element);
    }

    std::string where_now() const {
        const auto &c = context_signature_;
        std::string out =
            (c.parameter == "return" ? "result" : "parameter '" + c.parameter + "'");
        for (const std::string &segment : c.path) {
            out += (&segment == &c.path.front() ? ", " : ".") + segment;
        }

        return out;
    }

    std::expected<void, std::string> resolve_callable_use(TypeUse &use) {
        if (out_.types[static_cast<size_t>(use.type)].kind != Kind::Callback) {
            return {};
        }

        const auto &c = context_signature_;
        CallbackSite site;
        site.declaration = c.declaration;
        site.instance = c.instance;
        site.parameter = c.parameter;
        site.where = where_now();
        contracts::FactSet stated;
        if (const auto it = c.inline_callbacks.find(c.parameter + "#");
            it != c.inline_callbacks.end()) {
            stated = it->second;
        }

        auto contract = callback_contracts_.resolve(site, stated);
        if (!contract) {
            return std::unexpected(contract.error());
        }

        use.invocation = std::move(*contract);
        return {};
    }

    PointerSite site_here(const std::string &path) const {
        const auto &c = context_signature_;
        PointerSite site;
        site.declaration = c.declaration;
        site.instance = c.instance;
        site.parameter = c.parameter;
        site.path = path;
        site.where = where_now();
        site.scope = c.scope;
        site.parameters = c.parameters;
        site.function = c.function;
        site.input = c.input;
        site.has_object = c.has_object || std::ranges::contains(c.path, "result");
        site.nested = !c.path.empty();
        site.top_level_parameter = c.path.empty() && c.self_index >= 0;
        site.self_index = c.self_index;

        if (c.self_index >= 0) {
            const auto i = static_cast<size_t>(c.self_index);
            site.next_is_integer = i < c.next_is_integer.size() && c.next_is_integer[i];
            const bool inside_callable =
                std::ranges::any_of(c.path, [](const std::string &s) {
                    return s == "result" || s.starts_with("arg");
                });

            if (i < c.evidence.size() && !inside_callable) {
                site.evidence = c.evidence[i];
            }
        }

        return site;
    }

    std::expected<int, std::string> lower_pointer(QualType pointer) {
        const auto &c = context_signature_;
        const QualType pointee = pointer->getPointeeType();
        const std::string written = pointer.getAsString(policy());
        if (!c.active) {
            return std::unexpected(
                "'" + written +
                "': a pointer needs a function signature to carry its contract");
        }

        if (pointee.isVolatileQualified() || pointee->isFunctionType()) {
            return std::unexpected("'" + written + "': unsupported pointee");
        }

        auto id = lower_value(pointee.getUnqualifiedType());
        if (!id) {
            return std::unexpected(id.error());
        }

        const Type &item = out_.types[static_cast<size_t>(*id)];
        const bool collection = item.kind == Kind::Array || item.kind == Kind::Accessor;
        if ((collection &&
             (contains_view(*id) || contains_pointer(*id) || item.container == "span")) ||
            (!collection && item.kind != Kind::Scalar && item.kind != Kind::String &&
             item.kind != Kind::Enum)) {
            return std::unexpected("'" + written +
                           "': the pointee must be a scalar, enum, string or "
                           "self-contained collection");
        }

        if (is_char(pointee.getUnqualifiedType()) && pointee.isConstQualified()) {
            return std::unexpected("'" + written +
                           "': C strings are not supported (use std::string "
                           "or std::string_view)");
        }

        const std::string path = join(c.path, ".");
        PointerFacts stated;
        if (auto it = c.inline_facts.find(c.parameter + "#" + path);
            it != c.inline_facts.end()) {
            stated = it->second;
        }

        PointerSite site = site_here(path);
        site.pointee = collection		   ? PointeeClass::Collection
                   : item.kind == Kind::String ? PointeeClass::String
                   : item.kind == Kind::Enum   ? PointeeClass::Enum
                               : PointeeClass::Scalar;
        site.pointee_const = pointee.isConstQualified();
        PointerFacts directives;
        auto source = RepresentationSource::Inferred;
        if (path.empty() && c.directives != nullptr) {
            const std::string target = c.parameter == "return" ? "" : c.parameter;
            for (auto key : {DirectiveKey::Nullable, DirectiveKey::Mutability}) {
                if (auto at = c.directives->find({key, target});
                    at != c.directives->end()) {
                    const auto &d = at->second;
                    source = std::max(source, d.by);
                    if (key == DirectiveKey::Nullable) {
                        directives.nullable = d.value == "true";
                    } else {
                        directives.writable = d.value == "writable";
                    }
                }
            }
        }

        auto indirection =
            pointer_contracts_.resolve_pointer(site, stated, directives, source);
        if (!indirection && !directives.empty() &&
            !indirection.error().contains("missing pointer fact")) {
            return std::unexpected("xport directive: " + indirection.error());
        }

        if (!indirection) {
            return std::unexpected(indirection.error());
        }

        if (collection && indirection->extent != ExtentKind::One) {
            return std::unexpected(where_now() +
                           ": pointers to collections require extent:one");
        }

        indirection->has_receiver = indirection->extent == ExtentKind::FromParam &&
                        site.function == FunctionClass::Method;
        Type type;
        type.kind = Kind::Pointer;
        type.indirection = std::move(*indirection);
        type.args.push_back(*id);
        type.mutable_pointees = type.indirection.writable;
        type.retained_pointees = type.indirection.lifetime != Lifetime::Call;
        type.contract_key = type.indirection.key();
        type.cxx = std::string(site.pointee_const ? "const " : "") + item.cxx + " *";
        type.display = written;

        return intern(std::move(type));
    }

    enum class HandleVector { Unsupported, SharedOnly, Snapshot, Borrowed };

    std::expected<int, std::string>
    lower_collection(const std::string &container, const ClassTemplateSpecializationDecl *spec,
             const std::vector<QualType> &elements, const std::string &display,
             HandleVector handle_vector) {
        const bool map = container == "map" || container == "unordered_map";
        const bool span = container == "span";
        std::string native_hash;
        bool standard = true;

        if (container == "map") {
            standard =
                has_policy(elements[2], "std::less", elements[0]) &&
                has_policy(elements[3], "std::allocator", elements[0], elements[1]);
        } else if (container == "set") {
            standard = has_policy(elements[1], "std::less", elements[0]) &&
                   has_policy(elements[2], "std::allocator", elements[0]);
        } else if (container == "unordered_map") {
            standard =
                has_policy(elements[3], "std::equal_to", elements[0]) &&
                has_policy(elements[4], "std::allocator", elements[0], elements[1]);
            if (standard && !has_policy(elements[2], "std::hash", elements[0])) {
                const auto *hash =
                    elements[2].getCanonicalType()->getAsCXXRecordDecl();
                const auto *definition =
                    hash == nullptr ? nullptr : hash->getDefinition();
                // The ABI carries entries only. Reconstruct policies that have no
                // state to preserve and can be constructed without arguments.
                standard = definition != nullptr && has_public_access(definition) &&
                       name_parts(definition).has_value() &&
                       definition->isEmpty() &&
                       definition->getNumBases() == 0 &&
                       !definition->hasUserDeclaredConstructor() &&
                       definition->hasSimpleDestructor();
                if (standard) {
                    PrintingPolicy qualified = policy();
                    qualified.FullyQualifiedName = true;
                    native_hash =
                        elements[2].getCanonicalType().getAsString(qualified);
                }
            }
        } else if (container != "array" && !span) {
            standard = has_policy(elements[1], "std::allocator", elements[0]);
        }

        if (!standard) {
            return std::unexpected(
                "'" + display +
                "': custom collection allocators and policies are unsupported");
        }

        Type type;
        type.kind = map || container == "set" || container == "list" || container == "deque"
                ? Kind::Accessor
                : Kind::Array;
        type.display = display;
        type.container = container;
        type.const_element = span && elements[0].isConstQualified();

        if (elements[0].isVolatileQualified() ||
            (!span && elements[0].isConstQualified())) {
            return std::unexpected("'" + display + "': unsupported element qualifiers");
        }

        auto lower_element = [&]() -> std::expected<int, std::string> {
            if (map) {
                return lower_composite("pair", {elements[0], elements[1]}, display);
            }

            const QualType item_type = elements[0].getUnqualifiedType();
            if (handle_vector == HandleVector::Unsupported || container != "vector") {
                return lower_collection_element(item_type);
            }

            bool bad_deleter = false;
            const auto smart = smart_pointer(item_type, bad_deleter);
            if (handle_vector == HandleVector::Borrowed && !smart) {
                const QualType object = item_type->isPointerType()
                                ? item_type->getPointeeType()
                                : item_type;
                if (object->isRecordType() && !object.hasQualifiers()) {
                    auto id = lower_value_inner(object);
                    if (id && out_.types[static_cast<size_t>(*id)].kind ==
                              Kind::Class) {
                        type.borrowed_vector = true;
                        type.contract_key = "borrowed-vector";
                        if (!item_type->isPointerType()) {
                            return id;
                        }

                        Type pointer = out_.types[static_cast<size_t>(*id)];
                        pointer.cxx += " *";
                        pointer.contract_key = "borrowed-vector-element";
                        return intern(std::move(pointer));
                    }
                }
            }

            if (!smart || smart->first != Form::SharedPtr ||
                smart->second.hasQualifiers()) {
                if (handle_vector == HandleVector::Borrowed) {
                    return std::unexpected(
                        "a receiver-owned vector requires class elements");
                }

                if (handle_vector == HandleVector::Snapshot &&
                    item_type->isRecordType()) {
                    auto value = lower_value_inner(item_type);
                    if (value) {
                        const auto &item =
                            out_.types[static_cast<size_t>(*value)];
                        if (item.kind == Kind::Class &&
                            out_.classes[static_cast<size_t>(item.decl)]
                            .copyable) {
                            return value;
                        }
                    }
                }

                return lower_collection_element(item_type);
            }

            auto pointee = lower_value_inner(smart->second);
            if (!pointee) {
                return std::unexpected(pointee.error());
            }

            Type shared = out_.types[static_cast<size_t>(*pointee)];
            if (shared.kind != Kind::Class) {
                return std::unexpected(
                    "a shared pointer collection must contain class handles");
            }

            if (handle_vector == HandleVector::Borrowed) {
                type.borrowed_vector = true;
                type.contract_key = "borrowed-vector";
            }

            shared.container = "shared_ptr";
            shared.contract_key = "shared-vector-element";
            shared.cxx = "std::shared_ptr<" + shared.cxx + ">";
            return intern(std::move(shared));
        };

        auto element = lower_element();
        if (!element) {
            return std::unexpected(element.error());
        }

        const Type &item = out_.types[static_cast<size_t>(*element)];
        if (span && (item.kind != Kind::Scalar || item.dtype == Dtype::Bool)) {
            return std::unexpected("'" + display +
                           "': span requires a non-boolean scalar element");
        }

        if (item.kind == Kind::Class) {
            type.kind = Kind::Accessor;
        }

        type.args.push_back(*element);
        type.view = item.view;
        type.mutable_pointees = item.mutable_pointees;
        type.retained_pointees = item.retained_pointees;
        type.contract_key += item.contract_key;
        type.cxx = "std::" + container + "<";

        if (map) {
            type.cxx += out_.types[static_cast<size_t>(item.args[0])].cxx + ", " +
                    out_.types[static_cast<size_t>(item.args[1])].cxx;
            if (!native_hash.empty()) {
                type.cxx += ", " + native_hash;
            }
        } else {
            type.cxx += std::string(type.const_element ? "const " : "") + item.cxx;
        }

        if (container == "array" || span) {
            const auto extent = spec->getTemplateArgs()[1].getAsIntegral();
            if (!span || !extent.isAllOnes()) {
                // GDecl integers are signed OCaml ints.
                if (extent.getActiveBits() > 62) {
                    return std::unexpected(
                        "'" + display +
                        "': extent exceeds the GAD integer range");
                }

                type.extent = extent.getZExtValue();
                type.cxx += ", " + std::to_string(*type.extent);
            }
        }

        type.cxx += ">";
        return intern(std::move(type));
    }

    bool callback_result_has_view(int id) const {
        const Type &type = out_.types[static_cast<size_t>(id)];
        return type.view || type.container == "span" ||
               std::ranges::any_of(
               type.args, [&](int child) { return callback_result_has_view(child); });
    }

    static void collect_pointers(const std::vector<Type> &types, int id,
                     std::vector<const Type *> &out) {
        const Type &t = types[static_cast<size_t>(id)];
        if (t.kind == Kind::Pointer) {
            out.push_back(&t);
        }

        for (int child : t.args) {
            collect_pointers(types, child, out);
        }
    }

    std::optional<std::expected<int, std::string>> lower_callback_handle(QualType param) {
        const bool pointer = param->isPointerType();
        if (!pointer && !param->isLValueReferenceType()) {
            return std::nullopt;
        }

        const QualType target = param->getPointeeType();
        const auto *record = target->getAsCXXRecordDecl();
        if (record == nullptr || sm().isInSystemHeader(record->getLocation())) {
            return std::nullopt;
        }

        auto id = lower_value_inner(target.getUnqualifiedType());
        if (!id || out_.types[static_cast<size_t>(*id)].kind != Kind::Class) {
            return std::nullopt;
        }

        if (target.isVolatileQualified()) {
            return std::unexpected("cannot borrow a volatile class");
        }

        if (context_signature_.input) {
            const auto &context = context_signature_;
            const std::string path = join(context.path, ".");
            auto site = site_here(path);

            site.pointee = PointeeClass::Class;
            site.reference = !pointer;
            site.pointee_const = target.isConstQualified();

            PointerFacts facts;
            if (auto it = context.inline_facts.find(context.parameter + "#" + path);
                it != context.inline_facts.end()) {
                facts = it->second;
            }

            auto contract = pointer_contracts_.resolve_handle(site, facts);
            if (!contract) {
                return std::unexpected(contract.error());
            }

            if (contract->lifetime != Lifetime::Call) {
                return std::unexpected("a callback can borrow an input handle for "
                               "its invocation only");
            }
        }

        Type handle = out_.types[static_cast<size_t>(*id)];
        handle.callback_handle =
            pointer ? CallbackHandleForm::Pointer : CallbackHandleForm::Reference;
        handle.const_element = target.isConstQualified();
        handle.cxx += target.isConstQualified() ? " const" : "";
        handle.cxx += pointer ? " *" : " &";
        handle.display = param.getAsString(policy());
        return intern(std::move(handle));
    }

    std::optional<std::expected<int, std::string>>
    lower_callback_borrowed_result(QualType result, const FunctionProtoType *signature) {
        if (!result->isPointerType() || !context_signature_.active) {
            return std::nullopt;
        }

        const QualType object = result->getPointeeType();
        const auto *record = object->getAsCXXRecordDecl();
        if (!record || sm().isInSystemHeader(record->getLocation())) {
            return std::nullopt;
        }

        auto id = lower_value_inner(object.getUnqualifiedType());
        if (!id || out_.types[static_cast<size_t>(*id)].kind != Kind::Class) {
            return std::nullopt;
        }

        const auto &context = context_signature_;
        const auto path = join(context.path, ".");
        PointerFacts facts;
        if (auto it = context.inline_facts.find(context.parameter + "#" + path);
            it != context.inline_facts.end()) {
            facts = it->second;
        }

        auto parent = pointer_contracts_.callback_result_parent(site_here(path), facts);
        if (!parent) {
            return std::unexpected(parent.error());
        }

        if (object.isVolatileQualified() || *parent >= signature->getNumParams()) {
            return std::unexpected(
                "invalid parent or volatile pointee for borrowed callback result");
        }

        const QualType parameter = signature->getParamType(static_cast<unsigned>(*parent));
        if (!parameter->isLValueReferenceType() && !parameter->isPointerType()) {
            return std::unexpected("a borrowed callback result needs a class "
                           "reference or pointer as parent");
        }

        auto owner = lower_value_inner(parameter->getPointeeType().getUnqualifiedType());
        if (!owner || out_.types[static_cast<size_t>(*owner)].kind != Kind::Class) {
            return std::unexpected(
                "a borrowed callback result needs a class handle as parent");
        }

        Type handle = out_.types[static_cast<size_t>(*id)];
        handle.callback_handle = CallbackHandleForm::BorrowedResult;
        handle.callback_parent = *parent;
        handle.const_element = object.isConstQualified();
        handle.cxx += object.isConstQualified() ? " const *" : " *";
        handle.display = result.getAsString(policy());
        handle.contract_key = "borrowed-callback-result:" + std::to_string(*parent);
        return intern(std::move(handle));
    }

    std::optional<std::expected<int, std::string>>
    lower_callback_class_result(QualType result) {
        if (!result->isRecordType()) {
            return std::nullopt;
        }

        bool bad_deleter = false;
        const auto smart = smart_pointer(result, bad_deleter);
        const QualType target = smart ? smart->second : result;
        if (bad_deleter || target.hasQualifiers() ||
            (smart && smart->first == Form::WeakPtr)) {
            return std::unexpected("unsupported callback result ownership");
        }

        auto id = lower_value_inner(target);
        if (!id || out_.types[static_cast<size_t>(*id)].kind != Kind::Class) {
            return std::nullopt;
        }

        Type handle = out_.types[static_cast<size_t>(*id)];
        if (!smart) {
            if (!out_.classes[static_cast<size_t>(handle.decl)].copyable) {
                return std::unexpected(
                    "a class returned by value from a callback must be copyable");
            }

            handle.callback_handle = CallbackHandleForm::Value;
        } else if (smart->first == Form::UniquePtr) {
            handle.callback_handle = CallbackHandleForm::Unique;
            handle.cxx = "std::unique_ptr<" + handle.cxx + ">";
        } else {
            handle.callback_handle = CallbackHandleForm::Shared;
            handle.cxx = "std::shared_ptr<" + handle.cxx + ">";
        }

        handle.display = result.getAsString(policy());
        handle.contract_key = "callback-result";
        return intern(std::move(handle));
    }

    int shared_handle_value(int pointee) {
        Type handle = out_.types[static_cast<size_t>(pointee)];
        handle.value_handle = true;
        handle.contract_key = "value-handle";
        const std::string native = "std::shared_ptr<" + handle.cxx + ">";
        const int child = intern(std::move(handle));
        Type value;
        value.kind = Kind::Optional;
        value.container = "shared_handle";
        value.contract_key = "shared-value";
        value.cxx = native;
        value.display = native;
        value.args = {child};
        return intern(std::move(value));
    }

    std::expected<int, std::string> lower_callback_inout(QualType param) {
        const QualType target = param->getPointeeType().getUnqualifiedType();
        bool bad_deleter = false;
        const auto smart = smart_pointer(target, bad_deleter);
        std::expected<int, std::string> id = [&]() -> std::expected<int, std::string> {
            if (smart && smart->first == Form::SharedPtr &&
                !smart->second.hasQualifiers()) {
                auto child = lower_value_inner(smart->second);
                if (child &&
                    out_.types[static_cast<size_t>(*child)].kind == Kind::Class) {
                    return shared_handle_value(*child);
                }
            }

            return lower_value(target);
        }();
        if (!id) {
            return std::unexpected(id.error());
        }

        if (contains_view(*id) || contains_pointer(*id)) {
            return std::unexpected(
                "a mutable callback reference needs a self-contained value");
        }

        const Type &item = out_.types[static_cast<size_t>(*id)];
        Type ref;
        ref.kind = Kind::Pointer;
        ref.cxx = item.cxx + " &";
        ref.display = param.getAsString(policy());
        ref.args = {*id};
        ref.callback_inout = true;
        ref.indirection.writable = true;
        ref.indirection.why =
            "callback reference copies changes back before the invocation returns";
        ref.contract_key = "callback-inout";
        return intern(std::move(ref));
    }

    std::expected<int, std::string> lower_callback(const FunctionProtoType *signature,
                               const std::string &display) {
        if (signature == nullptr || signature->isVariadic()) {
            return std::unexpected("unsupported callback signature");
        }

        Type callback;
        callback.kind = Kind::Callback;
        callback.display = display;
        const bool consumer_implements = context_signature_.input;
        const auto result = signature->getReturnType();
        std::expected<int, std::string> return_type = unit();
        if (!result->isVoidType()) {
            PathStep step(context_signature_, "result", consumer_implements);
            if (auto borrowed = lower_callback_borrowed_result(result, signature)) {
                return_type = std::move(*borrowed);
            } else if (auto handle = lower_callback_class_result(result)) {
                return_type = std::move(*handle);
            } else {
                return_type = result->isPointerType() ? lower_pointer(result)
                                      : lower_value(result);
            }
        }

        if (!return_type || callback_result_has_view(*return_type)) {
            return std::unexpected(
                "a callback result must be void or a self-contained value" +
                (return_type ? "" : ": " + return_type.error()));
        }

        callback.args.push_back(*return_type);
        std::vector<const Type *> pointers;
        collect_pointers(out_.types, *return_type, pointers);
        for (const Type *pointer : pointers) {
            // The consumer's callable result is read by the provider after the
            // callable returns, so what it points at must be held by the callable or
            // live forever; a call has no end the callable can see.
            if (consumer_implements &&
                pointer->indirection.lifetime == Lifetime::Call) {
                return std::unexpected(
                    where_now() +
                    ", callback result: lifetime:call is not possible: the result "
                    "is read after the callback returns, so use lifetime:object "
                    "(held by the callable) or lifetime:program");
            }
        }

        size_t index = 0;
        for (QualType param : signature->param_types()) {
            PathStep step(context_signature_, "arg" + std::to_string(index++),
                      !consumer_implements);
            QualType value = param.getNonReferenceType();
            const bool reference =
                param->isLValueReferenceType() && value.isConstQualified();
            std::expected<int, std::string> id;
            if (auto handle = lower_callback_handle(param)) {
                if (!*handle) {
                    return std::unexpected("callback parameter: " +
                                   handle->error());
                }

                callback.args.push_back(**handle);
                callback.callback_params.push_back(
                    out_.types[static_cast<size_t>(**handle)].cxx);
                continue;
            }

            if (param->isPointerType()) {
                id = lower_pointer(param);
            } else if (value.isVolatileQualified() || param->isRValueReferenceType()) {
                return std::unexpected("a callback parameter cannot be volatile or "
                               "an rvalue reference");
            } else if (param->isLValueReferenceType() && !reference) {
                id = lower_callback_inout(param);
            } else {
                id = lower_value(value.getUnqualifiedType());
            }

            if (!id) {
                return std::unexpected("callback parameter: " + id.error());
            }

            std::vector<const Type *> inner;
            collect_pointers(out_.types, *id, inner);
            for (const Type *pointer : inner) {
                if (!consumer_implements &&
                    pointer->indirection.lifetime != Lifetime::Call) {
                    return std::unexpected(
                        where_now() +
                        ": a returned callable's arguments live only for each "
                        "invocation, so their lifetime must be call");
                }
            }

            callback.args.push_back(*id);
            const auto &native = out_.types[static_cast<size_t>(*id)].cxx;
            callback.callback_params.push_back(reference ? native + " const &"
                                     : native);
        }

        callback.cxx = "std::function<" +
                   out_.types[static_cast<size_t>(*return_type)].cxx + "(" +
                   join(callback.callback_params, ", ") + ")>";
        for (int arg : callback.args) {
            callback.contract_key +=
                out_.types[static_cast<size_t>(arg)].contract_key + ",";
            callback.retained_pointees |=
                out_.types[static_cast<size_t>(arg)].retained_pointees;
        }

        return intern(std::move(callback));
    }

    std::expected<int, std::string>
    lower_value_inner(QualType t, HandleVector handle_vector = HandleVector::Unsupported) {
        const QualType canonical = t.getCanonicalType().getUnqualifiedType();
        const std::string written = t.getAsString(policy());
        if (canonical->isReferenceType() || canonical->isPointerType()) {
            return std::unexpected("'" + written +
                           "': a reference or pointer is not a value here");
        }

        if (const auto *enum_decl =
            dyn_cast_or_null<clang::EnumDecl>(canonical->getAsTagDecl())) {
            return register_enum(enum_decl);
        }

        if (const CXXRecordDecl *rd = canonical->getAsCXXRecordDecl()) {
            if (const auto *spec = dyn_cast<ClassTemplateSpecializationDecl>(rd);
                spec != nullptr && sm().isInSystemHeader(rd->getLocation())) {
                const std::string name = std_name(spec->getSpecializedTemplate());
                const auto elements = template_types(spec);
                if (name == "std::basic_string" && elements.size() >= 1 &&
                    is_char(elements[0])) {
                    Type type;
                    type.kind = Kind::String;
                    type.cxx = "std::string";
                    type.display = "std::string";
                    return intern(std::move(type));
                }

                if (name == "std::basic_string_view" && elements.size() >= 1 &&
                    is_char(elements[0])) {
                    Type type;
                    type.kind = Kind::String;
                    type.cxx = "std::string_view";
                    type.display = "std::string_view";
                    type.view = true;
                    return intern(std::move(type));
                }

                if (name == "std::optional" && elements.size() == 1) {
                    return lower_composite("optional", elements, written);
                }

                if (name == "std::variant" && !elements.empty()) {
                    return lower_composite("variant", elements, written);
                }

                if ((name == "std::pair" && elements.size() == 2) ||
                    name == "std::tuple") {
                    return lower_composite(name == "std::pair" ? "pair"
                                           : "tuple",
                                   elements, written);
                }

                if (name == "std::vector" || name == "std::array" ||
                    name == "std::span" || name == "std::map" ||
                    name == "std::unordered_map" || name == "std::list" ||
                    name == "std::deque" || name == "std::set") {
                    return lower_collection(name.substr(5), spec, elements,
                                written, handle_vector);
                }

                if (name == "std::function") {
                    return lower_callback(
                        elements.empty()
                        ? nullptr
                        : elements.front()->getAs<FunctionProtoType>(),
                        written);
                }

                return std::unexpected("'" + written + "': the standard type " +
                               name + " is not supported");
            }

            if (sm().isInSystemHeader(rd->getLocation())) {
                return std::unexpected(
                    "'" + written +
                    "' is a standard library type that is not supported");
            }

            auto id = register_record(rd);
            if (!id) {
                return std::unexpected(id.error());
            }

            return *id;
        }

        auto scalar = lower_scalar(t, *context_);
        if (!scalar) {
            return std::unexpected(scalar.error());
        }

        Type type;
        type.kind = Kind::Scalar;
        type.dtype = scalar->dtype;
        type.cxx = scalar->cxx;
        type.display = written;
        return intern(std::move(type));
    }

    std::expected<int, std::string> lower_value(QualType t) {
        auto id = lower_value_inner(t);
        if (id && out_.types[static_cast<size_t>(*id)].kind == Kind::Callback) {
            return std::unexpected("a callback must be a direct parameter or result");
        }

        if (id && out_.types[static_cast<size_t>(*id)].container == "span") {
            return std::unexpected("'" + t.getAsString(policy()) +
                           "': a span must be a direct parameter or result");
        }

        if (id && out_.types[static_cast<size_t>(*id)].kind == Kind::Class) {
            return std::unexpected("'" + t.getAsString(policy()) +
                           "' is a class, which is a handle and cannot sit "
                           "inside a struct, optional, variant or tuple");
        }

        return id;
    }

    std::optional<std::pair<Form, QualType>> smart_pointer(QualType t,
                                   bool &unsupported_deleter) const {
        const CXXRecordDecl *rd = t.getCanonicalType()->getAsCXXRecordDecl();
        const auto *spec =
            rd != nullptr ? dyn_cast<ClassTemplateSpecializationDecl>(rd) : nullptr;
        if (spec == nullptr || !sm().isInSystemHeader(rd->getLocation())) {
            return std::nullopt;
        }

        const std::string name = std_name(spec->getSpecializedTemplate());
        const auto elements = template_types(spec);
        if (name == "std::unique_ptr" && !elements.empty()) {
            if (elements.size() > 1) {
                const CXXRecordDecl *deleter = elements[1]->getAsCXXRecordDecl();
                if (deleter == nullptr ||
                    !isa<ClassTemplateSpecializationDecl>(deleter) ||
                    std_name(cast<ClassTemplateSpecializationDecl>(deleter)
                         ->getSpecializedTemplate()) !=
                    "std::default_delete") {
                    unsupported_deleter = true;
                }
            }

            return std::pair{Form::UniquePtr, elements[0]};
        }

        if (name == "std::shared_ptr" && elements.size() == 1) {
            return std::pair{Form::SharedPtr, elements[0]};
        }

        if (name == "std::weak_ptr" && elements.size() == 1) {
            return std::pair{Form::WeakPtr, elements[0]};
        }

        return std::nullopt;
    }

public:
    std::expected<TypeUse, std::string> lower_use(QualType t, bool result = false) {
        TypeUse use;
        use.display = t.getAsString(policy());
        QualType base = t;
        Form form = Form::Value;
        if (t->isRValueReferenceType()) {
            return std::unexpected("'" + use.display +
                           "': rvalue references are not supported");
        }

        if (t->isLValueReferenceType()) {
            base = t->getPointeeType();
            form = base.isConstQualified() ? Form::ConstLRef : Form::LRef;
        } else if (t->isPointerType()) {
            base = t->getPointeeType();
            if (base->isFunctionType()) {
                return std::unexpected(
                    "'" + use.display +
                    "': raw function pointers do not carry callback userdata");
            }

            form = base.isConstQualified() ? Form::ConstPointer : Form::Pointer;
        }

        base = base.getUnqualifiedType();
        if (form == Form::ConstPointer && is_char(base)) {
            return std::unexpected("'" + use.display +
                           "': C strings are not supported (use std::string "
                           "or std::string_view)");
        }

        bool bad_deleter = false;
        if (auto smart = smart_pointer(base, bad_deleter)) {
            if (bad_deleter) {
                return std::unexpected(
                    "'" + use.display +
                    "': a unique_ptr with a custom deleter is not supported");
            }

            if (smart->second.isVolatileQualified()) {
                return std::unexpected(
                    "'" + use.display +
                    "': volatile smart-pointer pointees are unsupported");
            }

            const bool by_value = form == Form::Value;
            const bool copyable = smart->first != Form::UniquePtr;
            // Copy the control block from a returned reference. For input, a
            // non-const reference could reassign the caller's smart pointer.
            bool input_copy = false;
            if (!result && form == Form::LRef &&
                context_signature_.directives != nullptr) {
                const auto &directives = *context_signature_.directives;
                const auto direction = directives.find(
                    {DirectiveKey::Dir, context_signature_.parameter});
                input_copy = direction != directives.end() &&
                         direction->second.value == "in";
            }

            const bool copy_reference =
                copyable && (form == Form::ConstLRef ||
                     (form == Form::LRef && (result || input_copy)));
            const bool shared_inout = !result && form == Form::LRef &&
                          smart->first == Form::SharedPtr &&
                          !smart->second.hasQualifiers() && !input_copy;
            if (!by_value && !copy_reference && !shared_inout) {
                return std::unexpected(
                    "'" + use.display +
                    (copyable && form == Form::LRef
                     ? "': a mutable smart-pointer reference needs dir=in to "
                       "pass "
                       "a copy without write-back"
                     : "': this smart-pointer form must be passed by value"));
            }

            auto pointee = lower_value_inner(smart->second.getUnqualifiedType());
            if (!pointee) {
                return std::unexpected(pointee.error());
            }

            const Type &item = out_.types[static_cast<size_t>(*pointee)];
            if (smart->first == Form::SharedPtr && smart->second.isConstQualified() &&
                (item.kind == Kind::Array || item.kind == Kind::Accessor) &&
                !contains_view(*pointee) && !contains_pointer(*pointee) &&
                item.container != "span") {
                Type optional;
                optional.kind = Kind::Optional;
                optional.container = "shared_const_collection";
                optional.cxx = "std::shared_ptr<const " + item.cxx + ">";
                optional.display = use.display;
                optional.args.push_back(*pointee);
                use.type = intern(std::move(optional));
                use.form = result ? Form::Value : form;
                return use;
            }

            if (smart->second.isConstQualified() || item.kind != Kind::Class) {
                return std::unexpected(
                    "'" + use.display +
                    "': a smart pointer must own a mutable class or "
                    "share a const collection");
            }

            if (shared_inout) {
                use.type = shared_handle_value(*pointee);
                use.form = Form::LRef;
            } else {
                use.type = *pointee;
                use.form = smart->first;
            }

            return use;
        }

        const auto *directives = context_signature_.directives;
        const auto borrow = [&] {
            if (!result || context_signature_.function != FunctionClass::Method ||
                directives == nullptr ||
                (form != Form::LRef && form != Form::ConstLRef &&
                 form != Form::Value)) {
                return false;
            }

            const auto parent = directives->find({DirectiveKey::Parent, ""});
            return parent != directives->end() && parent->second.value == "self";
        }();
        const HandleVector handle_vector =
            borrow ? HandleVector::Borrowed
            : form == Form::Value || form == Form::ConstLRef ||
                (!result && form == Form::LRef)
            ? HandleVector::Snapshot
            : (result && form == Form::LRef) ? HandleVector::SharedOnly
                             : HandleVector::Unsupported;
        auto id = lower_value_inner(base, handle_vector);
        if (!id) {
            return std::unexpected(id.error());
        }

        if (out_.types[static_cast<size_t>(*id)].container == "span" &&
            form != Form::Value && form != Form::ConstLRef) {
            return std::unexpected("'" + use.display +
                           "': pass a span by value or const reference");
        }

        if (out_.types[static_cast<size_t>(*id)].kind == Kind::Callback &&
            form != Form::Value && form != Form::ConstLRef) {
            return std::unexpected("pass a callback by value or const reference");
        }

        const bool is_class = out_.types[static_cast<size_t>(*id)].kind == Kind::Class;
        if (!is_class && (form == Form::Pointer || form == Form::ConstPointer)) {
            // The pointer is part of the type, with its own contract, so it can sit
            // in a collection or a callable too.
            id = lower_pointer(t);
            if (!id) {
                return std::unexpected(id.error());
            }

            form = Form::Value;
        }

        if (borrow && form == Form::Value) {
            const auto &type = out_.types[static_cast<size_t>(*id)];
            if (type.borrowed_vector &&
                out_.types[static_cast<size_t>(type.args[0])].container !=
                "shared_ptr") {
                return std::unexpected("a borrowed vector returned by value needs "
                               "shared-pointer elements");
            }
        }

        use.type = *id;
        use.form = form;
        return use;
    }

    std::expected<TypeUse, std::string> lower_result(QualType t) {
        if (t->isVoidType()) {
            TypeUse use;
            use.display = "void";
            use.type = *unit();
            return use;
        }

        return lower_use(t, true);
    }

private:

    std::vector<Thrown> thrown_types(const FunctionDecl *fd) {
        const auto *prototype = fd->getType()->getAs<FunctionProtoType>();
        ThrowFinder finder;
        if (prototype != nullptr) {
            for (QualType type : prototype->exceptions()) {
                finder.thrown.push_back(
                    type.getNonReferenceType().getUnqualifiedType());
            }
        }

        const FunctionDecl *definition = nullptr;
        if (fd->hasBody(definition) && definition != nullptr) {
            finder.TraverseStmt(definition->getBody());
        }

        std::vector<std::pair<unsigned, Thrown>> found;
        std::set<std::string> seen;
        for (const QualType &type : finder.thrown) {
            const auto *rd = type->getAsCXXRecordDecl();
            if (rd == nullptr || !is_standard_exception(rd) ||
                !externally_nameable(rd)) {
                continue;
            }

            auto parts = name_parts(rd);
            if (!parts || parts->back().empty()) {
                continue;
            }

            const std::string name = join(*parts, "::");
            Thrown one{name, "::" + name};
            if (seen.insert(one.cxx).second) {
                found.emplace_back(depth(rd), std::move(one));
            }
        }

        std::ranges::stable_sort(
            found, [](const auto &a, const auto &b) { return a.first > b.first; });
        std::vector<Thrown> out;
        for (auto &entry : found) {
            out.push_back(std::move(entry.second));
        }

        return out;
    }

    std::expected<void, std::string> lower_signature(const FunctionDecl *fd, Function &f,
                             const Directives &directives) {
        const auto *method = dyn_cast<CXXMethodDecl>(fd);
        const bool member =
            method != nullptr && !method->isStatic() && !isa<CXXConstructorDecl>(method);
        if (member && (method->isVolatile() || method->getRefQualifier() == RQ_RValue ||
                   method->isConsteval())) {
            return std::unexpected("a volatile, rvalue-qualified or consteval method");
        }

        PrintingPolicy signature_policy = policy();
        signature_policy.FullyQualifiedName = true;
        std::vector<std::string> native_params;
        for (const ParmVarDecl *param : fd->parameters()) {
            native_params.push_back(
                param->getType().getCanonicalType().getUnqualifiedType().getAsString(
                signature_policy));
        }

        if (!isa<CXXConstructorDecl>(fd)) {
            const std::string owner =
                member ? out_.classes[static_cast<size_t>(f.owner)].cxx + "::" : "";
            f.pointer_type =
                fd->getReturnType().getCanonicalType().getAsString(signature_policy) +
                " (" + owner + "*)(" + join(native_params, ", ") + ")";
            if (member && method->isConst()) {
                f.pointer_type += " const";
            }

            if (member && method->getRefQualifier() == RQ_LValue) {
                f.pointer_type += " &";
            }
        }

        auto requests_nullable = [&](const std::string &target) {
            auto directive = directives.find({DirectiveKey::Nullable, target});
            return directive != directives.end() && directive->second.value == "true";
        };
        if (requests_nullable("") &&
            fd->getReturnType()->getNullability() ==
            std::optional<NullabilityKind>(NullabilityKind::NonNull)) {
            return std::unexpected("xport directive: nullable=true contradicts the "
                           "non-null result declaration");
        }

        SignatureContext signature;
        signature.active = true;
        signature.directives = &directives;
        signature.declaration = f.qualified_name();
        signature.has_object = member || isa<CXXConstructorDecl>(fd);
        signature.function = isa<CXXConstructorDecl>(fd) ? FunctionClass::Ctor
                     : member			 ? FunctionClass::Method
                     : method != nullptr	 ? FunctionClass::Static
                                 : FunctionClass::Free;
        signature.instance = f.where.file + ":" + std::to_string(f.where.line);
        signature.scope = f.scope;
        for (unsigned i = 0; i < fd->getNumParams(); i++) {
            const std::string written = fd->getParamDecl(i)->getNameAsString();
            signature.parameters.push_back(written.empty() ? "arg" + std::to_string(i)
                                       : written);
            signature.evidence.push_back(evidence_of(*context_, fd, i));
            if (requests_nullable(signature.parameters.back()) &&
                signature.evidence.back().nonnull) {
                return std::unexpected(
                    "xport directive: nullable." + signature.parameters.back() +
                    "=true contradicts the non-null parameter declaration");
            }

            const bool integer = i + 1 < fd->getNumParams() &&
                         fd->getParamDecl(i + 1)->getType()->isIntegerType() &&
                         !fd->getParamDecl(i + 1)->getType()->isBooleanType();
            signature.next_is_integer.push_back(integer);
        }

        auto on_function = pointer_annotations(fd, true, *context_);
        if (!on_function) {
            return std::unexpected(on_function.error());
        }

        signature.inline_facts = std::move(*on_function);
        auto callbacks_on_function = callback_annotations(fd, true, *context_);
        if (!callbacks_on_function) {
            return std::unexpected(callbacks_on_function.error());
        }

        signature.inline_callbacks = std::move(*callbacks_on_function);
        for (unsigned i = 0; i < fd->getNumParams(); i++) {
            auto on_parameter =
                pointer_annotations(fd->getParamDecl(i), false, *context_);
            if (!on_parameter) {
                return std::unexpected(on_parameter.error());
            }

            for (auto &[key, facts] : *on_parameter) {
                signature.inline_facts[signature.parameters[i] + key].overlay(
                    facts);
            }

            auto callbacks =
                callback_annotations(fd->getParamDecl(i), false, *context_);
            if (!callbacks) {
                return std::unexpected(callbacks.error());
            }

            for (auto &[key, facts] : *callbacks) {
                contracts::overlay(
                    signature.inline_callbacks[signature.parameters[i] + key],
                    facts);
            }
        }

        Suspended restore(context_signature_);
        context_signature_ = std::move(signature);
        for (unsigned i = 0; i < fd->getNumParams(); i++) {
            const ParmVarDecl *pd = fd->getParamDecl(i);
            context_signature_.parameter = context_signature_.parameters[i];
            context_signature_.self_index = static_cast<int>(i);
            context_signature_.input = true;
            context_signature_.path.clear();
            auto use = lower_use(pd->getType());
            if (!use) {
                // A pointer contract's message already says which parameter.
                return std::unexpected(use.error().starts_with("parameter '")
                               ? use.error()
                               : "parameter " + std::to_string(i) +
                                 ": " + use.error());
            }

            Parameter parameter;
            const std::string name = pd->getNameAsString();
            parameter.name = name.empty() ? "arg" + std::to_string(i) : name;
            parameter.use = std::move(*use);
            if (auto stated = resolve_callable_use(parameter.use); !stated) {
                return std::unexpected(stated.error());
            }

            if (out_.types[static_cast<size_t>(parameter.use.type)].kind ==
                Kind::Class) {
                const Form form = parameter.use.form;
                const bool reference =
                    form == Form::LRef || form == Form::ConstLRef;
                if (reference || form == Form::Pointer ||
                    form == Form::ConstPointer) {
                    PointerSite site = site_here("");
                    site.pointee = PointeeClass::Class;
                    site.reference = reference;
                    site.pointee_const =
                        form == Form::ConstLRef || form == Form::ConstPointer;
                    PointerFacts stated;
                    if (auto it = context_signature_.inline_facts.find(
                        parameter.name + "#");
                        it != context_signature_.inline_facts.end()) {
                        stated = it->second;
                    }

                    auto reason =
                        pointer_contracts_.resolve_handle(site, stated);
                    if (!reason) {
                        return std::unexpected(reason.error());
                    }

                    parameter.use.contract = reason->reason;
                    parameter.use.lifetime = reason->lifetime;
                }
            }

            const bool pointer =
                out_.types[static_cast<size_t>(parameter.use.type)].kind ==
                Kind::Pointer;
            if (parameter.use.form == Form::LRef || pointer) {
                parameter.written_first = written_before_read(fd, i, pointer);
            }

            f.params.push_back(std::move(parameter));
        }

        context_signature_.parameter = "return";
        context_signature_.self_index = -1;
        context_signature_.input = false;
        context_signature_.path.clear();
        auto result = lower_result(fd->getReturnType());
        if (!result) {
            return std::unexpected(result.error().starts_with("result")
                           ? result.error()
                           : "result: " + result.error());
        }

        f.ret = std::move(*result);
        if (auto stated = resolve_callable_use(f.ret); !stated) {
            return std::unexpected(stated.error());
        }

        const auto *prototype = fd->getType()->getAs<FunctionProtoType>();
        f.noexcept_declared = prototype != nullptr && prototype->isNothrow();
        if (!f.noexcept_declared) {
            f.throws = thrown_types(fd);
        }

        return {};
    }

    void skip(const std::string &name, const Location &where, std::string reason,
          bool quiet = false) {
        out_.skipped.push_back({name, where.file, where.line, std::move(reason), quiet});
    }

    void unsupported_function(const FunctionDecl *fd, const std::string &name,
                  std::string reason) {
        auto directives = directives_for(fd, name);
        if (directives && !ignored(*directives)) {
            skip(name, locate(fd), std::move(reason));
        }
    }

    std::string constructor_signature(const Function &f) const {
        if (f.kind != FunctionKind::Ctor) {
            return {};
        }

        std::string out;
        for (const auto &p : f.params) {
            out += ":" + out_.types[static_cast<size_t>(p.use.type)].cxx + "/" +
                   std::to_string(static_cast<int>(p.use.form));
        }

        return out;
    }

    bool first_sighting(const Function &f) {
        const std::string key = f.where.file + ":" + std::to_string(f.where.line) + ":" +
                    f.qualified_name() + f.native_name + f.pointer_type +
                    constructor_signature(f) + "/" +
                    std::to_string(static_cast<int>(f.kind));
        return seen_functions_.insert(key).second;
    }

    void add_member(const FunctionDecl *fd, Function f,
            std::optional<TypeUse> result = std::nullopt) {
        f.where = locate(fd);
        auto directives = directives_for(fd, f.qualified_name());
        if (!directives || ignored(*directives)) {
            return;
        }

        if (auto lowered = lower_signature(fd, f, *directives); !lowered) {
            if (lowered.error().contains("xport directive:")) {
                directive_error(fd, f.qualified_name(), lowered.error());
            } else {
                skip(f.qualified_name(), f.where, lowered.error());
            }

            return;
        }

        if (result) {
            f.ret = std::move(*result); // the new object, not void
        }

        if (f.override_constructor) {
            for (const auto &entry :
                 out_.classes[static_cast<size_t>(f.owner)].overrides) {
                TypeUse use;
                use.type = entry.callback_type;
                use.display = out_.types[static_cast<size_t>(use.type)].cxx;
                f.params.push_back({".override." + entry.name, std::move(use)});
            }
        }

        if (first_sighting(f) && apply(fd, f, *directives)) {
            out_.functions.push_back(std::move(f));
        }
    }

    void add_getter_and_setter(const FieldDecl *field, int class_index,
                   const std::vector<std::string> &scope) {
        const Location where = locate(field);
        Function getter;
        getter.name = field->getNameAsString();
        getter.scope = scope;
        getter.kind = FunctionKind::Getter;
        getter.owner = class_index;
        getter.where = where;
        auto directives = directives_for(field, getter.qualified_name());
        if (!directives || ignored(*directives)) {
            return;
        }

        const QualType type = field->getType();
        if (type->isReferenceType() || type->isArrayType() || field->isBitField()) {
            skip(getter.qualified_name(), where,
                 "field: a reference, array or bit-field member is not supported");
            return;
        }

        auto on_field = pointer_annotations(field, false, *context_);
        if (!on_field) {
            skip(getter.qualified_name(), where, "field: " + on_field.error());
            return;
        }

        Suspended restore(context_signature_);
        context_signature_.active = true;
        context_signature_.declaration = getter.qualified_name();
        context_signature_.instance = where.file + ":" + std::to_string(where.line);
        context_signature_.scope = scope;
        context_signature_.function = FunctionClass::Getter;
        context_signature_.directives = &*directives;
        context_signature_.parameter = "return";
        context_signature_.input = false;
        context_signature_.has_object = true;
        for (auto &[key, facts] : *on_field) {
            context_signature_.inline_facts["return" + key] = facts;
        }

        auto callbacks_on_field = callback_annotations(field, false, *context_);
        if (!callbacks_on_field) {
            skip(getter.qualified_name(), where,
                 "field: " + callbacks_on_field.error());
            return;
        }

        for (auto &[key, facts] : *callbacks_on_field) {
            context_signature_.inline_callbacks["return" + key] = facts;
        }

        auto use = lower_use(type.getUnqualifiedType());
        if (!use) {
            if (use.error().contains("xport directive:")) {
                directive_error(field, getter.qualified_name(), use.error());
            } else {
                skip(getter.qualified_name(), where, "field: " + use.error());
            }

            return;
        }

        if (use->form == Form::UniquePtr) {
            skip(getter.qualified_name(), where,
                 "field: a unique_ptr member is not supported");
            return;
        }

        // Class-valued fields borrow the object inside the receiver.
        const bool is_class =
            out_.types[static_cast<size_t>(use->type)].kind == Kind::Class &&
            use->form == Form::Value;
        if (is_class) {
            use->form = type.isConstQualified() ? Form::ConstLRef : Form::LRef;
        }

        getter.ret = *use;
        if (auto stated = resolve_callable_use(getter.ret); !stated) {
            skip(getter.qualified_name(), where, "field: " + stated.error());
            return;
        }

        if (!first_sighting(getter) || !apply(field, getter, *directives)) {
            return;
        }

        out_.functions.push_back(std::move(getter));
        if (type.isConstQualified() || contains_view(use->type) ||
            contains_pointer(use->type) ||
            (out_.types[static_cast<size_t>(use->type)].kind != Kind::Class &&
             type->isPointerType())) {
            return;
        }

        if (is_class) {
            auto *record = type->getAsCXXRecordDecl()->getDefinition();
            sema_->ForceDeclarationOfImplicitMembers(record);
            const bool assignable =
                std::ranges::any_of(record->methods(), [](const CXXMethodDecl *method) {
                    return method->isCopyAssignmentOperator() &&
                       method->getAccess() == AS_public &&
                       !method->isDeleted() &&
                       method->getRefQualifier() != RQ_RValue &&
                       method->getParamDecl(0)
                           ->getType()
                           .getNonReferenceType()
                           .isConstQualified();
                });
            if (!assignable) {
                return;
            }

            use->form = Form::ConstLRef;
        }

        Function setter;
        setter.name = field->getNameAsString();
        setter.scope = scope;
        setter.kind = FunctionKind::Setter;
        setter.owner = class_index;
        setter.where = where;
        setter.ret.type = *unit();
        setter.ret.display = "void";
        Parameter value;
        value.name = "value";
        value.use = *use;
        setter.params.push_back(std::move(value));
        // Record the setter for the audit. Its input is copied into the field.
        pointer_contracts_.note_fixed(
            setter.qualified_name(),
            setter.where.file + ":" + std::to_string(setter.where.line), "value", "");
        Directives setter_directives;
        if (auto rename = directives->find({DirectiveKey::Rename, ""});
            rename != directives->end()) {
            setter_directives.insert(*rename);
        }

        if (apply(field, setter, setter_directives)) {
            out_.functions.push_back(std::move(setter));
        }
    }

    bool contains_pointer(int type) const {
        const Type &t = out_.types[static_cast<size_t>(type)];
        return t.kind == Kind::Pointer ||
               std::ranges::any_of(t.args, [&](int a) { return contains_pointer(a); });
    }

    bool contains_view(int type) const {
        const Type &t = out_.types[static_cast<size_t>(type)];
        if (t.view || t.kind == Kind::Callback) {
            return true;
        }

        return std::ranges::any_of(t.args, [&](int a) { return contains_view(a); });
    }

    static std::string operator_name(const FunctionDecl *fn) {
        const auto *method = dyn_cast<CXXMethodDecl>(fn);
        const unsigned arity =
            fn->getNumParams() + (method != nullptr && !method->isStatic() ? 1 : 0);
        switch (fn->getOverloadedOperator()) {
        case OO_Plus:
            return arity == 1 ? "positive" : "add";
        case OO_Minus:
            return arity == 1 ? "negate" : "subtract";
        case OO_Star:
            return arity == 1 ? "dereference" : arity == 2 ? "multiply" : "";
        case OO_PlusPlus:
            return arity == 1 ? "increment" : "";
        case OO_MinusMinus:
            return arity == 1 ? "decrement" : "";
        case OO_PlusEqual:
            return "add_assign";
        case OO_MinusEqual:
            return "subtract_assign";
        case OO_Slash:
            return "divide";
        case OO_Percent:
            return "modulo";
        case OO_EqualEqual:
            return "equal";
        case OO_ExclaimEqual:
            return "not_equal";
        case OO_Less:
            return "less";
        case OO_LessEqual:
            return "less_equal";
        case OO_Greater:
            return "greater";
        case OO_GreaterEqual:
            return "greater_equal";
        case OO_Exclaim:
            return "logical_not";
        case OO_Subscript:
            return "at";
        case OO_Call:
            return "call";
        default:
            return {};
        }
    }

    std::vector<VirtualOverride> virtual_overrides(const CXXRecordDecl *rd) {
        if (rd->hasAttr<FinalAttr>() || rd->getNumVBases() != 0 ||
            !rd->getDestructor()->isVirtual()) {
            return {};
        }

        std::unordered_map<std::string, size_t> counts;
        for (const auto *method : rd->methods()) {
            if (method->isVirtual()) {
                ++counts[method->getNameAsString()];
            }
        }

        std::vector<VirtualOverride> overrides;
        std::set<const CXXMethodDecl *> implemented;
        for (const auto *method : rd->methods()) {
            if (!method->isVirtual() || isa<CXXDestructorDecl>(method) ||
                method->isImplicit()) {
                continue;
            }

            const std::string name = method->getNameAsString();
            const auto *signature = method->getType()->getAs<FunctionProtoType>();
            if (method->hasAttr<FinalAttr>() || method->isDeleted()) {
                continue;
            }

            if (method->getAccess() != AS_public || method->isOverloadedOperator() ||
                method->isVolatile() || method->getRefQualifier() == RQ_RValue ||
                counts[name] != 1 || signature == nullptr || signature->isNothrow()) {
                continue;
            }

            auto type = lower_callback(signature, name);
            if (type) {
                overrides.push_back({name, *type, method->isPureVirtual(),
                             method->isConst(),
                             method->getRefQualifier() == RQ_LValue});
                implemented.insert(method->getCanonicalDecl());
            }
        }

        if (rd->isAbstract()) {
            CXXFinalOverriderMap final_overriders;
            rd->getFinalOverriders(final_overriders);
            for (const auto &[method, subobjects] : final_overriders) {
                for (const auto &[subobject, methods] : subobjects) {
                    for (const auto &entry : methods) {
                        if (entry.Method->isPureVirtual() &&
                            !implemented.contains(
                            entry.Method->getCanonicalDecl())) {
                            return {};
                        }
                    }
                }
            }
        }

        return overrides;
    }

    void collect_bases(const CXXRecordDecl *record, int index) {
        const auto id_of = [&](const CXXRecordDecl *base) -> int {
            auto type = register_record(base);
            if (!type || out_.types[static_cast<size_t>(*type)].kind != Kind::Class) {
                return -1;
            }

            return out_.types[static_cast<size_t>(*type)].decl;
        };
        std::set<const CXXRecordDecl *> seen;
        std::vector<const CXXRecordDecl *> pending;
        std::vector<int> direct, upcasts;
        const auto visit_bases = [&](const CXXRecordDecl *derived) {
            for (const auto &base : derived->bases()) {
                if (base.getAccessSpecifier() != AS_public) {
                    continue;
                }

                const auto *decl = base.getType()->getAsCXXRecordDecl();
                if (decl == nullptr || (decl = decl->getDefinition()) == nullptr) {
                    continue;
                }

                if (derived == record) {
                    if (const int id = id_of(decl); id >= 0) {
                        direct.push_back(id);
                    }
                }

                if (seen.insert(decl).second) {
                    pending.push_back(decl);
                }
            }
        };
        visit_bases(record);
        for (size_t i = 0; i < pending.size(); i++) {
            const auto *base = pending[i];
            CXXBasePaths paths;
            const auto type = context_->getCanonicalType(context_->getRecordType(base));
            if (record->isDerivedFrom(base, paths) && !paths.isAmbiguous(type) &&
                std::ranges::any_of(
                paths, [](const auto &path) { return path.Access == AS_public; })) {
                if (const int id = id_of(base); id >= 0) {
                    upcasts.push_back(id);
                }
            }

            visit_bases(base);
        }

        out_.classes[static_cast<size_t>(index)].bases = std::move(direct);
        out_.classes[static_cast<size_t>(index)].upcasts = std::move(upcasts);
    }

    void extract_members(const CXXRecordDecl *rd, int class_index) {
        collect_bases(rd, class_index);
        out_.classes[static_cast<size_t>(class_index)].overrides = virtual_overrides(rd);
        const ClassDecl cls = out_.classes[static_cast<size_t>(class_index)];
        std::vector<std::string> scope = cls.scope;
        scope.push_back(cls.name);
        for (const CXXConstructorDecl *ctor : rd->ctors()) {
            if (ctor->isCopyOrMoveConstructor() || ctor->isInheritingConstructor() ||
                ctor->isDeleted() || ctor->getAccess() == AS_private) {
                continue;
            }

            if (ctor->isVariadic() || ctor->isConsteval() ||
                ctor->getDescribedFunctionTemplate() != nullptr) {
                unsupported_function(
                    ctor, cls.qualified_name() + "::new",
                    "variadic, consteval or templated constructor");
                continue;
            }

            Function f;
            f.name = "new";
            f.scope = scope;
            f.kind = FunctionKind::Ctor;
            f.owner = class_index;
            TypeUse result;
            result.type = class_types_[static_cast<size_t>(class_index)];
            result.form = Form::UniquePtr;
            result.display = cls.name;
            if (!rd->isAbstract() && ctor->getAccess() == AS_public) {
                add_member(ctor, f, result);
            }

            if (!cls.overrides.empty()) {
                f.name = "new_with_overrides";
                f.override_constructor = true;
                add_member(ctor, std::move(f), std::move(result));
            }
        }

        for (const CXXMethodDecl *method : rd->methods()) {
            if (isa<CXXConstructorDecl>(method) || isa<CXXDestructorDecl>(method) ||
                method->isImplicit() || method->getAccess() != AS_public ||
                method->isDeleted() || method->isCopyAssignmentOperator() ||
                method->isMoveAssignmentOperator()) {
                continue;
            }

            const std::string native_name =
                cls.qualified_name() + "::" + method->getNameAsString();
            if (method->getDescribedFunctionTemplate() != nullptr) {
                continue;
            }

            Function f;
            f.name = method->getNameAsString();
            if (const auto *conversion = dyn_cast<CXXConversionDecl>(method)) {
                const QualType target =
                    conversion->getConversionType().getCanonicalType();
                if (!target->isBuiltinType()) {
                    unsupported_function(method, native_name,
                                 "conversion to a non-builtin type");
                    continue;
                }

                const std::string name = target.getAsString(policy());
                f.native_name = "operator " + name;
                f.name = "as_" + name;
                std::ranges::replace(f.name, ' ', '_');
            } else if (method->isOverloadedOperator()) {
                f.native_name = f.name;
                f.name = operator_name(method);
                if (f.name.empty()) {
                    unsupported_function(method, native_name,
                                 "unsupported operator");
                    continue;
                }
            }

            f.scope = scope;
            f.owner = class_index;
            if (method->isVariadic()) {
                unsupported_function(method, f.qualified_name(), "variadic");
                continue;
            }

            if (method->isStatic()) {
                f.kind = FunctionKind::Free; // static: scoped by its class
                f.native_owner = cls.cxx;
                f.owner = -1;
            } else {
                f.kind = FunctionKind::Method;
                f.const_method = method->isConst();
            }

            add_member(method, std::move(f));
        }

        for (const Decl *decl : rd->decls()) {
            const auto *pattern = dyn_cast<FunctionTemplateDecl>(decl);
            if (!pattern || pattern->getAccess() != AS_public ||
                configured_functions_.contains(pattern->getCanonicalDecl())) {
                continue;
            }

            const auto *member = pattern->getTemplatedDecl();
            const auto local =
                isa<CXXConstructorDecl>(member) ? "new" : member->getNameAsString();
            unsupported_function(member, cls.qualified_name() + "::" + local,
                         "method template");
        }

        for (const FieldDecl *field : rd->fields()) {
            if (field->getAccess() == AS_public) {
                add_getter_and_setter(field, class_index, scope);
            }
        }
    }

public:
    Lowering(const Options &options, Extraction &out, PointerContractResolver pointer_contracts,
         CallbackContractResolver callback_contracts, OwnershipResolver ownership,
         DirectionResolver direction, ConsumeResolver consume, ExceptionResolver exception)
        : options_(options), out_(out), pointer_contracts_(std::move(pointer_contracts)),
          callback_contracts_(std::move(callback_contracts)), ownership_(std::move(ownership)),
          direction_(std::move(direction)), consume_(std::move(consume)),
          exception_(std::move(exception)) {}

    const PointerContractResolver &pointer_contracts() const { return pointer_contracts_; }
    const CallbackContractResolver &callback_contracts() const { return callback_contracts_; }
    const OwnershipResolver &ownership() const { return ownership_; }
    const DirectionResolver &direction() const { return direction_; }
    const ConsumeResolver &consume() const { return consume_; }
    const ExceptionResolver &exception() const { return exception_; }

    void begin(ASTContext &context, Sema &sema) {
        context_ = &context;
        sema_ = &sema;
    }

    void drain_classes() {
        while (!pending_.empty()) {
            auto [rd, index] = pending_.back();
            pending_.pop_back();
            extract_members(rd, index);
        }
    }

    static std::string template_suffix(const std::string &concrete) {
        size_t depth = 0;
        for (size_t i = concrete.size(); i > 0; --i) {
            if (concrete[i - 1] == '>') {
                ++depth;
            } else if (concrete[i - 1] == '<' && depth != 0 && --depth == 0) {
                return concrete.substr(i - 1);
            }
        }

        return {};
    }

    void add_function_instance(const FunctionDecl *fd, const Instantiation &entry) {
        const auto *method = dyn_cast<CXXMethodDecl>(fd);
        if (!method) {
            add_free_function(fd, &entry);
            return;
        }

        auto id = register_record(method->getParent(), true);
        if (!id || out_.types[static_cast<size_t>(*id)].kind != Kind::Class ||
            method->getAccess() != AS_public) {
            directive_error(fd, entry.concrete,
                    "the configured method needs a public exported class");
            return;
        }

        Function f;
        f.owner = out_.types[static_cast<size_t>(*id)].decl;
        const auto &cls = out_.classes[static_cast<size_t>(f.owner)];
        f.scope = cls.scope;
        f.scope.push_back(cls.name);
        f.name = entry.name;
        f.native_name = method->getNameAsString() + template_suffix(entry.concrete);
        f.kind = FunctionKind::Method;
        f.const_method = method->isConst();
        if (method->isStatic()) {
            f.kind = FunctionKind::Free;
            f.native_owner = cls.cxx;
            f.owner = -1;
        }

        add_member(method, std::move(f));
    }

    void configure_templates(TranslationUnitDecl *unit) {
        specializations_.clear();
        configured_functions_.clear();
        std::vector<const CXXRecordDecl *> records(options_.instantiations.size());
        std::vector<const FunctionDecl *> functions(options_.instantiations.size());
        for (const Decl *decl : unit->decls()) {
            const auto *named = dyn_cast<NamedDecl>(decl);
            const auto *alias = dyn_cast<TypeAliasDecl>(decl);
            const auto *binding = dyn_cast<VarDecl>(decl);
            if (named == nullptr || (!alias && !binding) || !named->getIdentifier() ||
                !named->getName().starts_with("__xport_instantiation_")) {
                continue;
            }

            unsigned index = 0;
            if (named->getName()
                .drop_front(sizeof("__xport_instantiation_") - 1)
                .getAsInteger(10, index) ||
                index >= options_.instantiations.size()) {
                continue;
            }

            const auto &entry = options_.instantiations[index];
            if (entry.function_template) {
                const auto *address =
                    binding && binding->hasInit()
                    ? dyn_cast<UnaryOperator>(
                          binding->getInit()->IgnoreParenImpCasts())
                    : nullptr;
                const auto *ref =
                    address && address->getOpcode() == UO_AddrOf
                    ? dyn_cast<DeclRefExpr>(
                          address->getSubExpr()->IgnoreParenImpCasts())
                    : nullptr;
                const auto *fn =
                    ref ? dyn_cast<FunctionDecl>(ref->getDecl()) : nullptr;
                if (fn && fn->getPrimaryTemplate()) {
                    functions[index] = fn;
                    configured_functions_.insert(
                        fn->getPrimaryTemplate()->getCanonicalDecl());
                }

                continue;
            }

            const auto *spec =
                alias ? dyn_cast_or_null<ClassTemplateSpecializationDecl>(
                    alias->getUnderlyingType()->getAsCXXRecordDecl())
                  : nullptr;
            if (spec != nullptr) {
                auto [_, inserted] =
                    specializations_.emplace(spec->getCanonicalDecl(), entry);
                if (inserted) {
                    records[index] = spec;
                }
            }
        }

        for (size_t i = 0; i < records.size(); i++) {
            if (options_.instantiations[i].function_template) {
                if (functions[i] == nullptr) {
                    auto &diagnostics = context_->getDiagnostics();
                    diagnostics.Report(diagnostics.getCustomDiagID(
                        DiagnosticsEngine::Error, "%0"))
                        << ("not a function-template specialization: " +
                        options_.instantiations[i].concrete);
                }

                continue;
            }

            const auto result = records[i] != nullptr
                        ? register_record(records[i], true)
                        : std::expected<int, std::string>(std::unexpected(
                              "invalid or repeated specialization"));
            if (!result) {
                auto &diagnostics = context_->getDiagnostics();
                diagnostics.Report(
                    diagnostics.getCustomDiagID(DiagnosticsEngine::Error, "%0"))
                    << ("configured specialization " +
                    options_.instantiations[i].concrete + ": " +
                    result.error());
            }
        }

        for (size_t i = 0; i < functions.size(); ++i) {
            if (functions[i] != nullptr) {
                add_function_instance(functions[i], options_.instantiations[i]);
            }
        }
    }

    const SourceManager &source_manager() const { return sm(); }

    void add_free_function(const FunctionDecl *fd,
                   const Instantiation *instantiation = nullptr) {
        Function f;
        f.name = fd->getNameAsString();
        bool internal = false;
        for (const DeclContext *dc = fd->getDeclContext(); dc != nullptr;
             dc = dc->getParent()) {
            if (const auto *ns = dyn_cast<NamespaceDecl>(dc)) {
                if (ns->isAnonymousNamespace()) {
                    internal = true;
                } else if (!ns->isInline()) {
                    f.scope.insert(f.scope.begin(), ns->getNameAsString());
                }
            } else if (!isa<TranslationUnitDecl>(dc) && !isa<LinkageSpecDecl>(dc)) {
                return; // declared inside a class or function
            }
        }

        f.where = locate(fd);
        if (internal || fd->getStorageClass() == SC_Static) {
            skip(f.qualified_name(), f.where, "internal linkage", true);
            return;
        }

        if (auto why = refuse(fd, f.where)) {
            skip(f.qualified_name(), f.where, *why, true);
            return;
        }

        if (const auto *pattern = fd->getDescribedFunctionTemplate()) {
            if (!configured_functions_.contains(pattern->getCanonicalDecl())) {
                unsupported_function(fd, f.qualified_name(), "function template");
            }

            return;
        }

        if (instantiation != nullptr) {
            f.native_name = f.name + template_suffix(instantiation->concrete);
            f.name = instantiation->name;
        } else if (fd->isOverloadedOperator()) {
            const std::string native_name = f.qualified_name();
            f.native_name = f.name;
            f.name = operator_name(fd);
            if (f.name.empty()) {
                unsupported_function(fd, native_name, "unsupported operator");
                return;
            }
        }

        if (fd->isDeleted()) {
            return;
        }

        if (fd->isVariadic() || fd->isConsteval()) {
            unsupported_function(fd, f.qualified_name(), "variadic or consteval");
            return;
        }

        add_member(fd, std::move(f));
    }

    void note_enum(const clang::EnumDecl *decl) {
        const Location where = locate(decl);
        if (!has_public_access(decl) || refuse(decl, where)) {
            return;
        }

        auto id = register_enum(decl);
        if (!id && !id.error().ends_with("excluded by xport directives")) {
            skip(decl->getQualifiedNameAsString(), where, id.error());
        }
    }

    void note_class(const CXXRecordDecl *rd) {
        if (!has_public_access(rd)) {
            return;
        }

        if (const auto *primary = rd->getDescribedClassTemplate();
            primary != nullptr &&
            std::ranges::any_of(specializations_, [&](const auto &entry) {
                const auto *spec = cast<ClassTemplateSpecializationDecl>(entry.first);
                return spec->getSpecializedTemplate()->getCanonicalDecl() ==
                   primary->getCanonicalDecl();
            })) {
            return;
        }

        auto id = register_record(rd, true);
        if (!id && id.error() != "a struct") {
            const Location where = locate(rd);
            const bool quiet =
                id.error().find("outside the include roots") != std::string::npos ||
                id.error().find("excluded namespace") != std::string::npos ||
                id.error().find("system header") != std::string::npos ||
                id.error().find("unnamed") != std::string::npos ||
                id.error().ends_with("excluded by xport directives");
            skip(rd->getNameAsString(), where, id.error(), quiet);
        }
    }
};

class Collector : public RecursiveASTVisitor<Collector> {
    ASTContext &context_;
    Lowering &lowering_;
    std::set<const FunctionDecl *> seen_functions_;

public:
    Collector(ASTContext &context, Lowering &lowering)
        : context_(context), lowering_(lowering) {}

    bool VisitCXXRecordDecl(CXXRecordDecl *rd) {
        if (rd->isImplicit() || isa<ClassTemplateSpecializationDecl>(rd) ||
            !rd->isThisDeclarationADefinition() || rd->isLocalClass() ||
            context_.getSourceManager().isInSystemHeader(rd->getLocation())) {
            return true;
        }

        lowering_.note_class(rd);
        return true;
    }

    bool VisitEnumDecl(clang::EnumDecl *decl) {
        if (decl->isThisDeclarationADefinition() && decl->getIdentifier() != nullptr &&
            !context_.getSourceManager().isInSystemHeader(decl->getLocation())) {
            lowering_.note_enum(decl);
        }

        return true;
    }

    bool VisitFunctionDecl(FunctionDecl *fd) {
        const SourceManager &sm = context_.getSourceManager();
        // A namespace declaration can follow a friend declaration. Use the
        // first non-friend declaration rather than Clang's canonical declaration.
        if (fd->isImplicit() || isa<CXXMethodDecl>(fd) ||
            (fd->getTemplatedKind() != FunctionDecl::TK_NonTemplate &&
             fd->getDescribedFunctionTemplate() == nullptr) ||
            sm.isInSystemHeader(fd->getLocation()) ||
            fd->getFriendObjectKind() != Decl::FOK_None) {
            return true;
        }

        if (seen_functions_.insert(fd->getCanonicalDecl()).second) {
            lowering_.add_free_function(fd);
        }

        return true;
    }
};

class Consumer : public ASTConsumer {
    CompilerInstance &compiler_;
    Lowering &lowering_;

public:
    Consumer(CompilerInstance &compiler, Lowering &lowering)
        : compiler_(compiler), lowering_(lowering) {}
    void HandleTranslationUnit(ASTContext &context) override {
        lowering_.begin(context, compiler_.getSema());
        lowering_.configure_templates(context.getTranslationUnitDecl());
        Collector(context, lowering_).TraverseDecl(context.getTranslationUnitDecl());
        lowering_.drain_classes();
    }
};

class Action : public ASTFrontendAction {
    Lowering &lowering_;

public:
    explicit Action(Lowering &lowering) : lowering_(lowering) {}
    std::unique_ptr<ASTConsumer> CreateASTConsumer(CompilerInstance &compiler,
                               llvm::StringRef) override {
        return std::make_unique<Consumer>(compiler, lowering_);
    }
};

class Factory : public tooling::FrontendActionFactory {
    Lowering &lowering_;

public:
    explicit Factory(Lowering &lowering) : lowering_(lowering) {}
    std::unique_ptr<FrontendAction> create() override {
        return std::make_unique<Action>(lowering_);
    }
};

bool has_flag(const std::vector<std::string> &flags, std::string_view name) {
    for (const std::string &f : flags) {
        if (f == name || f.starts_with(std::string(name) + "=")) {
            return true;
        }
    }

    return false;
}

#if defined(__APPLE__)
// libc++ needs the OS's C headers, which macOS only ships in an SDK. With
// no SDKROOT and no -isysroot, ask the OS.
std::string find_sdk() {
    if (const char *sdk = std::getenv("SDKROOT"); sdk != nullptr && *sdk != '\0') {
        return {};
    }

    std::string out;
    if (FILE *pipe = popen("xcrun --show-sdk-path 2>/dev/null", "r")) {
        char buf[512];
        while (std::fgets(buf, sizeof buf, pipe) != nullptr) {
            out += buf;
        }

        pclose(pipe);
    }
    while (!out.empty() && (out.back() == '\n' || out.back() == '\r')) {
        out.pop_back();
    }

    return out;
}
#endif

} // namespace

static void export_record_names(Extraction &model) {
    std::unordered_map<std::string, std::string> renamed;
    auto native_name = [](const auto &record) {
        auto parts = record.scope;
        parts.push_back(record.name);
        return join(parts, "::");
    };
    auto remember = [&](const auto &records) {
        for (const auto &r : records) {
            if (!r.exported_as.name.empty()) {
                renamed.emplace(native_name(r), r.exported_as.name);
            }
        }
    };
    remember(model.classes);
    remember(model.structs);
    auto export_scope = [&](std::vector<std::string> &scope) {
        std::string prefix;
        for (std::string &segment : scope) {
            if (!prefix.empty()) {
                prefix += "::";
            }

            prefix += segment;
            if (auto at = renamed.find(prefix); at != renamed.end()) {
                segment = at->second;
            }
        }
    };
    for (Function &f : model.functions) {
        auto native = f.scope;
        auto original = f.qualified_name();
        export_scope(f.scope);
        if (native != f.scope) {
            if (f.native_qualified_name.empty()) {
                f.native_qualified_name = std::move(original);
            }
        }
    }

    auto apply_names = [&](auto &records) {
        for (auto &r : records) {
            export_scope(r.scope);
            if (!r.exported_as.name.empty()) {
                r.name = r.exported_as.name;
            }
        }
    };
    apply_names(model.enums);
    apply_names(model.structs);
    apply_names(model.classes);
}

static std::expected<std::string, std::string>
build_instantiation_source(const std::string &header,
               const std::vector<Instantiation> &instantiations) {
    if (header.find_first_of("\"\r\n") != std::string::npos) {
        return std::unexpected(
            "the input header path cannot be written in a template translation unit");
    }

    std::string source = "#include \"" + header + "\"\n";
    for (size_t i = 0; i < instantiations.size(); i++) {
        const auto &entry = instantiations[i];
        const std::string alias = "__xport_instantiation_" + std::to_string(i);
        if (entry.function_template) {
            source +=
                "static constexpr auto " + alias + " = &" + entry.concrete + ";\n";
        } else {
            source += "template class " + entry.concrete + ";\n";
            source += "using " + alias + " = " + entry.concrete + ";\n";
        }
    }

    return source;
}

std::expected<Extraction, std::string> extract(const Options &options) {
    if (!options.header_mode && !options.instantiations.empty()) {
        return std::unexpected("[[instantiate]] requires input.header");
    }

    std::string template_source;
    const std::string template_path = "/__xport_instantiations__.hpp";
    std::unique_ptr<tooling::CompilationDatabase> database;
    std::vector<std::string> sources;
    std::vector<std::string> flags = options.flags;

    // TODO(liv): developer stubbing
    if (options.header_mode) {
        flags.insert(flags.begin(), {"-x", "c++-header"});

#if defined(__APPLE__)
        if (!has_flag(flags, "-isysroot")) {
            if (const std::string sdk = find_sdk(); !sdk.empty()) {
                flags.insert(flags.end(), {"-isysroot", sdk});
            }
        }
#endif

        database = std::make_unique<tooling::FixedCompilationDatabase>(".", flags);
        sources = {options.input};

        if (!options.instantiations.empty()) {
            auto source =
                build_instantiation_source(options.input, options.instantiations);
            if (!source) {
                return std::unexpected(source.error());
            }

            template_source = std::move(*source);
            sources = {template_path};
        }
    } else {
        std::string error;
        database = tooling::JSONCompilationDatabase::loadFromFile(
            options.input, error, tooling::JSONCommandLineSyntax::AutoDetect);
        if (!database) {
            return std::unexpected("cannot load " + options.input + ": " + error);
        }

        sources = database->getAllFiles();
        if (sources.empty()) {
            return std::unexpected(options.input + " lists no files");
        }
    }

    // Keep the provider's explicit include paths ahead of the bundled header.
    const std::string provider_include = "/__xport_provider_include__";
    const std::string provider_header_path = provider_include + "/xport.h";
    tooling::ClangTool tool(*database, sources);
    tool.mapVirtualFile(provider_header_path, xport_provider_header);
    if (!template_source.empty()) {
        tool.mapVirtualFile(template_path, template_source);
    }

    tool.appendArgumentsAdjuster(tooling::getInsertArgumentAdjuster(
        {"-isystem", provider_include}, tooling::ArgumentInsertPosition::END));

    const std::string prefix = XPORT_LLVM_PREFIX;
    tool.appendArgumentsAdjuster(tooling::getInsertArgumentAdjuster(
        {"-std=c++23", "-DXPORT_PARSING=1", "-fparse-all-comments", "-nostdinc++", "-isystem",
         prefix + "/include/c++/v1", "-resource-dir", XPORT_RESOURCE_DIR},
        tooling::ArgumentInsertPosition::BEGIN));

    Extraction extraction;
    auto pointer_contracts = PointerContractResolver::make(
        {options.pointer_facts, options.pointer_rules, options.profile});

    if (!pointer_contracts) {
        return std::unexpected(pointer_contracts.error());
    }

    auto callback_contracts = CallbackContractResolver::make(options.callback_facts);
    if (!callback_contracts) {
        return std::unexpected(callback_contracts.error());
    }

    auto ownership = OwnershipResolver::make(
        {options.ownership_facts, options.ownership_rules, options.profile});
    if (!ownership) {
        return std::unexpected(ownership.error());
    }

    auto direction = DirectionResolver::make(options.direction_facts, options.direction_rules,
                         options.profile);
    if (!direction) {
        return std::unexpected(direction.error());
    }

    auto consume =
        ConsumeResolver::make(options.consume_facts, options.consume_rules, options.profile);
    if (!consume) {
        return std::unexpected(consume.error());
    }

    auto exception = ExceptionResolver::make(options.exception_facts, options.exception_rules,
                         options.profile);
    if (!exception) {
        return std::unexpected(exception.error());
    }

    Lowering lowering(options, extraction, std::move(*pointer_contracts),
              std::move(*callback_contracts), std::move(*ownership),
              std::move(*direction), std::move(*consume), std::move(*exception));
    Factory factory(lowering);
    if (tool.run(&factory) != 0) {
        return std::unexpected("the provider did not parse cleanly");
    }

    for (const std::string &message : lowering.pointer_contracts().unused()) {
        extraction.warnings.push_back({"", "", 0, message});
    }

    for (const std::vector<std::string> &messages :
         {lowering.ownership().unused(), lowering.direction().unused(),
          lowering.consume().unused(), lowering.exception().unused()}) {
        for (const std::string &message : messages) {
            extraction.warnings.push_back({"", "", 0, message});
        }
    }

    for (const std::string &message : lowering.callback_contracts().unused()) {
        extraction.warnings.push_back({"", "", 0, message});
    }

    if (auto audited = lowering.callback_contracts().audit(extraction); !audited) {
        return std::unexpected(audited.error());
    }

    if (auto audited = lowering.pointer_contracts().audit(extraction); !audited) {
        return std::unexpected(audited.error());
    }

    export_record_names(extraction);
    return extraction;
}

} // namespace xport::ast
