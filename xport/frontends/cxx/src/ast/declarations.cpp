#include "declarations.hpp"

namespace xport::ast {

using namespace clang;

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
			return std::unexpected("'" + type.getAsString(policy) + "' has no " + std::to_string(bits) +
					       "-bit scalar");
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

bool has_public_access(const NamedDecl *decl) {
	if (decl->getAccess() == AS_private || decl->getAccess() == AS_protected) {
		return false;
	}

	for (const DeclContext *dc = decl->getDeclContext(); const auto *record = dyn_cast<CXXRecordDecl>(dc);
	     dc = dc->getParent()) {
		if (record->getAccess() == AS_private || record->getAccess() == AS_protected) {
			return false;
		}
	}

	return true;
}

} // namespace xport::ast
