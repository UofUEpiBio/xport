// scratch: dump the AST for a header so I can see what the visitor sees
#include <clang/AST/ASTContext.h>
#include <clang/Frontend/FrontendActions.h>
#include <clang/Tooling/CommonOptionsParser.h>
#include <clang/Tooling/Tooling.h>
#include <llvm/Support/CommandLine.h>

using namespace clang;
using namespace clang::tooling;

static llvm::cl::OptionCategory Category("dump");

int main(int argc, const char **argv) {
    auto parser = CommonOptionsParser::create(argc, argv, Category);
    if (!parser) {
        llvm::errs() << parser.takeError();
        return 1;
    }
    ClangTool tool(parser->getCompilations(), parser->getSourcePathList());
    return tool.run(newFrontendActionFactory<ASTDumpAction>().get());
}
