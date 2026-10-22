#include <algorithm>
#include <cstdio>
#include <cstdlib>
#include <filesystem>
#include <fstream>
#include <iterator>
#include <map>

#include <CLI/CLI.hpp>

#include "api/select.hpp"
#include "ast/extract.hpp"
#include "config/options.hpp"
#include "emission/gad_emit.hpp"
#include "emission/plan.hpp"
#include "emission/shim_emit.hpp"
#include "emission/tar.hpp"

namespace {
void say(FILE *fp, const char *fmt, ...) {
    va_list args;
    va_start(args, fmt);
    std::fprintf(fp, "xport-frontend-cxx: ");
    std::vfprintf(fp, fmt, args);
    std::fprintf(fp, "\n");
    va_end(args);
}
} // namespace

int main(int argc, char **argv) {
    using xport::ExceptionNames;
    using xport::RuleProfile;
    CLI::App cli{"xport cxx frontend", "xport-frontend-cxx"};

    xport::Options options;
    std::string config_path;
    auto *input = cli.add_option_group("Input", "Choose one input mode");
    input->require_option(1);
    auto *config =
        input->add_option("--config", config_path, "Driver configuration document (CBOR)");
    auto *header =
        input->add_option("--header", options.input, "Provider header for single-header mode");
    auto *library =
        cli.add_option("--library", options.library, "Library name in single-header mode");

    header->needs(library);
    library->excludes(config);

    cli.add_option("--gad-out", options.gad_out, "Path to write the GAD document")->required();
    cli.add_flag("--allow-partial", options.allow_partial,
             "Warn and continue when a declaration cannot be bound");
    cli.add_option("--exception-names", options.exception_names,
               "Provider exception type names (default: prefer-hardcoded)")
        ->transform(CLI::CheckedTransformer(std::map<std::string, ExceptionNames>{
        {"hardcoded", ExceptionNames::Hardcoded},
        {"prefer-hardcoded", ExceptionNames::PreferHardcoded},
        {"prefer-rtti", ExceptionNames::PreferRtti},
        {"rtti", ExceptionNames::Rtti},
        }))
        ->excludes(config);

    cli.add_option("--profile", options.profile, "Built-in contract rules (default: modern)")
        ->transform(CLI::CheckedTransformer(std::map<std::string, RuleProfile>{
        {"modern", RuleProfile::Modern},
        {"none", RuleProfile::None},
        }))
        ->excludes(config);

    // The compiler's arguments form a separate command line after the
    // separator.
    auto *separator = std::find(argv + 1, argv + argc, std::string_view{"--"});
    CLI11_PARSE(cli, static_cast<int>(separator - argv), argv);
    if (separator != argv + argc && config->count() != 0) {
        say(stderr, "compiler arguments after -- require --header");
        return EXIT_FAILURE;
    }

    if (config->count() != 0) {
        std::ifstream config_file(config_path, std::ios::binary);
        if (!config_file) {
            say(stderr, "cannot read %s", config_path.c_str());
            return EXIT_FAILURE;
        }

        const std::string bytes((std::istreambuf_iterator<char>(config_file)),
                    std::istreambuf_iterator<char>());
        auto configured = xport::options_from_config(bytes);
        if (!configured) {
            say(stderr, "%s", configured.error().c_str());
            return EXIT_FAILURE;
        }

        configured->gad_out = std::move(options.gad_out);
        configured->allow_partial = options.allow_partial;
        options = std::move(*configured);
    } else {
        options.input = std::filesystem::absolute(options.input).string();
        options.include_roots = {
            std::filesystem::path(options.input).parent_path().string()};
        options.exclude_namespaces = {"detail", "internal"};

        if (separator != argv + argc) {
            options.flags.assign(separator + 1, argv + argc);
        }
    }

    auto extraction = xport::ast::extract(options);
    if (!extraction) {
        say(stderr, "%s", extraction.error().c_str());
        return EXIT_FAILURE;
    }

    xport::Selection selection = xport::select(options, std::move(*extraction));
    bool unsupported = false;

    for (const xport::Skipped &s : selection.model.skipped) {
        if (s.quiet) {
            continue;
        }

        unsupported = true;
        std::fprintf(stderr, "xport-frontend-cxx: %s: %s:%d: %s %s: %s\n",
                 options.allow_partial ? "warning" : "error", s.file.c_str(), s.line,
                 options.allow_partial ? "skipped" : "cannot bind",
                 s.qualified_name.c_str(), s.reason.c_str());
    }

    if (unsupported && !options.allow_partial) {
        say(stderr, "cannot generate complete bindings (enable partial bindings explicitly "
                "to continue)");
        return EXIT_FAILURE;
    }

    for (const xport::Warning &w : selection.model.warnings) {
        std::fprintf(stderr, "xport-frontend-cxx: warning: %s:%d: %s: %s\n", w.file.c_str(),
                 w.line, w.qualified_name.c_str(), w.message.c_str());
    }

    auto plan = xport::make_plan(options, selection);
    if (!plan) {
        say(stderr, "%s", plan.error().c_str());
        return EXIT_FAILURE;
    }

    auto gad = xport::build_gad_cbor(*plan);
    if (!gad) {
        say(stderr, "%s", gad.error().c_str());
        return EXIT_FAILURE;
    }

    auto tar = xport::write_tar(xport::shim_files(*plan));
    if (!tar) {
        say(stderr, "%s", tar.error().c_str());
        return EXIT_FAILURE;
    }

    std::ofstream gad_file(options.gad_out, std::ios::binary);
    if (!gad_file.write(gad->data(), static_cast<std::streamsize>(gad->size()))) {
        say(stderr, "cannot write %s", options.gad_out.c_str());
        return EXIT_FAILURE;
    }

    if (std::fwrite(tar->data(), 1, tar->size(), stdout) != tar->size()) {
        say(stderr, "cannot write the archive to stdout");
        return EXIT_FAILURE;
    }

    return EXIT_SUCCESS;
}
