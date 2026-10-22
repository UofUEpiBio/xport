#include "callback/contract.hpp"

#include "api/vocabulary.hpp"
#include "contracts/typed.hpp"

namespace xport {

namespace {

constexpr contracts::Key<Invocation> invocation_fact{"invocation"};

const contracts::SchemaBuilder<CallbackSite> &binding() {
    static const auto builder = [] {
        contracts::SchemaBuilder<CallbackSite> out("callback");
        // A callback client can use the engine with zero match rules: nothing about a
        // callable's name or signature says when the provider invokes it.
        out.fact(invocation_fact,
             {.rules_may_set = false, .expected = "calling_thread or any_thread"});
        return out;
    }();
    return builder;
}

} // namespace

const contracts::Schema &callback_schema() {
    static const contracts::Schema schema = binding().schema();
    return schema;
}

std::expected<contracts::FactSet, std::string> parse_callback_facts(std::string_view text) {
    static const contracts::Engine engine = *contracts::Engine::make(callback_schema());
    return engine.parse_facts(text);
}

struct CallbackContractResolver::Impl {
    contracts::Engine engine;
    contracts::EntryTable table;
    PositionLedger ledger;

    explicit Impl(contracts::Engine e) : engine(std::move(e)) {}
};

CallbackContractResolver::CallbackContractResolver(std::unique_ptr<Impl> impl)
    : impl_(std::move(impl)) {}
CallbackContractResolver::CallbackContractResolver(CallbackContractResolver &&) noexcept = default;
CallbackContractResolver &
CallbackContractResolver::operator=(CallbackContractResolver &&) noexcept = default;
CallbackContractResolver::~CallbackContractResolver() = default;

std::expected<CallbackContractResolver, std::string>
CallbackContractResolver::make(const std::vector<std::string> &contracts) {
    auto engine = contracts::Engine::make(callback_schema());
    if (!engine) {
        return std::unexpected("internal: the callback schema: " + engine.error());
    }

    auto entries = contracts::parse_entries(*engine, contracts);
    if (!entries) {
        return std::unexpected(entries.error());
    }

    auto impl = std::make_unique<Impl>(std::move(*engine));
    impl->table = contracts::EntryTable(std::move(*entries));
    return CallbackContractResolver(std::move(impl));
}

std::expected<std::optional<InvocationContract>, std::string>
CallbackContractResolver::resolve(const CallbackSite &site,
                  const contracts::FactSet &inline_facts) {
    Impl &m = *impl_;
    m.ledger.record(site.declaration, site.instance, site.parameter, site.path);
    bool any_config = false;
    const contracts::FactSet configured =
        m.table.lookup(site.declaration, site.parameter, site.path, any_config);

    auto resolved =
        m.engine.resolve(binding().site(site, site.where),
                 {{"annotation", inline_facts}, {"config contract", configured}});
    if (!resolved) {
        return std::unexpected(resolved.error());
    }

    const auto context = contracts::get(resolved->facts, invocation_fact);
    if (!context) {
        return std::optional<InvocationContract>{};
    }

    InvocationContract out;
    const bool inline_source =
        resolved->origins.at(std::string(invocation_fact.name)).source == "annotation";
    out.context = *context;
    out.decided_by =
        inline_source ? RepresentationSource::Inline : RepresentationSource::Config;
    out.reason = out.context == Invocation::CallingThread
             ? "invoked on the calling thread, before the call returns"
             : "may be invoked on another thread";
    return std::optional{std::move(out)};
}

std::expected<void, std::string> CallbackContractResolver::audit(const Extraction &e) const {
    std::vector<std::string> missing;
    auto require = [&](const Function &f, const std::string &parameter, const TypeUse &use) {
        if (e.types[static_cast<size_t>(use.type)].kind != Kind::Callback) {
            return;
        }

        const std::string instance = f.where.file + ":" + std::to_string(f.where.line);
        const auto declaration =
            f.native_qualified_name.empty() ? f.qualified_name() : f.native_qualified_name;
        if (!impl_->ledger.contains(declaration, instance, parameter, "")) {
            missing.push_back(f.qualified_name() + ": " + parameter);
        }
    };

    for (const Function &f : e.functions) {
        for (const Parameter &p : f.params) {
            if (!p.name.starts_with(".override.")) {
                require(f, p.name, p.use);
            }
        }

        require(f, "return", f.ret);
    }

    if (missing.empty()) {
        return {};
    }

    std::string message = "internal error: the frontend bound a callable without resolving its "
                  "callback contract:";
    for (size_t i = 0; i < missing.size(); i++) {
        message += "\n  " + missing[i];
    }

    return std::unexpected(message);
}

std::vector<std::string> CallbackContractResolver::unused() const {
    return impl_->table.unused("callback");
}

} // namespace xport
