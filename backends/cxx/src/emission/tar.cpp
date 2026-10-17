#include "emission/tar.hpp"

#include <algorithm>
#include <array>
#include <cstdio>
#include <cstring>
#include <optional>
#include <utility>

namespace xport {

namespace {

constexpr size_t block = 512;

std::optional<std::pair<std::string, std::string>> split_name(const std::string &path) {
    if (path.size() <= 100) {
        return std::pair{std::string(), path};
    }

    for (size_t slash = path.find('/'); slash != std::string::npos;
         slash = path.find('/', slash + 1)) {
        if (slash <= 155 && path.size() - slash - 1 <= 100) {
            return std::pair{path.substr(0, slash), path.substr(slash + 1)};
        }
    }

    return std::nullopt;
}

bool valid_path(const std::string &path) {
    if (path.empty() || path.front() == '/' || path.find('\\') != std::string::npos) {
        return false;
    }

    size_t start = 0;
    while (start <= path.size()) {
        size_t end = path.find('/', start);
        end = end == std::string::npos ? path.size() : end;
        const std::string part = path.substr(start, end - start);
        if (part.empty() || part == "." || part == "..") {
            return false;
        }

        start = end + 1;
    }

    return true;
}

void put(std::array<char, block> &h, size_t offset, const std::string &s) {
    std::memcpy(h.data() + offset, s.data(), s.size());
}

std::string octal(size_t width, unsigned long n) {
    char buf[32];
    std::snprintf(buf, sizeof buf, "%0*lo", static_cast<int>(width - 1), n);
    return std::string(buf) + '\0';
}

std::array<char, block> header(const std::string &prefix, const std::string &name, size_t size,
                   char typeflag = '0') {
    std::array<char, block> h{};
    put(h, 0, name);
    put(h, 100, octal(8, 0644));
    put(h, 108, octal(8, 0));
    put(h, 116, octal(8, 0));
    put(h, 124, octal(12, size));
    put(h, 136, octal(12, 0));
    put(h, 148, "        ");
    h[156] = typeflag;
    put(h, 257, std::string("ustar\0", 6));
    put(h, 263, "00");
    put(h, 345, prefix);
    unsigned long sum = 0;
    for (char c : h) {
        sum += static_cast<unsigned char>(c);
    }

    char buf[16];
    std::snprintf(buf, sizeof buf, "%06lo", sum);
    put(h, 148, std::string(buf) + std::string("\0 ", 2));
    return h;
}

// "<len> key=value\n", where len counts its own digits.
std::string pax_record(const std::string &key, const std::string &value) {
    const std::string body = " " + key + "=" + value + "\n";
    size_t len = body.size() + 1;
    while (std::to_string(len).size() + body.size() != len) {
        len = std::to_string(len).size() + body.size();
    }

    return std::to_string(len) + body;
}

void add_body(std::string &out, const std::string &data) {
    out += data;
    out.append((block - data.size() % block) % block, '\0');
}

} // namespace

std::expected<std::string, std::string> write_tar(std::vector<TarEntry> entries) {
    std::ranges::sort(entries, {}, &TarEntry::path);
    std::string out;
    for (size_t i = 0; i < entries.size(); i++) {
        const TarEntry &e = entries[i];
        if (!valid_path(e.path)) {
            return std::unexpected(e.path + ": bad path for the archive");
        }

        if (i > 0 && entries[i - 1].path == e.path) {
            return std::unexpected(e.path + ": appears twice in the archive");
        }

        auto split = split_name(e.path);
        if (!split) {
            // too long for ustar: a pax extended header carries the path, the real
            // header a stand-in
            const std::string records = pax_record("path", e.path);
            const auto x = header("", "PaxHeaders/long", records.size(), 'x');
            out.append(x.data(), x.size());
            add_body(out, records);
            split = std::pair{std::string(), e.path.substr(0, 100)};
        }

        const auto h = header(split->first, split->second, e.contents.size());
        out.append(h.data(), h.size());
        add_body(out, e.contents);
    }

    out.append(2 * block, '\0');
    return out;
}

} // namespace xport
