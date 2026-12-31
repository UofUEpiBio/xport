#pragma once

#include "tracefile_tags.hpp"

#include <cbor.h>

#include <cstddef>
#include <cstdint>
#include <cstdio>
#include <mutex>
#include <string_view>

namespace tracefile {

// A trace is one indefinite-length CBOR array of records: a header, then the rest in the order they happened. Each
// record is an array of its tag and its fields. ../ocaml/tracefile.ml is the reader and changes with this file.
//
// "call", "callback" and "accessor" open a frame and are followed by their argument values. "done" closes it and is
// followed by the result, then the out values. Values are flat: the GAD says which records make one up.
// Records are written as they happen, each whole under a lock. The trace is only readable once closed, so a run that
// crashes leaves none.
class Writer {
public:
	explicit Writer(const char *path) : file_(std::fopen(path, "wb")), failed_(file_ == nullptr) {
		head(cbor_encode_indef_array_start);
	}

	~Writer() { close(); }

	Writer(const Writer &) = delete;
	Writer &operator=(const Writer &) = delete;

	// Ends the trace. False if any of it could not be written.
	bool close() {
		std::lock_guard<std::mutex> lock(mutex_);
		if (file_ != nullptr) {
			head(cbor_encode_break);
			if (std::fclose(file_) != 0) {
				failed_ = true;
			}

			file_ = nullptr;
		}

		return !failed_;
	}

	void header(std::string_view gad_hash, std::string_view library) {
		Record r(*this, Tag::Header, 2);
		bytes(gad_hash);
		text(library);
	}

	void call(uint64_t seq, uint32_t thread, std::string_view symbol) {
		Record r(*this, Tag::Call, 3);
		number(seq);
		number(thread);
		text(symbol);
	}

	void callback(uint64_t seq, uint32_t thread, uint64_t callee) {
		Record r(*this, Tag::Callback, 3);
		number(seq);
		number(thread);
		number(callee);
	}

	void accessor(uint64_t seq, uint32_t thread, uint64_t source, Operation operation) {
		Record r(*this, Tag::Accessor, 4);
		number(seq);
		number(thread);
		number(source);
		number(static_cast<uint64_t>(operation));
	}

	void done(uint64_t seq) { single(Tag::Done, seq); }

	// kind is an xp_error_kind.
	void failure(uint64_t seq, uint32_t kind, std::string_view type_name, std::string_view message,
		     std::string_view subject) {
		Record r(*this, Tag::Failure, 5);
		number(seq);
		number(kind);
		bytes(type_name);
		bytes(message);
		bytes(subject);
	}

	void release(uint64_t object) { single(Tag::Release, object); }

	void boolean(bool value) {
		Record r(*this, Tag::Bool, 1);
		head([&](unsigned char *out, size_t size) { return cbor_encode_bool(value, out, size); });
	}

	// 64-bit values are 8 big-endian bytes, because the reader's CBOR integers are OCaml ints.
	void integer(int64_t value) { wide(Tag::Int, static_cast<uint64_t>(value)); }
	void unsigned_integer(uint64_t value) { wide(Tag::Uint, value); }

	void floating(double value) {
		Record r(*this, Tag::Float, 1);
		head([&](unsigned char *out, size_t size) { return cbor_encode_double(value, out, size); });
	}

	// Strings are bytes because C++ does not promise UTF-8.
	void blob(std::string_view value) {
		Record r(*this, Tag::Blob, 1);
		bytes(value);
	}

	// dtype is an xp_dtype and data is dense and row-major.
	void array(uint32_t dtype, const size_t *shape, size_t rank, std::string_view data) {
		Record r(*this, Tag::Array, 3);
		number(dtype);
		start_array(rank);
		for (size_t i = 0; i < rank; i++) {
			number(shape[i]);
		}

		bytes(data);
	}

	// Comes before a list, and as 0 or 1 before an optional.
	void count(uint64_t length) { single(Tag::Count, length); }
	void variant(uint32_t index) { single(Tag::Variant, index); }

	// class_id is xp_type_info.id.
	void handle(uint64_t object, uint32_t class_id) {
		Record r(*this, Tag::Handle, 2);
		number(object);
		number(class_id);
	}

	void function(uint64_t callee) { single(Tag::Function, callee); }
	void view(uint64_t source) { single(Tag::View, source); }

private:
	struct Record {
		Writer &writer;
		std::lock_guard<std::mutex> lock;

		Record(Writer &w, Tag tag, size_t fields) : writer(w), lock(w.mutex_) {
			writer.start_array(fields + 1);
			writer.number(static_cast<uint64_t>(tag));
		}
	};

	void raw(const void *data, size_t size) {
		if (!failed_ && file_ != nullptr && size != 0 && std::fwrite(data, 1, size, file_) != size) {
			failed_ = true;
		}
	}

	template <class Encode> void head(Encode encode) {
		unsigned char buffer[9];
		raw(buffer, encode(buffer, sizeof(buffer)));
	}

	void number(uint64_t value) {
		head([&](unsigned char *out, size_t size) { return cbor_encode_uint(value, out, size); });
	}

	void start_array(size_t length) {
		head([&](unsigned char *out, size_t size) { return cbor_encode_array_start(length, out, size); });
	}

	void bytes(std::string_view value) {
		head([&](unsigned char *out, size_t size) {
			return cbor_encode_bytestring_start(value.size(), out, size);
		});
		raw(value.data(), value.size());
	}

	void text(std::string_view value) {
		head(
		    [&](unsigned char *out, size_t size) { return cbor_encode_string_start(value.size(), out, size); });
		raw(value.data(), value.size());
	}

	void single(Tag tag, uint64_t value) {
		Record r(*this, tag, 1);
		number(value);
	}

	void wide(Tag tag, uint64_t value) {
		char big_endian[8];
		for (int i = 0; i < 8; i++) {
			big_endian[i] = static_cast<char>(value >> (56 - 8 * i));
		}

		Record r(*this, tag, 1);
		bytes({big_endian, sizeof(big_endian)});
	}

	std::FILE *file_;
	bool failed_;
	std::mutex mutex_;
};

} // namespace tracefile
