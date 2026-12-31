// Records what crosses the ABI, for export shims compiled with XT_TRACE.
#pragma once

#include "tracefile.hpp"
#include "xport_abi.h"

#include <atomic>
#include <cstdlib>
#include <memory>
#include <mutex>
#include <string_view>
#include <unordered_map>
#include <vector>

namespace xport::trace {

// Records one value of an ABI type. It may replace function pointers in it.
using Value = void (*)(class Frame &, void *);

class Recorder {
public:
	tracefile::Writer writer;
	// Held while a record and the values that follow it are written.
	std::recursive_mutex mutex;

	explicit Recorder(const char *path) : writer(path) {}

	uint64_t seq() { return next_seq_++; }
	uint64_t id() { return next_id_++; }

	static uint32_t thread() {
		static std::atomic<uint32_t> next{0};
		static thread_local const uint32_t mine = next++;
		return mine;
	}

	// A handle the library has just made gets a new id, as its address may be a released one's.
	uint64_t object(const void *ptr, bool fresh) {
		if (ptr == nullptr) {
			return 0;
		}

		std::lock_guard<std::recursive_mutex> lock(mutex);
		uint64_t &known = objects_[ptr];
		if (fresh || known == 0) {
			known = id();
		}

		return known;
	}

	void release(const void *ptr) {
		if (ptr == nullptr) {
			return;
		}

		std::lock_guard<std::recursive_mutex> lock(mutex);
		writer.release(object(ptr, false));
		objects_.erase(ptr);
	}

	void failure(uint64_t seq, xp_status status, const xp_error *error) {
		const auto text = [](const char *s) { return std::string_view(s != nullptr ? s : ""); };
		writer.failure(seq, static_cast<uint32_t>(status), text(error ? error->type_name : nullptr),
			       text(error ? error->message : nullptr), text(error ? error->subject : nullptr));
	}

	using Retain = xp_status (*)(xp_handle, xp_handle *, xp_error **);
	std::unordered_map<const void *, Retain> retains;

private:
	std::atomic<uint64_t> next_seq_{1};
	std::atomic<uint64_t> next_id_{1};
	std::unordered_map<const void *, uint64_t> objects_;
};

// Null unless XT_TRACE_FILE names where to write. The trace is closed as the process exits.
inline Recorder *recorder(std::string_view gad_hash, std::string_view library) {
	static struct Owner {
		Recorder *recorder = nullptr;

		Owner(std::string_view hash, std::string_view name) {
			const char *path = std::getenv("XT_TRACE_FILE");
			if (path != nullptr && *path != '\0') {
				recorder = new Recorder(path);
				recorder->writer.header(hash, name);
			}
		}

		// The recorder is leaked: proxies can outlive this.
		~Owner() {
			if (recorder != nullptr) {
				recorder->writer.close();
			}
		}
	} owner(gad_hash, library);

	return owner.recorder;
}

struct CallbackShape {
	size_t arity;
	void (*args)(Frame &, const void **);
	Value result;
};

class Frame {
public:
	Recorder &recorder;
	// Whether callbacks and accessors are replaced by proxies, and whether handles are new ones.
	bool wrap;
	bool fresh;
	// What has to outlive the values written through this frame.
	std::vector<std::shared_ptr<void>> keep;

	Frame(Recorder &r, bool wrap_functions, bool fresh_handles)
	    : recorder(r), wrap(wrap_functions), fresh(fresh_handles) {}

	template <class T> T *copy(const void *value) {
		auto owned = std::make_shared<T>(*static_cast<const T *>(value));
		keep.push_back(owned);
		return owned.get();
	}

	void handle(xp_handle value) {
		recorder.writer.handle(recorder.object(value.ptr, fresh), value.type != nullptr ? value.type->id : 0);
	}

	void string(xp_str value) {
		recorder.writer.blob(
		    std::string_view(value.data != nullptr ? value.data : "", value.data != nullptr ? value.len : 0));
	}

	// A scalar array, made dense. One the shim is going to reject is recorded as empty.
	void array(const xp_array &value, xp_dtype dtype, size_t width) {
		std::string data;
		size_t total = 0;
		if (value.dtype == dtype && value.data != nullptr && value.rank != 0 && value.shape != nullptr &&
		    value.strides != nullptr) {
			total = 1;
			for (size_t axis = 0; axis < value.rank; axis++) {
				total *= value.shape[axis];
			}
		}

		for (size_t i = 0; i < total; i++) {
			size_t at = 0;
			if (!xp_array_index(&value, i, &at)) {
				break;
			}

			data.append(static_cast<const char *>(value.data) + at * width, width);
		}

		const bool whole = data.size() == total * width;
		recorder.writer.array(dtype, value.shape, total != 0 && whole ? value.rank : 0, whole ? data : "");
	}

	// Elements of an array that are not scalars.
	void records(const xp_array &value, size_t width, Value element) {
		const bool readable = value.dtype == XP_RECORD && value.data != nullptr && value.rank == 1 &&
				      value.shape != nullptr && value.strides != nullptr;
		const size_t count = readable ? value.shape[0] : 0;
		recorder.writer.count(count);
		for (size_t i = 0; i < count; i++) {
			size_t at = 0;
			if (xp_array_index(&value, i, &at)) {
				element(*this, static_cast<char *>(value.data) + at * width);
			}
		}
	}

	void callback(xp_callback &value, const CallbackShape &shape);
	void accessor(xp_accessor &value, Value element);
	void callback_handle(xp_callback_handle &value);
	void inout(xp_callback_inout &value, Value pointee);
};

namespace detail {

struct CallbackProxy {
	Recorder &recorder;
	const CallbackShape &shape;
	xp_callback inner;
	uint64_t id;
	std::atomic<size_t> references{1};

	static void drop(CallbackProxy *proxy) {
		if (--proxy->references == 0) {
			delete proxy;
		}
	}

	static void retain(void *userdata) {
		auto *proxy = static_cast<CallbackProxy *>(userdata);
		++proxy->references;
		if (proxy->inner.retain != nullptr) {
			proxy->inner.retain(proxy->inner.userdata);
		}
	}

	static void release(void *userdata) {
		auto *proxy = static_cast<CallbackProxy *>(userdata);
		if (proxy->inner.release != nullptr) {
			proxy->inner.release(proxy->inner.userdata);
		}

		drop(proxy);
	}

	struct Reply {
		CallbackProxy &proxy;
		uint64_t seq;
		xp_callback_sink sink;
		void *context;
		bool recorded = false;
	};

	static xp_status receive(void *context, const void *value, xp_error **error) {
		auto &reply = *static_cast<Reply *>(context);
		Recorder &recorder = reply.proxy.recorder;
		if (!reply.recorded && value != nullptr && reply.proxy.shape.result != nullptr) {
			std::lock_guard<std::recursive_mutex> lock(recorder.mutex);
			Frame frame(recorder, false, false);
			recorder.writer.done(reply.seq);
			reply.proxy.shape.result(frame, const_cast<void *>(value));
			reply.recorded = true;
		}

		return reply.sink(reply.context, value, error);
	}

	static xp_status call(void *userdata, const void *const *args, xp_callback_sink sink, void *context,
			      xp_error **error) {
		auto &proxy = *static_cast<CallbackProxy *>(userdata);
		Recorder &recorder = proxy.recorder;
		const uint64_t seq = recorder.seq();
		std::vector<const void *> passed(args, args + proxy.shape.arity);
		Frame frame(recorder, false, true);
		{
			std::lock_guard<std::recursive_mutex> lock(recorder.mutex);
			recorder.writer.callback(seq, Recorder::thread(), proxy.id);
			proxy.shape.args(frame, passed.data());
		}

		Reply reply{proxy, seq, sink, context};
		const xp_status status = proxy.inner.fn(proxy.inner.userdata, passed.data(),
							sink != nullptr ? &receive : nullptr, &reply, error);
		std::lock_guard<std::recursive_mutex> lock(recorder.mutex);
		if (status != XP_OK) {
			recorder.failure(seq, status, error != nullptr ? *error : nullptr);
		} else if (!reply.recorded) {
			recorder.writer.done(seq);
		}

		return status;
	}
};

struct AccessorProxy {
	Recorder &recorder;
	xp_accessor inner;
	Value element;
	uint64_t id;

	// One operation: its arguments, the call, then its results.
	template <class Arguments, class Invoke, class Results>
	xp_status record(tracefile::Operation operation, xp_error **error, Arguments arguments, Invoke invoke,
			 Results results) {
		const uint64_t seq = recorder.seq();
		{
			std::lock_guard<std::recursive_mutex> lock(recorder.mutex);
			Frame frame(recorder, false, false);
			recorder.writer.accessor(seq, Recorder::thread(), id, operation);
			arguments(frame);
		}

		const xp_status status = invoke();
		std::lock_guard<std::recursive_mutex> lock(recorder.mutex);
		if (status != XP_OK) {
			recorder.failure(seq, status, error != nullptr ? *error : nullptr);
		} else {
			Frame frame(recorder, false, true);
			recorder.writer.done(seq);
			results(frame);
		}

		return status;
	}

	static xp_status size(void *ctx, size_t *out, xp_error **err) {
		auto &proxy = *static_cast<AccessorProxy *>(ctx);
		return proxy.record(
		    tracefile::Operation::Size, err, [](Frame &) {},
		    [&] { return proxy.inner.size(proxy.inner.ctx, out, err); },
		    [&](Frame &frame) { frame.recorder.writer.count(*out); });
	}

	static xp_status get(void *ctx, size_t index, void *out, xp_error **err) {
		auto &proxy = *static_cast<AccessorProxy *>(ctx);
		return proxy.record(
		    tracefile::Operation::Get, err, [&](Frame &frame) { frame.recorder.writer.count(index); },
		    [&] { return proxy.inner.get(proxy.inner.ctx, index, out, err); },
		    [&](Frame &frame) { proxy.element(frame, out); });
	}

	static xp_status set(void *ctx, size_t index, const void *value, xp_error **err) {
		auto &proxy = *static_cast<AccessorProxy *>(ctx);
		return proxy.record(
		    tracefile::Operation::Set, err,
		    [&](Frame &frame) {
			    frame.recorder.writer.count(index);
			    proxy.element(frame, const_cast<void *>(value));
		    },
		    [&] { return proxy.inner.set(proxy.inner.ctx, index, value, err); }, [](Frame &) {});
	}

	struct Visit {
		AccessorProxy &proxy;
		xp_status (*visit)(void *, const void *);
		void *user;
	};

	// Each element visited is a frame of its own, as the visitor may call back into the library.
	static xp_status element_visited(void *user, const void *value) {
		auto &state = *static_cast<Visit *>(user);
		Recorder &recorder = state.proxy.recorder;
		const uint64_t seq = recorder.seq();
		{
			std::lock_guard<std::recursive_mutex> lock(recorder.mutex);
			Frame frame(recorder, false, true);
			recorder.writer.callback(seq, Recorder::thread(), state.proxy.id);
			state.proxy.element(frame, const_cast<void *>(value));
		}

		const xp_status status = state.visit(state.user, value);
		std::lock_guard<std::recursive_mutex> lock(recorder.mutex);
		if (status != XP_OK) {
			recorder.failure(seq, status, nullptr);
		} else {
			recorder.writer.done(seq);
		}

		return status;
	}

	static xp_status iterate(void *ctx, xp_status (*visit)(void *, const void *), void *user, xp_error **err) {
		auto &proxy = *static_cast<AccessorProxy *>(ctx);
		Visit state{proxy, visit, user};
		return proxy.record(
		    tracefile::Operation::Iterate, err, [](Frame &) {},
		    [&] { return proxy.inner.iterate(proxy.inner.ctx, &element_visited, &state, err); },
		    [](Frame &) {});
	}
};

struct InoutProxy {
	Recorder &recorder;
	xp_callback_inout inner;
	Value pointee;
	uint64_t id;

	static xp_status write(void *context, const void *updated, xp_error **err) {
		auto &proxy = *static_cast<InoutProxy *>(context);
		Recorder &recorder = proxy.recorder;
		const uint64_t seq = recorder.seq();
		{
			std::lock_guard<std::recursive_mutex> lock(recorder.mutex);
			Frame frame(recorder, false, false);
			recorder.writer.accessor(seq, Recorder::thread(), proxy.id, tracefile::Operation::Set);
			proxy.pointee(frame, const_cast<void *>(updated));
		}

		const xp_status status = proxy.inner.write(proxy.inner.context, updated, err);
		std::lock_guard<std::recursive_mutex> lock(recorder.mutex);
		if (status != XP_OK) {
			recorder.failure(seq, status, err != nullptr ? *err : nullptr);
		} else {
			recorder.writer.done(seq);
		}

		return status;
	}
};

// The ABI's retain has no context, so one function stands in for all of them.
inline Recorder *retaining = nullptr;

inline xp_status retain(xp_handle value, xp_handle *out, xp_error **err) {
	Recorder &recorder = *retaining;
	const uint64_t seq = recorder.seq();
	Recorder::Retain inner = nullptr;
	{
		std::lock_guard<std::recursive_mutex> lock(recorder.mutex);
		inner = recorder.retains.at(value.ptr);
		Frame frame(recorder, false, false);
		recorder.writer.call(seq, Recorder::thread(), "retain");
		frame.handle(value);
	}

	const xp_status status = inner(value, out, err);
	std::lock_guard<std::recursive_mutex> lock(recorder.mutex);
	if (status != XP_OK) {
		recorder.failure(seq, status, err != nullptr ? *err : nullptr);
	} else {
		Frame frame(recorder, false, true);
		recorder.writer.done(seq);
		frame.handle(*out);
	}

	return status;
}

} // namespace detail

inline void Frame::callback(xp_callback &value, const CallbackShape &shape) {
	const uint64_t id = value.fn != nullptr ? recorder.id() : 0;
	recorder.writer.function(id);
	// Half a retain and release pair is left for the shim to reject.
	if (!wrap || value.fn == nullptr || (value.retain == nullptr) != (value.release == nullptr)) {
		return;
	}

	auto *proxy = new detail::CallbackProxy{recorder, shape, value, id};
	// An argument's first reference lasts for the call; a result's belongs to the consumer.
	if (!fresh) {
		keep.push_back(std::shared_ptr<void>(
		    proxy, [](void *p) { detail::CallbackProxy::drop(static_cast<detail::CallbackProxy *>(p)); }));
	}

	value = {&detail::CallbackProxy::call, proxy, &detail::CallbackProxy::retain, &detail::CallbackProxy::release};
}

inline void Frame::accessor(xp_accessor &value, Value element) {
	const uint64_t id = recorder.id();
	recorder.writer.view(id);
	if (!wrap) {
		return;
	}

	auto proxy = std::make_shared<detail::AccessorProxy>(detail::AccessorProxy{recorder, value, element, id});
	keep.push_back(proxy);
	value.ctx = proxy.get();
	value.size = value.size != nullptr ? &detail::AccessorProxy::size : nullptr;
	value.get = value.get != nullptr ? &detail::AccessorProxy::get : nullptr;
	value.set = value.set != nullptr ? &detail::AccessorProxy::set : nullptr;
	value.iterate = value.iterate != nullptr ? &detail::AccessorProxy::iterate : nullptr;
}

// Changes `value`, so it has to be a copy when the original is not to change.
inline void Frame::callback_handle(xp_callback_handle &value) {
	handle(value.value);
	if (value.retain == nullptr || value.value.ptr == nullptr) {
		return;
	}

	std::lock_guard<std::recursive_mutex> lock(recorder.mutex);
	detail::retaining = &recorder;
	if (value.retain != &detail::retain) {
		recorder.retains[value.value.ptr] = value.retain;
		value.retain = &detail::retain;
	}
}

inline void Frame::inout(xp_callback_inout &value, Value pointee) {
	const uint64_t id = recorder.id();
	recorder.writer.view(id);
	if (value.value != nullptr) {
		pointee(*this, const_cast<void *>(value.value));
	}

	if (value.write != nullptr) {
		auto proxy = std::make_shared<detail::InoutProxy>(detail::InoutProxy{recorder, value, pointee, id});
		keep.push_back(proxy);
		value.context = proxy.get();
		value.write = &detail::InoutProxy::write;
	}
}

// One call of an export symbol. The lock is held while its arguments and its results are written, not during it.
class Call {
public:
	Call(Recorder *recorder, std::string_view symbol) {
		if (recorder == nullptr) {
			return;
		}

		lock_ = std::unique_lock<std::recursive_mutex>(recorder->mutex);
		frame_ = std::make_unique<Frame>(*recorder, true, false);
		seq_ = recorder->seq();
		recorder->writer.call(seq_, Recorder::thread(), symbol);
	}

	explicit operator bool() const { return frame_ != nullptr; }
	Frame &frame() { return *frame_; }

	void entered() { lock_.unlock(); }

	// True if the results are to be written.
	bool returned(xp_status status, const xp_error *error) {
		lock_.lock();
		frame_->keep.clear();
		frame_->fresh = true;
		if (status != XP_OK) {
			frame_->recorder.failure(seq_, status, error);
			return false;
		}

		frame_->recorder.writer.done(seq_);
		return true;
	}

	// Keeps the proxies in the results alive for as long as the results are.
	void attach(xp_release *release) {
		if (frame_->keep.empty()) {
			return;
		}

		struct Chain {
			xp_release inner;
			std::vector<std::shared_ptr<void>> proxies;
		};

		auto *chain = new Chain{*release, std::move(frame_->keep)};
		*release = {[](void *ctx) {
				    std::unique_ptr<Chain> owned(static_cast<Chain *>(ctx));
				    if (owned->inner.fn != nullptr) {
					    owned->inner.fn(owned->inner.ctx);
				    }
			    },
			    chain};
	}

private:
	std::unique_lock<std::recursive_mutex> lock_;
	std::unique_ptr<Frame> frame_;
	uint64_t seq_ = 0;
};

} // namespace xport::trace
