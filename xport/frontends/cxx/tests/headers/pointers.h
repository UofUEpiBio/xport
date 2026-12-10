#pragma once
#include <functional>
#include <string>
#include <vector>
#include <xport.h>
namespace p {
#define ONE XPORT_ANNO("xport:pointer=extent:one,lifetime:call")

int read_one(ONE const int *x);
void update_one(ONE int *x);
float sum_fixed(XPORT_ANNO("xport:pointer=extent:3,lifetime:call") const float *xs);
float sum_counted(XPORT_ANNO("xport:pointer=extent:param:n,lifetime:call") const float *xs, int n);
void scale_counted(XPORT_ANNO("xport:pointer=extent:param:n,lifetime:call") float *xs, int n);
int length_nul(XPORT_ANNO("xport:pointer=extent:nul,lifetime:call") const unsigned char *bytes);
void bump_all(XPORT_ANNO("xport:pointer.elem=extent:one,lifetime:call,alias:unique") std::vector<float *> &xs);
float sum_all(XPORT_ANNO("xport:pointer.elem=extent:one,lifetime:call") const std::vector<const float *> &xs);
void each(XPORT_ANNO("xport:pointer.arg0=extent:one") const std::function<void(const int *)> &visit);
class Store {
public:
	Store(XPORT_ANNO("xport:pointer.elem=extent:one,lifetime:object") const std::vector<const float *> &values);
	void adopt(XPORT_ANNO("xport:pointer=extent:one,lifetime:object") const float *value);
	float total() const;
};

int references_are_calls(const int &x);
XPORT_ANNO("xport:pointer.return=extent:one") const float *peek();

void conv_free(int *x);
class Evidence {
	const float *kept_;
	float sum_ = 0;

public:
	Evidence(const float *p) : kept_(p) {}
	float read(const float *p) const { return *p; }
	void pass_on(const float *p) { sink(p); }
	static void sink(const float *);
	void captured(const float *p [[clang::lifetime_capture_by(this)]]);
	void unknown(const float *x);
	void keep_chosen(const float *p, bool yes) { kept_ = yes ? p : nullptr; }
	void keep_element(const float *p) { kept_ = &p[0]; }
	void keep_pointee(const float *p) { kept_ = &*p; }
	void pass_element(const float *p) { sink(&p[0]); }
	void accumulate(const float *p) { sum_ += p[0] > 0 ? *p : p[1]; }
};

class Slot {
	float sum_ = 0;

public:
	void total(const std::vector<float> *values) {
		for (float value : *values) {
			sum_ += value;
		}
	}


	void fill(float *p) {
		*p = 0;
		++*p;
		p[1] += *p;
	}
};

void nonnull_one(int *x __attribute__((nonnull)));
class Handle {};
void handle_ref(Handle &h);
void handle_ptr_free(Handle *h);
class Observer {
	[[maybe_unused]] Handle *seen_;

public:
	Observer(Handle *h) : seen_(h) {}
};

void handle_forever(XPORT_ANNO("xport:pointer=lifetime:program") Handle *h);
void handle_free_object(XPORT_ANNO("xport:pointer=lifetime:object") Handle *h);
class RefKeeper {
	[[maybe_unused]] Handle &kept_;

public:
	RefKeeper(Handle &h) : kept_(h) {}
};

class Copier {
	[[maybe_unused]] Handle copy_;

public:
	Copier(const Handle &h) : copy_(h) {}
};

class Holder {
public:
	void hold(Handle *h);
	void hold_stated(XPORT_ANNO("xport:pointer=lifetime:call") Handle *h);
	void hold_retained(XPORT_ANNO("xport:pointer=lifetime:object") Handle *h);
};

void no_extent(int *x, int n);
class Sink {
public:
	void feed(XPORT_ANNO("xport:pointer=extent:one") const int *x);
};

void nested_no_extent(const std::vector<const float *> &xs);
void nested_no_alias(XPORT_ANNO("xport:pointer.elem=extent:one,lifetime:call") std::vector<float *> &xs);
void nested_alias_identity(XPORT_ANNO("xport:pointer.elem=extent:one,lifetime:call,alias:identity")
			       std::vector<float *> &xs);
void free_object(XPORT_ANNO("xport:pointer=extent:one,lifetime:object") const float *x);
void retained_write(XPORT_ANNO("xport:pointer=extent:one,lifetime:program") float *x);
void bad_extent_param(XPORT_ANNO("xport:pointer=extent:param:missing,lifetime:call") const float *xs, int n);
void callable_result_call(XPORT_ANNO("xport:pointer.result.elem=extent:one,lifetime:call")
			      const std::function<std::vector<const float *>()> &f);
float *result_writable();
} // namespace p
