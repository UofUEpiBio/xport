#pragma once
#include <memory>
#include <string>
#include <xport.h>
namespace t
{
#define ONE_CALL XPORT_ANNO("xport:pointer=extent:one,lifetime:call")
    class K
    {
    public:
        K();
    };
    void by_value(K k);
    void by_const_ref(const K &k);
    void by_ref(K & k);
    void by_const_ptr(const K *k);
    void by_ptr(K * k);
    void take_unique(std::unique_ptr<K> k);
    void take_shared(std::shared_ptr<K> k);
    void take_weak(std::weak_ptr<K> k);
    K ret_value();
    std::unique_ptr<K> ret_unique();
    std::shared_ptr<K> ret_shared();
    std::weak_ptr<K> ret_weak();
    const K &ret_const_ref();
    K *ret_ptr();
    void text_in(std::string s);
    void text_const_ref(const std::string &s);
    void text_inout(std::string & s);
    void text_out(std::string & s)
    {
        s = "x";
    }
    void int_inout(int &n);
    void int_read_first(int &n)
    {
        n = n + 1;
    }
    void int_pointer(ONE_CALL int *n);
    void int_pointer_out(ONE_CALL int *n)
    {
        *n = 1;
    }
    void int_pointer_read_first(ONE_CALL int *n)
    {
        if (n)
            *n = *n + 1;
    }
    int int_pointer_in(ONE_CALL const int *n) noexcept;
    XPORT_ANNO("xport:pointer.return=extent:one") const int *int_pointer_result();
}
