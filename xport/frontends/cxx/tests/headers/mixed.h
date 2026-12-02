#pragma once
#include <cstddef>
#include <string>
#include <vector>
#include <xport.h>
namespace lib
{
    /** Total of n things. */
    unsigned long total(std::size_t n, bool flag);
    float half(float x);
    extern "C" int c_style(unsigned char b);
    void bump(int &counter);
    double length(const std::string &s);
    void fill(XPORT_ANNO("xport:pointer=extent:one,lifetime:call") int *out);
    double sum(const std::vector<double> &v);
    char first();
    long double big();
    int over(int);
    int over(double);
    static int hidden(int);
    namespace detail
    {
        int impl();
    }
    class K
    {
    public:
        int method();
    };
    template<class T> T twice(T);
}
