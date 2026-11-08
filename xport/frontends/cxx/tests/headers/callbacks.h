#pragma once
#include <functional>
#include <xport.h>
namespace cb
{
    void each_now(
        XPORT_ANNO("xport:callback=invocation:calling_thread") std::function<void(int)> visit);
    void each_later(
        XPORT_ANNO("xport:callback=invocation:any_thread") std::function<void(int)> visit);
    void each_configured(std::function<void(int)> visit);
    void each_unspecified(std::function<void(int)> visit);
    class Holder
    {
    public:
        std::function<int(int)> sampler;
        std::function<int(int)> make() const
        {
            return sampler;
        }
    };
}
