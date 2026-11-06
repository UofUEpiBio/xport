// TODO(liv): this isn't technically runtime stuff esp. considering it is used by client code. Soln?

#ifndef XPORT_ANNOTATIONS_H
#define XPORT_ANNOTATIONS_H

#if defined(XPORT_PARSING) && XPORT_PARSING && defined(__clang__)
#define XPORT_ANNO(annotation) [[clang::annotate(annotation)]]
#else
#define XPORT_ANNO(annotation)
#endif

#endif
