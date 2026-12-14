#ifndef BUFFER_TEMPLATE_H
#define BUFFER_TEMPLATE_H

#include <stdatomic.h>
#include <stdbool.h>
#include <stddef.h>
#include <stdlib.h>

/*
 * Generates:
 *   - Non-blocking buffer
 *   - Blocking SPSC buffer
 *   - Unified typed buffer wrapper
 *
 * Name: prefix for generated types/functions
 * Type: type of the stored elements
 */

#define DEFINE_BUFFER(Name, Type)                                              \
                                                                               \
    typedef struct {                                                           \
        size_t size;                                                           \
        size_t used;                                                           \
        size_t head;                                                           \
        size_t tail;                                                           \
        Type *tokens;                                                          \
    } Name##_nonblocking;                                                      \
                                                                               \
    typedef struct {                                                           \
        size_t capacity;                                                       \
        size_t mask;                                                           \
        Type *buffer;                                                          \
        atomic_size_t head;                                                    \
        atomic_size_t tail;                                                    \
    } Name##_blocking;                                                         \
                                                                               \
    typedef enum { Name##_NONBLOCKING, Name##_BLOCKING } Name##_type;          \
                                                                               \
    typedef struct {                                                           \
        Name##_type type;                                                      \
        union {                                                                \
            Name##_nonblocking *nb;                                            \
            Name##_blocking *b;                                                \
        } handle;                                                              \
    } Name##_buffer;                                                           \
                                                                               \
    static inline size_t Name##_next_power_of_two(size_t n) {                  \
        if (n <= 2)                                                            \
            return 2;                                                          \
        n--;                                                                   \
        n |= n >> 1;                                                           \
        n |= n >> 2;                                                           \
        n |= n >> 4;                                                           \
        n |= n >> 8;                                                           \
        n |= n >> 16;                                                          \
        if (sizeof(size_t) > 4)                                                \
            n |= n >> 32;                                                      \
        return n + 1;                                                          \
    }                                                                          \
                                                                               \
    static inline Name##_buffer *Name##_blocking_new(size_t size) {            \
        if (size == 0)                                                         \
            return NULL;                                                       \
                                                                               \
        Name##_buffer *buf = malloc(sizeof(Name##_buffer));                    \
        if (!buf)                                                              \
            return NULL;                                                       \
                                                                               \
        buf->type = Name##_BLOCKING;                                           \
                                                                               \
        buf->handle.b = malloc(sizeof(Name##_blocking));                       \
        if (!buf->handle.b) {                                                  \
            free(buf);                                                         \
            return NULL;                                                       \
        }                                                                      \
                                                                               \
        Name##_blocking *b = buf->handle.b;                                    \
        b->capacity = Name##_next_power_of_two(size);                          \
        b->mask = b->capacity - 1;                                             \
        b->buffer = malloc(b->capacity * sizeof(Type));                        \
                                                                               \
        if (!b->buffer) {                                                      \
            free(b);                                                           \
            free(buf);                                                         \
            return NULL;                                                       \
        }                                                                      \
                                                                               \
        atomic_init(&b->head, 0);                                              \
        atomic_init(&b->tail, 0);                                              \
                                                                               \
        return buf;                                                            \
    }                                                                          \
    static inline Name##_buffer *Name##_nonblocking_new(size_t size) {         \
        if (size == 0)                                                         \
            return NULL;                                                       \
                                                                               \
        Name##_buffer *buf = malloc(sizeof(Name##_buffer));                    \
        if (!buf)                                                              \
            return NULL;                                                       \
                                                                               \
        buf->type = Name##_NONBLOCKING;                                        \
                                                                               \
        buf->handle.nb = malloc(sizeof(Name##_nonblocking));                   \
        if (!buf->handle.nb) {                                                 \
            free(buf);                                                         \
            return NULL;                                                       \
        }                                                                      \
                                                                               \
        Name##_nonblocking *nb = buf->handle.nb;                               \
        nb->tokens = malloc(size * sizeof(Type));                              \
        if (!nb->tokens) {                                                     \
            free(nb);                                                          \
            free(buf);                                                         \
            return NULL;                                                       \
        }                                                                      \
                                                                               \
        nb->size = size;                                                       \
        nb->used = 0;                                                          \
        nb->head = 0;                                                          \
        nb->tail = 0;                                                          \
                                                                               \
        return buf;                                                            \
    }                                                                          \
                                                                               \
    static inline void Name##_free(Name##_buffer *buf) {                       \
        if (!buf)                                                              \
            return;                                                            \
                                                                               \
        if (buf->type == Name##_NONBLOCKING) {                                 \
            free(buf->handle.nb->tokens);                                      \
            free(buf->handle.nb);                                              \
        } else {                                                               \
            free(buf->handle.b->buffer);                                       \
            free(buf->handle.b);                                               \
        }                                                                      \
        free(buf);                                                             \
    }                                                                          \
                                                                               \
    static inline void Name##_write(Name##_buffer *buf, Type data) {           \
        if (buf->type == Name##_NONBLOCKING) {                                 \
            Name##_nonblocking *nb = buf->handle.nb;                           \
            nb->tokens[nb->head] = data;                                       \
            nb->head = (nb->head + 1) % nb->size;                              \
            ++nb->used;                                                        \
        } else {                                                               \
            Name##_blocking *b = buf->handle.b;                                \
            size_t head, tail;                                                 \
            do {                                                               \
                head = atomic_load_explicit(&b->head, memory_order_relaxed);   \
                tail = atomic_load_explicit(&b->tail, memory_order_acquire);   \
            } while (head - tail >= b->capacity);                              \
                                                                               \
            b->buffer[head & b->mask] = data;                                  \
            atomic_store_explicit(&b->head, head + 1, memory_order_release);   \
        }                                                                      \
    }                                                                          \
                                                                               \
    static inline void Name##_read(Name##_buffer *buf, Type *data) {           \
        if (buf->type == Name##_NONBLOCKING) {                                 \
            Name##_nonblocking *nb = buf->handle.nb;                           \
            *data = nb->tokens[nb->tail];                                      \
            nb->tail = (nb->tail + 1) % nb->size;                              \
            --nb->used;                                                        \
        } else {                                                               \
            Name##_blocking *b = buf->handle.b;                                \
            size_t head, tail;                                                 \
            do {                                                               \
                tail = atomic_load_explicit(&b->tail, memory_order_relaxed);   \
                head = atomic_load_explicit(&b->head, memory_order_acquire);   \
            } while (tail == head);                                            \
                                                                               \
            *data = b->buffer[tail & b->mask];                                 \
            atomic_store_explicit(&b->tail, tail + 1, memory_order_release);   \
        }                                                                      \
    }                                                                          \
                                                                               \
    static inline size_t Name##_contained(Name##_buffer *buf) {                \
        if (buf->type == Name##_NONBLOCKING)                                   \
            return buf->handle.nb->used;                                       \
                                                                               \
        size_t head =                                                          \
            atomic_load_explicit(&buf->handle.b->head, memory_order_relaxed);  \
        size_t tail =                                                          \
            atomic_load_explicit(&buf->handle.b->tail, memory_order_relaxed);  \
        return head - tail;                                                    \
    }

#endif
