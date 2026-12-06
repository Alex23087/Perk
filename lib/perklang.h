#pragma once

#include <gc/gc.h>
#include <string.h>
#include <stdbool.h>
#include <stdint.h>

typedef struct __perk_closure {
    void *func;
    void *env;
} __perk_closure;

__perk_closure* alloclabmd(int size, void *labmda, void *env)
{
    __perk_closure* ptr = (__perk_closure*)GC_malloc(sizeof(__perk_closure));
    ptr->env = GC_malloc(size);
    memcpy(ptr->env, env, size);
    ptr->func = labmda;
    return ptr;
}

#define CALL_LAMBDA(l, ...) (l->func(l->env, (__VA_ARGS__)))
