#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdint.h>

void snek_builtin_printStr(char *in)
{
    puts(in);
}

void snek_builtin_printInt(uint64_t in)
{
    printf("%lu\n", in);
}

void snek_builtin_printBool(uint64_t in)
{
    printf("%s\n", in ? "true" : "false");
}

char *snek_builtin_input(void)
{
    char *buf = NULL;
    size_t len;
    if (getline(&buf, &len, stdin) < 0) {
        printf("%s\n", strerror(errno));
        abort();
    }

    return buf;
}

uint64_t snek_builtin_expn(uint64_t *b)
{
    uint64_t base = b[0];
    uint64_t expn = b[1];

    for (uint64_t i = 0; i < expn; i++) {
        base *= base;
    }

    return base;
}

uint64_t *snek_builtin_allocTuple(uint64_t n)
{
    uint64_t *r = calloc(n, 8);
    if (!r) {
        abort();
    }
    return r;
}
