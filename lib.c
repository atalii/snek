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
