#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

void snek_builtin_printStr(char *out)
{
    puts(out);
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
