#import <AppKit/AppKit.h>
#import <objc/runtime.h>
#include <dlfcn.h>
#include <ptrauth.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>

int main(int argc, char **argv) {
    @autoreleasepool {
        if (argc != 4) return 2;
        unsigned long words = strtoul(argv[3], NULL, 10);
        if (!words || words > 600) return 2;
        Class cls = objc_getClass(argv[1]);
        Method method = class_getInstanceMethod(cls, sel_registerName(argv[2]));
        if (!method) return 3;
        IMP implementation = method_getImplementation(method);
        const uint32_t *code = (const uint32_t *)ptrauth_strip(implementation, ptrauth_key_function_pointer);
        Dl_info image;
        if (!dladdr(code, &image)) return 4;
        fprintf(stderr, "%s %s\n", image.dli_fname, image.dli_sname ?: "");
        for (Class current = cls; current; current = class_getSuperclass(current)) {
            unsigned count = 0;
            Ivar *variables = class_copyIvarList(current, &count);
            for (unsigned index = 0; index < count; ++index)
                fprintf(stderr, "%zx %s\n", ivar_getOffset(variables[index]),
                        ivar_getName(variables[index]));
            free(variables);
        }
        puts(".text");
        for (unsigned long index = 0; index < words; ++index) {
            uint32_t word = code[index];
            uint32_t offset = index * sizeof(word);
            if ((word & 0x7c000000) == 0x14000000) {
                int32_t displacement = (int32_t)(word << 6) >> 4;
                const void *target = (const void *)((uintptr_t)code + offset + displacement);
                Dl_info destination;
                if (dladdr(target, &destination) && destination.dli_sname)
                    fprintf(stderr, "branch at 0x%x %s\n", offset, destination.dli_sname);
            }
            printf(".long 0x%08x\n", word);
        }
    }
    return 0;
}
