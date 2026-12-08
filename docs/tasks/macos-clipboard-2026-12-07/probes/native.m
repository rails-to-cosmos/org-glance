#import <AppKit/AppKit.h>
#import <ApplicationServices/ApplicationServices.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

@interface NSPasteboard (ExpirationProbe)
- (BOOL)_setExpirationDate:(NSDate *)date;
@end

static const char *text(NSPasteboard *board) {
    return [board stringForType:NSPasteboardTypeString].UTF8String ?: "(empty)";
}

static int core(NSString *name, const char *op, unsigned flags) {
    PasteboardRef board = NULL;
    if (PasteboardCreate((__bridge CFStringRef)name, &board)) return 3;
    PasteboardItemID item = (PasteboardItemID)1;
    CFStringRef type = CFSTR("public.utf8-plain-text");
    if (!strcmp(op, "core-owner")) {
        NSData *bytes = [@"glance-synthetic" dataUsingEncoding:NSUTF8StringEncoding];
        if (PasteboardClear(board) ||
            PasteboardPutItemFlavor(board, item, type, (__bridge CFDataRef)bytes, flags))
            return 4;
        puts("ready");
        getchar();
    } else {
        unsigned sync = PasteboardSynchronize(board);
        if (PasteboardGetItemIdentifier(board, 1, &item)) return 5;
        OSStatus written = PasteboardPutItemFlavor(board, item, type,
                                                    (__bridge CFDataRef)[NSData data], 0);
        printf("owner=%d write=%d\n", !!(sync & kPasteboardClientIsOwner), (int)written);
    }
    CFRelease(board);
    return 0;
}

int main(int argc, char **argv) {
    @autoreleasepool {
        if (argc != 4) return 2;
        NSString *name = @(argv[1]);
        if (![name hasPrefix:@"org.glance.probe."]) return 2;
        const char *op = argv[2];
        setbuf(stdout, NULL);
        if (!strncmp(op, "core-", 5)) return core(name, op, atoi(argv[3]));
        NSPasteboard *board = [NSPasteboard pasteboardWithName:name];
        if (!strcmp(op, "hold")) {
            printf("holding %ld\n", (long)board.changeCount);
            getchar();
            [board releaseGlobally];
        } else if (!strcmp(op, "read")) {
            puts(text(board));
        } else if (!strcmp(op, "replace")) {
            [board clearContents];
            if (![board setString:@"replacement" forType:NSPasteboardTypeString]) return 6;
        } else {
            if (![board respondsToSelector:@selector(_setExpirationDate:)]) return 7;
            if (!strcmp(op, "publisher")) {
                [board prepareForNewContentsWithOptions:NSPasteboardContentsCurrentHostOnly];
                NSDate *expiry = [NSDate dateWithTimeIntervalSinceNow:atof(argv[3])];
                if (![board _setExpirationDate:expiry] ||
                    ![board writeObjects:@[@"glance-synthetic"]]) return 8;
            } else if (strcmp(op, "guardian")) return 2;
            printf("ready %s\n", text(board));
            double seconds;
            if (scanf("%lf", &seconds) == 1) {
                NSDate *expiry = [NSDate dateWithTimeIntervalSinceNow:seconds];
                printf("updated=%d\n", [board _setExpirationDate:expiry]);
                getchar();
                getchar();
            }
        }
        return 0;
    }
}
