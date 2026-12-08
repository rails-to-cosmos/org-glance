#import <UIKit/UIPasteboard.h>
#include <stdio.h>
#include <stdlib.h>

int main(int argc, char **argv) {
    @autoreleasepool {
        if (argc != 4) return 2;
        NSString *name = @(argv[1]);
        if (![name hasPrefix:@"org.glance.probe."]) return 2;
        UIPasteboard *board = [UIPasteboard pasteboardWithName:name create:YES];
        if (!board) return 3;
        [board setItems:@[@{@"public.utf8-plain-text": @"glance-synthetic"}]
                options:@{UIPasteboardOptionExpirationDate:
                              [NSDate dateWithTimeIntervalSinceNow:atof(argv[3])],
                          UIPasteboardOptionLocalOnly: @YES}];
        printf("ready %s\n", board.string.UTF8String ?: "(empty)");
        fflush(stdout);
        getchar();
    }
}
