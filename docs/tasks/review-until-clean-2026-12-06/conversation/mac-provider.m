#import <AppKit/AppKit.h>
@interface Provider : NSObject<NSPasteboardItemDataProvider,NSPasteboardTypeOwner>
@end
@implementation Provider
-(void)pasteboard:(NSPasteboard *)b item:(NSPasteboardItem *)i provideDataForType:(NSPasteboardType)t {
  fprintf(stderr,"item promise fired\n"); [i setString:@"dummy" forType:t];
}
-(void)pasteboard:(NSPasteboard *)b provideDataForType:(NSPasteboardType)t {
  fprintf(stderr,"old promise fired\n"); [b setString:@"dummy" forType:t];
}
@end
int main(int argc,char **argv) {
  @autoreleasepool {
    NSPasteboard *p=[NSPasteboard pasteboardWithName:@(argv[1])];
    if (!strcmp(argv[2],"read")) { NSString *t=[p stringForType:NSPasteboardTypeString]; puts(t.UTF8String ?: "(nil)"); return 0; }
    if (!strcmp(argv[2],"release")) { [p releaseGlobally];return 0; }
    Provider *prov=[Provider new];
    [p prepareForNewContentsWithOptions:NSPasteboardContentsCurrentHostOnly];
    if (!strcmp(argv[2],"item")) {
      NSPasteboardItem *it=[NSPasteboardItem new];
      [it setDataProvider:prov forTypes:@[NSPasteboardTypeString]];
      [p writeObjects:@[it]];
    } else {
      [p declareTypes:@[NSPasteboardTypeString] owner:prov];
    }
    puts("ready"); fflush(stdout);
    [[NSRunLoop currentRunLoop] runUntilDate:[NSDate dateWithTimeIntervalSinceNow:20]];
    [prov description];
  }
}
