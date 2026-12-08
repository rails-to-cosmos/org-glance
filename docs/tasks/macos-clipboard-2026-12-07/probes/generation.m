#import <AppKit/AppKit.h>
#include <unistd.h>
int main(int argc,char **argv) { @autoreleasepool {
 NSPasteboard *p=[NSPasteboard pasteboardWithName:@(argv[1])];
 NSString *op=@(argv[2]);
 if ([op isEqualToString:@"publish"]) {
  [p declareTypes:@[NSPasteboardTypeString] owner:nil];
  BOOL ok=[p setString:@"synthetic-generation-value" forType:NSPasteboardTypeString];
  printf("%d %ld\n",ok,(long)p.changeCount);fflush(stdout); sleep(60);
 } else if ([op isEqualToString:@"read"]) {
  printf("%s\n",[p stringForType:NSPasteboardTypeString].UTF8String ?: "(nil)");
 } else if ([op isEqualToString:@"replace"]) {
  [p clearContents]; [p setString:@"replacement" forType:NSPasteboardTypeString];
 } else if ([op isEqualToString:@"write"]) {
  printf("gen-before=%s current=%ld\n",[[p valueForKey:@"gen"] description].UTF8String,(long)p.changeCount);
  if(argc>3) [p setValue:@(atoll(argv[3])) forKey:@"gen"];
  BOOL ok=[p setString:@"" forType:NSPasteboardTypeString];
  printf("ok=%d gen-after=%s\n",ok,[[p valueForKey:@"gen"] description].UTF8String);
 } else if ([op isEqualToString:@"release"]) [p releaseGlobally];
} }
