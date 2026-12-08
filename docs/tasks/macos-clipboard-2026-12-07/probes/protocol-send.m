#import <Foundation/Foundation.h>
#include <xpc/xpc.h>
#include <uuid/uuid.h>
int main(int argc,char **argv) { @autoreleasepool {
 if(argc!=6 || strncmp(argv[1],"org.glance.probe.",17)) return 2;
 xpc_connection_t conn=xpc_connection_create_mach_service("com.apple.pasteboard.1",NULL,0);
 xpc_connection_set_event_handler(conn,^(xpc_object_t e){});
 xpc_connection_resume(conn);
 xpc_object_t create=xpc_dictionary_create(NULL,NULL,0);
 xpc_dictionary_set_string(create,"com.apple.pboard.message","com.apple.pboard.create");
 xpc_dictionary_set_string(create,"com.apple.pboard.pboardName",argv[1]);
 xpc_object_t reply=xpc_connection_send_message_with_reply_sync(conn,create);
 char *desc=xpc_copy_description(reply); puts(desc); free(desc);
 uuid_t uuid; if(uuid_parse(argv[2],uuid)) return 3;
 xpc_object_t msg=xpc_dictionary_create(NULL,NULL,0);
 xpc_dictionary_set_string(msg,"com.apple.pboard.message",!strcmp(argv[5],"expiry") ? "com.apple.pboard.set-expiration-date" : "com.apple.pboard.register-entries");
 xpc_dictionary_set_string(msg,"com.apple.pboard.pboardName",argv[1]);
 xpc_dictionary_set_uuid(msg,"com.apple.pboard.uuid",uuid);
 xpc_dictionary_set_uint64(msg,"com.apple.pboard.generation",strtoull(argv[3],NULL,10));
 if (!strcmp(argv[5],"expiry")) {
 xpc_dictionary_set_double(msg,"com.apple.pboard.date",CFAbsoluteTimeGetCurrent()+0.1);
 } else {
 xpc_dictionary_set_uint64(msg,"com.apple.pboard.change",strtoull(argv[4],NULL,10)+1);
 xpc_object_t entry=xpc_dictionary_create(NULL,NULL,0);
 xpc_dictionary_set_uint64(entry,"dataflags",536870912);
 xpc_dictionary_set_int64(entry,"identifier",789514);
 xpc_dictionary_set_bool(entry,"hidden",false);
 xpc_dictionary_set_data(entry,"data","",0);
 xpc_dictionary_set_string(entry,"flavorName","public.utf8-plain-text");
 xpc_object_t entries=xpc_array_create(&entry,1);
 xpc_dictionary_set_value(msg,"com.apple.pboard.entry-array",entries);
 }
 if (!strcmp(argv[5],"expiry")) xpc_connection_send_message(conn,msg);
 else reply=xpc_connection_send_message_with_reply_sync(conn,msg);
 desc=xpc_copy_description(reply);puts(desc);free(desc);
 sleep(1);
 return 0;
}}
