#include <xpc/xpc.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <CoreFoundation/CoreFoundation.h>
static xpc_connection_t saved_conn;
static xpc_object_t saved_msg;
void replay_expiry(double seconds) {
 xpc_dictionary_set_double(saved_msg,"com.apple.pboard.date",CFAbsoluteTimeGetCurrent()+seconds);
 xpc_connection_send_message(saved_conn,saved_msg);
}

static int show(xpc_object_t msg,const char *prefix) {
 const char *kind=xpc_dictionary_get_string(msg,"com.apple.pboard.message");
 if (!kind) return 0;
 char *desc=xpc_copy_description(msg); fprintf(stderr,"%s %s\n",prefix,desc); free(desc); return 1;
}
static xpc_object_t trace_sync(xpc_connection_t conn,xpc_object_t msg) {
 int printed=show(msg,"SYNC");
 xpc_object_t reply=xpc_connection_send_message_with_reply_sync(conn,msg);
 if (printed) { char *d=xpc_copy_description(reply); fprintf(stderr,"REPLY %s\n",d); free(d); }
 return reply;
}
static void trace_async(xpc_connection_t conn,xpc_object_t msg,dispatch_queue_t queue,xpc_handler_t handler) {
 show(msg,"ASYNC"); xpc_connection_send_message_with_reply(conn,msg,queue,handler);
}
static void trace_send(xpc_connection_t conn,xpc_object_t msg) {
 const char *kind=xpc_dictionary_get_string(msg,"com.apple.pboard.message");
 if(kind && !strcmp(kind,"com.apple.pboard.set-expiration-date")) { saved_conn=conn; saved_msg=xpc_copy(msg); xpc_retain(conn); }
 show(msg,"SEND"); xpc_connection_send_message(conn,msg);
}
__attribute__((used)) static struct { const void *replacement; const void *original; } interposers[]
__attribute__((section("__DATA,__interpose"))) = {
 {(const void*)trace_sync,(const void*)xpc_connection_send_message_with_reply_sync},
 {(const void*)trace_async,(const void*)xpc_connection_send_message_with_reply},
 {(const void*)trace_send,(const void*)xpc_connection_send_message}};
