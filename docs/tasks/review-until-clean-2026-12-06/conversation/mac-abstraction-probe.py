import os,subprocess,sys,uuid
name='org.glance.probe.'+str(uuid.uuid4())
pre="ObjC.import('AppKit');var b=$.NSPasteboard.pasteboardWithName($('"+name+"'));var typ=$.NSPasteboardTypeString;var ts=$.NSMutableArray.alloc.init;ts.addObject(typ);"
def args(script):return ['/usr/bin/osascript','-l','JavaScript','-e',pre+script]
def call(script):
 p=subprocess.run(args(script),text=True,capture_output=True,timeout=5);return p.stdout.strip()+' '+p.stderr.strip()
writer=subprocess.Popen(args("b.prepareForNewContentsWithOptions($.NSPasteboardContentsCurrentHostOnly);b.declareTypesOwner(ts,null);b.setStringForType('dummy',typ);$.NSFileHandle.fileHandleWithStandardOutput.writeData($('ready\\n').dataUsingEncoding($.NSUTF8StringEncoding));delay(60)"),stdout=subprocess.PIPE,text=True)
try:
 assert writer.stdout.readline().strip()=='ready'
 for when in ['live','killed']:
  if when=='killed':
   writer.kill();writer.wait()
  for op in ["b.setStringForType('',typ)", "b.pasteboardItems.firstObject.setStringForType('',typ)", "b.addTypesOwner(ts,null)", "b.setStringForType('',typ)"]:
   print(when,op,call("var was=b.changeCount;var res="+op+";JSON.stringify([was,res,b.changeCount,ObjC.unwrap(b.stringForType(typ))]);"),"peer",call("String(ObjC.unwrap(b.stringForType(typ)))"))
finally:
 writer.kill();writer.wait();call("b.releaseGlobally;true")
