import subprocess
import uuid
name = 'org.glance.test.' + uuid.uuid4().hex
base = "ObjC.import('AppKit');var b=$.NSPasteboard.pasteboardWithName($('" + name + "'));var t=$.NSPasteboardTypeString;"
def fresh(src):
    return subprocess.check_output(['/usr/bin/osascript', '-l', 'JavaScript', '-e', base + src], text=True).strip()
reader = 'JSON.stringify([ObjC.unwrap(b.stringForType(t))])'
def owner(body):
    p = subprocess.Popen(['/usr/bin/osascript','-l','JavaScript','-e',base+body],stdout=subprocess.PIPE,text=True)
    for line in p.stdout:
        print(line.strip(),fresh(reader),flush=True)
    p.wait()
    print('post-exit',p.returncode,fresh(reader))
out = "function say(m){$.NSFileHandle.fileHandleWithStandardOutput.writeData($(m+'\\n').dataUsingEncoding($.NSUTF8StringEncoding));delay(0.35);}"
for mode in ('item', 'declare'):
    init = "var i=$.NSPasteboardItem.alloc.init;i.setStringForType('dummy',t);var a=$.NSMutableArray.alloc.init;a.addObject(i);b.writeObjects(a);" if mode=='item' else "var a=$.NSMutableArray.alloc.init;a.addObject(t);b.declareTypesOwner(a,null);b.setStringForType('dummy',t);"
    print(mode,flush=True)
    owner(out+"b.prepareForNewContentsWithOptions($.NSPasteboardContentsCurrentHostOnly);"+init+"say('published');say('cleaned='+b.setStringForType('',t));")
    fresh('b.releaseGlobally;')
