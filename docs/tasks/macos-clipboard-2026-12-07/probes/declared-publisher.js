ObjC.import('AppKit'); ObjC.import('Foundation');
ObjC.bindFunction('clock_gettime_nsec_np', ['unsigned long long', ['int']]);
ObjC.bindFunction('getppid', ['int', []]);
ObjC.bindFunction('getpgrp', ['int', []]);
ObjC.bindFunction('setpgid', ['int', ['int', 'int']]);
function now() {
  var value = Number($.clock_gettime_nsec_np(4)) / 1e9;
  if (!(value > 0)) throw Error('Continuous clock unavailable');
  return value;
}
var leaseType = 'org.glance.clipboard.lease';
var deadlineType = 'org.glance.clipboard.deadline';
function owned(board, token) {
  return ObjC.unwrap(board.stringForType(leaseType)) === token;
}
function clearOwned(board, token) {
  var generation = board.changeCount;
  if (owned(board, token) && board.changeCount === generation)
    return board.setStringForType('', $.NSPasteboardTypeString);
  return false;
}
function run(args) {
  if ($.getpgrp() !== $.NSProcessInfo.processInfo.processIdentifier &&
      $.setpgid(0, 0) !== 0) throw Error('Cannot isolate publisher');
  var parent = $.getppid(), token = args[1];
  var data = $.NSFileHandle.fileHandleWithStandardInput.readDataToEndOfFile;
  var text = $.NSString.alloc.initWithDataEncoding(data, $.NSUTF8StringEncoding);
  var board = $.NSPasteboard.pasteboardWithName('org.glance.review.debug');
  var deadline = now() + Number(args[0]);
  try {
    board.prepareForNewContentsWithOptions($.NSPasteboardContentsCurrentHostOnly);
    var types=$.NSMutableArray.alloc.init;
    [$.NSPasteboardTypeString,'org.nspasteboard.ConcealedType','org.nspasteboard.TransientType',leaseType,deadlineType].forEach(function(t){types.addObject($(t));});
    board.declareTypesOwner(types,null);
    board.setStringForType(text,$.NSPasteboardTypeString);
    board.setStringForType('', 'org.nspasteboard.ConcealedType');
    board.setStringForType('', 'org.nspasteboard.TransientType');
    board.setStringForType(String(deadline), deadlineType);
    board.setStringForType(token, leaseType);
    while (now() < deadline && $.getppid() === parent && owned(board, token))
      $.NSThread.sleepForTimeInterval(.02);
  } finally { clearOwned(board, token); }
}