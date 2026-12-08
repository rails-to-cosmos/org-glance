function run(args) {
    var board = $.NSPasteboard.pasteboardWithName($(args[0]));
    function onFreshBoard(expression) {
        var task = $.NSTask.alloc.init;
        task.launchPath = '/usr/bin/osascript';
        task.arguments = ['-l', 'JavaScript', '-e',
            "ObjC.import('AppKit'); function run(a) {" +
            "var b = $.NSPasteboard.pasteboardWithName($(a[0]));" +
            expression + "}",
            args[0]];
        var output = $.NSPipe.pipe;
        task.standardOutput = output;
        task.standardError = $.NSFileHandle.fileHandleForWritingAtPath('/dev/null');
        task.launch;
        task.waitUntilExit;
        if (task.terminationStatus !== 0) throw Error('Fresh pasteboard operation failed');
        var bytes = output.fileHandleForReading.readDataToEndOfFile;
        return ObjC.unwrap($.NSString.alloc.initWithDataEncoding(bytes, $.NSUTF8StringEncoding));
    }
    function replace() {
        onFreshBoard("b.clearContents; b.setStringForType('replacement', $.NSPasteboardTypeString);");
    }
    function checkText(expected) {
        return JSON.parse(onFreshBoard("return JSON.stringify([ObjC.unwrap(b.stringForType($.NSPasteboardTypeString))]);"))[0] === expected;
    }
    try {
        var failures = [];
        ['none', 'before-cleanup', 'after-final-check', 'during-write'].forEach(function (race) {
            var item = $.NSPasteboardItem.alloc.init;
            item.setStringForType('synthetic secret', $.NSPasteboardTypeString);
            item.setStringForType('lease', leaseType);
            board.prepareForNewContentsWithOptions($.NSPasteboardContentsCurrentHostOnly);
            var items = $.NSMutableArray.alloc.init;
            items.addObject(item);
            if (!board.writeObjects(items)) throw Error('Publication failed');
            if (!checkText('synthetic secret')) throw Error('Published text unavailable');
            var checks = 0;
            var proxy = {
                get changeCount() {
                    var observed = board.changeCount;
                    if (++checks === 2 && race === 'after-final-check') replace();
                    return observed;
                },
                stringForType: function (type) {return board.stringForType(type);},
                setStringForType: function (value, type) {
                    if (race === 'during-write') replace();
                    return board.setStringForType(value, type);
                },
                get clearContents() {throw Error('Cleanup must not clear the pasteboard');}
            };
            if (race === 'before-cleanup') replace();
            var written = clearOwned(proxy, 'lease');
            var expected = race === 'none' ? '' : 'replacement';
            if (!checkText(expected)) failures.push('Unexpected clipboard text: ' + race);
            if (written !== (race === 'none')) failures.push('Unexpected write result: ' + race);
        });
        if (failures.length) throw Error(failures.join(', '));
    } finally {board.releaseGlobally;}
    return 'ok';
}
