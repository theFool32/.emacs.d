// Finder delivers documents as Apple events, not command-line arguments.
#import <AppKit/AppKit.h>

@interface ClientDelegate : NSObject <NSApplicationDelegate>
@property BOOL receivedFiles;
@end

@implementation ClientDelegate
- (BOOL)launchClient:(NSArray<NSString *> *)files {
    NSTask *task = [[NSTask alloc] init];
    task.executableURL = [NSBundle.mainBundle URLForAuxiliaryExecutable:@"emacs-client"];
    task.arguments = files;
    NSError *error = nil;
    if (![task launchAndReturnError:&error]) {
        [NSApp presentError:error];
        return NO;
    }
    // The launcher uses emacsclient --no-wait and exits once Emacs accepts.
    [task waitUntilExit];
    return task.terminationStatus == 0;
}

- (void)application:(NSApplication *)app openFiles:(NSArray<NSString *> *)files {
    self.receivedFiles = YES;
    BOOL ok = [self launchClient:files];
    [app replyToOpenOrPrint:ok ? NSApplicationDelegateReplySuccess
                               : NSApplicationDelegateReplyFailure];
}

- (void)applicationDidFinishLaunching:(NSNotification *)notification {
    // Initial open-document events arrive before this callback. A plain
    // launch from Raycast should still focus or create a client window.
    if (!self.receivedFiles) [self launchClient:@[]];
    [NSApp terminate:nil];
}
@end

int main(void) {
    @autoreleasepool {
        NSApplication *app = NSApplication.sharedApplication;
        __attribute__((objc_precise_lifetime)) ClientDelegate *delegate = [ClientDelegate new];
        app.delegate = delegate;
        [app run];
    }
    return 0;
}
