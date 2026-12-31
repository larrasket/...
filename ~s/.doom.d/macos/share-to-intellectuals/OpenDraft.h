#import <AppKit/AppKit.h>

// Both extensions pass a single web link directly to their containing app.
static void OpenDraft(NSURL *url, void (^finish)(NSError *)) {
    if (!url.host.length || ![@[@"http", @"https"] containsObject:url.scheme.lowercaseString]) {
        finish([NSError errorWithDomain:NSURLErrorDomain code:NSURLErrorUnsupportedURL userInfo:nil]);
        return;
    }
    NSURLComponents *request = [NSURLComponents componentsWithString:@"lr0-intellectuals://compose"];
    request.queryItems = @[[NSURLQueryItem queryItemWithName:@"url" value:url.absoluteString]];
    NSURL *app = NSBundle.mainBundle.bundleURL;
    for (int i = 0; i < 3; i++) app = app.URLByDeletingLastPathComponent;
    [NSWorkspace.sharedWorkspace openURLs:@[request.URL] withApplicationAtURL:app
        configuration:NSWorkspaceOpenConfiguration.configuration
        completionHandler:^(NSRunningApplication *app, NSError *error) { finish(error); }];
}
