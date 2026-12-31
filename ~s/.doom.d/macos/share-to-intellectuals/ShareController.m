#import <AppKit/AppKit.h>
#import <UniformTypeIdentifiers/UniformTypeIdentifiers.h>

@interface ShareController : NSViewController
@end

@implementation ShareController {
    BOOL started;
}

- (void)loadView {
    NSTextField *label = [NSTextField labelWithString:@"Opening draft in Emacs…"];
    label.alignment = NSTextAlignmentCenter;
    self.view = [[NSView alloc] initWithFrame:NSMakeRect(0, 0, 280, 70)];
    label.frame = NSMakeRect(0, 24, 280, 22);
    [self.view addSubview:label];
}

- (void)finish:(NSError *)error {
    dispatch_async(dispatch_get_main_queue(), ^{
        if (error) [self.extensionContext cancelRequestWithError:error];
        else [self.extensionContext completeRequestReturningItems:@[] completionHandler:nil];
    });
}

- (void)viewDidAppear {
    [super viewDidAppear];
    if (started) return;
    started = YES;
    for (NSExtensionItem *item in self.extensionContext.inputItems) {
        for (NSItemProvider *provider in item.attachments) {
            if (![provider hasItemConformingToTypeIdentifier:UTTypeURL.identifier]) continue;
            [provider loadObjectOfClass:NSURL.class completionHandler:^(id object, NSError *error) {
                NSURL *url = object;
                if (!url || !url.host.length ||
                    ![@[@"http", @"https"] containsObject:url.scheme.lowercaseString]) {
                    [self finish:error ?: [NSError errorWithDomain:NSURLErrorDomain
                                                            code:NSURLErrorUnsupportedURL userInfo:nil]];
                    return;
                }
                // Target the containing app explicitly, even if another app claims the scheme.
                NSURLComponents *request = [NSURLComponents componentsWithString:@"lr0-intellectuals://compose"];
                request.queryItems = @[[NSURLQueryItem queryItemWithName:@"url" value:url.absoluteString]];
                NSURL *app = NSBundle.mainBundle.bundleURL;
                for (int i = 0; i < 3; i++) app = app.URLByDeletingLastPathComponent;
                NSWorkspaceOpenConfiguration *config = NSWorkspaceOpenConfiguration.configuration;
                [NSWorkspace.sharedWorkspace openURLs:@[request.URL] withApplicationAtURL:app
                    configuration:config completionHandler:^(NSRunningApplication *app, NSError *err) {
                        [self finish:err];
                    }];
            }];
            return;
        }
    }
    [self finish:[NSError errorWithDomain:NSURLErrorDomain code:NSURLErrorBadURL userInfo:nil]];
}
@end
