#import "OpenDraft.h"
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
            NSString *title = item.attributedTitle.string;
            if (!title.length) title = provider.suggestedName;
            [provider loadObjectOfClass:NSURL.class completionHandler:^(id object, NSError *error) {
                if (error) [self finish:error];
                else OpenDraft(object, title, ^(NSError *err) { [self finish:err]; });
            }];
            return;
        }
    }
    [self finish:[NSError errorWithDomain:NSURLErrorDomain code:NSURLErrorBadURL userInfo:nil]];
}
@end
