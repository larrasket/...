#import "OpenDraft.h"
#import <SafariServices/SafariServices.h>

@interface SafariHandler : NSObject <NSExtensionRequestHandling>
@end

@implementation SafariHandler
- (void)beginRequestWithExtensionContext:(NSExtensionContext *)context {
    NSExtensionItem *request = context.inputItems.firstObject;
    id link = request.userInfo[SFExtensionMessageKey];
    NSURL *url = [link isKindOfClass:NSString.class] ? [NSURL URLWithString:link] : nil;
    OpenDraft(url, ^(NSError *error) {
        NSExtensionItem *response = [NSExtensionItem new];
        response.userInfo = @{ SFExtensionMessageKey: @(error == nil) };
        [context completeRequestReturningItems:@[response] completionHandler:nil];
    });
}
@end
