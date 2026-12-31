#import "OpenDraft.h"
#import <SafariServices/SafariServices.h>

@interface SafariHandler : NSObject <NSExtensionRequestHandling>
@end

@implementation SafariHandler
- (void)beginRequestWithExtensionContext:(NSExtensionContext *)context {
    NSExtensionItem *request = context.inputItems.firstObject;
    id payload = request.userInfo[SFExtensionMessageKey];
    // An open Safari window can still have the previous URL-only script.
    NSDictionary *page = [payload isKindOfClass:NSDictionary.class] ? payload : nil;
    id link = page ? page[@"url"] : payload;
    id title = page[@"title"];
    NSURL *url = [link isKindOfClass:NSString.class] ? [NSURL URLWithString:link] : nil;
    OpenDraft(url, [title isKindOfClass:NSString.class] ? title : nil, ^(NSError *error) {
        NSExtensionItem *response = [NSExtensionItem new];
        response.userInfo = @{ SFExtensionMessageKey: @(error == nil) };
        [context completeRequestReturningItems:@[response] completionHandler:nil];
    });
}
@end
