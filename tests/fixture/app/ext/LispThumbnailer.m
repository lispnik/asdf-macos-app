// A thumbnail extension that runs Lisp in its own process: it loads the
// library core and calls an export.  Built, not run, by the suite.
#import <Foundation/Foundation.h>
#import <QuickLookThumbnailing/QuickLookThumbnailing.h>

extern int asdf_macos_app_start_lisp(void);
extern int (*fixture_add)(int, int);

@interface LispThumbnailer : QLThumbnailProvider
@end

@implementation LispThumbnailer
- (void)provideThumbnailForFileRequest:(QLFileThumbnailRequest *)request
                     completionHandler:(void (^)(QLThumbnailReply *, NSError *))handler {
    if (asdf_macos_app_start_lisp() == 0)
        NSLog(@"fixture_add(1, 2) = %d", fixture_add(1, 2));
    handler(nil, nil);
}
@end
