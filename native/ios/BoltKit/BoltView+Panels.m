/* What the system shows over the app: the pickers, the alert and the sheets. Each with a token is
 * answered once, with bolt_host_answer, whether the person chooses something or closes it. */

#import <AuthenticationServices/AuthenticationServices.h>
#import <PhotosUI/PhotosUI.h>
#import <UniformTypeIdentifiers/UniformTypeIdentifiers.h>

#import "BoltViewPrivate.h"

NS_ASSUME_NONNULL_BEGIN

/* One panel that is up: what hears from it, and holds what has to be held until it answers. */
@interface BoltPanel : NSObject <UIDocumentPickerDelegate, PHPickerViewControllerDelegate,
                                 UIAdaptivePresentationControllerDelegate,
                                 ASWebAuthenticationPresentationContextProviding>
@property(nonatomic, weak) BoltView *view;
@property(nonatomic) int token;
@property(nonatomic, nullable) ASWebAuthenticationSession *session;
/* The date sheet's. */
@property(nonatomic, nullable) UIDatePicker *date;
@property(nonatomic, weak, nullable) UIViewController *sheet;
- (void)abandon;
@end

/* Where what is chosen is copied, since the library reads paths. */
static NSString *_Nullable chosen_copy(NSURL *url) {
  NSString *folder = [NSTemporaryDirectory() stringByAppendingPathComponent:@"chosen"];
  NSString *path = [folder stringByAppendingPathComponent:url.lastPathComponent];
  NSFileManager *files = NSFileManager.defaultManager;
  [files createDirectoryAtPath:folder withIntermediateDirectories:YES attributes:nil error:nil];
  [files removeItemAtPath:path error:nil];
  return [files copyItemAtPath:url.path toPath:path error:nil] ? path : nil;
}

@implementation BoltPanel

- (void)answer:(nullable NSString *)answer {
  /* The sign-in session holds its handler, which holds this: let go of it. */
  self.session = nil;
  [self.view answer:self.token with:answer];
}

/* The view is closing and nothing is waiting any more. */
- (void)abandon {
  [self.session cancel];
  self.session = nil;
}

- (void)documentPicker:(UIDocumentPickerViewController *)picker
    didPickDocumentsAtURLs:(NSArray<NSURL *> *)urls {
  [self answer:urls.firstObject.path];
}

- (void)documentPickerWasCancelled:(UIDocumentPickerViewController *)picker {
  [self answer:nil];
}

- (void)picker:(PHPickerViewController *)picker
    didFinishPicking:(NSArray<PHPickerResult *> *)results {
  NSItemProvider *picture = results.firstObject.itemProvider;
  [picker dismissViewControllerAnimated:YES completion:nil];
  if (!picture) {
    [self answer:nil];
    return;
  }
  [picture loadFileRepresentationForTypeIdentifier:UTTypeImage.identifier
                                 completionHandler:^(NSURL *url, NSError *error) {
                                   /* The file is gone when this returns: copy it here. */
                                   NSString *path = url ? chosen_copy(url) : nil;
                                   dispatch_async(dispatch_get_main_queue(), ^{
                                     [self answer:path];
                                   });
                                 }];
}

- (void)cancelDate {
  [self.sheet dismissViewControllerAnimated:YES completion:nil];
  [self answer:nil];
}

- (void)doneDate {
  NSDateComponents *picked = [self.date.calendar
      components:NSCalendarUnitYear | NSCalendarUnitMonth | NSCalendarUnitDay
        fromDate:self.date.date];
  [self.sheet dismissViewControllerAnimated:YES completion:nil];
  [self answer:[NSString stringWithFormat:@"%04ld-%02ld-%02ld", (long)picked.year,
                                          (long)picked.month, (long)picked.day]];
}

/* A sheet swiped away. */
- (void)presentationControllerDidDismiss:(UIPresentationController *)presentation {
  [self answer:nil];
}

- (ASPresentationAnchor)presentationAnchorForWebAuthenticationSession:
    (ASWebAuthenticationSession *)session {
  return self.view.window;
}

@end

@implementation BoltView (Panels)

- (BoltPanel *)panel:(int)token {
  BoltPanel *panel = [BoltPanel new];
  panel.view = self;
  panel.token = token;
  self.panels[@(token)] = panel;
  return panel;
}

- (void)abandonPanels {
  for (BoltPanel *panel in self.panels.allValues)
    [panel abandon];
  [self.panels removeAllObjects];
}

/* The answer to the panel of `token`, the first time only. */
- (void)answer:(int)token with:(nullable NSString *)answer {
  if (!self.panels[@(token)])
    return;
  [self.panels removeObjectForKey:@(token)];
  bolt_host_answer(self.host, token, answer.UTF8String);
}

/* Show `controller` over what is on top, after the frame that asked. `nowhere` is run where nothing
 * can present it: the library is waiting for an answer. */
- (void)present:(UIViewController *)controller otherwise:(nullable void (^)(void))nowhere {
  dispatch_async(dispatch_get_main_queue(), ^{
    UIViewController *top = self.window.rootViewController;
    while (top.presentedViewController && !top.presentedViewController.isBeingDismissed)
      top = top.presentedViewController;
    if (top.viewIfLoaded.window)
      [top presentViewController:controller animated:YES completion:nil];
    else if (nowhere)
      nowhere();
  });
}

- (void)present:(UIViewController *)controller panel:(BoltPanel *)panel {
  int token = panel.token;
  [self present:controller
      otherwise:^{
        [self answer:token with:nil];
      }];
}

- (void)chooseFile:(int)token save:(BOOL)save types:(NSString *)types name:(NSString *)name {
  BoltPanel *panel = [self panel:token];
  if (save) {
    /* iOS has no panel that names a file still to be written: it goes among the app's own. */
    NSString *documents =
        NSSearchPathForDirectoriesInDomains(NSDocumentDirectory, NSUserDomainMask, YES).firstObject;
    NSString *path = [documents stringByAppendingPathComponent:name.length ? name : @"Untitled"];
    dispatch_async(dispatch_get_main_queue(), ^{
      [panel answer:path];
    });
    return;
  }
  NSMutableArray<UTType *> *allowed = [NSMutableArray array];
  for (NSString *extension in [types componentsSeparatedByString:@" "]) {
    UTType *type = extension.length ? [UTType typeWithFilenameExtension:extension] : nil;
    if (type)
      [allowed addObject:type];
  }
  if (!allowed.count)
    [allowed addObject:UTTypeItem];
  UIDocumentPickerViewController *picker =
      [[UIDocumentPickerViewController alloc] initForOpeningContentTypes:allowed asCopy:YES];
  picker.delegate = panel;
  [self present:picker panel:panel];
}

- (void)choosePhoto:(int)token {
  BoltPanel *panel = [self panel:token];
  PHPickerConfiguration *configuration = [PHPickerConfiguration new];
  configuration.filter = PHPickerFilter.imagesFilter;
  PHPickerViewController *picker =
      [[PHPickerViewController alloc] initWithConfiguration:configuration];
  picker.delegate = panel;
  picker.presentationController.delegate = panel;
  [self present:picker panel:panel];
}

- (void)shareText:(NSString *)text url:(NSString *)url {
  NSMutableArray *items = [NSMutableArray array];
  if (text.length)
    [items addObject:text];
  NSURL *address = url.length ? [NSURL URLWithString:url] : nil;
  if (address)
    [items addObject:address];
  if (!items.count)
    return;
  UIActivityViewController *sheet =
      [[UIActivityViewController alloc] initWithActivityItems:items applicationActivities:nil];
  /* On an iPad the sheet points at something. */
  sheet.popoverPresentationController.sourceView = self;
  sheet.popoverPresentationController.sourceRect =
      CGRectMake(CGRectGetMidX(self.bounds), CGRectGetMidY(self.bounds), 1, 1);
  sheet.popoverPresentationController.permittedArrowDirections = 0;
  [self present:sheet otherwise:nil];
}

- (void)alert:(int)token
          title:(NSString *)title
        message:(NSString *)message
        buttons:(NSArray<NSString *> *)buttons
    destructive:(int)destructive {
  BoltPanel *panel = [self panel:token];
  UIAlertController *alert =
      [UIAlertController alertControllerWithTitle:title
                                          message:message.length ? message : nil
                                   preferredStyle:UIAlertControllerStyleAlert];
  [buttons enumerateObjectsUsingBlock:^(NSString *button, NSUInteger i, BOOL *stop) {
    UIAlertActionStyle style =
        (int)i == destructive ? UIAlertActionStyleDestructive : UIAlertActionStyleDefault;
    [alert addAction:[UIAlertAction actionWithTitle:button
                                              style:style
                                            handler:^(UIAlertAction *action) {
                                              [panel answer:@(i).stringValue];
                                            }]];
  }];
  [self present:alert panel:panel];
}

- (void)pickDate:(int)token year:(int)year month:(int)month day:(int)day {
  BoltPanel *panel = [self panel:token];
  NSCalendar *calendar = [NSCalendar calendarWithIdentifier:NSCalendarIdentifierGregorian];
  UIDatePicker *picker = [UIDatePicker new];
  picker.datePickerMode = UIDatePickerModeDate;
  picker.preferredDatePickerStyle = UIDatePickerStyleInline;
  picker.calendar = calendar;
  if (year) {
    NSDateComponents *given = [NSDateComponents new];
    given.year = year;
    given.month = month;
    given.day = day;
    given.hour = 12;
    picker.date = [calendar dateFromComponents:given] ?: NSDate.date;
  }

  UIViewController *sheet = [UIViewController new];
  sheet.view.backgroundColor = UIColor.systemBackgroundColor;
  picker.translatesAutoresizingMaskIntoConstraints = NO;
  [sheet.view addSubview:picker];
  UILayoutGuide *safe = sheet.view.safeAreaLayoutGuide;
  [NSLayoutConstraint activateConstraints:@[
    [picker.topAnchor constraintEqualToAnchor:safe.topAnchor],
    [picker.leadingAnchor constraintEqualToAnchor:safe.leadingAnchor constant:16],
    [picker.trailingAnchor constraintEqualToAnchor:safe.trailingAnchor constant:-16],
  ]];
  UINavigationController *navigation =
      [[UINavigationController alloc] initWithRootViewController:sheet];
  sheet.navigationItem.leftBarButtonItem =
      [[UIBarButtonItem alloc] initWithBarButtonSystemItem:UIBarButtonSystemItemCancel
                                                    target:panel
                                                    action:@selector(cancelDate)];
  sheet.navigationItem.rightBarButtonItem =
      [[UIBarButtonItem alloc] initWithBarButtonSystemItem:UIBarButtonSystemItemDone
                                                    target:panel
                                                    action:@selector(doneDate)];
  panel.date = picker;
  panel.sheet = navigation;
  navigation.presentationController.delegate = panel;
  [self present:navigation panel:panel];
}

- (void)webSignIn:(int)token url:(NSString *)url scheme:(NSString *)scheme {
  BoltPanel *panel = [self panel:token];
  NSURL *address = [NSURL URLWithString:url];
  /* The session takes only web addresses, and raises an exception for another. */
  BOOL web = [address.scheme.lowercaseString isEqualToString:@"https"] ||
             [address.scheme.lowercaseString isEqualToString:@"http"];
  dispatch_async(dispatch_get_main_queue(), ^{
    if (!web || !self.window) {
      [panel answer:nil];
      return;
    }
    panel.session = [[ASWebAuthenticationSession alloc]
              initWithURL:address
        callbackURLScheme:scheme
        completionHandler:^(NSURL *callback, NSError *error) {
          dispatch_async(dispatch_get_main_queue(), ^{
            [panel answer:callback.absoluteString];
          });
        }];
    panel.session.presentationContextProvider = panel;
    if (![panel.session start])
      [panel answer:nil];
  });
}

@end

NS_ASSUME_NONNULL_END
