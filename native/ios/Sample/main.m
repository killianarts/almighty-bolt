/* A list of the sample's apps, each opened in a BoltViewController. Launched with
 * `-BoltApp <name>`, it opens that one instead, which is how the UI tests run them. */

#import <UIKit/UIKit.h>

#import "BoltView.h"
#include "bolt_mobile.h"

static NSArray<NSString *> *appNames(void) {
  return @[
    @"tabs", @"glass", @"panels", @"files", @"counter", @"places", @"todo", @"gallery", @"7guis-counter", @"7guis-temperature", @"7guis-flight",
    @"7guis-timer", @"7guis-crud", @"7guis-circles", @"7guis-cells"
  ];
}

/* Where the code native/push.sh sends is taken from, or nil: live reload is for a build being
 * worked on, as whoever can write there can run code in the app. -BoltReload YES takes it from
 * Documents/reload, -BoltReload <directory> from there, which a test can write to. */
static NSString *_Nullable reloadFolder(void) {
#if DEBUG
  NSString *given = [NSUserDefaults.standardUserDefaults stringForKey:@"BoltReload"];
  if (given.isAbsolutePath)
    return given;
  if ([NSUserDefaults.standardUserDefaults boolForKey:@"BoltReload"])
    return [NSSearchPathForDirectoriesInDomains(NSDocumentDirectory, NSUserDomainMask, YES)
                .firstObject stringByAppendingPathComponent:@"reload"];
#endif
  return nil;
}

/* One Bolt view is open at a time, and is closed when it is gone back from. */
@interface AppController : BoltViewController
@end

@implementation AppController
- (void)viewWillAppear:(BOOL)animated {
  [super viewWillAppear:animated];
  [self.navigationController setNavigationBarHidden:NO animated:animated];
  self.boltView.reloadDirectory = reloadFolder();
}
- (void)didMoveToParentViewController:(UIViewController *)parent {
  [super didMoveToParentViewController:parent];
  if (!parent)
    [self.boltView close];
}
@end

@interface MenuController : UITableViewController
@end

@implementation MenuController
- (NSInteger)tableView:(UITableView *)tableView numberOfRowsInSection:(NSInteger)section {
  return appNames().count;
}
- (UITableViewCell *)tableView:(UITableView *)tableView
         cellForRowAtIndexPath:(NSIndexPath *)path {
  UITableViewCell *cell = [[UITableViewCell alloc] initWithStyle:UITableViewCellStyleDefault
                                                 reuseIdentifier:nil];
  cell.textLabel.text = appNames()[path.row];
  return cell;
}
- (void)tableView:(UITableView *)tableView didSelectRowAtIndexPath:(NSIndexPath *)path {
  [tableView deselectRowAtIndexPath:path animated:YES];
  [self.navigationController
      pushViewController:[[AppController alloc] initWithAppName:appNames()[path.row]]
                animated:YES];
}
@end

/* For the UI tests (-BoltFrames YES): how many frames the app has made, read only when asked, so
 * that reading it does not make one. */
@interface FrameProbe : UIView
@end

@implementation FrameProbe
- (NSString *)accessibilityValue {
  UIViewController *root = self.window.rootViewController;
  return [root isKindOfClass:[BoltViewController class]]
             ? @(((BoltViewController *)root).boltView.frameCount).stringValue
             : nil;
}
@end

@interface SceneDelegate : UIResponder <UIWindowSceneDelegate>
@property(nonatomic) UIWindow *window;
@end

@implementation SceneDelegate
- (void)scene:(UIScene *)scene
    willConnectToSession:(UISceneSession *)session
                 options:(UISceneConnectionOptions *)options {
  self.window = [[UIWindow alloc] initWithWindowScene:(UIWindowScene *)scene];
  NSString *name = [NSUserDefaults.standardUserDefaults stringForKey:@"BoltApp"];
  /* -BoltInNavigation YES shows it as the menu does, pushed onto a navigation controller. */
  BOOL pushed = [NSUserDefaults.standardUserDefaults boolForKey:@"BoltInNavigation"];
  if (name && !pushed) {
    self.window.rootViewController = [[BoltViewController alloc] initWithAppName:name];
  } else {
    MenuController *menu = [[MenuController alloc] init];
    menu.title = @"almighty-bolt";
    self.window.rootViewController =
        [[UINavigationController alloc] initWithRootViewController:menu];
    if (name)
      [(UINavigationController *)self.window.rootViewController
          pushViewController:[[AppController alloc] initWithAppName:name]
                    animated:NO];
  }
  [self.window makeKeyAndVisible];
  if ([self.window.rootViewController isKindOfClass:BoltViewController.class])
    ((BoltViewController *)self.window.rootViewController).boltView.reloadDirectory = reloadFolder();
  /* -BoltReplaceWith <name> puts another app's view in this one's place a second on, without closing
   * this one: letting go of it is to close it, or the other cannot open. */
  NSString *next = [NSUserDefaults.standardUserDefaults stringForKey:@"BoltReplaceWith"];
  if (next) {
    dispatch_after(dispatch_time(DISPATCH_TIME_NOW, NSEC_PER_SEC), dispatch_get_main_queue(), ^{
      self.window.rootViewController = [UIViewController new];
      dispatch_after(dispatch_time(DISPATCH_TIME_NOW, NSEC_PER_SEC / 2), dispatch_get_main_queue(), ^{
        self.window.rootViewController = [[BoltViewController alloc] initWithAppName:next];
      });
    });
  }
  if ([NSUserDefaults.standardUserDefaults boolForKey:@"BoltFrames"]) {
    FrameProbe *probe = [[FrameProbe alloc] initWithFrame:CGRectMake(0, 0, 4, 4)];
    probe.userInteractionEnabled = NO;
    probe.isAccessibilityElement = YES;
    probe.accessibilityIdentifier = @"bolt-frames";
    probe.accessibilityLabel = @"frames";
    [self.window addSubview:probe];
  }
}
@end

@interface AppDelegate : UIResponder <UIApplicationDelegate>
@end

@implementation AppDelegate
@end

int main(int argc, char *argv[]) {
  @autoreleasepool {
    if (!bolt_runtime_init(argc, argv)) {
      NSLog(@"BoltSample: the Lisp did not start");
      return 1;
    }
    return UIApplicationMain(argc, argv, nil, NSStringFromClass([AppDelegate class]));
  }
}
