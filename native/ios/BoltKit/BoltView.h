/* A view that shows an almighty-bolt app: draws it with Metal, passes it fingers, keys, what the
 * software keyboard types, the safe area and the person's settings, and reads it out to VoiceOver. */

#import <UIKit/UIKit.h>

NS_ASSUME_NONNULL_BEGIN

@interface BoltView : UIView

/* The app registered as `name` (almighty-bolt/mobile/c-api:register-app). bolt_runtime_init has
 * been called, on the main thread. One view at a time. */
- (instancetype)initWithAppName:(NSString *)name;

/* For a build being worked on: while this names a directory, the .lisp files put there are loaded,
 * deleted, and the app made again by them with its state kept (bolt_dev_reload). Whoever can write
 * there can run any code in the app: leave it nil in what you ship. */
@property(nonatomic, copy, nullable) NSString *reloadDirectory;

/* Close the app. The view draws nothing more. */
- (void)close;

/* Frames made since the view was, for tests: it stops rising when the app rests. */
@property(nonatomic, readonly) NSUInteger frameCount;

@end

@interface BoltViewController : UIViewController

- (instancetype)initWithAppName:(NSString *)name;
@property(nonatomic, readonly) BoltView *boltView;

@end

NS_ASSUME_NONNULL_END
