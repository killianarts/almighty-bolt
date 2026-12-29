#import "BoltViewPrivate.h"

#define SELF ((__bridge BoltView *)userdata)

@implementation BoltInput
@end

@interface BoltView ()
@property(nonatomic) NSString *clipboard;
- (void)tick:(CADisplayLink *)link;
@end

/* What the display link holds, strongly, in the view's place: a view that nothing else holds is let
 * go, and closes its app, though the link was never stopped. */
@interface BoltTick : NSObject
@property(nonatomic, weak) BoltView *view;
@end

@implementation BoltTick
- (void)tick:(CADisplayLink *)link {
  [self.view tick:link];
}
@end

@implementation BoltView {
  CADisplayLink *_link;
  /* Looks in the reload directory, while there is one. */
  NSTimer *_reload;
  NSMutableDictionary<NSValue *, NSNumber *> *_fingers;
  UIView *_keyboardTracker;
  CFTimeInterval _keyboardMovesUntil;
  /* Until the keyboard's resting place has been sent. */
  BOOL _keyboardMoving;
  CGFloat _keyboardHeight;
  /* The navigation controller whose own ways back have been put aside, if any. */
  __weak UINavigationController *_navigation;
}

+ (Class)layerClass {
  return [CAMetalLayer class];
}

/* --- what the library asks --- */

static uint64_t now_ns(void *userdata) {
  return (uint64_t)(CACurrentMediaTime() * 1e9);
}

static void request_frame(void *userdata) {
  BoltView *view = SELF;
  if ([NSThread isMainThread])
    [view requestFrame];
  else
    dispatch_async(dispatch_get_main_queue(), ^{
      [view requestFrame];
    });
}

static int font_open(void *userdata, const char *name, float size, int weight, float tracking) {
  return [SELF.text openFontNamed:name size:size weight:weight tracking:tracking];
}

static void font_metrics(void *userdata, int font, float *ascent, float *descent) {
  [SELF.text metricsOfFont:font ascent:ascent descent:descent];
}

static const bolt_line *shape(void *userdata, int font, const char *string) {
  return [SELF.text shape:string font:font];
}

static int line_break(void *userdata, int font, const char *string, int start, float width) {
  return [SELF.text lineBreakIn:string font:font start:start width:width];
}

static void glyph_bounds(void *userdata, int font, int glyph, float scale, int *width, int *height,
                         int *bearingX, int *bearingY) {
  [SELF.text boundsOfGlyph:glyph
                      font:font
                     scale:scale
                     width:width
                    height:height
                  bearingX:bearingX
                  bearingY:bearingY];
}

static void glyph_draw(void *userdata, int font, int glyph, float scale, int index, int x, int y,
                       int width, int height) {
  const uint8_t *bitmap = [SELF.text rasterizeGlyph:glyph
                                               font:font
                                              scale:scale
                                              width:width
                                             height:height];
  [SELF.renderer drawGlyphBitmap:bitmap index:index x:x y:y width:width height:height];
}

static void glyphs_reset(void *userdata) {
  [SELF.renderer waitForFrames];
}

static void image_draw(void *userdata, int index, int x, int y, int width, int height,
                       const uint8_t *pixels) {
  [SELF.renderer drawImagePixels:pixels index:index x:x y:y width:width height:height];
}

static void images_reset(void *userdata) {
  [SELF.renderer waitForFrames];
}

static void *instances(void *userdata) {
  return SELF.renderer.instances;
}

static void frame_begin(void *userdata, float width, float height, float scale, int clear,
                        uint32_t color) {
  [SELF.renderer beginFrameWidth:width height:height scale:scale clear:clear != 0 color:color];
}

static void draw_run(void *userdata, int first, int count, int x, int y, int width, int height,
                     int backdrop) {
  [SELF.renderer drawRunFirst:first count:count x:x y:y width:width height:height
                     backdrop:backdrop != 0];
}

static void frame_end(void *userdata, int count) {
  [SELF.renderer endFrame:count];
}

static void haptic(void *userdata, int kind) {
  switch (kind) {
  case 0:
    [[UISelectionFeedbackGenerator new] selectionChanged];
    break;
  case 1:
  case 2:
  case 3: {
    UIImpactFeedbackStyle style = kind == 1   ? UIImpactFeedbackStyleLight
                                  : kind == 2 ? UIImpactFeedbackStyleMedium
                                              : UIImpactFeedbackStyleHeavy;
    [[[UIImpactFeedbackGenerator alloc] initWithStyle:style] impactOccurred];
    break;
  }
  default: {
    UINotificationFeedbackType type = kind == 4   ? UINotificationFeedbackTypeSuccess
                                      : kind == 5 ? UINotificationFeedbackTypeWarning
                                                  : UINotificationFeedbackTypeError;
    [[UINotificationFeedbackGenerator new] notificationOccurred:type];
  }
  }
}

static const char *clipboard_get(void *userdata) {
  BoltView *view = SELF;
  view.clipboard = UIPasteboard.generalPasteboard.string;
  return view.clipboard.UTF8String;
}

static void clipboard_set(void *userdata, const char *string) {
  UIPasteboard.generalPasteboard.string = @(string);
}

static void choose_file(void *userdata, int token, int save, const char *types, const char *name) {
  [SELF chooseFile:token
              save:save != 0
             types:@(types)
              name:@(name)];
}

static void choose_photo(void *userdata, int token) {
  [SELF choosePhoto:token];
}

static void share(void *userdata, const char *text, const char *url) {
  [SELF shareText:@(text) url:@(url)];
}

static void alert(void *userdata, int token, const char *title, const char *message,
                  const char *buttons, int destructive) {
  [SELF alert:token
            title:@(title)
          message:@(message)
          buttons:[@(buttons) componentsSeparatedByString:@"\n"]
      destructive:destructive];
}

static void pick_date(void *userdata, int token, int year, int month, int day) {
  [SELF pickDate:token year:year month:month day:day];
}

static void web_sign_in(void *userdata, int token, const char *url, const char *scheme) {
  [SELF webSignIn:token url:@(url) scheme:@(scheme)];
}

static void text_input(void *userdata, const bolt_text_input *input) {
  [SELF takeTextInput:input];
}

static void announce(void *userdata, const char *string) {
  UIAccessibilityPostNotification(UIAccessibilityAnnouncementNotification, @(string));
}

static void accessibility_changed(void *userdata) {
  SELF.elements = nil;
  UIAccessibilityPostNotification(UIAccessibilityLayoutChangedNotification, nil);
}

/* A picture as it is meant to be seen: a photo is stored as the camera was held, with a note of
 * which way up that was, which UIImage follows. From the file's bytes, so that no @2x of the same
 * name is taken in its place. */
static int image_read(void *userdata, const char *path, int *width, int *height,
                      const uint8_t **pixels) {
  static NSMutableData *bytes;
  NSData *data = [NSData dataWithContentsOfFile:@(path)];
  UIImage *image = data ? [UIImage imageWithData:data scale:1] : nil;
  size_t wide = (size_t)lround(image.size.width), high = (size_t)lround(image.size.height);
  if (!image.CGImage || !wide || !high)
    return 0;
  bytes = [NSMutableData dataWithLength:4 * wide * high];
  CGColorSpaceRef space = CGColorSpaceCreateWithName(kCGColorSpaceSRGB);
  CGContextRef context = CGBitmapContextCreate(bytes.mutableBytes, wide, high, 8, 4 * wide, space,
                                               (CGBitmapInfo)kCGImageAlphaPremultipliedLast);
  CGColorSpaceRelease(space);
  if (!context)
    return 0;
  /* UIKit draws from the top, a bitmap context from the bottom. */
  CGContextTranslateCTM(context, 0, high);
  CGContextScaleCTM(context, 1, -1);
  UIGraphicsPushContext(context);
  [image drawInRect:CGRectMake(0, 0, wide, high)];
  UIGraphicsPopContext();
  CGContextRelease(context);
  *width = (int)wide;
  *height = (int)high;
  *pixels = bytes.bytes;
  return 1;
}

static const char *font_register(void *userdata, const char *path) {
  return [SELF.text registerFontFile:path];
}

/* --- making and closing --- */

- (instancetype)initWithAppName:(NSString *)name {
  if (!(self = [super initWithFrame:UIScreen.mainScreen.bounds]))
    return nil;
  self.multipleTouchEnabled = YES;
  self.opaque = YES;
  _fingers = [NSMutableDictionary dictionary];
  _panels = [NSMutableDictionary dictionary];
  _text = [BoltText new];
  _renderer = [[BoltRenderer alloc] initWithLayer:(CAMetalLayer *)self.layer];

  BoltTick *tick = [BoltTick new];
  tick.view = self;
  _link = [CADisplayLink displayLinkWithTarget:tick selector:@selector(tick:)];
  _link.preferredFrameRateRange = CAFrameRateRangeMake(60, 120, 120);
  _link.paused = YES;
  [_link addToRunLoop:NSRunLoop.mainRunLoop forMode:NSRunLoopCommonModes];

  /* Its top goes where the keyboard's does, so that it can be followed as the keyboard moves. */
  _keyboardTracker = [[UIView alloc] init];
  _keyboardTracker.userInteractionEnabled = NO;
  /* Clear rather than hidden, so that Core Animation moves its presentation layer. */
  _keyboardTracker.alpha = 0;
  _keyboardTracker.backgroundColor = UIColor.clearColor;
  _keyboardTracker.translatesAutoresizingMaskIntoConstraints = NO;
  [self addSubview:_keyboardTracker];
  [NSLayoutConstraint activateConstraints:@[
    [_keyboardTracker.topAnchor constraintEqualToAnchor:self.keyboardLayoutGuide.topAnchor],
    [_keyboardTracker.bottomAnchor constraintEqualToAnchor:self.bottomAnchor],
    [_keyboardTracker.leadingAnchor constraintEqualToAnchor:self.leadingAnchor],
    [_keyboardTracker.widthAnchor constraintEqualToConstant:1]
  ]];

  static const bolt_callbacks callbacks = {
      .now_ns = now_ns, .request_frame = request_frame, .font_open = font_open,
      .font_metrics = font_metrics, .shape = shape, .line_break = line_break,
      .glyph_bounds = glyph_bounds, .glyph_draw = glyph_draw, .glyphs_reset = glyphs_reset,
      .image_draw = image_draw, .images_reset = images_reset, .instances = instances,
      .frame_begin = frame_begin, .draw_run = draw_run, .frame_end = frame_end, .haptic = haptic,
      .clipboard_get = clipboard_get, .clipboard_set = clipboard_set, .choose_file = choose_file,
      .choose_photo = choose_photo, .share = share, .alert = alert, .pick_date = pick_date,
      .web_sign_in = web_sign_in,
      .text_input = text_input, .announce = announce,
      .accessibility_changed = accessibility_changed, .image_read = image_read,
      .font_register = font_register};
  /* The app's files are in its bundle, where bolt:resource looks for them. */
  bolt_set_resource_directory(NSBundle.mainBundle.resourcePath.UTF8String);
  /* With no renderer there is nowhere for a frame's instances to be written. */
  if (_renderer)
    _host = bolt_host_create(name.UTF8String, &callbacks, (__bridge void *)self,
                             UIScreen.mainScreen.scale);
  if (!_host)
    NSLog(@"BoltKit: could not open %@", name);

  UIScreenEdgePanGestureRecognizer *back =
      [[UIScreenEdgePanGestureRecognizer alloc] initWithTarget:self action:@selector(goBack:)];
  back.edges = UIRectEdgeLeft;
  [self addGestureRecognizer:back];

  NSNotificationCenter *center = NSNotificationCenter.defaultCenter;
  [center addObserver:self selector:@selector(keyboardMoves:)
                 name:UIKeyboardWillChangeFrameNotification object:nil];
  [center addObserver:self selector:@selector(entersBackground)
                 name:UIApplicationDidEnterBackgroundNotification object:nil];
  [center addObserver:self selector:@selector(entersForeground)
                 name:UIApplicationWillEnterForegroundNotification object:nil];
  [center addObserver:self selector:@selector(memoryWarning)
                 name:UIApplicationDidReceiveMemoryWarningNotification object:nil];
  [center addObserver:self selector:@selector(sendTraits)
                 name:UIContentSizeCategoryDidChangeNotification object:nil];
  [center addObserver:self selector:@selector(sendTraits)
                 name:UIAccessibilityReduceMotionStatusDidChangeNotification object:nil];
  [center addObserver:self selector:@selector(sendTraits)
                 name:UIAccessibilityDarkerSystemColorsStatusDidChangeNotification object:nil];
  return self;
}

- (void)setReloadDirectory:(NSString *)directory {
  _reloadDirectory = [directory copy];
  [_reload invalidate];
  _reload = nil;
  if (!_reloadDirectory)
    return;
  [NSFileManager.defaultManager createDirectoryAtPath:_reloadDirectory
                          withIntermediateDirectories:YES
                                           attributes:nil
                                                error:nil];
  __weak BoltView *view = self;
  _reload = [NSTimer scheduledTimerWithTimeInterval:0.5
                                            repeats:YES
                                              block:^(NSTimer *timer) {
                                                NSString *from = view.reloadDirectory;
                                                if (from)
                                                  bolt_dev_reload(from.fileSystemRepresentation);
                                              }];
}

- (void)close {
  [_reload invalidate];
  _reload = nil;
  [_link invalidate];
  _link = nil;
  [NSNotificationCenter.defaultCenter removeObserver:self];
  if (_host)
    bolt_host_destroy(_host);
  _host = 0;
  [self abandonPanels];
  [self shareBackGesture];
}

- (void)dealloc {
  [self close];
}

/* --- frames --- */

- (void)requestFrame {
  _link.paused = NO;
}

- (void)tick:(CADisplayLink *)link {
  if (!_host || !_renderer) {
    link.paused = YES;
    return;
  }
  BOOL moving = link.timestamp < _keyboardMovesUntil;
  /* Each step while the keyboard moves, and once more where it came to rest. */
  if (_keyboardMoving) {
    [self sendInsets];
    _keyboardMoving = moving;
  }
  _frameCount++;
  int again = bolt_host_frame(_host, (uint64_t)(link.targetTimestamp * 1e9));
  [self shareBackGesture];
  if (!again && !moving)
    link.paused = YES;
}

/* In a navigation controller a swipe to the right goes back a UIKit screen, taking the finger from
 * the app: UIKit's ways back (the edge, and on iOS 26 anywhere) are put aside while the app has
 * somewhere of its own to go back to. */
- (void)shareBackGesture {
  if (!self.window || !_host) {
    _navigation.interactivePopGestureRecognizer.enabled = YES;
    if (@available(iOS 26.0, *))
      _navigation.interactiveContentPopGestureRecognizer.enabled = YES;
    _navigation = nil;
    return;
  }
  UIResponder *next = self.nextResponder;
  while (next && ![next isKindOfClass:UIViewController.class])
    next = next.nextResponder;
  _navigation = ((UIViewController *)next).navigationController;
  BOOL takes = bolt_host_takes_back(_host);
  _navigation.interactivePopGestureRecognizer.enabled = !takes;
  if (@available(iOS 26.0, *))
    _navigation.interactiveContentPopGestureRecognizer.enabled = !takes;
}

- (void)layoutSubviews {
  [super layoutSubviews];
  CGFloat scale = self.window.screen.scale ?: UIScreen.mainScreen.scale;
  CAMetalLayer *layer = (CAMetalLayer *)self.layer;
  layer.contentsScale = scale;
  CGSize size = self.bounds.size;
  layer.drawableSize = CGSizeMake(size.width * scale, size.height * scale);
  bolt_host_resize(_host, size.width, size.height, scale);
  [self sendInsets];
  [self requestFrame];
}

- (void)safeAreaInsetsDidChange {
  [super safeAreaInsetsDidChange];
  [self sendInsets];
}

- (void)keyboardMoves:(NSNotification *)notification {
  double duration = [notification.userInfo[UIKeyboardAnimationDurationUserInfoKey] doubleValue];
  CGRect end = [notification.userInfo[UIKeyboardFrameEndUserInfoKey] CGRectValue];
  CGRect here = [self convertRect:end fromCoordinateSpace:UIScreen.mainScreen.coordinateSpace];
  _keyboardHeight = MAX(0, CGRectGetMaxY(self.bounds) - CGRectGetMinY(here));
  _keyboardMovesUntil = CACurrentMediaTime() + duration + 0.05;
  _keyboardMoving = YES;
  [self requestFrame];
}

- (void)sendInsets {
  UIEdgeInsets safe = self.safeAreaInsets;
  CGFloat keyboard = _keyboardHeight;
  CALayer *tracker = _keyboardTracker.layer.presentationLayer;
  /* While it moves, where it is now; at rest, where it was said to end. */
  if (tracker && CACurrentMediaTime() < _keyboardMovesUntil) {
    keyboard = CGRectGetMaxY(self.bounds) - CGRectGetMinY(tracker.frame);
    if (keyboard <= safe.bottom)
      keyboard = 0;
  }
  bolt_host_set_insets(_host, safe.top, safe.right, safe.bottom, safe.left, keyboard);
}

/* --- the person's settings --- */

- (void)sendTraits {
  BOOL dark = self.traitCollection.userInterfaceStyle == UIUserInterfaceStyleDark;
  UIFontMetrics *metrics = [UIFontMetrics metricsForTextStyle:UIFontTextStyleBody];
  CGFloat scale = [metrics scaledValueForValue:17 compatibleWithTraitCollection:self.traitCollection] / 17;
  bolt_host_set_traits(_host, dark, scale, UIAccessibilityIsReduceMotionEnabled(),
                       UIAccessibilityDarkerSystemColorsEnabled());
}

- (void)traitCollectionDidChange:(UITraitCollection *)previous {
  [super traitCollectionDidChange:previous];
  [self sendTraits];
}

- (void)didMoveToWindow {
  [super didMoveToWindow];
  if (self.window) {
    [self sendTraits];
    [self requestFrame];
  } else {
    [self shareBackGesture];
  }
}

/* --- the application --- */

- (void)entersBackground {
  bolt_host_lifecycle(_host, 1);
  _link.paused = YES;
}

- (void)entersForeground {
  bolt_host_lifecycle(_host, 0);
  [self requestFrame];
}

- (void)memoryWarning {
  bolt_host_lifecycle(_host, 3);
}

/* --- fingers --- */

- (void)touches:(NSSet<UITouch *> *)touches phase:(int)phase {
  for (UITouch *touch in touches) {
    NSValue *key = [NSValue valueWithNonretainedObject:touch];
    NSNumber *number = _fingers[key];
    if (!number) {
      int free = 1;
      while ([_fingers.allValues containsObject:@(free)])
        free++;
      number = _fingers[key] = @(free);
    }
    CGPoint at = [touch locationInView:self];
    int kind = touch.type == UITouchTypePencil            ? 2
               : touch.type == UITouchTypeIndirectPointer ? 1
                                                          : 0;
    float pressure = touch.maximumPossibleForce > 0 ? touch.force / touch.maximumPossibleForce : 0;
    bolt_host_touch(_host, phase, number.intValue, at.x, at.y, kind, pressure);
    if (phase >= 2)
      [_fingers removeObjectForKey:key];
  }
  [self requestFrame];
}

- (void)touchesBegan:(NSSet<UITouch *> *)touches withEvent:(UIEvent *)event {
  [self finishComposing];
  [self touches:touches phase:0];
}
- (void)touchesMoved:(NSSet<UITouch *> *)touches withEvent:(UIEvent *)event {
  [self touches:touches phase:1];
}
- (void)touchesEnded:(NSSet<UITouch *> *)touches withEvent:(UIEvent *)event {
  [self touches:touches phase:2];
}
- (void)touchesCancelled:(NSSet<UITouch *> *)touches withEvent:(UIEvent *)event {
  [self touches:touches phase:3];
}

- (void)goBack:(UIScreenEdgePanGestureRecognizer *)gesture {
  float progress = [gesture translationInView:self].x / MAX(1, self.bounds.size.width);
  switch (gesture.state) {
  case UIGestureRecognizerStateBegan:
    bolt_host_back_gesture(_host, 0, 0, 0);
    break;
  case UIGestureRecognizerStateChanged:
    bolt_host_back_gesture(_host, 1, progress, 0);
    break;
  case UIGestureRecognizerStateEnded:
    bolt_host_back_gesture(_host, progress > 0.3 ? 2 : 3, progress, 0);
    break;
  default:
    bolt_host_back_gesture(_host, 3, progress, 0);
  }
  [self requestFrame];
}

/* --- files --- */

@end

@implementation BoltViewController {
  NSString *_name;
}

- (instancetype)initWithAppName:(NSString *)name {
  if ((self = [super initWithNibName:nil bundle:nil]))
    _name = name;
  return self;
}

- (void)loadView {
  self.view = [[BoltView alloc] initWithAppName:_name];
}

- (BoltView *)boltView {
  return (BoltView *)self.view;
}

/* For a hardware keyboard's keys while nothing takes text. */
- (BOOL)canBecomeFirstResponder {
  return YES;
}

- (void)viewDidAppear:(BOOL)animated {
  [super viewDidAppear:animated];
  [self becomeFirstResponder];
}

@end
