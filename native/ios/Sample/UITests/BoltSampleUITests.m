/* The sample, worked as a person works it, and read as VoiceOver reads it. Run with
 * `native/ios/build.sh test`. The typing test needs the simulator's software keyboard: with
 * I/O > Keyboard > Connect Hardware Keyboard on, there is none. */

#import <XCTest/XCTest.h>

static const NSTimeInterval patience = 20;

@interface BoltSampleUITests : XCTestCase
@end

@implementation BoltSampleUITests

- (void)setUp {
  self.continueAfterFailure = NO;
}

- (XCUIApplication *)open:(NSString *)name {
  XCUIApplication *app = [[XCUIApplication alloc] init];
  app.launchArguments = @[ @"-BoltApp", name, @"-BoltFrames", @"YES" ];
  [app launch];
  return app;
}

- (void)waitFor:(XCUIElement *)element {
  XCTAssertTrue([element waitForExistenceWithTimeout:patience], @"%@", element);
}

- (NSInteger)framesOf:(XCUIApplication *)app {
  XCUIElement *probe = app.otherElements[@"bolt-frames"];
  [self waitFor:probe];
  return [probe.value integerValue];
}

- (void)pause:(NSTimeInterval)seconds {
  [NSThread sleepForTimeInterval:seconds];
}

/* The darkest and the lightest of the pixels where `element` is, as they are on the screen: 0 to
 * 255 each. */
- (void)shadesOf:(XCUIElement *)element
              in:(XCUIApplication *)app
         darkest:(int *)darkest
        lightest:(int *)lightest {
  UIImage *screen = XCUIScreen.mainScreen.screenshot.image;
  CGFloat scale = CGImageGetWidth(screen.CGImage) / CGRectGetWidth(app.frame);
  CGRect frame = element.frame;
  CGRect pixels = CGRectMake(frame.origin.x * scale, frame.origin.y * scale,
                             frame.size.width * scale, frame.size.height * scale);
  CGImageRef part = CGImageCreateWithImageInRect(screen.CGImage, CGRectIntegral(pixels));
  size_t width = CGImageGetWidth(part), height = CGImageGetHeight(part);
  NSMutableData *gray = [NSMutableData dataWithLength:width * height];
  CGColorSpaceRef space = CGColorSpaceCreateDeviceGray();
  CGContextRef context = CGBitmapContextCreate(gray.mutableBytes, width, height, 8, width, space,
                                               (CGBitmapInfo)kCGImageAlphaNone);
  CGContextDrawImage(context, CGRectMake(0, 0, width, height), part);
  CGContextRelease(context);
  CGColorSpaceRelease(space);
  CGImageRelease(part);
  const uint8_t *bytes = gray.bytes;
  *darkest = 255;
  *lightest = 0;
  for (size_t i = 0; i < width * height; i++) {
    *darkest = MIN(*darkest, bytes[i]);
    *lightest = MAX(*lightest, bytes[i]);
  }
}

- (void)testDrawsAndAnswersATap {
  XCUIApplication *app = [self open:@"counter"];
  [self waitFor:app.buttons[@"Count"]];
  [self waitFor:app.staticTexts[@"0"]];
  /* Dark letters on a light face. */
  [self pause:1];
  int darkest, lightest;
  [self shadesOf:app.buttons[@"Count"] in:app darkest:&darkest lightest:&lightest];
  XCTAssertLessThan(darkest, 60, @"the button has no dark letters");
  XCTAssertGreaterThan(lightest, 180, @"the button has no light face");
  [app.buttons[@"Count"] tap];
  [self waitFor:app.staticTexts[@"1"]];
}

- (void)testRestsWhenNothingChanges {
  XCUIApplication *app = [self open:@"counter"];
  [self waitFor:app.buttons[@"Count"]];
  [self pause:2];
  NSInteger before = [self framesOf:app];
  XCTAssertGreaterThan(before, 0);
  [self pause:2];
  XCTAssertEqual([self framesOf:app], before, @"frames are made though nothing changes");
  [app.buttons[@"Count"] tap];
  [self pause:2];
  NSInteger after = [self framesOf:app];
  XCTAssertGreaterThan(after, before, @"a tap made no frame");
  [self pause:2];
  XCTAssertEqual([self framesOf:app], after, @"frames are made though nothing changes");
}

- (void)testReadsWhatIsChecked {
  XCUIApplication *app = [self open:@"todo"];
  XCUIElement *first = app.buttons[@"Read the README"];
  XCUIElement *second = app.buttons[@"Open a window from the REPL"];
  [self waitFor:first];
  [self waitFor:app.staticTexts[@"2 left"]];
  XCTAssertEqualObjects(first.value, @"1");
  XCTAssertTrue(first.isSelected);
  XCTAssertEqualObjects(second.value, @"0");
  XCTAssertFalse(second.isSelected);
  [second tap];
  [self waitFor:app.staticTexts[@"1 left"]];
  XCTAssertEqualObjects(second.value, @"1");
}

- (void)testScrollsOnAfterAFlick {
  XCUIApplication *app = [self open:@"gallery"];
  XCUIElement *button = app.buttons[@"Press me"];
  [self waitFor:button];
  CGFloat before = CGRectGetMinY(button.frame);
  CGFloat travel = 80;
  XCUICoordinate *from = [app coordinateWithNormalizedOffset:CGVectorMake(0.45, 0.8)];
  [from pressForDuration:0.01
      thenDragToCoordinate:[from coordinateWithOffset:CGVectorMake(0, -travel)]
              withVelocity:XCUIGestureVelocityFast
       thenHoldForDuration:0];
  [self pause:3];
  CGFloat moved = button.exists ? before - CGRectGetMinY(button.frame) : before;
  XCTAssertGreaterThan(moved, travel + 40, @"the page stopped with the finger");
}

/* Text is composed by the Japanese keyboard where the simulator has it up, and typed on a Latin
 * one where not. */
- (void)testTypesOnTheSoftwareKeyboard {
  XCUIApplication *app = [self open:@"todo"];
  XCUIElement *field = [app descendantsMatchingType:XCUIElementTypeAny][@"draft"];
  [self waitFor:field];
  [field tap];
  XCTAssertTrue([app.keyboards.firstMatch waitForExistenceWithTimeout:patience],
                @"no software keyboard");
  NSString *typed;
  if (app.keys[@"か"].exists) {
    [app.keys[@"か"] tap];
    [app.keys[@"な"] tap];
    /* Still composing as Add is pressed, which is to have what is on the screen. */
    typed = @"かな";
  } else {
    [app.keys[@"H"] tap];
    [app.keys[@"i"] tap];
    typed = @"Hi";
  }
  [app.buttons[@"Add"] tap];
  [self waitFor:app.buttons[typed]];
  [self waitFor:app.staticTexts[@"3 left"]];
}

- (void)testClosesAViewThatNothingHoldsAnyMore {
  XCUIApplication *app = [[XCUIApplication alloc] init];
  app.launchArguments = @[ @"-BoltApp", @"counter", @"-BoltReplaceWith", @"todo" ];
  [app launch];
  [self waitFor:app.buttons[@"Read the README"]];
}

- (void)testReadsWhatSaysNothingYet {
  XCUIApplication *app = [self open:@"access"];
  [self waitFor:[app descendantsMatchingType:XCUIElementTypeAny][@"notes"]];
  /* A button that opens a menu is a button. */
  [self waitFor:app.buttons[@"actions"]];
}

/* What the app says came back from the last of the system's panels. */
- (void)waitForAnswer:(NSString *)answer in:(XCUIApplication *)app {
  XCUIElement *label = app.staticTexts[@"answer"];
  [self waitFor:label];
  NSPredicate *says = [NSPredicate predicateWithFormat:@"label CONTAINS %@", answer];
  XCTNSPredicateExpectation *told = [[XCTNSPredicateExpectation alloc] initWithPredicate:says
                                                                                  object:label];
  XCTAssertEqual([XCTWaiter waitForExpectations:@[ told ] timeout:patience],
                 XCTWaiterResultCompleted, @"%@, not %@", label.label, answer);
}

- (void)testAnswersFromTheAlertAndTheDatePicker {
  XCUIApplication *app = [self open:@"panels"];
  [self waitFor:app.buttons[@"alert-button"]];

  [app.buttons[@"alert-button"] tap];
  XCUIElement *alert = app.alerts[@"Delete it?"];
  [self waitFor:alert];
  XCTAssertTrue(alert.staticTexts[@"It is gone for good."].exists);
  [alert.buttons[@"Delete"] tap];
  [self waitForAnswer:@"Delete" in:app];

  /* Done answers with the date it was opened on. */
  [app.buttons[@"date-button"] tap];
  XCUIElement *bar = app.navigationBars.firstMatch;
  [self waitFor:bar];
  [self waitFor:app.datePickers.firstMatch];
  [[bar.buttons elementBoundByIndex:bar.buttons.count - 1] tap];
  [self waitForAnswer:@"2026-12-29" in:app];

  /* Swiped away, it has answered too, and can be asked for again. */
  [app.buttons[@"alert-button"] tap];
  [self waitFor:alert];
  [alert.buttons[@"Keep"] tap];
  [self waitForAnswer:@"Keep" in:app];
  [app.buttons[@"date-button"] tap];
  [self waitFor:bar];
  [[bar coordinateWithNormalizedOffset:CGVectorMake(0.5, 0.5)]
      pressForDuration:0.05
      thenDragToCoordinate:[app coordinateWithNormalizedOffset:CGVectorMake(0.5, 0.95)]];
  XCTAssertTrue([bar waitForNonExistenceWithTimeout:patience]);
  [self pause:1];
  [app.buttons[@"date-button"] tap];
  [self waitFor:bar];
  [[bar.buttons elementBoundByIndex:bar.buttons.count - 1] tap];
  [self waitForAnswer:@"2026-12-29" in:app];
}

/* The person picks a picture, and the app is given a copy it can read. */
- (void)testAnswersFromThePhotoPicker {
  XCUIApplication *app = [self open:@"panels"];
  [self waitFor:app.buttons[@"photo-button"]];
  [app.buttons[@"photo-button"] tap];
  /* The pictures in the grid, not the icons above it. */
  XCUIElement *picture = [app.images matchingIdentifier:@"PXGGridLayout-Info"].firstMatch;
  [self waitFor:picture];
  [self pause:1];
  /* The picker is another process's view, which XCUITest does not take to be hittable. */
  [[picture coordinateWithNormalizedOffset:CGVectorMake(0.5, 0.5)] tap];
  [self waitForAnswer:@"/chosen/" in:app];
}

/* The share sheet, and the sheet for signing in on the web, which the person turns down. */
- (void)testShowsTheShareAndSignInSheets {
  XCUIApplication *app = [self open:@"panels"];
  [self waitFor:app.buttons[@"share-button"]];
  [app.buttons[@"share-button"] tap];
  XCUIElement *sheet = app.otherElements[@"ActivityListView"];
  [self waitFor:sheet];
  [self waitForAnswer:@"shared" in:app];

  app = [self open:@"panels"];
  [self waitFor:app.buttons[@"web-button"]];
  XCUIApplication *system =
      [[XCUIApplication alloc] initWithBundleIdentifier:@"com.apple.springboard"];
  for (int i = 0; i < 2; i++) {
    /* The system asks first; turned down, the panel has answered and can be asked for again. */
    [app.buttons[@"web-button"] tap];
    XCUIElement *cancel = [system.alerts.firstMatch.buttons
        matchingPredicate:[NSPredicate predicateWithFormat:@"label IN {'Cancel', 'キャンセル'}"]]
        .firstMatch;
    [self waitFor:cancel];
    [self pause:1]; /* a tap while the alert is still arriving is lost */
    [cancel tap];
    XCTAssertTrue([cancel waitForNonExistenceWithTimeout:patience]);
    [self pause:1];
  }
}

/* Code put where the app looks is taken up while it runs, and the count is where it was. */
- (void)testTakesUpNewCodeWithItsStateKept {
  [self takesUpNewCodeLaunchedWith:@[]];
}

/* The same in an app that is pushed onto a navigation controller, as the sample's list opens one. */
- (void)testTakesUpNewCodeInAnAppOpenedByNavigation {
  [self takesUpNewCodeLaunchedWith:@[ @"-BoltInNavigation", @"YES" ]];
}

- (void)takesUpNewCodeLaunchedWith:(NSArray<NSString *> *)arguments {
  NSString *folder = [NSTemporaryDirectory() stringByAppendingPathComponent:NSUUID.UUID.UUIDString];
  XCUIApplication *app = [[XCUIApplication alloc] init];
  app.launchArguments = [@[ @"-BoltApp", @"counter", @"-BoltReload", folder ]
      arrayByAddingObjectsFromArray:arguments];
  [app launch];
  [self waitFor:app.buttons[@"count-button"]];
  [app.buttons[@"count-button"] tap];
  [self waitFor:app.staticTexts[@"1"]];
  NSString *code =
      @"(in-package #:almighty-bolt-examples/counter)\n"
       "(defun make-counter ()\n"
       "  (bolt:session-let ((count 0))\n"
       "    (lambda ()\n"
       "      (bolt:safe-area ()\n"
       "        (bolt:row ()\n"
       "          (bolt:label (format nil \"~d so far\" count) :id :count)\n"
       "          (when (bolt:button \"Count\" :id :count-button)\n"
       "            (incf count)))))))\n"
       "(almighty-bolt/mobile/c-api:register-app \"counter\" 'make-counter)\n";
  NSError *error = nil;
  XCTAssertTrue([code writeToFile:[folder stringByAppendingPathComponent:@"counter.lisp"]
                       atomically:YES
                         encoding:NSUTF8StringEncoding
                            error:&error],
                @"%@", error);
  [self waitFor:app.staticTexts[@"1 so far"]];
  [app.buttons[@"count-button"] tap];
  [self waitFor:app.staticTexts[@"2 so far"]];
}

/* A swipe from the left edge. It begins at the very edge: a synthesized drag from further in, even
 * a few points, is not taken by UIKit as coming from the edge. */
- (void)swipeBack:(XCUIApplication *)app {
  XCUICoordinate *edge = [app coordinateWithNormalizedOffset:CGVectorMake(0.0, 0.6)];
  XCUICoordinate *across = [app coordinateWithNormalizedOffset:CGVectorMake(0.9, 0.6)];
  /* About half a second across; UIKit does not take a quicker drag from the edge for its own. */
  [edge pressForDuration:0.05
      thenDragToCoordinate:across
              withVelocity:700
       thenHoldForDuration:0];
}

/* In a navigation controller: from a screen of the app's, the swipe is the app's and goes back
 * there; from its first screen it is UIKit's and leaves the app. */
- (void)testSharesTheBackSwipeWithUIKit {
  XCUIApplication *app = [[XCUIApplication alloc] init];
  app.launchArguments = @[ @"-BoltApp", @"tabs", @"-BoltInNavigation", @"YES" ];
  [app launch];
  [self waitFor:app.buttons[@"Place 1"]];
  [app.buttons[@"Place 1"] tap];
  NSString *hint = @"Go back from the left edge, or with the button.";
  [self waitFor:app.staticTexts[hint]];
  [self pause:1];
  [self swipeBack:app];
  [self waitFor:app.buttons[@"Place 1"]];
  XCTAssertFalse(app.staticTexts[hint].exists);
  XCTAssertFalse(app.tables.element.exists, @"UIKit went back too");
  [self pause:1];
  [self swipeBack:app];
  [self waitFor:app.tables.element];
}

@end
