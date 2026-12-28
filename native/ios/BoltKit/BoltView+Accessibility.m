/* What VoiceOver reads, and UI tests: an element for each thing the library says is on the screen.
 * The library is asked only when the system asks, and tells when the answer has changed. */

#import "BoltViewPrivate.h"

@interface BoltElement : UIAccessibilityElement
@property(nonatomic) int node;
@property(nonatomic, weak) BoltView *view;
@end

@implementation BoltElement
- (BOOL)perform:(int)action {
  int done = bolt_a11y_perform(self.view.host, self.node, action, "");
  [self.view requestFrame];
  return done != 0;
}
- (BOOL)accessibilityActivate {
  return [self perform:0];
}
- (void)accessibilityIncrement {
  [self perform:4];
}
- (void)accessibilityDecrement {
  [self perform:5];
}
@end

@implementation BoltView (Accessibility)

- (BOOL)isAccessibilityElement {
  return NO;
}

- (NSArray *)accessibilityElements {
  if (self.elements)
    return self.elements;
  int count = bolt_a11y_sync(self.host);
  NSMutableArray *elements = [NSMutableArray array];
  for (int i = 0; i < count; i++) {
    bolt_a11y_node node;
    if (!bolt_a11y_item(self.host, i, &node))
      continue;
    NSString *role = @(node.role), *label = @(node.label), *value = @(node.value);
    /* What holds others and says nothing is not read itself. */
    if (!label.length && !value.length &&
        ![@[ @"text-field", @"text-area", @"combo-box", @"button" ] containsObject:role])
      continue;
    BoltElement *element = [[BoltElement alloc] initWithAccessibilityContainer:self];
    element.node = node.id;
    element.view = self;
    /* The widget's :id, for UI tests; its kind where it has none. */
    NSString *identifier = @(node.identifier);
    element.accessibilityIdentifier = identifier.length ? identifier : role;
    element.accessibilityFrameInContainerSpace =
        CGRectMake(node.x, node.y, node.width, node.height);
    BOOL isText = [role isEqualToString:@"static-text"];
    element.accessibilityLabel = isText && !label.length ? value : label;
    element.accessibilityValue = isText && !label.length ? nil : (value.length ? value : nil);
    UIAccessibilityTraits traits = UIAccessibilityTraitNone;
    if (isText)
      traits |= UIAccessibilityTraitStaticText;
    if ([role isEqualToString:@"button"] || [role isEqualToString:@"checkbox"] ||
        [role isEqualToString:@"radio-button"] || [role isEqualToString:@"menu-item"] ||
        [role isEqualToString:@"tab"] || [role isEqualToString:@"pop-up-button"] ||
        [role isEqualToString:@"menu-button"])
      traits |= UIAccessibilityTraitButton;
    if ([role isEqualToString:@"image"])
      traits |= UIAccessibilityTraitImage;
    if ([role isEqualToString:@"slider"])
      traits |= UIAccessibilityTraitAdjustable;
    if (!(node.flags & 1))
      traits |= UIAccessibilityTraitNotEnabled;
    if ((node.flags & 4) ||
        (([role isEqualToString:@"checkbox"] || [role isEqualToString:@"radio-button"]) &&
         [value isEqualToString:@"1"]))
      traits |= UIAccessibilityTraitSelected;
    if (node.flags & 32)
      traits |= UIAccessibilityTraitUpdatesFrequently;
    element.accessibilityTraits = traits;
    [elements addObject:element];
  }
  self.elements = elements;
  return elements;
}

@end
