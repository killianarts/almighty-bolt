/* The software keyboard and input methods (UITextInput), and a hardware keyboard's keys.
 *
 * The library holds the text. What is here is the copy it last gave (BoltInput), changed as soon as
 * something is typed so that the keyboard sees it at once, and what an input method is composing,
 * which the library draws and does not hold until it is committed. A change names the revision of
 * the copy it was made against, and the library drops one that is stale. Positions are offsets in
 * UTF-16 units into the text with what is composed spliced in where the selection is. */

#import <objc/runtime.h>

#import "BoltViewPrivate.h"

@interface BoltPosition : UITextPosition
@property(nonatomic) NSInteger offset;
@end
@implementation BoltPosition
+ (instancetype)at:(NSInteger)offset {
  BoltPosition *position = [BoltPosition new];
  position.offset = offset;
  return position;
}
@end

@interface BoltRange : UITextRange
@property(nonatomic) NSRange range;
@end
@implementation BoltRange
+ (instancetype)of:(NSRange)range {
  BoltRange *result = [BoltRange new];
  result.range = range;
  return result;
}
- (UITextPosition *)start {
  return [BoltPosition at:self.range.location];
}
- (UITextPosition *)end {
  return [BoltPosition at:NSMaxRange(self.range)];
}
- (BOOL)isEmpty {
  return self.range.length == 0;
}
@end

static NSInteger offsetOf(UITextPosition *position) {
  return ((BoltPosition *)position).offset;
}

@implementation BoltView (TextInput)

/* What the keyboard is shown: the text, with what is composed in the selection's place. */
- (NSString *)document {
  BoltInput *input = self.input;
  if (!input)
    return @"";
  if (!input.marked)
    return input.text;
  return [input.text stringByReplacingCharactersInRange:input.selection withString:input.marked];
}

- (void)takeTextInput:(const bolt_text_input *)given {
  if (!given) {
    if (self.input) {
      self.input = nil;
      if (self.isFirstResponder) {
        [self resignFirstResponder];
        [self.window.rootViewController becomeFirstResponder];
      }
    }
    return;
  }
  BoltInput *input = self.input ?: [BoltInput new];
  NSString *text = @(given->text) ?: @"";
  NSRange selection = NSMakeRange(MIN(given->selection_start, given->selection_end),
                                  abs(given->selection_end - given->selection_start));
  BOOL changedText = ![input.text isEqualToString:text];
  BOOL changedSelection = !NSEqualRanges(input.selection, selection);
  BOOL changedKind = input.keyboard != given->keyboard || input.returnKey != given->return_key ||
                     input.secure != given->secure || input.autocorrect != given->autocorrect;
  BOOL fresh = !self.input;
  /* While an input method composes, the library still holds what was there before. */
  BOOL tell = !fresh && !input.marked;
  if (tell && changedText)
    [self.inputDelegate textWillChange:self];
  if (tell && changedSelection)
    [self.inputDelegate selectionWillChange:self];
  input.text = text;
  input.selection = selection;
  input.revision = given->revision;
  input.keyboard = given->keyboard;
  input.returnKey = given->return_key;
  input.secure = given->secure != 0;
  input.autocorrect = given->autocorrect != 0;
  input.caret = CGRectMake(given->caret_x, given->caret_y, given->caret_width, given->caret_height);
  self.input = input;
  if (tell && changedSelection)
    [self.inputDelegate selectionDidChange:self];
  if (tell && changedText)
    [self.inputDelegate textDidChange:self];
  if (!self.isFirstResponder)
    [self becomeFirstResponder];
  else if (changedKind)
    [self reloadInputViews];
}

- (BOOL)canBecomeFirstResponder {
  return self.input != nil;
}

/* --- the kind of keyboard --- */

- (UIKeyboardType)keyboardType {
  static const UIKeyboardType types[] = {UIKeyboardTypeDefault,  UIKeyboardTypeEmailAddress,
                                         UIKeyboardTypeNumberPad, UIKeyboardTypePhonePad,
                                         UIKeyboardTypeURL,       UIKeyboardTypeDecimalPad};
  return types[self.input.keyboard];
}

- (UIReturnKeyType)returnKeyType {
  static const UIReturnKeyType types[] = {UIReturnKeyDefault, UIReturnKeyDone,   UIReturnKeyGo,
                                          UIReturnKeyNext,    UIReturnKeySearch, UIReturnKeySend};
  return types[self.input.returnKey];
}

- (BOOL)isSecureTextEntry {
  return self.input.secure;
}

- (UITextAutocorrectionType)autocorrectionType {
  return self.input.autocorrect ? UITextAutocorrectionTypeDefault : UITextAutocorrectionTypeNo;
}

- (UITextAutocapitalizationType)autocapitalizationType {
  return self.input.keyboard == 1 || self.input.keyboard == 4 || self.input.secure
             ? UITextAutocapitalizationTypeNone
             : UITextAutocapitalizationTypeSentences;
}

/* --- typing --- */

- (void)edit:(NSRange)range with:(NSString *)string {
  BoltInput *input = self.input;
  NSUInteger after = range.location + string.length;
  bolt_host_text_edit(self.host, input.revision, (int)range.location, (int)NSMaxRange(range),
                      string.UTF8String, (int)after, (int)after);
  input.text = [input.text stringByReplacingCharactersInRange:range withString:string];
  input.selection = NSMakeRange(after, 0);
  [self requestFrame];
}

- (void)sendKey:(uint32_t)key modifiers:(int)modifiers {
  bolt_host_key(self.host, 1, key, modifiers);
  bolt_host_key(self.host, 0, key, modifiers);
  [self requestFrame];
}

/* Put what is composed in the text, as `string`. */
- (void)commit:(NSString *)string {
  BoltInput *input = self.input;
  bolt_host_composition(self.host, 1, string.UTF8String, (int)string.length, 0);
  input.text = [input.text stringByReplacingCharactersInRange:input.selection withString:string];
  input.selection = NSMakeRange(input.selection.location + string.length, 0);
  input.marked = nil;
  [self requestFrame];
}

/* A finger is going down: what is composed is put in the text first, so that it is there for
 * whatever is pressed. */
- (void)finishComposing {
  if (!self.input.marked)
    return;
  [self.inputDelegate textWillChange:self];
  [self commit:self.input.marked];
  [self.inputDelegate textDidChange:self];
}

- (BOOL)hasText {
  return self.document.length > 0;
}

- (void)insertText:(NSString *)text {
  if (!self.input)
    return;
  if ([text isEqualToString:@"\n"]) {
    if (self.input.marked)
      [self commit:self.input.marked];
    [self sendKey:13 modifiers:0];
  } else if (self.input.marked) {
    [self commit:text];
  } else {
    [self edit:self.input.selection with:text];
  }
}

- (void)deleteBackward {
  BoltInput *input = self.input;
  if (!input)
    return;
  if (input.marked) {
    NSString *marked = input.marked;
    NSRange last = marked.length
                       ? [marked rangeOfComposedCharacterSequenceAtIndex:marked.length - 1]
                       : NSMakeRange(0, 0);
    NSString *shorter = [marked substringToIndex:last.location];
    [self setMarkedText:shorter selectedRange:NSMakeRange(shorter.length, 0)];
    return;
  }
  NSRange range = input.selection;
  if (range.length == 0) {
    if (range.location == 0 || range.location > input.text.length) {
      [self sendKey:8 modifiers:0];
      return;
    }
    range = [input.text rangeOfComposedCharacterSequenceAtIndex:range.location - 1];
  }
  [self edit:range with:@""];
}

- (void)replaceRange:(UITextRange *)range withText:(NSString *)text {
  if (self.input.marked)
    [self commit:self.input.marked];
  NSRange given = ((BoltRange *)range).range;
  given.location = MIN(given.location, self.input.text.length);
  given.length = MIN(given.length, self.input.text.length - given.location);
  [self edit:given with:text];
}

/* --- composing --- */

- (void)setMarkedText:(NSString *)markedText selectedRange:(NSRange)selectedRange {
  BoltInput *input = self.input;
  if (!input)
    return;
  NSString *marked = markedText ?: @"";
  if (!input.marked && input.selection.length) {
    /* What is composed takes the place of the selection, which the library removes too. */
    input.text = [input.text stringByReplacingCharactersInRange:input.selection withString:@""];
    input.selection = NSMakeRange(input.selection.location, 0);
  }
  input.marked = marked.length ? marked : nil;
  input.markedSelection = selectedRange;
  bolt_host_composition(self.host, 0, marked.UTF8String, (int)selectedRange.location,
                        (int)selectedRange.length);
  [self requestFrame];
}

- (void)unmarkText {
  if (self.input.marked)
    [self commit:self.input.marked];
}

- (UITextRange *)markedTextRange {
  BoltInput *input = self.input;
  return input.marked
             ? [BoltRange of:NSMakeRange(input.selection.location, input.marked.length)]
             : nil;
}

- (NSDictionary *)markedTextStyle {
  return nil;
}
- (void)setMarkedTextStyle:(NSDictionary *)style {
}

/* --- the text, as the keyboard reads it --- */

- (UITextRange *)selectedTextRange {
  BoltInput *input = self.input;
  if (!input)
    return nil;
  if (input.marked)
    return [BoltRange of:NSMakeRange(input.selection.location + input.markedSelection.location,
                                     input.markedSelection.length)];
  return [BoltRange of:input.selection];
}

- (void)setSelectedTextRange:(UITextRange *)range {
  BoltInput *input = self.input;
  if (!input || input.marked || !range)
    return;
  NSRange given = ((BoltRange *)range).range;
  if (NSMaxRange(given) > input.text.length || NSEqualRanges(given, input.selection))
    return;
  bolt_host_text_edit(self.host, input.revision, (int)given.location, (int)given.location, "",
                      (int)given.location, (int)NSMaxRange(given));
  input.selection = given;
  [self requestFrame];
}

- (NSString *)textInRange:(UITextRange *)range {
  NSString *document = self.document;
  NSRange given = ((BoltRange *)range).range;
  if (NSMaxRange(given) > document.length)
    return @"";
  return [document substringWithRange:given];
}

- (UITextPosition *)beginningOfDocument {
  return [BoltPosition at:0];
}
- (UITextPosition *)endOfDocument {
  return [BoltPosition at:self.document.length];
}

- (UITextRange *)textRangeFromPosition:(UITextPosition *)from toPosition:(UITextPosition *)to {
  NSInteger a = offsetOf(from), b = offsetOf(to);
  return [BoltRange of:NSMakeRange(MIN(a, b), labs(b - a))];
}

- (UITextPosition *)positionFromPosition:(UITextPosition *)position offset:(NSInteger)offset {
  NSInteger to = offsetOf(position) + offset;
  return to < 0 || to > (NSInteger)self.document.length ? nil : [BoltPosition at:to];
}

- (UITextPosition *)positionFromPosition:(UITextPosition *)position
                             inDirection:(UITextLayoutDirection)direction
                                  offset:(NSInteger)offset {
  BOOL back = direction == UITextLayoutDirectionLeft || direction == UITextLayoutDirectionUp;
  return [self positionFromPosition:position offset:back ? -offset : offset];
}

- (NSComparisonResult)comparePosition:(UITextPosition *)a toPosition:(UITextPosition *)b {
  NSInteger x = offsetOf(a), y = offsetOf(b);
  return x < y ? NSOrderedAscending : x > y ? NSOrderedDescending : NSOrderedSame;
}

- (NSInteger)offsetFromPosition:(UITextPosition *)from toPosition:(UITextPosition *)to {
  return offsetOf(to) - offsetOf(from);
}

- (UITextPosition *)positionWithinRange:(UITextRange *)range
                    farthestInDirection:(UITextLayoutDirection)direction {
  return direction == UITextLayoutDirectionLeft || direction == UITextLayoutDirectionUp
             ? range.start
             : range.end;
}

- (UITextRange *)characterRangeByExtendingPosition:(UITextPosition *)position
                                       inDirection:(UITextLayoutDirection)direction {
  NSInteger at = offsetOf(position);
  BOOL back = direction == UITextLayoutDirectionLeft || direction == UITextLayoutDirectionUp;
  return [BoltRange of:back ? NSMakeRange(0, at) : NSMakeRange(at, self.document.length - at)];
}

- (NSWritingDirection)baseWritingDirectionForPosition:(UITextPosition *)position
                                          inDirection:(UITextStorageDirection)direction {
  return NSWritingDirectionNatural;
}
- (void)setBaseWritingDirection:(NSWritingDirection)direction forRange:(UITextRange *)range {
}

/* The library knows where the caret is, and not yet where each character is. */
- (CGRect)firstRectForRange:(UITextRange *)range {
  return self.input.caret;
}
- (CGRect)caretRectForPosition:(UITextPosition *)position {
  return self.input.caret;
}
- (NSArray<UITextSelectionRect *> *)selectionRectsForRange:(UITextRange *)range {
  return @[];
}
- (UITextPosition *)closestPositionToPoint:(CGPoint)point {
  return [BoltPosition at:NSMaxRange(self.input.selection)];
}
- (UITextPosition *)closestPositionToPoint:(CGPoint)point withinRange:(UITextRange *)range {
  return range.end;
}
- (UITextRange *)characterRangeAtPoint:(CGPoint)point {
  return nil;
}

- (id<UITextInputTokenizer>)tokenizer {
  return [[UITextInputStringTokenizer alloc] initWithTextInput:self];
}

- (id<UITextInputDelegate>)inputDelegate {
  return objc_getAssociatedObject(self, @selector(inputDelegate));
}
- (void)setInputDelegate:(id<UITextInputDelegate>)delegate {
  objc_setAssociatedObject(self, @selector(inputDelegate), delegate, OBJC_ASSOCIATION_ASSIGN);
}

/* --- a hardware keyboard --- */

/* The library's name for a key that types nothing, or for a chord: AppKit's code points
 * (src/event.lisp). 0 for a key that the input system is to make text of. */
static uint32_t keyFor(UIKey *key, int modifiers, BOOL typing) {
  switch (key.keyCode) {
  case UIKeyboardHIDUsageKeyboardUpArrow: return 0xF700;
  case UIKeyboardHIDUsageKeyboardDownArrow: return 0xF701;
  case UIKeyboardHIDUsageKeyboardLeftArrow: return 0xF702;
  case UIKeyboardHIDUsageKeyboardRightArrow: return 0xF703;
  case UIKeyboardHIDUsageKeyboardDeleteForward: return 0xF728;
  case UIKeyboardHIDUsageKeyboardHome: return 0xF729;
  case UIKeyboardHIDUsageKeyboardEnd: return 0xF72B;
  case UIKeyboardHIDUsageKeyboardPageUp: return 0xF72C;
  case UIKeyboardHIDUsageKeyboardPageDown: return 0xF72D;
  case UIKeyboardHIDUsageKeyboardEscape: return 27;
  case UIKeyboardHIDUsageKeyboardTab: return 9;
  case UIKeyboardHIDUsageKeyboardReturnOrEnter: return typing ? 0 : 13;
  case UIKeyboardHIDUsageKeyboardDeleteOrBackspace: return typing ? 0 : 8;
  default: break;
  }
  NSString *characters = key.charactersIgnoringModifiers;
  /* 2 control, 8 super: with either, a letter is a shortcut and types nothing. */
  if (characters.length == 1 && ((modifiers & (2 | 8)) || !typing))
    return [characters characterAtIndex:0];
  return 0;
}

- (NSSet<UIPress *> *)presses:(NSSet<UIPress *> *)presses down:(BOOL)down {
  NSMutableSet *others = [NSMutableSet set];
  for (UIPress *press in presses) {
    UIKey *key = press.key;
    int modifiers = 0;
    if (key.modifierFlags & UIKeyModifierShift)
      modifiers |= 1;
    if (key.modifierFlags & UIKeyModifierControl)
      modifiers |= 2;
    if (key.modifierFlags & UIKeyModifierAlternate)
      modifiers |= 4;
    if (key.modifierFlags & UIKeyModifierCommand)
      modifiers |= 8;
    uint32_t code = key ? keyFor(key, modifiers, self.input != nil) : 0;
    if (code) {
      bolt_host_key(self.host, down, code, modifiers);
      [self requestFrame];
    } else {
      [others addObject:press];
    }
  }
  return others;
}

- (void)pressesBegan:(NSSet<UIPress *> *)presses withEvent:(UIPressesEvent *)event {
  NSSet *others = [self presses:presses down:YES];
  if (others.count)
    [super pressesBegan:others withEvent:event];
}

- (void)pressesEnded:(NSSet<UIPress *> *)presses withEvent:(UIPressesEvent *)event {
  NSSet *others = [self presses:presses down:NO];
  if (others.count)
    [super pressesEnded:others withEvent:event];
}

@end
