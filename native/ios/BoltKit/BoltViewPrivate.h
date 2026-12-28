#import "BoltRenderer.h"
#import "BoltText.h"
#import "BoltView.h"

#include "bolt_mobile.h"

NS_ASSUME_NONNULL_BEGIN

/* What the library last said the software keyboard is to know, and what an input method is
 * composing, which the library draws but does not hold until it is committed. */
@interface BoltInput : NSObject
@property(nonatomic) NSString *text;
@property(nonatomic) NSRange selection; /* in `text`, in UTF-16 units */
@property(nonatomic, nullable) NSString *marked;
@property(nonatomic) NSRange markedSelection; /* in `marked` */
@property(nonatomic) int revision;
@property(nonatomic) int keyboard, returnKey;
@property(nonatomic) BOOL secure, autocorrect;
@property(nonatomic) CGRect caret;
@end

@interface BoltView ()
@property(nonatomic) bolt_host host;
@property(nonatomic) BoltText *text;
@property(nonatomic, nullable) BoltRenderer *renderer;
/* Present while something takes text. */
@property(nonatomic, nullable) BoltInput *input;
/* UITextInput's: the system's, which may go before the view does. */
@property(nonatomic, weak, nullable) id<UITextInputDelegate> inputDelegate;
/* The elements VoiceOver was last given, or nil if the screen has changed since. */
@property(nonatomic, nullable) NSArray *elements;
/* The system's panels that are up and not yet answered, by their tokens. */
@property(nonatomic, readonly) NSMutableDictionary<NSNumber *, id> *panels;
- (void)requestFrame;
@end

@interface BoltView (Panels)
- (void)answer:(int)token with:(nullable NSString *)answer;
- (void)abandonPanels;
- (void)chooseFile:(int)token save:(BOOL)save types:(NSString *)types name:(NSString *)name;
- (void)choosePhoto:(int)token;
- (void)shareText:(NSString *)text url:(NSString *)url;
- (void)alert:(int)token
          title:(NSString *)title
        message:(NSString *)message
        buttons:(NSArray<NSString *> *)buttons
    destructive:(int)destructive;
- (void)pickDate:(int)token year:(int)year month:(int)month day:(int)day;
- (void)webSignIn:(int)token url:(NSString *)url scheme:(NSString *)scheme;
@end

@interface BoltView (TextInput) <UITextInput>
/* Show, change or hide the keyboard; NULL hides it. */
- (void)takeTextInput:(nullable const bolt_text_input *)input;
- (void)finishComposing;
@end

NS_ASSUME_NONNULL_END
