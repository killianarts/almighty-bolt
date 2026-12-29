/* The text half of bolt_callbacks, with Core Text: as src/text/ does it on macOS. */

#import <CoreText/CoreText.h>
#import <UIKit/UIKit.h>

#include "bolt_mobile.h"

NS_ASSUME_NONNULL_BEGIN

@interface BoltText : NSObject

/* Make the fonts in the file at `path` ones that openFontNamed: finds; their families, a line each,
 * or NULL. */
- (const char *)registerFontFile:(const char *)path;
- (int)openFontNamed:(const char *)name size:(float)size weight:(int)weight tracking:(float)tracking;
- (void)metricsOfFont:(int)font ascent:(float *)ascent descent:(float *)descent;
/* The line, whose arrays last until the next call. */
- (const bolt_line *)shape:(const char *)string font:(int)font;
- (int)lineBreakIn:(const char *)string font:(int)font start:(int)start width:(float)width;
- (void)boundsOfGlyph:(int)glyph
                 font:(int)font
                scale:(float)scale
                width:(int *)width
               height:(int *)height
             bearingX:(int *)bearingX
             bearingY:(int *)bearingY;
/* The coverage of the glyph, width bytes a row from the top, in a buffer that lasts until the next
 * call. */
- (const uint8_t *)rasterizeGlyph:(int)glyph
                             font:(int)font
                            scale:(float)scale
                            width:(int)width
                           height:(int)height;

@end

NS_ASSUME_NONNULL_END
