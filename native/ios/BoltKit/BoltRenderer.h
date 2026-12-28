/* The drawing half of bolt_callbacks, with Metal: as src/render/metal/ does it on macOS. */

#import <Metal/Metal.h>
#import <QuartzCore/CAMetalLayer.h>

#include "bolt_mobile.h"

NS_ASSUME_NONNULL_BEGIN

@interface BoltRenderer : NSObject

/* NULL if the device or the shader could not be had. */
- (nullable instancetype)initWithLayer:(CAMetalLayer *)layer;

/* Where the library writes a frame's instances. */
- (void *)instances;

- (void)drawGlyphBitmap:(const uint8_t *)bitmap
                  index:(int)index
                      x:(int)x
                      y:(int)y
                  width:(int)width
                 height:(int)height;
- (void)drawImagePixels:(const uint8_t *)pixels
                  index:(int)index
                      x:(int)x
                      y:(int)y
                  width:(int)width
                 height:(int)height;
/* Wait for the frames being drawn before the textures are written over. */
- (void)waitForFrames;

- (void)beginFrameWidth:(float)width
                 height:(float)height
                  scale:(float)scale
                  clear:(BOOL)clear
                  color:(uint32_t)color;
- (void)drawRunFirst:(int)first
               count:(int)count
                   x:(int)x
                   y:(int)y
               width:(int)width
              height:(int)height
            backdrop:(BOOL)backdrop;
- (void)endFrame:(int)count;

@end

NS_ASSUME_NONNULL_END
