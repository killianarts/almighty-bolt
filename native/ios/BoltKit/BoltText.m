#import "BoltText.h"

/* Empty pixels kept round a glyph, as +glyph-padding+ in src/text/common.lisp. */
static const int padding = 2;
/* How many lines are kept shaped before all are let go. */
static const NSUInteger lineLimit = 2048;

@interface BoltFont : NSObject
@property(nonatomic) CTFontRef font;
@property(nonatomic) float tracking;
@property(nonatomic, strong) NSDictionary *attributes;
@end

@implementation BoltFont
- (void)dealloc {
  if (_font)
    CFRelease(_font);
}
@end

/* A shaped line, with the arrays a bolt_line points at. */
@interface BoltLine : NSObject {
@public
  bolt_line line;
}
@property(nonatomic, strong) NSMutableData *glyphs, *fonts, *xs, *ys, *carets;
@end

@implementation BoltLine
@end

/* Where each weight is on the system's scale, between which by a straight line. */
static CGFloat systemWeight(int weight) {
  static const struct { int weight; CGFloat value; } table[] = {
      {100, -0.8}, {200, -0.6}, {300, -0.4}, {400, 0},  {500, 0.23},
      {600, 0.3},  {700, 0.4},  {800, 0.56}, {900, 0.62}};
  for (int i = 0; i + 1 < 9; i++)
    if (weight <= table[i + 1].weight) {
      if (weight <= table[i].weight)
        return table[i].value;
      return table[i].value + (table[i + 1].value - table[i].value) * (weight - table[i].weight) /
                                  (double)(table[i + 1].weight - table[i].weight);
    }
  return 0.62;
}

static double trait(CTFontDescriptorRef descriptor, CFStringRef key) {
  NSDictionary *traits =
      CFBridgingRelease(CTFontDescriptorCopyAttribute(descriptor, kCTFontTraitsAttribute));
  return [traits[(__bridge NSString *)key] doubleValue];
}

/* The upright face of the font's family, as wide as it, whose weight is nearest; or NULL. */
static CTFontRef createFontOfWeight(CTFontRef font, CGFloat size, int weight) {
  NSString *family = CFBridgingRelease(CTFontCopyFamilyName(font));
  CTFontDescriptorRef wanted = CTFontDescriptorCreateWithAttributes(
      (__bridge CFDictionaryRef) @{(__bridge NSString *)kCTFontFamilyNameAttribute : family});
  NSArray *faces =
      CFBridgingRelease(CTFontDescriptorCreateMatchingFontDescriptors(wanted, NULL));
  CFRelease(wanted);
  CTFontDescriptorRef own = CTFontCopyFontDescriptor(font);
  double width = trait(own, kCTFontWidthTrait);
  CFRelease(own);
  CTFontDescriptorRef best = NULL;
  double distance = 0, target = systemWeight(weight);
  for (id face in faces) {
    CTFontDescriptorRef descriptor = (__bridge CTFontDescriptorRef)face;
    if ((uint32_t)trait(descriptor, kCTFontSymbolicTrait) & kCTFontTraitItalic)
      continue;
    /* A step in width outweighs any in weight. */
    double d = 10 * fabs(trait(descriptor, kCTFontWidthTrait) - width) +
               fabs(trait(descriptor, kCTFontWeightTrait) - target);
    if (!best || d < distance) {
      best = descriptor;
      distance = d;
    }
  }
  return best ? CTFontCreateWithFontDescriptor(best, size, NULL) : NULL;
}

@implementation BoltText {
  NSMutableArray<BoltFont *> *_fonts;
  NSMutableDictionary<NSString *, BoltLine *> *_lines;
  NSMutableData *_bitmap;
}

- (instancetype)init {
  if ((self = [super init])) {
    _fonts = [NSMutableArray array];
    _lines = [NSMutableDictionary dictionary];
    _bitmap = [NSMutableData data];
  }
  return self;
}

/* The number of this font, which is added if it is not among them. */
- (int)numberOfFont:(CTFontRef)font tracking:(float)tracking {
  for (NSUInteger i = 0; i < _fonts.count; i++)
    if (_fonts[i].tracking == tracking && CFEqual(_fonts[i].font, font))
      return (int)i;
  BoltFont *entry = [BoltFont new];
  entry.font = CFRetain(font);
  entry.tracking = tracking;
  NSMutableDictionary *attributes = [NSMutableDictionary
      dictionaryWithObject:(__bridge id)font
                    forKey:(__bridge NSString *)kCTFontAttributeName];
  if (tracking != 0)
    attributes[(__bridge NSString *)kCTKernAttributeName] = @(tracking);
  entry.attributes = attributes;
  [_fonts addObject:entry];
  return (int)_fonts.count - 1;
}

- (int)openFontNamed:(const char *)name size:(float)size weight:(int)weight tracking:(float)tracking {
  NSString *family = @(name);
  CTFontRef font = NULL;
  if ([family caseInsensitiveCompare:@"System"] == NSOrderedSame) {
    font = CFRetain((__bridge CTFontRef)[UIFont systemFontOfSize:size weight:systemWeight(weight)]);
  } else if ([family caseInsensitiveCompare:@"System Mono"] == NSOrderedSame) {
    font = CFRetain((__bridge CTFontRef)[UIFont monospacedSystemFontOfSize:size
                                                                    weight:systemWeight(weight)]);
  } else {
    font = CTFontCreateWithName((__bridge CFStringRef)family, size, NULL);
    if (weight != 400) {
      CTFontRef weighted = createFontOfWeight(font, size, weight);
      if (weighted) {
        CFRelease(font);
        font = weighted;
      }
    }
  }
  int number = [self numberOfFont:font tracking:tracking];
  CFRelease(font);
  return number;
}

- (void)metricsOfFont:(int)font ascent:(float *)ascent descent:(float *)descent {
  *ascent = CTFontGetAscent(_fonts[font].font);
  *descent = CTFontGetDescent(_fonts[font].font);
}

- (const bolt_line *)shape:(const char *)string font:(int)font {
  NSString *text = @(string) ?: @"";
  NSString *key = [NSString stringWithFormat:@"%d:%@", font, text];
  BoltLine *found = _lines[key];
  if (found)
    return &found->line;
  if (_lines.count >= lineLimit)
    [_lines removeAllObjects];

  NSAttributedString *attributed =
      [[NSAttributedString alloc] initWithString:text attributes:_fonts[font].attributes];
  CTLineRef ctLine = CTLineCreateWithAttributedString((__bridge CFAttributedStringRef)attributed);
  CGFloat ascent = 0, descent = 0, leading = 0;
  double width = CTLineGetTypographicBounds(ctLine, &ascent, &descent, &leading);
  CFIndex count = CTLineGetGlyphCount(ctLine);
  BoltLine *result = [BoltLine new];
  result.glyphs = [NSMutableData dataWithLength:count * sizeof(int)];
  result.fonts = [NSMutableData dataWithLength:count * sizeof(int)];
  result.xs = [NSMutableData dataWithLength:count * sizeof(float)];
  result.ys = [NSMutableData dataWithLength:count * sizeof(float)];
  result.carets = [NSMutableData dataWithLength:(text.length + 1) * sizeof(float)];
  int *glyphs = result.glyphs.mutableBytes, *faces = result.fonts.mutableBytes;
  float *xs = result.xs.mutableBytes, *ys = result.ys.mutableBytes;
  float *carets = result.carets.mutableBytes;

  CFIndex at = 0;
  for (id object in (__bridge NSArray *)CTLineGetGlyphRuns(ctLine)) {
    CTRunRef run = (__bridge CTRunRef)object;
    CFIndex length = CTRunGetGlyphCount(run);
    /* The run's font is another where the line's font has not the character. */
    CTFontRef runFont =
        (CTFontRef)CFDictionaryGetValue(CTRunGetAttributes(run), kCTFontAttributeName);
    int face = [self numberOfFont:runFont tracking:_fonts[font].tracking];
    for (CFIndex i = 0; i < length; i++, at++) {
      CGGlyph glyph;
      CGPoint point;
      CTRunGetGlyphs(run, CFRangeMake(i, 1), &glyph);
      CTRunGetPositions(run, CFRangeMake(i, 1), &point);
      glyphs[at] = glyph;
      faces[at] = face;
      xs[at] = point.x;
      ys[at] = point.y;
    }
  }
  for (NSUInteger i = 0; i <= text.length; i++)
    carets[i] = CTLineGetOffsetForStringIndex(ctLine, i, NULL);
  CFRelease(ctLine);

  result->line = (bolt_line){.glyph_count = (int)count,
                             .glyphs = glyphs,
                             .fonts = faces,
                             .xs = xs,
                             .ys = ys,
                             .caret_count = (int)text.length + 1,
                             .carets = carets,
                             .width = width,
                             .ascent = ascent,
                             .descent = descent};
  _lines[key] = result;
  return &result->line;
}

- (int)lineBreakIn:(const char *)string font:(int)font start:(int)start width:(float)width {
  NSString *text = @(string) ?: @"";
  NSAttributedString *attributed =
      [[NSAttributedString alloc] initWithString:text attributes:_fonts[font].attributes];
  CTTypesetterRef typesetter =
      CTTypesetterCreateWithAttributedString((__bridge CFAttributedStringRef)attributed);
  CFIndex count = CTTypesetterSuggestLineBreak(typesetter, start, width);
  CFRelease(typesetter);
  return (int)MIN((CFIndex)text.length, start + MAX(1, count));
}

- (void)boundsOfGlyph:(int)glyph
                 font:(int)font
                scale:(float)scale
                width:(int *)width
               height:(int *)height
             bearingX:(int *)bearingX
             bearingY:(int *)bearingY {
  CGGlyph g = glyph;
  CGRect box;
  CTFontGetBoundingRectsForGlyphs(_fonts[font].font, kCTFontOrientationDefault, &g, &box, 1);
  if (box.size.width <= 0 || box.size.height <= 0) {
    *width = *height = *bearingX = *bearingY = 0;
    return;
  }
  /* The bitmap's edges, in whole pixels from the origin (y up): the ink's box rounded outwards,
   * and a margin. See src/text/glyph-raster.lisp on why the origin is on a whole pixel. */
  int left = (int)floor(box.origin.x * scale) - padding;
  int bottom = (int)floor(box.origin.y * scale) - padding;
  int right = (int)ceil((box.origin.x + box.size.width) * scale) + padding;
  int top = (int)ceil((box.origin.y + box.size.height) * scale) + padding;
  *width = right - left;
  *height = top - bottom;
  *bearingX = left;
  *bearingY = top;
}

- (const uint8_t *)rasterizeGlyph:(int)glyph
                             font:(int)font
                            scale:(float)scale
                            width:(int)width
                           height:(int)height {
  int w, h, bearingX, bearingY;
  [self boundsOfGlyph:glyph
                 font:font
                scale:scale
                width:&w
               height:&h
             bearingX:&bearingX
             bearingY:&bearingY];
  _bitmap.length = (NSUInteger)width * height;
  memset(_bitmap.mutableBytes, 0, _bitmap.length);
  CGContextRef context = CGBitmapContextCreate(_bitmap.mutableBytes, width, height, 8, width, NULL,
                                               (CGBitmapInfo)kCGImageAlphaOnly);
  CGContextSetShouldAntialias(context, true);
  CGContextSetAllowsFontSmoothing(context, false);
  CGContextSetShouldSmoothFonts(context, false);
  CGContextScaleCTM(context, scale, scale);
  CGGlyph g = glyph;
  /* The origin, in points from the bitmap's bottom left: a whole number of pixels. */
  CGPoint origin = CGPointMake(-bearingX / scale, (height - bearingY) / scale);
  CTFontDrawGlyphs(_fonts[font].font, &g, &origin, 1, context);
  CGContextRelease(context);
  return _bitmap.bytes;
}

@end
