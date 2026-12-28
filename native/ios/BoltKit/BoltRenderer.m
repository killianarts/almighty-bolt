#import "BoltRenderer.h"

enum { framesInFlight = 3, maxRuns = 4096 };

typedef struct {
  int first, count, x, y, width, height, backdrop;
} Run;

@implementation BoltRenderer {
  CAMetalLayer *_layer;
  id<MTLDevice> _device;
  id<MTLCommandQueue> _queue;
  id<MTLRenderPipelineState> _pipeline;
  id<MTLTexture> _glyphs, _images;
  id<MTLTexture> _backdrop; /* A copy of the frame so far, which a backdrop blur reads. */
  id<MTLBuffer> _glyphPlaces, _imagePlaces;
  id<MTLBuffer> _buffers[framesInFlight];
  id<MTLCommandBuffer> _commands[framesInFlight];
  dispatch_semaphore_t _free;
  NSMutableData *_instances;
  int _slot;
  Run _runs[maxRuns];
  int _runCount;
  float _frame[4];
  BOOL _clear;
  uint32_t _clearColor;
}

- (instancetype)initWithLayer:(CAMetalLayer *)layer {
  if (!(self = [super init]))
    return nil;
  _layer = layer;
  _device = MTLCreateSystemDefaultDevice();
  _layer.device = _device;
  _layer.pixelFormat = MTLPixelFormatBGRA8Unorm;
  /* The drawable can be copied from, which a backdrop blur does. */
  _layer.framebufferOnly = NO;
  _queue = [_device newCommandQueue];
  _free = dispatch_semaphore_create(framesInFlight);
  _instances = [NSMutableData dataWithLength:BOLT_INSTANCE_CAPACITY * BOLT_INSTANCE_BYTES];
  for (int i = 0; i < framesInFlight; i++)
    _buffers[i] = [_device newBufferWithLength:_instances.length
                                       options:MTLResourceStorageModeShared];
  _glyphPlaces = [_device newBufferWithLength:BOLT_GLYPH_CAPACITY * 16
                                      options:MTLResourceStorageModeShared];
  _imagePlaces = [_device newBufferWithLength:BOLT_IMAGE_CAPACITY * 16
                                      options:MTLResourceStorageModeShared];

  MTLTextureDescriptor *descriptor =
      [MTLTextureDescriptor texture2DDescriptorWithPixelFormat:MTLPixelFormatR8Unorm
                                                         width:BOLT_GLYPH_ATLAS_SIZE
                                                        height:BOLT_GLYPH_ATLAS_SIZE
                                                     mipmapped:NO];
  descriptor.usage = MTLTextureUsageShaderRead;
  _glyphs = [_device newTextureWithDescriptor:descriptor];
  descriptor = [MTLTextureDescriptor texture2DDescriptorWithPixelFormat:MTLPixelFormatRGBA8Unorm
                                                                  width:BOLT_IMAGE_ATLAS_SIZE
                                                                 height:BOLT_IMAGE_ATLAS_SIZE
                                                              mipmapped:NO];
  descriptor.usage = MTLTextureUsageShaderRead;
  _images = [_device newTextureWithDescriptor:descriptor];

  NSError *error = nil;
  id<MTLLibrary> library = [_device newLibraryWithSource:@(bolt_msl_source())
                                                 options:nil
                                                   error:&error];
  if (!library) {
    NSLog(@"BoltKit: the shader did not compile: %@", error);
    return nil;
  }
  MTLRenderPipelineDescriptor *pipeline = [MTLRenderPipelineDescriptor new];
  pipeline.vertexFunction = [library newFunctionWithName:@"rect_vertex"];
  pipeline.fragmentFunction = [library newFunctionWithName:@"rect_fragment"];
  MTLRenderPipelineColorAttachmentDescriptor *color = pipeline.colorAttachments[0];
  color.pixelFormat = _layer.pixelFormat;
  color.blendingEnabled = YES;
  color.sourceRGBBlendFactor = color.sourceAlphaBlendFactor = MTLBlendFactorOne;
  color.destinationRGBBlendFactor = color.destinationAlphaBlendFactor =
      MTLBlendFactorOneMinusSourceAlpha;
  _pipeline = [_device newRenderPipelineStateWithDescriptor:pipeline error:&error];
  if (!_pipeline) {
    NSLog(@"BoltKit: no pipeline: %@", error);
    return nil;
  }
  return self;
}

- (void *)instances {
  return _instances.mutableBytes;
}

static void place(id<MTLBuffer> places, int index, int x, int y, int width, int height,
                  float size) {
  float *box = (float *)places.contents + 4 * index;
  box[0] = x / size;
  box[1] = y / size;
  box[2] = (x + width) / size;
  box[3] = (y + height) / size;
}

- (void)drawGlyphBitmap:(const uint8_t *)bitmap
                  index:(int)index
                      x:(int)x
                      y:(int)y
                  width:(int)width
                 height:(int)height {
  [_glyphs replaceRegion:MTLRegionMake2D(x, y, width, height)
             mipmapLevel:0
               withBytes:bitmap
             bytesPerRow:width];
  place(_glyphPlaces, index, x, y, width, height, BOLT_GLYPH_ATLAS_SIZE);
}

- (void)drawImagePixels:(const uint8_t *)pixels
                  index:(int)index
                      x:(int)x
                      y:(int)y
                  width:(int)width
                 height:(int)height {
  [_images replaceRegion:MTLRegionMake2D(x, y, width, height)
             mipmapLevel:0
               withBytes:pixels
             bytesPerRow:4 * width];
  place(_imagePlaces, index, x, y, width, height, BOLT_IMAGE_ATLAS_SIZE);
}

- (void)waitForFrames {
  for (int i = 0; i < framesInFlight; i++)
    [_commands[i] waitUntilCompleted];
}

- (void)beginFrameWidth:(float)width
                 height:(float)height
                  scale:(float)scale
                  clear:(BOOL)clear
                  color:(uint32_t)color {
  _frame[0] = width;
  _frame[1] = height;
  _frame[2] = scale;
  _frame[3] = 1.0f / BOLT_IMAGE_ATLAS_SIZE;
  _clear = clear;
  _clearColor = color;
  _runCount = 0;
}

- (void)drawRunFirst:(int)first
               count:(int)count
                   x:(int)x
                   y:(int)y
               width:(int)width
              height:(int)height
            backdrop:(BOOL)backdrop {
  if (_runCount < maxRuns && count > 0 && width > 0 && height > 0)
    _runs[_runCount++] = (Run){first, count, x, y, width, height, backdrop};
}

/* What has been drawn into `target`, and its mipmaps, in the texture that a blur reads. */
- (void)copyBackdrop:(id<MTLTexture>)target commands:(id<MTLCommandBuffer>)commands {
  if (_backdrop.width != target.width || _backdrop.height != target.height) {
    MTLTextureDescriptor *descriptor =
        [MTLTextureDescriptor texture2DDescriptorWithPixelFormat:target.pixelFormat
                                                           width:target.width
                                                          height:target.height
                                                       mipmapped:YES];
    descriptor.usage = MTLTextureUsageShaderRead | MTLTextureUsageRenderTarget;
    descriptor.storageMode = MTLStorageModePrivate;
    _backdrop = [_device newTextureWithDescriptor:descriptor];
  }
  id<MTLBlitCommandEncoder> blit = [commands blitCommandEncoder];
  [blit copyFromTexture:target
            sourceSlice:0
            sourceLevel:0
              toTexture:_backdrop
       destinationSlice:0
       destinationLevel:0
             sliceCount:1
             levelCount:1];
  [blit generateMipmapsForTexture:_backdrop];
  [blit endEncoding];
}

/* An encoder that draws into `pass` with everything that the instances need. */
- (id<MTLRenderCommandEncoder>)encoderFor:(MTLRenderPassDescriptor *)pass
                                 commands:(id<MTLCommandBuffer>)commands
                                instances:(id<MTLBuffer>)instances {
  id<MTLRenderCommandEncoder> encoder = [commands renderCommandEncoderWithDescriptor:pass];
  [encoder setRenderPipelineState:_pipeline];
  [encoder setVertexBuffer:instances offset:0 atIndex:0];
  [encoder setVertexBytes:_frame length:sizeof _frame atIndex:1];
  [encoder setVertexBuffer:_glyphPlaces offset:0 atIndex:2];
  [encoder setVertexBuffer:_imagePlaces offset:0 atIndex:3];
  [encoder setFragmentTexture:_glyphs atIndex:0];
  [encoder setFragmentTexture:_images atIndex:1];
  [encoder setFragmentTexture:_backdrop ?: _images atIndex:2];
  return encoder;
}

- (void)endFrame:(int)count {
  if (_layer.drawableSize.width < 1 || _layer.drawableSize.height < 1)
    return;
  id<CAMetalDrawable> drawable = [_layer nextDrawable];
  if (!drawable)
    return;
  dispatch_semaphore_wait(_free, DISPATCH_TIME_FOREVER);
  id<MTLBuffer> instances = _buffers[_slot];
  memcpy(instances.contents, _instances.bytes, (size_t)count * BOLT_INSTANCE_BYTES);

  MTLRenderPassDescriptor *pass = [MTLRenderPassDescriptor renderPassDescriptor];
  pass.colorAttachments[0].texture = drawable.texture;
  pass.colorAttachments[0].loadAction = MTLLoadActionClear;
  pass.colorAttachments[0].storeAction = MTLStoreActionStore;
  if (_clear)
    pass.colorAttachments[0].clearColor = MTLClearColorMake(
        ((_clearColor >> 24) & 255) / 255.0, ((_clearColor >> 16) & 255) / 255.0,
        ((_clearColor >> 8) & 255) / 255.0, (_clearColor & 255) / 255.0);
  id<MTLCommandBuffer> commands = [_queue commandBuffer];
  id<MTLRenderCommandEncoder> encoder = [self encoderFor:pass commands:commands instances:instances];
  NSUInteger wide = drawable.texture.width, high = drawable.texture.height;
  for (int i = 0; i < _runCount; i++) {
    Run run = _runs[i];
    /* A scissor rectangle must lie within the texture, which lags the window by a frame while it
     * changes size. */
    NSUInteger x = MIN((NSUInteger)MAX(0, run.x), wide), y = MIN((NSUInteger)MAX(0, run.y), high);
    NSUInteger w = MIN((NSUInteger)run.width, wide - x), h = MIN((NSUInteger)run.height, high - y);
    if (w == 0 || h == 0)
      continue;
    if (run.backdrop) {
      /* The encoder ends, the frame so far is copied, and another goes on with it. */
      [encoder endEncoding];
      [self copyBackdrop:drawable.texture commands:commands];
      pass.colorAttachments[0].loadAction = MTLLoadActionLoad;
      encoder = [self encoderFor:pass commands:commands instances:instances];
    }
    [encoder setScissorRect:(MTLScissorRect){x, y, w, h}];
    [encoder drawPrimitives:MTLPrimitiveTypeTriangleStrip
                vertexStart:0
                vertexCount:4
              instanceCount:run.count
               baseInstance:run.first];
  }
  [encoder endEncoding];
  dispatch_semaphore_t free = _free;
  [commands addCompletedHandler:^(id<MTLCommandBuffer> done) {
    dispatch_semaphore_signal(free);
  }];
  [commands presentDrawable:drawable];
  [commands commit];
  _commands[_slot] = commands;
  _slot = (_slot + 1) % framesInFlight;
}

@end
