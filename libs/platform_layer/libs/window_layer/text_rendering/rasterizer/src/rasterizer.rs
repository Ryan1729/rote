#![deny(unused)]

#[cfg(not(any(feature = "rusttype", feature = "glyph_brush_draw_cache")))]
compile_error!("Either feature \"rusttype\" or \"glyph_brush_draw_cache\" must be enabled for this crate.");

use window_layer_types::{TextureRect, U24Dimensions, U24};

/// RGBA `[0, 1]` colour data.
pub type Colour = [f32; 4];

/// A `TextureCoords` struct specifies floating point coordinates on the given
/// texture.
pub type TextureCoords = per_backend::Rect;

/// A `PixelCoords` struct specifies floating point coordinates on the screen
/// for the given glyph.
pub type PixelCoords = per_backend::Rect;

pub struct Coords {
    pub texture: TextureCoords,
    pub pixel: PixelCoords,
}

pub use per_backend::*;

// TODO? Add a backend that uses the crate `swash`, I guess by using the rusttype versions of the parts
// that swash doesn't cover, including caching? Probably involves vendoring rusttype

//
// rusttype
//
#[cfg(feature = "rusttype")]
mod per_backend {
    use crate::{Colour, Coords, TextureRect, U24Dimensions, U24};

    pub use rusttype::{
        Font, PositionedGlyph as Glyph, GlyphId,
        Scale, ScaledGlyph,
        point,
        gpu_cache::{CachedBy, CacheReadErr, CacheWriteErr},
    };

    use rusttype::gpu_cache;

    pub fn font_from_bytes(bytes: &[u8]) -> Result<Font<'_>, Box<dyn std::error::Error + 'static>> {
        Font::try_from_bytes(bytes)
            .ok_or("Embedded font was invalid".into())
    }

    pub fn scale_from_f32(x: f32) -> Scale {
        Scale::uniform(x)
    }

    pub struct Cache<'font>{
        cache: gpu_cache::Cache<'font>,
    }

    #[must_use]
    pub fn new_cache<'font>() -> Cache<'font> {
        Cache {
            cache: gpu_cache::Cache::builder()
                .dimensions(256, 256)
                .scale_tolerance(0.5_f32)
                .position_tolerance(0.25_f32)
                .align_4x4(false)
                .build()
        }
    }

    pub fn queue_glyph<'font>(cache: &mut Cache<'font>, font_index: usize, glyph: Glyph<'font>) {
        cache.cache.queue_glyph(font_index, glyph);
    }

    /// # Errors
    ///
    /// Will return `Err` if there is not enough room in the cache.
    pub fn cache_queued<'font, UpdateTexture>(
        cache: &mut Cache<'font>,
        _: &[Font],
        mut update_texture: UpdateTexture
    ) -> Result<CachedBy, CacheWriteErr>
    where for <'r> UpdateTexture: FnMut(TextureRect, &'r [u8]) {
        cache.cache.cache_queued(|t_r, bytes| {
            macros::invariant_assert!(t_r.min.x <= U24::MAX.into());
            macros::invariant_assert!(t_r.min.y <= U24::MAX.into());
            macros::invariant_assert!(t_r.max.x <= U24::MAX.into());
            macros::invariant_assert!(t_r.max.y <= U24::MAX.into());
            update_texture(
                TextureRect {
                    x: U24::from_u32_saturating(t_r.min.x),
                    y: U24::from_u32_saturating(t_r.min.y),
                    w: U24::from_u32_saturating(t_r.width()),
                    h: U24::from_u32_saturating(t_r.height()),
                },
                bytes,
            );
        })
    }

    #[must_use]
    pub fn dimensions(cache: &Cache<'_>) -> U24Dimensions {
        let (w, h) = cache.cache.dimensions();
        macros::invariant_assert!(w <= U24::MAX.into());
        macros::invariant_assert!(h <= U24::MAX.into());
        (U24::from_u32_saturating(w), U24::from_u32_saturating(h))
    }

    /// # Errors
    ///
    /// Will return `Err` if glyph cannot be read. For example, if that glyph is not
    /// currently cached.
    pub fn rect_for(cache: &Cache<'_>, font_index: usize, glyph: &Glyph) -> Result<Option<Coords>, CacheReadErr> {
        cache.cache
            .rect_for(font_index, glyph)
            .map(|op|
                op.map(|(texture, pixel)| {
                    Coords {
                        texture,
                        pixel: convert_rect(pixel),
                    }
                })
            )
    }

    fn convert_rect(pixel_coords: rusttype::Rect<i32>) -> Rect {
        // These casts do lose precision if the cache is large enough.
        // At the moment it seems unlikely that the cache will actually
        // get large enough in practice for actual precision loss to be
        // observed.
        // TODO address this by capping the max size of the cache?
        #[allow(clippy::cast_precision_loss)]
        let min = point(pixel_coords.min.x as f32, pixel_coords.min.y as f32);
        #[allow(clippy::cast_precision_loss)]
        let max = point(pixel_coords.max.x as f32, pixel_coords.max.y as f32);

        Rect { min, max }
    }

    pub fn resize_texture(
        cache: &mut Cache<'_>,
        (new_width, new_height): U24Dimensions,
    ) {
        cache.cache
            .to_builder()
            .dimensions(new_width.into(), new_height.into())
            .rebuild(&mut cache.cache);
    }

    pub type Point = rusttype::Point<f32>;
    pub type Rect = rusttype::Rect<f32>;

    #[derive(Clone, Debug)]
    pub struct CalculatedGlyph<'font> {
        pub glyph: Glyph<'font>,
        pub colour: Colour,
    }

    impl PartialEq for CalculatedGlyph<'_> {
        fn eq(&self, other: &Self) -> bool {
            self.colour == other.colour
            && self.glyph.id() == other.glyph.id()
            && self.glyph.position() == other.glyph.position()
            && self.glyph.scale() == other.glyph.scale()
        }
    }

    #[must_use]
    pub fn new_glyph<'font>(
        font: &Font<'font>,
        c: char,
        scale: Scale,
        position: Point
    ) -> Glyph<'font> {
        font.glyph(c).scaled(scale).positioned(position)
    }

    pub fn add_position(glyph: &mut Glyph, position: Point) {
        let mut pos = glyph.position();

        pos.x += position.x;
        pos.y += position.y;

        glyph.set_position(pos);
    }

    #[must_use]
    pub fn get_scale(glyph: &Glyph) -> Scale {
        glyph.scale()
    }

    #[must_use]
    pub fn get_id(glyph: &Glyph) -> GlyphId {
        glyph.id()
    }

    #[must_use]
    pub fn get_advance_width(_: &Font, glyph: &Glyph) -> f32 {
        glyph.unpositioned().h_metrics().advance_width
    }

    #[must_use]
    pub fn get_line_height(font: &Font, scale: Scale) -> f32 {
        let v_metrics = font.v_metrics(scale);
        v_metrics.ascent - v_metrics.descent + v_metrics.line_gap
    }

    pub fn get_ascent(font: &Font, scale: Scale) -> f32 {
        font.v_metrics(scale).ascent
    }

    pub fn pair_kerning(font: &Font, scale: Scale, first: GlyphId, second: GlyphId) -> f32 {
        font.pair_kerning(scale, first, second)
    }

    #[must_use]
    pub fn intersects(_: &Font, glyph: &Glyph, clip: &Rect) -> bool {
        glyph
            // TODO when is this None?
            .pixel_bounding_box()
            .map_or(
                true,
                move |pixel_coords| {
                    let rect = convert_rect(pixel_coords);

                    // true if pixel_coords intersects clip
                    rect.min.x <= clip.max.x
                    && rect.min.y <= clip.max.y
                    && clip.min.x <= rect.max.x
                    && clip.min.y <= rect.max.y
                }
            )
    }
}

//
// glyph_brush_draw_cache
//

#[cfg(feature = "glyph_brush_draw_cache")]
mod per_backend {
    use crate::{Colour, Coords, TextureRect, U24Dimensions, U24};

    pub use glyph_brush_draw_cache::{
        ab_glyph::{
            GlyphId, Point,
            Rect, PxScale as Scale,
            point,
        },
        CachedBy,
        CacheWriteErr,
    };

    use glyph_brush_draw_cache::{
        ab_glyph::{
            self,
            Font as _,
            ScaleFont as _,
        },
        DrawCache,
    };

    use std::marker::PhantomData;

    pub struct Cache<'font>{
        cache: DrawCache,
        allow_lifetime_param: PhantomData<&'font ()>,
    }

    pub fn new_cache<'font>() -> Cache<'font> {
        Cache {
            cache: DrawCache::builder()
                .dimensions(256, 256)
                .scale_tolerance(0.5f32)
                .position_tolerance(0.25f32)
                .align_4x4(false)
                .build(),
            allow_lifetime_param: PhantomData,
        }
    }

    pub fn queue_glyph<'font>(
        cache: &mut Cache<'font>,
        font_index: usize,
        glyph: Glyph<'font>
    ) {
        cache.cache.queue_glyph(font_index, glyph.glyph);
    }

    /// # Errors
    ///
    /// Will return `Err` if there is not enough room in the cache.
    pub fn cache_queued<'font, UpdateTexture>(
        cache: &mut Cache<'font>,
        fonts: &[Font],
        mut update_texture: UpdateTexture
    ) -> Result<CachedBy, CacheWriteErr>
    where for <'r> UpdateTexture: FnMut(TextureRect, &'r [u8]) {
        cache.cache.cache_queued(
            fonts,
            |rect, bytes| update_texture(
                TextureRect {
                    x: U24::from_u32_saturating(rect.min[0]),
                    y: U24::from_u32_saturating(rect.min[1]),
                    w: U24::from_u32_saturating(rect.max[0] - rect.min[0]),
                    h: U24::from_u32_saturating(rect.max[1] - rect.min[1]),
                },
                bytes
            )
        )
    }

    pub fn dimensions<'font>(cache: &Cache<'font>) -> U24Dimensions {
        let (w, h) = cache.cache.dimensions();

        (U24::from_u32_saturating(w), U24::from_u32_saturating(h))
    }

    /// This has no variants because we're just trying to match the signature for
    /// `rect_for`
    pub enum CacheReadErr {}

    impl core::fmt::Display for CacheReadErr {
        fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
            // This shouldn't be possible, but, famous last words...
            write!(f, "CacheReadErr")
        }
    }

    pub fn rect_for(cache: &Cache<'_>, font_index: usize, glyph: &Glyph) -> Result<Option<Coords>, CacheReadErr> {
        Ok(
            cache.cache
                .rect_for(font_index, &glyph.glyph)
                .map(|(texture, pixel)| Coords {
                    texture,
                    pixel,
                })
        )
    }

    pub fn resize_texture<'font>(
        cache: &mut Cache<'font>,
        (new_width, new_height): U24Dimensions,
    ) {
        cache.cache
            .to_builder()
            .dimensions(new_width.into(), new_height.into())
            .rebuild(&mut cache.cache);
    }

    pub struct Font<'font> {
        font: ab_glyph::FontVec,
        allow_lifetime_param: PhantomData<&'font ()>,
    }

    pub fn font_from_bytes(bytes: &[u8]) -> Result<Font<'_>, Box<dyn std::error::Error + 'static>> {
        // TODO Use a ab_glyph::FontRef instead, since we are apparently
        // carting the lifetime generic around anyway?
        Ok(Font {
            font: ab_glyph::FontVec::try_from_vec(bytes.into())?,
            allow_lifetime_param: PhantomData,
        })   
    }

    pub fn scale_from_f32(x: f32) -> Scale {
        Scale::from(x)
    }

    #[derive(Clone, Debug)]
    pub struct CalculatedGlyph<'font> {
        pub glyph: Glyph<'font>,
        pub colour: Colour,
    }

    impl PartialEq for CalculatedGlyph<'_> {
        fn eq(&self, other: &Self) -> bool {
            self.colour == other.colour
            && self.glyph.glyph == other.glyph.glyph
        }
    }

    #[derive(Clone, Debug)]
    pub struct Glyph<'font>{
        glyph: ab_glyph::Glyph,
        allow_lifetime_param: PhantomData<&'font ()>,
    }

    pub fn new_glyph<'font>(
        font: &Font<'font>,
        c: char,
        scale: Scale,
        position: Point,
    ) -> Glyph<'font> {
        Glyph {
            glyph: ab_glyph::Glyph {
                id: font.font.glyph_id(c),
                scale,
                position,
            },
            allow_lifetime_param: PhantomData,
        }
    }

    pub fn add_position(glyph: &mut Glyph, position: Point) {
        glyph.glyph.position.x += position.x;
        glyph.glyph.position.x += position.y;
    }

    pub fn get_scale(glyph: &Glyph) -> Scale {
        glyph.glyph.scale
    }

    #[must_use]
    pub fn get_id(glyph: &Glyph) -> GlyphId {
        glyph.glyph.id
    }

    pub fn get_advance_width(font: &Font, glyph: &Glyph) -> f32 {
        font.font.as_scaled(glyph.glyph.scale).h_advance(glyph.glyph.id)
    }

    pub fn get_line_height(font: &Font, scale: Scale) -> f32 {
        let scale_font = font.font.as_scaled(scale);
        scale_font.height() + scale_font.line_gap()
    }

    pub fn get_ascent(font: &Font, scale: Scale) -> f32 {
        let scale_font = font.font.as_scaled(scale);
        scale_font.ascent()
    }

    pub fn pair_kerning(font: &Font, scale: Scale, first: GlyphId, second: GlyphId) -> f32 {
        font.font.as_scaled(scale).font.kern_unscaled(first, second)
    }

    pub fn intersects(font: &Font, glyph: &Glyph, clip: &Rect) -> bool {
        let pixel_coords = font.glyph_bounds(&glyph.glyph);

        // true if pixel_coords intersects clip
        pixel_coords.min.x as f32 <= clip.max.x
        && pixel_coords.min.y as f32 <= clip.max.y
        && clip.min.x <= pixel_coords.max.x as f32
        && clip.min.y <= pixel_coords.max.y as f32
    }

    impl ab_glyph::Font for Font<'_> {
        fn units_per_em(&self) -> std::option::Option<f32> {
            self.font.units_per_em()
        }
        fn ascent_unscaled(&self) -> f32 {
            self.font.ascent_unscaled()
        }
        fn descent_unscaled(&self) -> f32 {
            self.font.descent_unscaled()
        }
        fn line_gap_unscaled(&self) -> f32 {
            self.font.line_gap_unscaled()
        }
        fn glyph_id(&self, c: char) -> glyph_brush_draw_cache::ab_glyph::GlyphId {
            self.font.glyph_id(c)
        }
        fn h_advance_unscaled(&self, id: glyph_brush_draw_cache::ab_glyph::GlyphId) -> f32 {
            self.font.h_advance_unscaled(id)
        }
        fn h_side_bearing_unscaled(&self, id: glyph_brush_draw_cache::ab_glyph::GlyphId) -> f32 {
            self.font.h_side_bearing_unscaled(id)
        }
        fn v_advance_unscaled(&self, id: glyph_brush_draw_cache::ab_glyph::GlyphId) -> f32 {
            self.font.v_advance_unscaled(id)
        }
        fn v_side_bearing_unscaled(&self, id: glyph_brush_draw_cache::ab_glyph::GlyphId) -> f32 {
            self.font.v_side_bearing_unscaled(id)
        }
        fn kern_unscaled(&self, id_a: glyph_brush_draw_cache::ab_glyph::GlyphId, id_b: glyph_brush_draw_cache::ab_glyph::GlyphId) -> f32 {
            self.font.kern_unscaled(id_a, id_b)
        }
        fn outline(&self, id: glyph_brush_draw_cache::ab_glyph::GlyphId) -> std::option::Option<glyph_brush_draw_cache::ab_glyph::Outline> {
            self.font.outline(id)
        }
        fn glyph_count(&self) -> usize {
            self.font.glyph_count()
        }
        fn codepoint_ids(&self) -> ab_glyph::CodepointIdIter<'_> { 
            self.font.codepoint_ids()
        }
        fn glyph_raster_image(&self, id: GlyphId, thing: u16) -> Option<ab_glyph::GlyphImage<'_>> {
            self.font.glyph_raster_image(id, thing)
        }
    }
}