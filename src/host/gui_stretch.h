// a part of a texture stretched to another size, for the GUI drivers that
// draw with the CPU, gui_raw.cpp and gui_fb.c. The nearest texel to the
// middle of each pixel, no blend between them: what is stretched is the
// middle of a widget's skin, lib/gui/skin.inc, whose rows are one colour, so
// a row of one colour is found and filled whole

#ifndef GUI_STRETCH_H
#define GUI_STRETCH_H

#include <stdint.h>
#include "gui_event.h"

// a texture as either driver has it, its colour as that driver multiplies by
// it, so what is stretched is the very shade of what is not
typedef struct gui_stretch_source
{
	const uint8_t *data;
	int32_t w, h, pitch;
	int32_t mode;		// 1 a glyph's alpha, 2 alpha and grey with it in it, else argb
	uint32_t rb, g;
} gui_stretch_source;

// a texel as argb, premultiplied, in the texture's colour
static inline uint32_t gui_stretch_texel(const gui_stretch_source *t, const uint8_t *row, int32_t x)
{
	uint32_t a, light;
	if (t->mode == 1) light = a = row[x];
	else if (t->mode == 2)
	{
		uint32_t both = ((const uint16_t*)row)[x];
		a = both >> 8;
		light = both & 0xff;
	}
	else return ((const uint32_t*)row)[x];
	return (a << 24) | (((light * t->rb) >> 8) & 0xff00ff) | (((light * t->g) >> 8) & 0xff00);
}

static inline uint32_t gui_stretch_blend(uint32_t src, uint32_t dst)
{
	uint32_t da = 0xff - (src >> 24);
	return ((((dst & 0xff00ff) * da >> 8) & 0xff00ff) + (src & 0xff00ff))
		+ ((((dst & 0xff00) * da >> 8) & 0xff00) + (src & 0xff00));
}

// which texel is nearest the middle of a pixel, never one off the texture
static inline int32_t gui_stretch_at(int32_t pixel, int32_t pixels, int32_t from, int32_t texels, int32_t most)
{
	int32_t at = from + (int32_t)(((2 * (int64_t)pixel + 1) * texels) / (2 * (int64_t)pixels));
	return at < 0 ? 0 : (at < most ? at : most - 1);
}

// s of the texture onto d of a buffer of 32 bit pixels, but only where it is
// in seen, which is x, y, x1, y1 and all on the buffer
static void gui_stretch(const gui_stretch_source *t, const host_gui_rect *s, const host_gui_rect *d,
	const host_gui_rect *seen, uint8_t *pixels, int32_t pitch)
{
	if (s->w <= 0 || s->h <= 0 || t->w <= 0 || t->h <= 0) return;
	int32_t first = gui_stretch_at(seen->x - d->x, d->w, s->x, s->w, t->w);
	int32_t last = gui_stretch_at(seen->w - 1 - d->x, d->w, s->x, s->w, t->w);
	int32_t was = -1, plain = 0;
	uint32_t color = 0;
	for (int32_t y = seen->y; y < seen->h; y++)
	{
		uint32_t *dst = (uint32_t*)(pixels + (int64_t)y * pitch) + seen->x;
		uint32_t *end = dst + (seen->w - seen->x);
		int32_t sy = gui_stretch_at(y - d->y, d->h, s->y, s->h, t->h);
		const uint8_t *row = t->data + (int64_t)sy * t->pitch;
		if (sy != was)
		{
			was = sy;
			color = gui_stretch_texel(t, row, first);
			plain = 1;
			for (int32_t x = first + 1; plain && x <= last; x++) plain = gui_stretch_texel(t, row, x) == color;
		}
		if (plain)
		{
			if ((color >> 24) == 0xff) do { *dst++ = color & 0xffffff; } while (dst != end);
			else if (color >> 24) do { *dst = gui_stretch_blend(color, *dst); dst++; } while (dst != end);
		}
		else for (int32_t x = seen->x; dst != end; x++, dst++)
		{
			uint32_t src = gui_stretch_texel(t, row, gui_stretch_at(x - d->x, d->w, s->x, s->w, t->w));
			if (src >> 24) *dst = gui_stretch_blend(src, *dst);
		}
	}
}

#endif
