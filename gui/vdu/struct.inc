(import "././view/struct.inc")

(structure +vdu +view_size
	(ptr font textures codes wide)
	(plong chars)
	(uint width height)
	(ushort char_width char_height))
