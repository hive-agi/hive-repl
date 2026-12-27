# Raster finish of the hive-repl splash. Runs inside GIMP 3.2, for example
# through hive-gimp's `gimp_exec`:
#
#   SRC, OUT, XCF = "/abs/splash.png", "/abs/out.png", None
#   exec(open("/abs/dev/art/finish_gimp.py").read())
#
# SRC is the PNG that VectorCraft exported. Adds bloom, a vignette and fine
# grain, and writes OUT (and a layered XCF when asked).
from gi.repository import Gegl, Gimp, Gio


def run_filter(layer, op, **props):
    f = Gimp.DrawableFilter.new(layer, op, op)
    cfg = f.get_config()
    for k, v in props.items():
        cfg.set_property(k.replace("_", "-"), v)
    f.update()
    layer.merge_filter(f)


def copy_of(image, layer, name, mode, opacity):
    new = layer.copy()
    new.set_name(name)
    image.insert_layer(new, None, 0)
    new.set_mode(mode)
    new.set_opacity(opacity)
    return new


image = Gimp.file_load(Gimp.RunMode.NONINTERACTIVE, Gio.File.new_for_path(SRC))
art = image.get_layers()[0]
art.set_name("vector art")

# Bloom: the light of the bright cells, blurred, in one amber for both combs.
# The wide bloom leaves out the lettering, which would sit in a fog.
AMBER = ((Gimp.HistogramChannel.RED, 1.0), (Gimp.HistogramChannel.GREEN, 0.60),
         (Gimp.HistogramChannel.BLUE, 0.20))
TITLE_TOP = 0.76  # of the height

for name, sigma, opacity in (("bloom near", 6.0, 16.0), ("bloom far", 30.0, 24.0)):
    bloom = copy_of(image, art, name, Gimp.LayerMode.SCREEN, opacity)
    bloom.desaturate(Gimp.DesaturateMode.LUMINANCE)
    bloom.curves_spline(Gimp.HistogramChannel.VALUE, [0.0, 0.0, 0.3, 0.0, 0.75, 0.7, 1.0, 1.0])
    if name == "bloom far":
        top = int(image.get_height() * TITLE_TOP)
        image.select_rectangle(Gimp.ChannelOps.REPLACE, 0, top, image.get_width(),
                               image.get_height() - top)
        Gimp.context_push()
        Gimp.context_set_foreground(Gegl.Color.new("#000000"))
        bloom.edit_fill(Gimp.FillType.FOREGROUND)
        Gimp.context_pop()
        Gimp.Selection.none(image)
    run_filter(bloom, "gegl:gaussian-blur", std_dev_x=sigma, std_dev_y=sigma)
    for channel, top_value in AMBER:
        bloom.curves_spline(channel, [0.0, 0.0, 1.0, top_value])

# Vignette on the ground only: a mask keeps it off the lit cells and the
# lettering, whose hues stay those of the vector art.
shade = Gimp.Layer.new_from_visible(image, image, "vignette")
image.insert_layer(shade, None, 0)
mask = shade.create_mask(Gimp.AddMaskType.COPY)
shade.add_mask(mask)
mask.curves_spline(Gimp.HistogramChannel.VALUE, [0.0, 0.0, 0.12, 0.05, 0.3, 1.0, 1.0, 1.0])
mask.invert(False)
run_filter(shade, "gegl:vignette", radius=1.45, softness=0.7, gamma=2.0, proportion=1.0,
           color=Gegl.Color.new("#070402"))

# Grain: neutral grey with noise, in overlay.
grain = Gimp.Layer.new(image, "grain", image.get_width(), image.get_height(),
                       Gimp.ImageType.RGBA_IMAGE, 6.0, Gimp.LayerMode.OVERLAY)
image.insert_layer(grain, None, 0)
Gimp.context_push()
Gimp.context_set_foreground(Gegl.Color.new("#808080"))
grain.edit_fill(Gimp.FillType.FOREGROUND)
Gimp.context_pop()
run_filter(grain, "gegl:noise-rgb", correlated=False, independent=False, linear=False,
           red=0.35, green=0.35, blue=0.35, alpha=0.0, seed=7)

if XCF:
    Gimp.file_save(Gimp.RunMode.NONINTERACTIVE, image, Gio.File.new_for_path(XCF), None)
image.flatten()
Gimp.file_save(Gimp.RunMode.NONINTERACTIVE, image, Gio.File.new_for_path(OUT), None)
print("finished", image.get_width(), image.get_height(), Gimp.version(), OUT)
image.delete()
