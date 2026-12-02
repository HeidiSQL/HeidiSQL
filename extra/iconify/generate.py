"""Generate the ImageListIconify component in source/main.lfm from Iconify icons.

Reads mapping.txt (one line per image index), downloads the SVGs from the
Iconify API, renders them with ImageMagick (rsvg delegate) in 16/24/32/48 px
and writes the TImageList as Bitmap (16 px) plus BitmapAdv (24/32/48 px) into
main.lfm, after ImageListIcons8. An existing ImageListIconify is replaced.

Usage (from the lazarus checkout root):
    py -3.12 -I extra/iconify/generate.py [--magick <path to magick.exe>]

Requires Python 3 with Pillow, and ImageMagick 7 with rsvg support.
"""
import argparse, json, os, re, shutil, struct, subprocess, sys, tempfile, urllib.request, zlib
from PIL import Image

HERE = os.path.dirname(os.path.abspath(__file__))
LFM = os.path.normpath(os.path.join(HERE, '..', '..', 'source', 'main.lfm'))
MAPPING = os.path.join(HERE, 'mapping.txt')
LIST_NAME = 'ImageListIconify'
INSERT_AFTER = 'ImageListIcons8'
ICON_COUNT = 210
SIZES = (16, 24, 32, 48)
SMALL_SCALE = 0.6
BADGE_SCALE = 0.55
DEFAULT_PREFIX = 'withicons-suite'

# withicons-suite palette: main, mid, dark. Recoloring swaps these three.
SUITE = ('#3478f6', '#1f4fb8', '#0b1e5b')
COLORS = {
    'green':  ('#2fb344', '#1f8a32', '#0b3d14'),
    'red':    ('#e5484d', '#b8262c', '#5b0b0e'),
    'yellow': ('#f5b800', '#c98f00', '#5b3f00'),
    'orange': ('#ff7a3d', '#d4541a', '#5b2208'),
    'violet': ('#7b61f0', '#5a40c8', '#24125b'),
    'cyan':   ('#22b8cf', '#1590a3', '#0b4a5b'),
    'gray':   ('#8a94a6', '#5f6878', '#2a2f38'),
}


def read_mapping():
    mapping = {}
    for line in open(MAPPING, encoding='utf-8'):
        if not line.strip() or line.startswith('#'):
            continue
        idx, icon, color, size, _note = (line.rstrip('\n').split('|') + [''] * 5)[:5]
        parts = []
        for p in icon.split('+'):
            if p == 'keep':
                parts.append(('keep', ''))
            else:
                parts.append(tuple(p.split(':', 1)) if ':' in p else (DEFAULT_PREFIX, p))
        mapping[int(idx)] = dict(parts=parts, color=color, small=(size == 's'))
    missing = [i for i in range(ICON_COUNT) if i not in mapping]
    if missing:
        sys.exit(f'mapping.txt: missing indexes {missing}')
    return mapping


def fetch_icons(mapping):
    need = {}
    for m in mapping.values():
        for prefix, name in m['parts']:
            if prefix != 'keep':
                need.setdefault(prefix, set()).add(name)
    icons = {}
    for prefix, names in sorted(need.items()):
        url = f'https://api.iconify.design/{prefix}.json?icons=' + ','.join(sorted(names))
        req = urllib.request.Request(url, headers={'User-Agent': 'curl/8.0'})
        with urllib.request.urlopen(req) as r:
            d = json.load(r)
        if d.get('not_found'):
            sys.exit(f'Icons not found in {prefix}: {d["not_found"]}')
        for n, v in d['icons'].items():
            icons[(prefix, n)] = dict(
                body=v['body'],
                left=v.get('left', d.get('left', 0)), top=v.get('top', d.get('top', 0)),
                width=v.get('width', d.get('width', 16)), height=v.get('height', d.get('height', 16)))
        for alias, a in d.get('aliases', {}).items():
            if (prefix, alias) not in icons and (prefix, a['parent']) in icons:
                icons[(prefix, alias)] = icons[(prefix, a['parent'])]
    return icons


def recolor(body, color):
    if color in ('', '-'):
        return body
    if color.startswith('#'):
        # Monochrome sets (simple-icons) use currentColor
        return body.replace('currentColor', color)
    for src, dst in zip(SUITE, COLORS[color]):
        body = re.sub(re.escape(src), dst, body, flags=re.I)
    return body


def unique_ids(body, tag):
    for i in set(re.findall(r'id="([^"]+)"', body)):
        body = (body.replace(f'id="{i}"', f'id="{i}{tag}"')
                    .replace(f'#{i})', f'#{i}{tag})')
                    .replace(f'"#{i}"', f'"#{i}{tag}"'))
    return body


def nested_svg(icon, x, y, size, color, tag):
    body = unique_ids(recolor(icon['body'], color), tag)
    return (f'<svg x="{x}" y="{y}" width="{size}" height="{size}" '
            f'viewBox="{icon["left"]} {icon["top"]} {icon["width"]} {icon["height"]}">{body}</svg>')


def build_svg(m, icons, px):
    full = 100.0
    base = icons[m['parts'][0]]
    if m['small']:
        s = full * SMALL_SCALE
        inner = [nested_svg(base, (full - s) / 2, (full - s) / 2, s, m['color'], 'a')]
    else:
        inner = [nested_svg(base, 0, 0, full, m['color'], 'a')]
    if len(m['parts']) > 1:
        b = full * BADGE_SCALE
        inner.append(f'<circle cx="{full - b / 2}" cy="{full - b / 2}" r="{b / 2}" fill="#fff"/>')
        inner.append(nested_svg(icons[m['parts'][1]], full - b, full - b, b, '', 'b'))
    return (f'<svg xmlns="http://www.w3.org/2000/svg" width="{px}" height="{px}" '
            f'viewBox="0 0 100 100">{"".join(inner)}</svg>')


def read_imagelist(lfm_text, name):
    """Decode Bitmap/BitmapAdv of an image list: {width: (count, raw BGRA)}."""
    m = re.search(r'\n  object ' + name + r': TImageList\n(.*?)\n  end\n', lfm_text, re.S)
    res = {}
    for pm in re.finditer(r'(Bitmap|BitmapAdv) = \{(.*?)\}', m.group(1), re.S):
        data = bytes.fromhex(re.sub(r'\s', '', pm.group(2)))
        pos = 0
        n = 1
        if pm.group(1) == 'BitmapAdv':
            n = struct.unpack('<I', data[2:6])[0]
            pos = 6
        for _ in range(n):
            sig = data[pos:pos + 2]
            c, w, h = struct.unpack('<III', data[pos + 2:pos + 14])
            if sig == b'Lz':
                sz = struct.unpack('<q', data[pos + 14:pos + 22])[0]
                raw = zlib.decompress(data[pos + 22:pos + 22 + sz])
                pos += 22 + sz
            else:
                raw = data[pos + 14:pos + 14 + w * h * c * 4]
                pos += 14 + w * h * c * 4
            res[w] = (c, raw)
    return res


def render_all(mapping, icons, keep_source, magick, workdir):
    images = {px: [] for px in SIZES}
    for i in range(ICON_COUNT):
        m = mapping[i]
        for px in SIZES:
            if m['parts'][0][0] == 'keep':
                count, raw = keep_source[px]
                off = i * px * px * 4
                im = Image.frombuffer('RGBA', (px, px), raw[off:off + px * px * 4], 'raw', 'BGRA', 0, 1).copy()
            else:
                svg = os.path.join(workdir, f'{i}_{px}.svg')
                png = os.path.join(workdir, f'{i}_{px}.png')
                with open(svg, 'w', encoding='utf-8') as f:
                    f.write(build_svg(m, icons, px))
                subprocess.run([magick, '-background', 'none', 'rsvg:' + svg, 'PNG32:' + png], check=True)
                im = Image.open(png).convert('RGBA')
                if im.size != (px, px):
                    im = im.resize((px, px), Image.LANCZOS)
            images[px].append(im)
        print(f'\r{i + 1}/{ICON_COUNT}', end='', flush=True)
    print()
    return images


def resolution_data(images, px):
    raw = b''.join(im.tobytes('raw', 'BGRA') for im in images)
    comp = zlib.compress(raw, 9)
    return b'Lz' + struct.pack('<III', len(images), px, px) + struct.pack('<q', len(comp)) + comp


def hex_property(name, data):
    h = data.hex().upper()
    lines = [h[i:i + 64] for i in range(0, len(h), 64)]
    return f'    {name} = {{\n' + ''.join(f'      {l}\n' for l in lines) + '    }\n'


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument('--magick', default=shutil.which('magick'))
    args = ap.parse_args()
    if not args.magick:
        sys.exit('ImageMagick (magick) not found, pass --magick')

    lfm_text = open(LFM, encoding='utf-8', newline='').read()
    mapping = read_mapping()
    icons = fetch_icons(mapping)
    keep_source = read_imagelist(lfm_text, 'ImageListMain')
    with tempfile.TemporaryDirectory() as workdir:
        images = render_all(mapping, icons, keep_source, args.magick, workdir)

    adv = b'Li' + struct.pack('<I', len(SIZES) - 1) + b''.join(resolution_data(images[px], px) for px in SIZES[1:])
    block = (f'  object {LIST_NAME}: TImageList\n'
             '    Tag = 1\n'
             '    Scaled = True\n'
             '    OnGetWidthForPPI = ImageListGetWidthForPPI\n'
             '    Left = 141\n'
             '    Top = 64\n'
             + hex_property('Bitmap', resolution_data(images[SIZES[0]], SIZES[0]))
             + hex_property('BitmapAdv', adv)
             + '  end\n')

    existing = re.compile(r'  object ' + LIST_NAME + r': TImageList\n.*?\n  end\n', re.S)
    if existing.search(lfm_text):
        lfm_text = existing.sub(lambda _m: block, lfm_text, count=1)
    else:
        anchor = re.compile(r'(  object ' + INSERT_AFTER + r': TImageList\n.*?\n  end\n)', re.S)
        if not anchor.search(lfm_text):
            sys.exit(f'{INSERT_AFTER} not found in main.lfm')
        lfm_text = anchor.sub(lambda m: m.group(1) + block, lfm_text, count=1)
    with open(LFM, 'w', encoding='utf-8', newline='') as f:
        f.write(lfm_text)
    print(f'{LIST_NAME} written to {LFM}')


if __name__ == '__main__':
    main()
