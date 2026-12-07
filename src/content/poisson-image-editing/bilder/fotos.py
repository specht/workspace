#!/usr/bin/env python3
"""Writes the pictures students work with into src/static/poisson-image-editing/,
small enough that a solve in Python or Ruby takes seconds:

- lake.png (320 x 200): the glacier lake Jökulsárlón at sunset, with the ice
  floe the membrane removes and the sky the balloon goes into
- hot-air-balloon.png (60 x 60): the balloon with blue sky around it
- balloon.png (224 x 175): the whole balloon photo, with the moon
- phone-box.png (224 x 168): the phone box in Chester
- bricks.png and text.png (240 x 160): the brick wall of »Image Quilting« and
  the word to put on it, dark blue on paper
- coffee.png (96 x 96): the coffee beans of »Image Quilting«, lit unevenly,
  so that the photo repeated two by two shows edges

    src/content/poisson-image-editing/bilder/fotos.py
"""
import os
from PIL import Image, ImageDraw, ImageFont

HERE = os.path.dirname(os.path.abspath(__file__))
QUILTING = os.path.join(HERE, '..', '..', 'image-quilting', 'bilder')
OUT = os.path.join(HERE, '..', '..', '..', 'static', 'poisson-image-editing')
FONT = '/usr/share/fonts/truetype/dejavu/DejaVuSans-Bold.ttf'


def cover(im, w, h):
    """scaled so that it covers w x h, then the top left part"""
    f = max(w / im.width, h / im.height)
    im = im.resize((round(im.width * f), round(im.height * f)), Image.LANCZOS)
    return im.crop((0, 0, w, h))


def save(im, name):
    im.save(os.path.join(OUT, name), optimize=True)
    print(name, im.size)


def text_picture(w, h, size=40):
    im = Image.new('RGB', (w, h), (250, 248, 240))
    ImageDraw.Draw(im).text((w / 2, h / 2), 'Poisson', font=ImageFont.truetype(FONT, size),
                            fill=(20, 30, 120), anchor='mm')
    return im


def coffee(size):
    beans = Image.open(os.path.join(QUILTING, 'coffee-beans.jpg')).convert('RGB')
    return cover(beans, size, size)


if __name__ == '__main__':
    lake = Image.open(os.path.join(HERE, 'lake-jokulsarlon.jpg')).convert('RGB')
    save(lake.crop((0, 0, 1600, 1000)).resize((320, 200), Image.LANCZOS), 'lake.png')
    balloon = Image.open(os.path.join(HERE, 'balloon-moon.jpg')).convert('RGB')
    save(balloon.crop((170, 340, 1010, 1180)).resize((60, 60), Image.LANCZOS), 'hot-air-balloon.png')
    save(balloon.resize((224, 175), Image.LANCZOS), 'balloon.png')
    box = Image.open(os.path.join(HERE, 'phone-box-chester.jpg')).convert('RGB')
    save(box.resize((224, 168), Image.LANCZOS), 'phone-box.png')
    save(cover(Image.open(os.path.join(QUILTING, 'bricks-wall.jpg')).convert('RGB'), 240, 160), 'bricks.png')
    save(text_picture(240, 160), 'text.png')
    save(coffee(96), 'coffee.png')
