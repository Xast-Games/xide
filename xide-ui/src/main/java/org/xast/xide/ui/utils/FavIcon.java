package org.xast.xide.ui.utils;

import java.awt.image.BufferedImage;

public class FavIcon {
    private BufferedImage image;

    FavIcon(BufferedImage image) {
        this.image = image;
    }

    public BufferedImage getImage() {
        return image;
    }
}
