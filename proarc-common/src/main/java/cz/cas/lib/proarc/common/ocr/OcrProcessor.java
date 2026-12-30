/*
 * Copyright (C) 2026 Lukas Sykora
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program. If not, see <http://www.gnu.org/licenses/>.
 */
package cz.cas.lib.proarc.common.ocr;

import java.io.File;
import java.io.IOException;

/** A page OCR service producing plain UTF-8 text and ALTO XML. */
public interface OcrProcessor {

    boolean process(String imagePath, String txtPath, String altoPath) throws IOException;

    default boolean generate(File image, String textSuffix, String altoSuffix) throws IOException {
        File[] outputs = getOcrFiles(image, textSuffix, altoSuffix);
        return process(image.getAbsolutePath(), outputs[0].getAbsolutePath(), outputs[1].getAbsolutePath());
    }

    static File[] getOcrFiles(File image, String textSuffix, String altoSuffix) {
        String path = image.getAbsolutePath();
        int dot = path.lastIndexOf('.');
        String base = dot > path.lastIndexOf(File.separatorChar) ? path.substring(0, dot) : path;
        return new File[]{new File(base + textSuffix), new File(base + altoSuffix)};
    }
}
