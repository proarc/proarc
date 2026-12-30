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
package cz.cas.lib.proarc.common.process.external;

import cz.cas.lib.proarc.common.config.AppConfiguration;
import cz.cas.lib.proarc.common.dao.BatchParams;
import cz.cas.lib.proarc.common.ocr.AltoDatastream;
import cz.cas.lib.proarc.common.ocr.OcrProcessor;
import cz.cas.lib.proarc.common.ocr.OcrProcessorFactory;
import cz.cas.lib.proarc.common.process.export.mets.MetsUtils;
import cz.cas.lib.proarc.common.process.imports.ImportProfile;
import cz.cas.lib.proarc.common.storage.BinaryEditor;
import cz.cas.lib.proarc.common.storage.FoxmlUtils;
import cz.cas.lib.proarc.common.storage.ProArcObject;
import cz.cas.lib.proarc.common.storage.Storage;
import cz.cas.lib.proarc.common.storage.StringEditor;
import cz.cas.lib.proarc.common.storage.akubra.AkubraConfiguration;
import cz.cas.lib.proarc.common.storage.akubra.AkubraStorage;
import cz.cas.lib.proarc.common.storage.akubra.AkubraUtils;
import jakarta.ws.rs.core.MediaType;
import java.io.File;
import java.io.IOException;
import java.io.InputStream;
import java.io.InterruptedIOException;
import java.io.StringWriter;
import java.nio.file.Files;
import java.util.Arrays;
import java.util.List;
import java.util.Locale;

/** Shared scheduling work for OCR of a folder or existing repository objects. */
public class OcrProcess {

    private final AppConfiguration config;
    private final AkubraConfiguration akubraConfiguration;
    private StringWriter currentOcrLog;
    private String currentOcrImage;

    public OcrProcess(AppConfiguration config, AkubraConfiguration akubraConfiguration) throws IOException {
        this.config = config;
        this.akubraConfiguration = akubraConfiguration;
    }

    public Result generateAlto(List<String> pids, File folder, BatchParams params) {
        Result result = new Result();
        currentOcrLog = null;
        currentOcrImage = null;
        try {
            if (folder != null) {
                File[] files = folder.listFiles();
                if (files == null || !folder.canWrite()) throw new IOException("Cannot access OCR folder: " + folder);
                Arrays.sort(files);
                for (File file : files) {
                    if (file.isFile() && supportedImage(file)) generateOCR(file, params);
                }
            } else if (pids != null && !pids.isEmpty()) {
                for (String pid : pids) generateForObject(pid, params);
            } else {
                throw new IllegalArgumentException("Missing OCR source folder or PIDs");
            }
        } catch (Exception ex) {
            result.setException(new IOException("OCR failed for " + currentOcrImage
                    + System.lineSeparator() + (currentOcrLog == null ? "" : currentOcrLog), ex));
        }
        return result;
    }

    private boolean supportedImage(File file) {
        String name = file.getName().toLowerCase(Locale.ROOT);
        return name.endsWith(".jpg") || name.endsWith(".jpeg") || name.endsWith(".tif")
                || name.endsWith(".tiff") || name.endsWith(".png");
    }

    private void generateForObject(String pid, BatchParams params) throws Exception {
        currentOcrImage = pid;
        currentOcrLog = null;
        if (!Storage.AKUBRA.equals(config.getTypeOfStorage())) {
            throw new IllegalStateException("Unsupported type of storage: " + config.getTypeOfStorage());
        }
        AkubraStorage storage = AkubraStorage.getInstance(akubraConfiguration);
        ProArcObject object = storage.find(pid);
        File parent = new File(config.getConfigHome(), "temp");
        Files.createDirectories(parent.toPath());
        File work = Files.createTempDirectory(parent.toPath(), "ocr-").toFile();
        try {
            File image = new File(work, FoxmlUtils.pidAsUuid(pid) + ".jpg");
            try (InputStream input = AkubraUtils.getDatastreamDissemination((AkubraStorage.AkubraObject) object, "FULL")) {
                Files.copy(input, image.toPath());
            }
            File[] outputs = generateOCR(image, params);
            AltoDatastream.importAlto(object, outputs[1].toURI(), null);
            MediaType mime = MediaType.TEXT_PLAIN_TYPE;
            BinaryEditor editor = BinaryEditor.dissemination(object, StringEditor.OCR_ID, mime);
            if (editor == null) {
                editor = new BinaryEditor(object, FoxmlUtils.managedProfile(StringEditor.OCR_ID, mime, StringEditor.OCR_LABEL));
            }
            editor.write(outputs[0], editor.getLastModified(), null);
            object.flush();
        } finally {
            MetsUtils.deleteFolder(work);
        }
    }

    private File[] generateOCR(File image, BatchParams params) throws IOException {
        if (Thread.currentThread().isInterrupted()) throw new InterruptedIOException("OCR interrupted");
        currentOcrImage = image.getAbsolutePath();
        currentOcrLog = new StringWriter();
        ImportProfile profile = config.getImportConfiguration();
        File[] outputs = OcrProcessor.getOcrFiles(image, profile.getPlainOcrFileSuffix(), profile.getAltoFileSuffix());
        OcrProcessor processor = OcrProcessorFactory.create(profile, params, currentOcrLog);
        if (!processor.process(image.getAbsolutePath(), outputs[0].getAbsolutePath(), outputs[1].getAbsolutePath())
                || !outputs[0].isFile() || !outputs[1].isFile()) {
            throw new IOException("Missing OCR/ALTO results for " + image);
        }
        return outputs;
    }

    public static class Result {
        private Exception exception;

        public Exception getException() {
            return exception;
        }

        public void setException(Exception exception) {
            this.exception = exception;
        }
    }
}
