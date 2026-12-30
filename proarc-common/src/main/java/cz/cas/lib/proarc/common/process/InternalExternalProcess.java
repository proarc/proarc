/*
 * Copyright (C) 2023 Lukas Sykora
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program. If not, see <http://www.gnu.org/licenses/>.
 */
package cz.cas.lib.proarc.common.process;

import cz.cas.lib.proarc.common.actions.ReindexDigitalObjects;
import cz.cas.lib.proarc.common.config.AppConfiguration;
import cz.cas.lib.proarc.common.dao.Batch;
import cz.cas.lib.proarc.common.dao.BatchParams;
import cz.cas.lib.proarc.common.dao.BatchUtils;
import cz.cas.lib.proarc.common.process.export.ExportDispatcher;
import cz.cas.lib.proarc.common.process.external.OcrProcess;
import cz.cas.lib.proarc.common.process.external.PdfaProcess;
import cz.cas.lib.proarc.common.process.external.ThumbnailPdfProcess;
import cz.cas.lib.proarc.common.process.external.bagit.BagitProcess;
import cz.cas.lib.proarc.common.process.external.bagit.MissingSourceDirectoryException;
import cz.cas.lib.proarc.common.process.external.cesnet.CesnetCheckProcess;
import cz.cas.lib.proarc.common.process.external.cesnet.CesnetProcess;
import cz.cas.lib.proarc.common.process.internal.CatalogUpdateProcess;
import cz.cas.lib.proarc.common.process.internal.DeleteProcess;
import cz.cas.lib.proarc.common.process.internal.LoggingMetadataBackfillProcess;
import cz.cas.lib.proarc.common.process.internal.Mods38UpgradeProcess;
import cz.cas.lib.proarc.common.process.internal.ValidationProcess;
import cz.cas.lib.proarc.common.storage.akubra.AkubraConfiguration;
import cz.cas.lib.proarc.common.user.UserManager;
import cz.cas.lib.proarc.common.user.UserProfile;
import cz.cas.lib.proarc.common.user.UserUtil;
import java.io.File;
import java.io.IOException;
import java.sql.Timestamp;
import java.util.List;
import java.util.Locale;
import java.util.logging.Logger;

import static cz.cas.lib.proarc.common.dao.BatchUtils.finishedExternalSuccessfully;
import static cz.cas.lib.proarc.common.dao.BatchUtils.finishedExternalWithError;
import static cz.cas.lib.proarc.common.dao.BatchUtils.finishedInternalSuccessfully;
import static cz.cas.lib.proarc.common.dao.BatchUtils.finishedInternalWithError;
import static cz.cas.lib.proarc.common.dao.BatchUtils.finishedInternalWithWarning;
import static cz.cas.lib.proarc.common.dao.BatchUtils.finishedSuccessfully;

/**
 * Other process
 * {@link #start() runs} the run other process than Export and Import
 *
 * @author Lukas Sykora
 */
public final class InternalExternalProcess implements Runnable {

    private static final Logger LOG = Logger.getLogger(InternalExternalProcess.class.getName());

    private final BatchManager batchManager;
    private final AppConfiguration config;
    private final AkubraConfiguration akubraConfiguration;
    private final UserProfile user;
    private final InternalExternalOptions options;

    InternalExternalProcess(InternalExternalOptions options, BatchManager batchManager, AppConfiguration config, AkubraConfiguration akubraConfiguration, UserProfile user) {
        this.batchManager = batchManager;
        this.config = config;
        this.akubraConfiguration = akubraConfiguration;
        this.user = user;
        this.options = options;
    }

    public Batch getBatch() {
        return options.getBatch();
    }

    /**
     * Prepares a new other process.
     * to run with {@link #start} immediately or later with {@link ExportDispatcher}.
     */
    public static InternalExternalProcess prepare(AppConfiguration config, AkubraConfiguration akubraConfig, Batch batch, BatchManager batchManager, UserProfile user, String log, Locale locale) throws IOException {
        InternalExternalOptions options = new InternalExternalOptions(config, batch, log, locale);
        InternalExternalProcess process = new InternalExternalProcess(options, batchManager, config, akubraConfig, user);
        return process;
    }

    /**
     * Prepares a new other process.
     * to run with {@link #start} immediately or later with {@link ExportDispatcher}.
     */
    public static InternalExternalProcess prepare(AppConfiguration config, AkubraConfiguration akubraConfig, Batch batch, BatchManager batchManager, UserProfile user, String log, Locale locale, File folder) throws IOException {
        InternalExternalOptions options = new InternalExternalOptions(config, batch, log, locale, folder);
        InternalExternalProcess process = new InternalExternalProcess(options, batchManager, config, akubraConfig, user);
        return process;
    }

    @Override
    public void run() {


        Batch batch = getBatch();

        if (batch.hasExternalProfile()) {
            batch = batchManager.get(batch.getId());
            if (batch == null || batch.getState() != Batch.State.EXTERNAL_PLANNED) return;
        }

        // Jsme v pracovní době a proces je odložený
        if (WorkWindow.isWorkingTime() && !WorkWindow.isNotAllowed(batch)) {

            WorkWindow.reschedule(batch);

            // znovu zařadit, ale NEspouštět
            InternalExternalDispatcher.getDefault().addInternalExternalProcess(this);

            return; // HOTOVO, žádná výjimka
        }

        start();
    }

    /**
     * Starts the process.
     *
     * @return the import batch
     */
    public Batch start() {
        Batch batch = options.getBatch();
        if (batch == null) {
            throw new IllegalStateException("Batch is null!");
        }
        if (batch.hasExternalProfile()) {
            batch = batchManager.get(batch.getId());
            if (batch == null) throw new IllegalStateException("Batch is null!");
            if (batch.getState() != Batch.State.EXTERNAL_PLANNED) return batch;
        }
        String profileId = batch.getProfileId();
        BatchParams params = batch.getParamsAsObject();
        if (params == null) {
            switch (profileId) {
                case Batch.EXTERNAL_BAGIT:
                case Batch.EXTERNAL_CESNET:
                case Batch.EXTERNAL_TUZKA:
                case Batch.EXTERNAL_PERO:
                case Batch.EXTERNAL_PDFA:
                case Batch.EXTERNAL_THUMBNAIL:
                    return finishedExternalWithError(batchManager, batch, batch.getFolder(), new Exception("Batch params are null."));
                case Batch.INTERNAL_VALIDATION:
                    return finishedInternalWithError(batchManager, batch, batch.getFolder(), new Exception("Batch params are null."));
                case Batch.INTERNAL_DELETION:
                    return finishedInternalWithError(batchManager, batch, batch.getFolder(), new Exception("Batch params are null."));
                case Batch.INTERNAL_UPGRADE_MODS_38:
                    return finishedInternalWithError(batchManager, batch, batch.getFolder(), new Exception("Batch params are null."));
                default:
                    return finishedInternalWithError(batchManager, batch, batch.getFolder(), new Exception("Batch params are null."));
            }
        }
        try {
            switch (profileId) {
                case Batch.EXTERNAL_BAGIT:
                    batch = BatchUtils.startWaitingExternalBatch(batchManager, batch);
                    return bagitProcess(batch, params);
                case Batch.EXTERNAL_CESNET:
                    batch = BatchUtils.startWaitingExternalBatch(batchManager, batch);
                    return cesnetProcess(batch, params);
                case Batch.EXTERNAL_CESNET_CHECK:
                    batch = BatchUtils.startWaitingExternalBatch(batchManager, batch);
                    return new CesnetCheckProcess(config, akubraConfiguration, batchManager, user, params.getPids()).run(batch,
                            next -> InternalExternalDispatcher.getDefault().addInternalExternalProcess(prepare(config,
                                    akubraConfiguration, next, batchManager, user, options.getLog(), options.getLocale())));
                case Batch.EXTERNAL_CESNET_CATALOG:
                    batch = BatchUtils.startWaitingExternalBatch(batchManager, batch);
                    return new CesnetCheckProcess(config, akubraConfiguration, batchManager, user).updateCatalog(batch);
                case Batch.EXTERNAL_TUZKA:
                case Batch.EXTERNAL_PERO:
                    batch = BatchUtils.startWaitingExternalBatch(batchManager, batch);
                    return ocrProcess(batch, params);
                case Batch.EXTERNAL_PDFA:
                    batch = BatchUtils.startWaitingExternalBatch(batchManager, batch);
                    return pdfaProcess(batch, params);
                case Batch.EXTERNAL_THUMBNAIL:
                    batch = BatchUtils.startWaitingExternalBatch(batchManager, batch);
                    return thumbnailProcess(batch, params);
                case Batch.INTERNAL_DELETION:
                    batch = BatchUtils.startWaitingInternalBatch(batchManager, batch);
                    return deleteObjectProcess(batch, params);
                case Batch.INTERNAL_VALIDATION:
                    batch = BatchUtils.startWaitingInternalBatch(batchManager, batch);
                    return validationProcess(batch, params);
                case Batch.INTERNAL_UPDATE_CATALOG_RECORDS:
                    return CatalogUpdateProcess.run(
                            config, akubraConfiguration, batchManager, user, batch, params, options.getLocale());
                case Batch.INTERNAL_BACKFILL_LOG_METADATA:
                    return LoggingMetadataBackfillProcess.run(akubraConfiguration, batchManager, batch);
                case Batch.INTERNAL_REINDEX:
                    batch = BatchUtils.startWaitingInternalBatch(batchManager, batch);
                    return reindexProcess(batch, params);
                case Batch.INTERNAL_UPGRADE_MODS_38:
                    batch = BatchUtils.startWaitingInternalBatch(batchManager, batch);
                    return upgradeMods38Process(batch);
                default:
                    return finishedInternalWithError(batchManager, batch, batch.getFolder(), new Exception("Unknown profile."));
            }
        } catch (Throwable t) {
            if (batch.hasExternalProfile()) {
                Batch latest = batchManager.get(batch.getId());
                if (latest != null && latest.getState() == Batch.State.STOPPED) return latest;
            }
            if (profileId.startsWith("externalProfile.")) {
                if (t instanceof MissingSourceDirectoryException) {
                    return finishedExternalWithError(batchManager, batch, batch.getFolder(), t.getMessage());
                }
                return finishedExternalWithError(batchManager, batch, batch.getFolder(),
                        t instanceof Exception ? (Exception) t : new Exception(t));
            }
            return BatchUtils.finishedInternalWithError(batchManager, batch, batch.getFolder(), t);
        }
    }

    private Batch ocrProcess(Batch batch, BatchParams params) {
        try {
            OcrProcess ocrProcess = new OcrProcess(config, akubraConfiguration);
            File folder = options.getFolder();
            if (folder == null && params.getImportFolder() != null) {
                folder = new File(params.getImportFolder());
            }
            OcrProcess.Result result = ocrProcess.generateAlto(params.getPids(), folder, params);
            if (result.getException() != null) {
                batch = finishedExternalWithError(this.batchManager, batch, batch.getFolder(), result.getException());
                throw result.getException();
            } else {
                batch = finishedExternalSuccessfully(this.batchManager, batch, batch.getFolder());
            }
            return batch;
        } catch (Exception ex) {
            return finishedExternalWithError(this.batchManager, batch, batch.getFolder(), ex);
        }
    }

    private Batch bagitProcess(Batch batch, BatchParams params) throws Exception {
        BagitProcess process = new BagitProcess(config, batchManager, user);
        return scheduleCesnetUpload(process.run(batch, params));
    }

    private Batch cesnetProcess(Batch batch, BatchParams params) throws Exception {
        return new CesnetProcess(config, batchManager, user).run(batch, params);
    }

    private Batch scheduleCesnetUpload(Batch result) {
        if (result.getState() == Batch.State.EXTERNAL_DONE) {
            try {
                Batch next = new CesnetProcess(config, batchManager, user).planAfterBagit(result);
                if (next != null) {
                    if (next.getState() == Batch.State.EXTERNAL_PLANNED) {
                        InternalExternalDispatcher.getDefault().addInternalExternalProcess(prepare(config, akubraConfiguration,
                                next, batchManager, user, options.getLog(), options.getLocale()));
                    }
                    result.setLog((result.getLog() == null ? "" : result.getLog() + "\n")
                            + "Navazující proces: " + next.getProfileId() + ", dávka " + next.getId()
                            + (next.getState() == Batch.State.EXTERNAL_FAILED ? "; " + next.getLog() : ""));
                    batchManager.update(result);
                }
            } catch (Exception ex) {
                result.setLog((result.getLog() == null ? "" : result.getLog() + "\n")
                        + "Proces byl dokončen; nahrávání do CESNETu se nepodařilo naplánovat: " + ex.getMessage());
                batchManager.update(result);
            }
        }
        return result;
    }

    private Batch pdfaProcess(Batch batch, BatchParams params) {
        try {
            PdfaProcess pdfaProcess = new PdfaProcess(config, akubraConfiguration);
            PdfaProcess.Result result = pdfaProcess.generatePdfA(params.getPids(), options.getFolder());
            if (result.getException() != null) {
                batch = finishedExternalWithError(this.batchManager, batch, batch.getFolder(), result.getException());
                throw result.getException();
            } else {
                batch = finishedExternalSuccessfully(this.batchManager, batch, batch.getFolder());
            }
            return batch;
        } catch (Exception ex) {
            return finishedExternalWithError(this.batchManager, batch, batch.getFolder(), ex);
        }
    }

    private Batch thumbnailProcess(Batch batch, BatchParams params) {
        try {
            ThumbnailPdfProcess thumbnailProcess = new ThumbnailPdfProcess(config, akubraConfiguration);
            ThumbnailPdfProcess.Result result = thumbnailProcess.generateThumbnail(params.getPids(), options.getFolder());
            if (result.getException() != null) {
                batch = finishedExternalWithError(this.batchManager, batch, batch.getFolder(), result.getException());
                throw result.getException();
            } else {
                batch = finishedExternalSuccessfully(this.batchManager, batch, batch.getFolder());
            }
            return batch;
        } catch (Exception ex) {
            return finishedExternalWithError(this.batchManager, batch, batch.getFolder(), ex);
        }
    }

    private Batch validationProcess(Batch batch, BatchParams params) {
        try {
            ValidationProcess validationProcess = new ValidationProcess(config, akubraConfiguration, params.getPids(), options.getLocale());
            ValidationProcess.Result result = validationProcess.validate(ValidationProcess.Type.VALIDATION);
            if (result.isStatusOk(false)) {
                batch = finishedInternalSuccessfully(this.batchManager, batch, batch.getFolder());
            } else if (result.isStatusOk(true)) {
                batch = finishedInternalWithWarning(this.batchManager, batch, batch.getFolder(), result.getMessages());
            } else {
                batch = finishedInternalWithError(this.batchManager, batch, batch.getFolder(), result.getMessages());
            }
            validationProcess.indexResult(batch);
            return batch;
        } catch (Exception ex) {
            return finishedInternalWithError(this.batchManager, batch, batch.getFolder(), ex);
        }
    }

    private Batch reindexProcess(Batch batch, BatchParams params) {
        try {
            ReindexDigitalObjects reindex = new ReindexDigitalObjects(
                    config, akubraConfiguration, user, null, null);
            for (String parentPid : params.getPids()) {
                reindex.reindex(parentPid, options.getLocale());
            }
            return finishedInternalSuccessfully(this.batchManager, batch, batch.getFolder());
        } catch (Exception ex) {
            return finishedInternalWithError(this.batchManager, batch, batch.getFolder(), ex);
        }
    }

    private Batch upgradeMods38Process(Batch batch) {
        try {
            Mods38UpgradeProcess process = new Mods38UpgradeProcess(akubraConfiguration);
            Mods38UpgradeProcess.Result result = process.upgrade();
            String log = result.toLog();
            return finishedSuccessfully(batchManager, batch,
                    akubraConfiguration.getObjectStorePath(), log, Batch.State.INTERNAL_DONE);
        } catch (Exception ex) {
            return finishedInternalWithError(batchManager, batch,
                    akubraConfiguration.getObjectStorePath(), ex);
        }
    }


    private Batch deleteObjectProcess(Batch batch, BatchParams params) {
        UserManager users = UserUtil.getDefaultManger();
        UserProfile user = users.find(batch.getUserId());

        if (params.getType() != null && ("orphan".equalsIgnoreCase(params.getType()) || "deleted".equalsIgnoreCase(params.getType()))) {
            try {
                DeleteProcess process = new DeleteProcess(config, akubraConfiguration, params.isPurge(), options.getLocale(), user);
                DeleteProcess.Result result = process.findAndDelete(params.getType());
                if (result.isStatusOk()) {
                    batch = finishedInternalSuccessfully(this.batchManager, batch, batch.getFolder());
                } else {
                    batch = finishedInternalWithError(this.batchManager, batch, batch.getFolder(), result.getResult());
                }
                return batch;
            } catch (Exception ex) {
                return finishedInternalWithError(this.batchManager, batch, batch.getFolder(), ex);
            }
        }

        try {
            DeleteProcess process = new DeleteProcess(config, akubraConfiguration, params.getPids(), params.isPurge(), params.isRestore(), params.getHierarchy(), options.getLocale(), user);
            DeleteProcess.Result result = process.deleteObject();
            if (result.isStatusOk()) {
                batch = finishedInternalSuccessfully(this.batchManager, batch, batch.getFolder());
            } else {
                batch = finishedInternalWithError(this.batchManager, batch, batch.getFolder(), result.getResult());
            }
            return batch;
        } catch (Exception ex) {
            return finishedInternalWithError(this.batchManager, batch, batch.getFolder(), ex);
        }
    }

    public static void resumeAll(BatchManager ibm, InternalExternalDispatcher dispatcher, AppConfiguration config, AkubraConfiguration akubraConfiguration) {
        List<Batch> batches2schedule = ibm.findWaitingInternalExternalBatches();
        for (Batch batch : batches2schedule) {
            try {
                InternalExternalProcess resume = InternalExternalProcess.resume(batch, ibm, config, akubraConfiguration);
                dispatcher.addInternalExternalProcess(resume);
            } catch (Exception ex) {
                if (batch.hasExternalProfile()) {
                    BatchUtils.finishedExternalWithError(ibm, batch, batch.getFolder(), ex);
                } else {
                    BatchUtils.finishedInternalWithError(ibm, batch, batch.getFolder(), ex);
                }
            }
        }
    }

    public static InternalExternalProcess resume(Batch batch, BatchManager ibm, AppConfiguration config, AkubraConfiguration akubraConfiguration) throws IOException {
        UserManager users = UserUtil.getDefaultManger();
        UserProfile user = users.find(batch.getUserId());
        // if necessary reset old computed batch items
        InternalExternalProcess process = InternalExternalProcess.prepare(config, akubraConfiguration, batch, ibm, user, "Resume internal process", new Locale("cs", "CZ"));
        return process;
    }

    public static void cancelPlannedBatch(Batch batch, BatchManager importManager, AppConfiguration appConfig, AkubraConfiguration akubraConfiguration) {
        batch.setState(Batch.State.STOPPED);
        batch.setUpdated(new Timestamp(System.currentTimeMillis()));
        importManager.update(batch);
    }

    public static void stopExternalBatch(Batch batch, BatchManager manager, AppConfiguration config, AkubraConfiguration akubra) {
        if (!batch.hasExternalProfile()) throw new IllegalArgumentException("Not an external process");
        cancelPlannedBatch(batch, manager, config, akubra);
        InternalExternalDispatcher dispatcher = InternalExternalDispatcher.getDefault();
        dispatcher.stopNow();
        dispatcher.restart();
        resumeAll(manager, dispatcher, config, akubra);
    }

    public static final class InternalExternalOptions {

        private AppConfiguration configuration;
        private Batch batch;
        private String log;
        private Locale locale;
        private File folder;

        public InternalExternalOptions(AppConfiguration config, Batch batch, String log, Locale locale) {
            this.configuration = config;
            this.batch = batch;
            this.log = log;
            this.locale = locale;
        }

        public InternalExternalOptions(AppConfiguration config, Batch batch, String log, Locale locale, File folder) {
            this.configuration = config;
            this.batch = batch;
            this.log = log;
            this.locale = locale;
            this.folder = folder;
        }

        public File getFolder() {
            return folder;
        }

        public void setFolder(File folder) {
            this.folder = folder;
        }

        public AppConfiguration getConfiguration() {
            return configuration;
        }

        public void setConfiguration(AppConfiguration configuration) {
            this.configuration = configuration;
        }

        public Batch getBatch() {
            return batch;
        }

        public void setBatch(Batch batch) {
            this.batch = batch;
        }

        public String getLog() {
            return log;
        }

        public void setLog(String log) {
            this.log = log;
        }

        public Locale getLocale() {
            return locale;
        }

        public void setLocale(Locale locale) {
            this.locale = locale;
        }
    }
}
