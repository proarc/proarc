/*
 * Copyright (C) 2011 Jan Pokorsky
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

import cz.cas.lib.proarc.common.config.AppConfiguration;
import cz.cas.lib.proarc.common.config.ConfigurationProfile;
import cz.cas.lib.proarc.common.dao.Batch;
import cz.cas.lib.proarc.common.dao.Batch.State;
import cz.cas.lib.proarc.common.dao.BatchDao;
import cz.cas.lib.proarc.common.dao.BatchItem;
import cz.cas.lib.proarc.common.dao.BatchItem.FileState;
import cz.cas.lib.proarc.common.dao.BatchItem.ObjectState;
import cz.cas.lib.proarc.common.dao.BatchItemDao;
import cz.cas.lib.proarc.common.dao.BatchParams;
import cz.cas.lib.proarc.common.dao.BatchView;
import cz.cas.lib.proarc.common.dao.BatchViewFilter;
import cz.cas.lib.proarc.common.dao.DaoFactory;
import cz.cas.lib.proarc.common.dao.Transaction;
import cz.cas.lib.proarc.common.ocr.OcrProcessorFactory;
import cz.cas.lib.proarc.common.process.imports.FileSet.FileEntry;
import cz.cas.lib.proarc.common.process.imports.ImportFileScanner;
import cz.cas.lib.proarc.common.process.imports.ImportFolderStatus;
import cz.cas.lib.proarc.common.process.imports.ImportProcess;
import cz.cas.lib.proarc.common.process.imports.ImportProfile;
import cz.cas.lib.proarc.common.storage.DigitalObjectException;
import cz.cas.lib.proarc.common.storage.LocalStorage;
import cz.cas.lib.proarc.common.storage.LocalStorage.LocalObject;
import cz.cas.lib.proarc.common.storage.relation.RelationEditor;
import cz.cas.lib.proarc.common.user.UserProfile;
import jakarta.xml.bind.JAXB;
import java.io.File;
import java.io.FileNotFoundException;
import java.io.IOException;
import java.io.PrintWriter;
import java.io.StringWriter;
import java.net.URI;
import java.sql.Timestamp;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.List;
import java.util.Locale;
import java.util.ResourceBundle;
import java.util.Set;
import java.util.logging.Level;
import java.util.logging.Logger;

import static cz.cas.lib.proarc.common.process.MessageConsts.JHOVE_CANNOT_GENERATE_MIX;
import static cz.cas.lib.proarc.common.process.MessageConsts.JHOVE_CANNOT_GENERATE_MIX_KEY;
import static cz.cas.lib.proarc.common.process.MessageConsts.KAKADU_ILLEGAL_BAND_SIZE;
import static cz.cas.lib.proarc.common.process.MessageConsts.KAKADU_ILLEGAL_BAND_SIZE_KEY;
import static cz.cas.lib.proarc.common.process.MessageConsts.KAKADU_ONLY_UNCOMPRESS_FILE;
import static cz.cas.lib.proarc.common.process.MessageConsts.KAKADU_ONLY_UNCOMPRESS_FILE_KEY;
import static cz.cas.lib.proarc.common.process.MessageConsts.KAKADU_VALID_SUFFICES;
import static cz.cas.lib.proarc.common.process.MessageConsts.KAKADU_VALID_SUFFICES_KEY;
import static cz.cas.lib.proarc.common.process.MessageConsts.LINUX_NO_SPACE_LEFT;
import static cz.cas.lib.proarc.common.process.MessageConsts.LINUX_NO_SPACE_LEFT_KEY;
import static cz.cas.lib.proarc.common.process.MessageConsts.PERO_GENERATE_OCR_FOR;
import static cz.cas.lib.proarc.common.process.MessageConsts.PERO_GENERATE_OCR_FOR_KEY;
import static cz.cas.lib.proarc.common.process.MessageConsts.PROARC_APPLICATION_HAS_BEEN_STOPPED;
import static cz.cas.lib.proarc.common.process.MessageConsts.PROARC_APPLICATION_HAS_BEEN_STOPPED_KEY;
import static cz.cas.lib.proarc.common.process.MessageConsts.PROARC_DUPLICATE_BLOB;
import static cz.cas.lib.proarc.common.process.MessageConsts.PROARC_DUPLICATE_BLOB_KEY;
import static cz.cas.lib.proarc.common.process.MessageConsts.PROARC_FOLDER_TRACKED_BY_ANOTHER_BATCH;
import static cz.cas.lib.proarc.common.process.MessageConsts.PROARC_FOLDER_TRACKED_BY_ANOTHER_BATCH_KEY;
import static cz.cas.lib.proarc.common.process.MessageConsts.PROARC_MISSING_OCR;
import static cz.cas.lib.proarc.common.process.MessageConsts.PROARC_MISSING_OCR_KEY;
import static cz.cas.lib.proarc.common.process.imports.ImportProcess.getTargetFolder;

/**
 *
 * @author Jan Pokorsky
 */
public class BatchManager {

    private static final Logger LOG = Logger.getLogger(BatchManager.class.getName());
    private static BatchManager INSTANCE;
    public static final String ROOT_ITEM_PID = "proarc:root_item";
    public static final String ROOT_ITEM_FILENAME = ".proarc_root.foxml";

    private AppConfiguration appConfig;
    private final DaoFactory daos;


    public AppConfiguration getAppConfig() {
        return appConfig;
    }


    /**
     * XXX replace with guice
     */
    public static void setInstance(AppConfiguration config, DaoFactory daos) {
        INSTANCE = new BatchManager(config, daos);
    }

    public static BatchManager getInstance() {
        return getInstance(null);
    }

    @Deprecated
    public static BatchManager getInstance(AppConfiguration config) {
        if (INSTANCE == null) {
            throw new IllegalStateException("set instance first!");
        }
        return INSTANCE;
    }

    /**
     * package private for unit tests
     */
    public BatchManager(AppConfiguration appConfig, DaoFactory daos) {
        if (appConfig == null) {
            throw new NullPointerException("appConfig");
        }
        if (daos == null) {
            throw new NullPointerException("daos");
        }
        this.appConfig = appConfig;
        this.daos = daos;
    }

    /**
     * Finds given object.
     *
     * @param batchId batch to find
     * @param pid     object ID to find
     * @return the object or {@code null}.
     */
    public BatchItemObject findBatchObject(int batchId, String pid) {
        if (pid == null || pid.isEmpty()) {
            throw new IllegalArgumentException("pid: " + pid);
        }
        List<BatchItemObject> result = findBatchObjects(batchId, pid);
        return result.isEmpty() ? null : result.get(0);
    }

    public List<BatchItemObject> findBatchObjects(int batchId, String pid) {
        return findBatchObjects(batchId, pid, null);
    }

    /**
     * Finds all objects of given batch.
     *
     * @param batchId batch to find
     * @param pid     object ID to find; can be {@code null}
     * @return list of objects in unspecified order.
     */
    public List<BatchItemObject> findBatchObjects(int batchId, String pid, BatchItem.ObjectState state) {
        BatchItemDao itemDao = daos.createBatchItem();
        Transaction tx = daos.createTransaction();
        itemDao.setTransaction(tx);
        pid = (pid == null || pid.isEmpty()) ? null : pid;
        String stateParam = state == null ? null : state.name();
        try {
            List<BatchItem> result = itemDao.find(batchId, pid, null, null, stateParam, BatchItem.Type.OBJECT.name());
            tx.commit();
            return toBatchObjects(result);
        } catch (Throwable t) {
            tx.rollback();
            throw new IllegalStateException(String.format("batchId: %s, pid: %s", batchId, pid), t);
        } finally {
            tx.close();
        }
    }

    /**
     * Finds objects of given batch prepared for ingest.
     *
     * @param batch batch to find
     * @return objects sorted according to RELS-EXT.
     */
    public List<BatchItemObject> findLoadedObjects(Batch batch) {
        List<BatchItemObject> items = findBatchObjects(batch.getId(), null, ObjectState.LOADED);
        if (batch.getState() == State.LOADING || batch.getState() == State.IMPORT_PLANNED) {
            // issue 245: scheduled or loading batches do not have created or complete
            //      the root object! Timestamp order should be sufficient here.
            return items;
        }
        LocalObject root = getRootObject(batch);
        RelationEditor relationEditor = new RelationEditor(root);
        List<String> members;
        try {
            members = relationEditor.getMembers();
        } catch (DigitalObjectException ex) {
            throw new IllegalStateException(batch.toString(), ex);
        }
        ArrayList<BatchItemObject> result = new ArrayList<BatchItemObject>(items.size());
        for (String member : members) {
            if (items.isEmpty()) {
                throw new IllegalStateException(String.format("Unknown %s in %s", member, batch));
            }
            for (int i = 0; i < items.size(); i++) {
                BatchItemObject item = items.get(i);
                if (member.equals(item.getPid())) {
                    result.add(item);
                    items.remove(i);
                    break;
                }
            }
        }
        return result;
    }

    private List<BatchItemObject> toBatchObjects(List<BatchItem> items) {
        ArrayList<BatchItemObject> result = new ArrayList<BatchItemObject>(items.size());
        URI batchRoot = getBatchRoot();
        for (BatchItem item : items) {
            result.add(new BatchItemObject(item, batchRoot));
        }
        return result;
    }

    public BatchView viewBatch(int batchId) {
        List<BatchView> view = viewBatch(new BatchViewFilter().setBatchIds(Collections.singletonList(batchId)).setOffset(0).setMaxCount(1), true);
        return view.get(0);
    }

    public List<BatchView> viewBatch(BatchViewFilter filter, boolean fetchAllData) {
        BatchDao dao = daos.createBatch();
        BatchItemDao itemDao = daos.createBatchItem();
        Transaction tx = daos.createTransaction();
        dao.setTransaction(tx);
        itemDao.setTransaction(tx);
        try {
            List<BatchView> result = dao.view(filter);
            Set<Batch.State> state = filter.getState();
            if (fetchAllData) {
                for (BatchView bv : result) {
                    Batch batchOriginal = get(bv.getId());
                    BatchParams params = batchOriginal.getParamsAsObject();
                    bv.setParameters(getImportantParams(params, bv.getProfileId()));
                }
            }
            if (state != null && !state.contains(Batch.State.INGESTING_FAILED)) {
                return result;
            }
            // issue 265: ingest failures are stored within object items
            StringBuilder sb = new StringBuilder(1024);
            int threshold = 3;
            for (BatchView bv : result) {
                if (Batch.State.INGESTING_FAILED.name().equals(bv.getState())) {
                    List<BatchItem> failures = itemDao.find(bv.getId(), null, null, null,
                            BatchItem.ObjectState.INGESTING_FAILED.name(), BatchItem.Type.OBJECT.name());
                    sb.setLength(0);
                    if (bv.getLog() != null) {
                        sb.append(bv.getLog()).append("\n\n");
                    }
                    int itemCounter = 0;
                    for (BatchItem failure : failures) {
                        if (itemCounter >= threshold) {
                            sb.append("...\n\nTotal errors: ").append(failures.size()).append('\n');
                            break;
                        }
                        String log = failure.getLog();
                        if (log != null) {
                            ++itemCounter;
                            sb.append(failure.getFile()).append('\n');
                            sb.append(log).append("\n\n");
                        }
                    }
                    if (sb.length() > 0) {
                        bv.setLog(sb.toString());
                    }
                }
            }
            return result;
        } finally {
            tx.close();
        }
    }

    static String getImportantParams(BatchParams params, String profileId) {
        if (params == null || profileId == null) {
            return "";
        }
        StringBuilder sb = new StringBuilder();
//        if (params.getSourceBatchId() != null) {
//            sb.append("Zdrojová dávka: ").append(params.getSourceBatchId()).append("\n");
//        }
//        if (params.getNextBatchId() != null) {
//            sb.append("Navazující dávka: ").append(params.getNextBatchId()).append("\n");
//        }
        if (params.getBagitArchives() != null) {
            sb.append("Archivy BagIt: ").append(params.getBagitArchives()).append("\n");
        }
        if (params.getCompletedUploads() != null) {
            sb.append("Nahrané archivy: ").append(params.getCompletedUploads()).append("\n");
        }
        if (profileId.startsWith("exportProfile") || profileId.startsWith("uploadProfile")
                || Batch.EXTERNAL_BAGIT.equals(profileId) || Batch.EXTERNAL_CESNET.equals(profileId)) {
            if (params.getTypeOfPackage() != null && !params.getTypeOfPackage().isEmpty()) {
                sb.append("Typ exportu: ").append(params.getTypeOfPackage()).append("\n");
            }
            if (params.getKrameriusInstanceId() != null && !params.getKrameriusInstanceId().isEmpty()) {
                sb.append("Instance Krameria: ").append(params.getKrameriusInstanceId()).append("\n");
            }
            if (params.getPolicy() != null && !params.getPolicy().isEmpty()) {
                sb.append("Příznak: ").append(params.getPolicy()).append("\n");
            }
            if (params.getLicense() != null && !params.getLicense().isEmpty()) {
                sb.append("Licence: ").append(params.getLicense()).append("\n");
            }
            if (params.getCollections() != null && !params.getCollections().isEmpty()) {
                sb.append("Sbírky: ").append(params.getCollections()).append("\n");
            }
            if (params.isUpdateCatalog() != null) {
                sb.append("Zápis do katalogu: ").append(getBooleanAs(params.isUpdateCatalog())).append("\n");
            }
            if (params.isUpdateMods() != null) {
                sb.append("Aktualizace MODS: ").append(getBooleanAs(params.isUpdateMods())).append("\n");
            }
            if (params.isIgnoreMissingUrnNbn() != null) {
                sb.append("Ignorace chybějícího URN:NBN: ").append(getBooleanAs(params.isIgnoreMissingUrnNbn())).append("\n");
            }
            if (params.isBagit() != null) {
                sb.append("Bagit export: ").append(getBooleanAs(params.isBagit())).append("\n");
            }
            if (params.isLtpCesnet() != null) {
                sb.append("Nahrání do LTP Cesnet: ").append(getBooleanAs(params.isLtpCesnet())).append("\n");
            }
            if (params.getExtendedArchivePackage() != null) {
                sb.append("Rozšířený archivní balík: ").append(getBooleanAs(params.getExtendedArchivePackage())).append("\n");
            }
            if (params.getDeleteRawScans() != null) {
                sb.append("Smazat surové skeny po BAGIT exportu: ").append(getBooleanAs(params.getDeleteRawScans())).append("\n");
            }
            if (params.getNoTifAvailableMessage() != null && !params.getNoTifAvailableMessage().isEmpty()) {
                sb.append("Zpráva (tiff není k dispozici): ").append(params.getNoTifAvailableMessage()).append("\n");
            }
        } else if (profileId.startsWith("internalProfile")) {
            if (params.getCatalogId() != null) {
                sb.append("Katalog: ").append(params.getCatalogId()).append("\n");
            }
            if (params.isPurge() != null) {
                sb.append("Trvalé smazání objektů: ").append(getBooleanAs(params.isPurge())).append("\n");
            }
            if (params.isRestore() != null) {
                sb.append("Obnova objektů: ").append(getBooleanAs(params.isRestore())).append("\n");
            }
        }
        if (params.getMetakatEngine() != null) {
            sb.append("MetaKat engine: ").append(params.getMetakatEngine()).append("\n");
        }
        if (params.getOcrProvider() != null) {
            sb.append("OCR služba: ").append(params.getOcrProvider()).append("\n");
        }
        if (params.getPeroOcrEngine() != null) {
            sb.append("PeroOCR engine: ").append(params.getPeroOcrEngine()).append("\n");
        }
        if (params.getTuzkaOcrEngine() != null) {
            sb.append("TuzkaOCR engine: ").append(params.getTuzkaOcrEngine()).append("\n");
        }
        if (params.getNotBefore() != null && params.getNotAfter() != null) {
            sb.append("Naplánováno mezi: ").append(params.getNotBefore()).append(" - ").append(params.getNotAfter()).append("\n");
        }
        if (params.getPids() != null && !params.getPids().isEmpty()) {
            sb.append("PIDs: ").append(params.getPids()).append("\n");
        }
        return sb.toString();
    }

    private static String getBooleanAs(Boolean booleanValue) {
        return Boolean.TRUE.equals(booleanValue) ? "Ano" : "Ne";
    }

    public List<BatchView> viewProcessingBatches(BatchViewFilter filter, UserProfile user) {
        BatchDao dao = daos.createBatch();
        BatchItemDao itemDao = daos.createBatchItem();
        Transaction tx = daos.createTransaction();
        dao.setTransaction(tx);
        itemDao.setTransaction(tx);
        try {
            List<BatchView> result = dao.view(filter);
            for (BatchView batchView : result) {
                batchView.setPageCount(batchView.getEstimateItemNumber() != null ? batchView.getEstimateItemNumber() : 0);
                batchView.setParentPid("SECRET");
//                batchView.setProfileId("SECRET");
                batchView.setLog("SECRET");
            }
            return result;
        } finally {
            tx.close();
        }
    }

    public Batch add(File folder, String title, UserProfile user, int itemNumber, Integer peroOcrEngine, String metakatEngine, Boolean isNightOnly, List<String> pids, ImportProcess.ImportOptions options) {
        Batch batch = new Batch();
        batch.setCreate(new Timestamp(System.currentTimeMillis()));
        batch.setDevice(options.getDevice());
        batch.setSoftware(options.getSoftware());
        batch.setEstimateItemNumber(itemNumber);
        String folderPath = relativizeBatchFile(folder);
        batch.setFolder(folderPath);
        batch.setGenerateIndices(options.isGenerateIndices());
        batch.setGeneratePageNumber(options.isGeneratePageNumber());
        batch.setPriority(options.getPriority());
        batch.setState(State.IMPORT_PLANNED);
        batch.setUpdated(new Timestamp(System.currentTimeMillis()));
        batch.setTitle(title);
        batch.setUserId(user.getId());
        batch.setProfileId(options.getConfig().getProfileId());
        batch.setNightOnly(isNightOnly);

        BatchParams params = new BatchParams();
        params.setPids(pids);
        params.setGeneratePageType(options.isGeneratePageType());
        params.setPeroOcrEngine(peroOcrEngine);
        BatchParams ocrSelection = options.getOcrSelection();
        OcrProcessorFactory.configure(params, options.getConfig(),
                ocrSelection == null ? null : ocrSelection.getOcrProvider(),
                ocrSelection == null ? null : ocrSelection.getTuzkaOcrEngine());
        params.setMetakatEngine(metakatEngine);
        batch.setParamsFromObject(params);

        Batch updated = update(batch);
        updateFolderStatus(updated);

        if (isNightOnly) {
            updated = WorkWindow.scheduleBatch(batch);
        }

        return updated;
    }

    public Batch add(String pid, UserProfile user, String profile, State state, Boolean isNightOnly, String priority, BatchParams params) {
        Batch batch = new Batch();
        batch.setCreate(new Timestamp(System.currentTimeMillis()));
        batch.setDevice(null);
        batch.setSoftware(null);
        batch.setEstimateItemNumber(null);
        batch.setFolder(pid);
        batch.setPriority(priority);
        batch.setState(state);
        batch.setUpdated(new Timestamp(System.currentTimeMillis()));
        batch.setTitle(pid);
        batch.setUserId(user.getId());
        batch.setProfileId(profile);
        batch.setNightOnly(isNightOnly);
        batch.setParamsFromObject(params);
        Batch updated = update(batch);

        if (isNightOnly) {
            updated = WorkWindow.scheduleBatch(updated);
        }

        return updated;
    }

    public Batch update(Batch update) {
        if (update == null) {
            throw new NullPointerException();
        }
        BatchDao batchDao = daos.createBatch();
        Transaction tx = daos.createTransaction();
        batchDao.setTransaction(tx);
        try {
            LOG.fine("Batch " + update.getId() + " state " + update.getState().name() + " - " + update.getLog());
            batchDao.update(update);
            tx.commit();
            return update;
        } catch (Throwable t) {
            tx.rollback();
            throw new IllegalStateException(String.valueOf(update), t);
        } finally {
            tx.close();
        }
    }

    public void updateFolderStatus(Batch batch) {
        File importFolder = resolveBatchFile(batch.getFolder());
        ImportFolderStatus ifs = new ImportFolderStatus(batch);
        JAXB.marshal(ifs, new File(importFolder, ImportFileScanner.IMPORT_STATE_FILENAME));
    }

    /**
     * Gets batch import folder status.
     *
     * @param batch
     * @return status or {@code null} in case of empty file (backward compatibility)
     * @throws FileNotFoundException missing batch import folder
     */
    public ImportFolderStatus getFolderStatus(Batch batch) throws FileNotFoundException {
        File importFolder = resolveBatchFile(batch.getFolder());
        ImportFileScanner.validateImportFolder(importFolder);
        File f = new File(importFolder, ImportFileScanner.IMPORT_STATE_FILENAME);
        ImportFolderStatus ifs = null;
        if (f.exists() && f.length() > 0) {
            ifs = JAXB.unmarshal(f, ImportFolderStatus.class);
        }
        return ifs;
    }

    public List<Batch> findLoadingBatches() {
        BatchDao batchDao = daos.createBatch();
        Transaction tx = daos.createTransaction();
        batchDao.setTransaction(tx);
        try {
            return batchDao.findLoadingBatches();
        } finally {
            tx.close();
        }
    }

    public List<Batch> findWaitingImportBatches() {
        BatchDao batchDao = daos.createBatch();
        Transaction tx = daos.createTransaction();
        batchDao.setTransaction(tx);
        try {
            return batchDao.findWaitingImportBatches();
        } finally {
            tx.close();
        }
    }

    public List<Batch> findWaitingExportBatches() {
        BatchDao batchDao = daos.createBatch();
        Transaction tx = daos.createTransaction();
        batchDao.setTransaction(tx);
        try {
            return batchDao.findWaitingExportBatches();
        } finally {
            tx.close();
        }
    }

    public List<Batch> findExportingBatches() {
        BatchDao batchDao = daos.createBatch();
        Transaction tx = daos.createTransaction();
        batchDao.setTransaction(tx);
        try {
            return batchDao.findExportingBatches();
        } finally {
            tx.close();
        }
    }

    public List<Batch> findUploadingBatches() {
        BatchDao batchDao = daos.createBatch();
        Transaction tx = daos.createTransaction();
        batchDao.setTransaction(tx);
        try {
            return batchDao.findUploadingBatches();
        } finally {
            tx.close();
        }

    }

    public List<Batch> findWaitingInternalExternalBatches() {
        BatchDao batchDao = daos.createBatch();
        Transaction tx = daos.createTransaction();
        batchDao.setTransaction(tx);
        try {
            return batchDao.findWaitingInternalExternalBatches();
        } finally {
            tx.close();
        }
    }

    public List<Batch> findInternalExternalRunningBatches() {
        BatchDao batchDao = daos.createBatch();
        Transaction tx = daos.createTransaction();
        batchDao.setTransaction(tx);
        try {
            return batchDao.findIntenalExternalRunningBatches();
        } finally {
            tx.close();
        }

    }

    public List<Batch> findWaitingCesnetBatches() {
        BatchDao batchDao = daos.createBatch();
        Transaction tx = daos.createTransaction();
        batchDao.setTransaction(tx);
        try {
            return batchDao.findWaitingCesnetBatches();
        } finally {
            tx.close();
        }
    }

    public List<Batch> findBatch(String pid, String processProfile, State state) {
        BatchDao batchDao = daos.createBatch();
        Transaction tx = daos.createTransaction();
        batchDao.setTransaction(tx);
        try {
            return batchDao.findBatch(pid, processProfile, state);
        } finally {
            tx.close();
        }
    }

    public String relativizeBatchFile(File file) {
        return file == null ? null : getBatchRoot().relativize(file.toURI()).toASCIIString();
    }

    public File resolveBatchFile(String file) {
        URI uri = getBatchRoot().resolve(file);
        return new File(uri);
    }

    public URI getBatchRoot() {
        try {
            return appConfig.getDefaultUsersHome().toURI();
        } catch (IOException ex) {
            throw new IllegalStateException(ex);
        }
    }

    public Batch get(int id) {
        BatchDao dao = daos.createBatch();
        Transaction tx = daos.createTransaction();
        dao.setTransaction(tx);
        try {
            return dao.find(id);
        } catch (Throwable t) {
            tx.rollback();
            throw new IllegalStateException(String.valueOf(id), t);
        } finally {
            tx.close();
        }
    }

    public BatchItemObject addLocalObject(Batch batchDb, LocalObject local) {
        File foxml = local.getFoxml();
        BatchItemDao bitemDao = daos.createBatchItem();
        Transaction tx = daos.createTransaction();
        bitemDao.setTransaction(tx);
        BatchItem batchItem = bitemDao.create();
        try {
            batchItem.setBatchId(batchDb.getId());
            batchItem.setFile(relativizeBatchFile(foxml));
            batchItem.setPid(local.getPid());
            batchItem.setState(ObjectState.LOADING.name());
            batchItem.setType(BatchItem.Type.OBJECT);
            bitemDao.update(batchItem);
            tx.commit();
            return new BatchItemObject(batchItem, getBatchRoot());
        } catch (Throwable ex) {
            tx.rollback();
            throw new IllegalStateException(String.valueOf(batchItem), ex);
        } finally {
            tx.close();
        }

    }

    public List<BatchItem> findBatchItemObject(ImportProcess.ImportOptions ctx, String originalFilename) {
        File tempBatchFolder = ctx.getTargetFolder();
        File foxml = new File(tempBatchFolder, originalFilename + ".foxml");
        BatchItemDao bitemDao = daos.createBatchItem();
        Transaction tx = daos.createTransaction();
        bitemDao.setTransaction(tx);

        try {
            List<BatchItem> batchItems = bitemDao.find(ctx.getBatch().getId(), null, null, relativizeBatchFile(foxml),
                    BatchItem.ObjectState.LOADED.name(), BatchItem.Type.OBJECT.name());
            return batchItems;
        } finally {
            tx.close();
        }
    }

    public LocalObject getRootObject(Batch batch) {
        File folder = resolveBatchFile(batch.getFolder());
        LocalStorage storage = new LocalStorage();
        File targetBatchFolder = getTargetFolder(folder, appConfig.getImportConfiguration(findImportProfile(batch.getId(), batch.getProfileId())));
        if (!targetBatchFolder.exists()) {
            throw new IllegalStateException(
                    String.format("Cannot resolve folder path: %s for %s!", targetBatchFolder, batch));
        }
        File root = new File(targetBatchFolder, ROOT_ITEM_FILENAME);
        LocalObject loRoot;
        if (root.exists()) {
            loRoot = storage.load(ROOT_ITEM_PID, root);
        } else {
            loRoot = storage.create(ROOT_ITEM_PID, root);
        }
        return loRoot;
    }

    private ConfigurationProfile findImportProfile(Integer batchId, String profileId) {
        ConfigurationProfile profile = appConfig.getProfiles().getProfile(ImportProfile.PROFILES, profileId);
        if (profile == null) {
            LOG.log(Level.SEVERE, "Batch {3}: Unknown profile: {0}! Check {1} in proarc.cfg",
                    new Object[]{ImportProfile.PROFILES, profileId, batchId});
            return null;
        }
        return profile;
    }

    public void addFileItem(int batchId, String pid, FileState state, List<FileEntry> files) {
        BatchItemDao bitemDao = daos.createBatchItem();
        Transaction tx = daos.createTransaction();
        bitemDao.setTransaction(tx);
        String filename = null;
        try {
            for (FileEntry file : files) {
                filename = file.getFile().getName();
                addFileItem(batchId, pid, state.name(), filename, bitemDao);
            }
            tx.commit();
        } catch (Throwable ex) {
            tx.rollback();
            throw new IllegalStateException(
                    String.format("batch: %s, pid: %s, state: %s, file: %s", batchId, pid, state, filename),
                    ex);
        } finally {
            tx.close();
        }
    }

    private BatchItem addFileItem(int batchId, String pid, String state, String file, BatchItemDao bitemDao) {
        BatchItem bitem = bitemDao.create();
        bitem.setBatchId(batchId);
        bitem.setFile(file);
        bitem.setPid(pid);
        bitem.setState(state);
        bitem.setType(BatchItem.Type.FILE);
        bitemDao.update(bitem);
        return bitem;
    }

    public void update(AbstractBatchItem item) {
        update(item.getItem());
    }

    public void update(BatchItem item) {
        BatchItemDao bitemDao = daos.createBatchItem();
        Transaction tx = daos.createTransaction();
        bitemDao.setTransaction(tx);
        try {
            bitemDao.update(item);
            tx.commit();
        } catch (Throwable ex) {
            tx.rollback();
            throw new IllegalStateException(String.valueOf(item), ex);
        } finally {
            tx.close();
        }
    }

    public boolean excludeBatchObject(Batch batch, String pid) {
        return excludeBatchObject(batch, pid == null ? null : Collections.singleton(pid));
    }

    public boolean excludeBatchObject(Batch batch, Collection<String> pids) {
        if (batch == null) {
            throw new NullPointerException("batch");
        }
        if (pids == null || pids.isEmpty()) {
            throw new IllegalArgumentException("pid");
        }
        BatchItemDao bitemDao = daos.createBatchItem();
        Transaction tx = daos.createTransaction();
        bitemDao.setTransaction(tx);
        try {
            List<BatchItem> items;
            if (pids.isEmpty()) {
                items = bitemDao.find(batch.getId(), null, null, null, null, BatchItem.Type.OBJECT.name());
                items = filterBatchItems(items, pids);
            } else {
                items = bitemDao.find(batch.getId(), pids.iterator().next(), null, null, null, BatchItem.Type.OBJECT.name());
            }
            if (items.isEmpty()) {
                return false;
            }
            List<BatchItemObject> objs = toBatchObjects(items);
            for (BatchItemObject obj : objs) {
                obj.setState(ObjectState.EXCLUDED);
                bitemDao.update(obj.getItem());
            }
            removeChildRelation(batch, null, pids);
            tx.commit();
            return true;
        } catch (Throwable ex) {
            tx.rollback();
            throw new IllegalStateException(String.format("pid: %s, %s", pids, batch), ex);
        } finally {
            tx.close();
        }
    }

    private List<BatchItem> filterBatchItems(List<BatchItem> items, Collection<String> pids) {
        if (items.isEmpty()) {
            return items;
        } else if (pids == null || pids.isEmpty()) {
            return Collections.emptyList();
        }
        ArrayList<BatchItem> result = new ArrayList<BatchItem>(pids.size());
        for (BatchItem item : items) {
            if (pids.contains(item.getPid())) {
                result.add(item);
            }
        }
        return result;
    }

    public boolean addChildRelation(Batch batch, String parentPid, String childPid) throws DigitalObjectException {
        if (batch == null) {
            throw new NullPointerException("batch");
        }
        LocalObject rootObject;
        if (parentPid == null) {
            rootObject = getRootObject(batch);
        } else {
            throw new UnsupportedOperationException();
        }
        RelationEditor relationEditor = new RelationEditor(rootObject);
        List<String> members = relationEditor.getMembers();
        if (members.contains(childPid)) {
            return false;
        }
        members.add(childPid);
        relationEditor.setMembers(members);
        relationEditor.write(relationEditor.getLastModified(), null);
        rootObject.flush();
        return true;
    }

    boolean removeChildRelation(Batch batch, String parentPid, Collection<String> childPid) throws DigitalObjectException {
        if (batch == null) {
            throw new NullPointerException("batch");
        }
        LocalObject rootObject;
        if (parentPid == null) {
            rootObject = getRootObject(batch);
        } else {
            throw new UnsupportedOperationException();
        }
        RelationEditor relationEditor = new RelationEditor(rootObject);
        List<String> members = relationEditor.getMembers();
        boolean changed = members.removeAll(childPid);
        if (changed) {
            relationEditor.setMembers(members);
            relationEditor.write(relationEditor.getLastModified(), null);
            rootObject.flush();
        }
        return changed;
    }

    /**
     * Clears all batch items and RELS-EXTs
     *
     * @param batch batch to reset
     */
    public void resetBatch(Batch batch) {
        if (batch == null) {
            throw new NullPointerException("batch");
        }
        Batch.State originalBatchState = batch.getState();
        batch.setState(State.IMPORT_PLANNED);
        batch.setUpdated(new Timestamp(System.currentTimeMillis()));
        batch.setLog(null);
        BatchDao dao = daos.createBatch();
        BatchItemDao itemDao = daos.createBatchItem();
        Transaction tx = daos.createTransaction();
        dao.setTransaction(tx);
        itemDao.setTransaction(tx);
        try {
            dao.update(batch);
            itemDao.removeItems(batch.getId());
            tx.commit();
        } catch (Throwable t) {
            tx.rollback();
            throw new IllegalStateException(String.format("batch: %s", batch), t);
        } finally {
            tx.close();
        }
    }

    public static String toString(Throwable ex) {
        StringWriter sw = new StringWriter();
//        ex.printStackTrace();
        ex.printStackTrace(new PrintWriter(sw, true));
        String log = sw.toString();
        return processLog(log);
    }

    private static String processLog(String log) {
        if (log == null || log.isEmpty()) {
            return null;
        } else {
            String key = null;
            if (log.contains(JHOVE_CANNOT_GENERATE_MIX)) {
                key = JHOVE_CANNOT_GENERATE_MIX_KEY;
            } else if (log.contains(KAKADU_ILLEGAL_BAND_SIZE)) {
                key = KAKADU_ILLEGAL_BAND_SIZE_KEY;
            } else if (log.contains(KAKADU_ONLY_UNCOMPRESS_FILE)) {
                key = KAKADU_ONLY_UNCOMPRESS_FILE_KEY;
            } else if (log.contains(KAKADU_VALID_SUFFICES)) {
                key = KAKADU_VALID_SUFFICES_KEY;
            } else if (log.contains(LINUX_NO_SPACE_LEFT)) {
                key = LINUX_NO_SPACE_LEFT_KEY;
            } else if (log.contains(PERO_GENERATE_OCR_FOR)) {
                key = PERO_GENERATE_OCR_FOR_KEY;
            } else if (log.contains(PROARC_APPLICATION_HAS_BEEN_STOPPED)) {
                key = PROARC_APPLICATION_HAS_BEEN_STOPPED_KEY;
            } else if (log.contains(PROARC_DUPLICATE_BLOB)) {
                key = PROARC_DUPLICATE_BLOB_KEY;
            } else if (log.contains(PROARC_FOLDER_TRACKED_BY_ANOTHER_BATCH)) {
                key = PROARC_FOLDER_TRACKED_BY_ANOTHER_BATCH_KEY;
            } else if (log.contains(PROARC_MISSING_OCR)) {
                key = PROARC_MISSING_OCR_KEY;
            }

            if (key == null) {
                return log;
            } else {
                Locale locale = new Locale("cs");
                ResourceBundle serverMessages = ResourceBundle.getBundle("cz.cas.lib.proarc.common.config.serverMessages", locale);
                return serverMessages.getString(key);
            }
        }
    }

    public void deleteBatch(int batchId) {
        BatchDao dao = daos.createBatch();
        BatchItemDao itemDao = daos.createBatchItem();
        Transaction tx = daos.createTransaction();
        dao.setTransaction(tx);
        itemDao.setTransaction(tx);
        try {
            itemDao.removeItems(batchId);
            dao.removeBatch(batchId);
            tx.commit();
        } catch (Throwable t) {
            tx.rollback();
            throw t;
        } finally {
            tx.close();
        }
    }

    public static abstract class AbstractBatchItem {

        protected final BatchItem item;

        public AbstractBatchItem(BatchItem item) {
            this.item = item;
        }

        public BatchItem getItem() {
            return item;
        }

        public Integer getId() {
            return item.getId();
        }

        public Integer getBatchId() {
            return item.getBatchId();
        }

        public String getPid() {
            return item.getPid();
        }

        public String getLog() {
            return item.getLog();
        }

        public void setLog(String log) {
            item.setLog(log);
        }

        @Override
        public String toString() {
            return getClass().getSimpleName() + " as " + item.toString();
        }
    }

    public static class BatchItemObject extends AbstractBatchItem {

        private final URI root;

        BatchItemObject(BatchItem item, URI root) {
            super(item);
            this.root = root;
        }

        public File getFile() {
            URI uri = root.resolve(item.getFile());
            return new File(uri);
        }

        public ObjectState getState() {
            String state = item.getState();
            return state == null ? null : ObjectState.valueOf(state);
        }

        public void setState(ObjectState state) {
            item.setState(state == null ? null : state.name());
        }

    }

}
