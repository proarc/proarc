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
package cz.cas.lib.proarc.webapp.server.rest.v1;

import com.fasterxml.jackson.annotation.JsonProperty;
import cz.cas.lib.proarc.common.config.AppConfiguration;
import cz.cas.lib.proarc.common.config.AppConfigurationException;
import cz.cas.lib.proarc.common.config.AppConfigurationFactory;
import cz.cas.lib.proarc.common.config.ConfigurationProfile;
import cz.cas.lib.proarc.common.dao.Batch;
import cz.cas.lib.proarc.common.dao.BatchParams;
import cz.cas.lib.proarc.common.dao.BatchUtils;
import cz.cas.lib.proarc.common.dao.BatchView;
import cz.cas.lib.proarc.common.dao.BatchViewFilter;
import cz.cas.lib.proarc.common.externalApp.ltpCesnet.CesnetTokenStore;
import cz.cas.lib.proarc.common.ocr.OcrProcessorFactory;
import cz.cas.lib.proarc.common.process.BatchManager;
import cz.cas.lib.proarc.common.process.BatchManager.BatchItemObject;
import cz.cas.lib.proarc.common.process.InternalExternalDispatcher;
import cz.cas.lib.proarc.common.process.InternalExternalProcess;
import cz.cas.lib.proarc.common.process.export.ExportProcess;
import cz.cas.lib.proarc.common.process.export.mets.MetsUtils;
import cz.cas.lib.proarc.common.process.external.bagit.BagitProcess;
import cz.cas.lib.proarc.common.process.external.cesnet.CesnetProcess;
import cz.cas.lib.proarc.common.process.imports.ImportDispatcher;
import cz.cas.lib.proarc.common.process.imports.ImportFileScanner;
import cz.cas.lib.proarc.common.process.imports.ImportFileScanner.Folder;
import cz.cas.lib.proarc.common.process.imports.ImportProcess;
import cz.cas.lib.proarc.common.process.imports.ImportProfile;
import cz.cas.lib.proarc.common.storage.DigitalObjectException;
import cz.cas.lib.proarc.common.storage.PageView;
import cz.cas.lib.proarc.common.storage.PageView.Item;
import cz.cas.lib.proarc.common.storage.Storage;
import cz.cas.lib.proarc.common.storage.akubra.AkubraConfiguration;
import cz.cas.lib.proarc.common.storage.akubra.AkubraConfigurationFactory;
import cz.cas.lib.proarc.common.storage.akubra.AkubraImport;
import cz.cas.lib.proarc.common.user.UserManager;
import cz.cas.lib.proarc.common.user.UserProfile;
import cz.cas.lib.proarc.common.user.UserUtil;
import cz.cas.lib.proarc.webapp.server.ServerMessages;
import cz.cas.lib.proarc.webapp.server.rest.DateTimeParam;
import cz.cas.lib.proarc.webapp.server.rest.ImportFolder;
import cz.cas.lib.proarc.webapp.server.rest.ProArcRequest;
import cz.cas.lib.proarc.webapp.server.rest.ProArcResponse;
import cz.cas.lib.proarc.webapp.server.rest.ProfileStates;
import cz.cas.lib.proarc.webapp.server.rest.RestException;
import cz.cas.lib.proarc.webapp.server.rest.SessionContext;
import cz.cas.lib.proarc.webapp.shared.rest.ImportResourceApi;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.ws.rs.Consumes;
import jakarta.ws.rs.DELETE;
import jakarta.ws.rs.DefaultValue;
import jakarta.ws.rs.FormParam;
import jakarta.ws.rs.GET;
import jakarta.ws.rs.POST;
import jakarta.ws.rs.PUT;
import jakarta.ws.rs.Path;
import jakarta.ws.rs.Produces;
import jakarta.ws.rs.QueryParam;
import jakarta.ws.rs.core.Context;
import jakarta.ws.rs.core.HttpHeaders;
import jakarta.ws.rs.core.MediaType;
import jakarta.ws.rs.core.Response.Status;
import jakarta.ws.rs.core.SecurityContext;
import jakarta.ws.rs.core.UriInfo;
import jakarta.xml.bind.annotation.XmlAccessType;
import jakarta.xml.bind.annotation.XmlAccessorType;
import jakarta.xml.bind.annotation.XmlElement;
import java.io.File;
import java.io.FileNotFoundException;
import java.io.IOException;
import java.net.URI;
import java.net.URISyntaxException;
import java.sql.Timestamp;
import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Set;
import java.util.logging.Level;
import java.util.logging.Logger;
import java.util.regex.Pattern;

import static cz.cas.lib.proarc.common.process.imports.ImportFileScanner.IMPORT_STATE_FILENAME;
import static cz.cas.lib.proarc.common.process.imports.ImportProcess.TMP_DIR_NAME;
import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.ERR_BATCH_CANNOT_BE_STOPED;
import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.ERR_NO_PERMISSION;
import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.PERMISSION_FUNCTION_CHECK_BATCH;
import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.PERMISSION_FUNCTION_PREPARE_BATCH;
import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.PERMISSION_FUNCTION_SYS_ADMIN;
import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.URL_API_VERSION_1;
import static cz.cas.lib.proarc.webapp.server.rest.UserPermission.canAccessImportBatch;
import static cz.cas.lib.proarc.webapp.server.rest.UserPermission.checkPermission;
import static cz.cas.lib.proarc.webapp.server.rest.UserPermission.hasPermission;

/**
 * Resource to handle imports.
 * <p>
 * /import/folder/ GET - lists subfolders; POST - import folder; DELETE - delete folder
 * /import/batch/ GET - lists imported folders; POST - import folder
 * /import/item/ GET - lists imported objects; POST - import folder
 *
 * @author Jan Pokorsky
 * @see <a href="http://127.0.0.1:8888/Editor/rest/import">test in dev mode</a>
 * @see <a href="http://127.0.0.1:8888/Editor/rest/application.wadl">WADL in dev mode</a>
 * @see <a href="http://127.0.0.1:8888/Editor/rest/application.wadl/xsd0.xsd">XML Scema in dev mode</a>
 */
@Deprecated
@Path(URL_API_VERSION_1 + "/" + ImportResourceApi.PATH)
public class ImportResourceV1 {

    private static final Logger LOG = Logger.getLogger(ImportResourceV1.class.getName());
    private static final Pattern INVALID_PATH_CONTENT = Pattern.compile("\\.\\.|//");

    private final HttpHeaders httpHeaders;
    // XXX inject with guice
    private final BatchManager importManager;
    private final AppConfiguration appConfig;
    private final AkubraConfiguration akubraConfiguration;

    protected final UserProfile user;
    private final SessionContext session;

    public ImportResourceV1(
            @Context SecurityContext securityCtx,
            @Context HttpHeaders httpHeaders,
            @Context UriInfo uriInfo,
            @Context HttpServletRequest httpRequest
            /*UserManager userManager*/
    ) throws AppConfigurationException {

        this.httpHeaders = httpHeaders;
        this.appConfig = AppConfigurationFactory.getInstance().defaultInstance();
        if (Storage.AKUBRA.equals(appConfig.getTypeOfStorage())) {
            this.akubraConfiguration = AkubraConfigurationFactory.getInstance().defaultInstance(appConfig.getConfigHome());
        } else {
            this.akubraConfiguration = null;
        }
        this.importManager = BatchManager.getInstance();
        session = SessionContext.from(httpRequest);
        user = session.getUser();
    }

    /**
     * Lists subfolders and their import states.
     *
     * @param parent    folder path relative to user's import folder
     * @param profileId profile ID
     * @return folder contents (path without initial slash and always terminated with slash: A/, A/B/)
     * @throws FileNotFoundException
     * @throws URISyntaxException
     */
    @Path(ImportResourceApi.FOLDER_PATH)
    @GET
    @Produces({MediaType.APPLICATION_XML, MediaType.APPLICATION_JSON})
    public ProArcResponse<ImportFolder> listFolder(
            @QueryParam(ImportResourceApi.IMPORT_FOLDER_PARENT_PARAM) @DefaultValue("") String parent,
            @QueryParam(ImportResourceApi.IMPORT_BATCH_PROFILE) String profileId,
            @QueryParam(ImportResourceApi.IMPORT_START_ROW_PARAM) @DefaultValue("-1") int startRow

    ) throws IOException, URISyntaxException {

        int endRow = 0;
        int total = 0;
        String parentPath = validateParentPath(parent);
        ImportProfile importProfile;
        if (profileId == null || profileId.isEmpty()) {
            importProfile = appConfig.getImportConfiguration();
        } else {
            ConfigurationProfile profile = findImportProfile(null, profileId);
            importProfile = appConfig.getImportConfiguration(profile);
        }

        URI userRoot = user.getImportFolder();
        URI path = (parentPath != null)
                // URI multi param constructor escapes input unlike single param constructor or URI.create!
                ? userRoot.resolve(new URI(null, null, parentPath, null))
                : userRoot;
        LOG.log(Level.FINE, "parent: {0} used as {1} resolved to {2}", new Object[]{parent, parentPath, path});

        ImportFileScanner scanner = new ImportFileScanner();
        List<Folder> subfolders = scanner.findSubfolders(new File(path), importProfile.createImporter());
        List<ImportFolder> result = new ArrayList<ImportFolder>();
        if (startRow < 0) {
            result = setResult(result, subfolders, userRoot, parentPath);
            startRow = 0;
            total = subfolders.size();
            endRow = startRow + total - 1;
        } else {
            int size = 100;
            List<Folder> selectedSubfolders = new ArrayList<>();
            for (int i = startRow; i < startRow + size; i++) {
                if (subfolders.size() - 1 < i) {
                    break;
                }
                selectedSubfolders.add(subfolders.get(i));
            }
            result = setResult(result, selectedSubfolders, userRoot, parentPath);
            total = subfolders.size();
            endRow = startRow + total - 1;
        }
        return new ProArcResponse<ImportFolder>(ProArcResponse.STATUS_SUCCESS, startRow, endRow, total, result);
    }

    private List<ImportFolder> setResult(List<ImportFolder> result, List<Folder> subfolders, URI userRoot, String parentPath) {
        for (Folder subfolder : subfolders) {
            String subfolderName = subfolder.getHandle().getName();
            String subfolderStatus = subfolder.getStatus().name();
            String subfolderPath = userRoot.relativize(subfolder.getHandle().toURI()).getPath();


            List<ProfileStates> states = new ArrayList();
            List<ConfigurationProfile> profiles = appConfig.getProfiles().getProfiles("import.profiles");
            for (ConfigurationProfile profile : profiles) {
                switch (profile.getId()) {
                    case ConfigurationProfile.DEFAULT_ARCHIVE_IMPORT:
                        states.add(createProfileStates(profile, subfolder.getStatusArchive(appConfig).name(), false, false, false, false, false, false));
                        break;
                    case ConfigurationProfile.DEFAULT_NDK_IMPORT:
                        states.add(createProfileStates(profile, subfolder.getStatusNdk(appConfig).name(), false, false, false, false, false, false));
                        break;
                    case ConfigurationProfile.DEFAULT_KRAMERIUS_IMPORT:
                        states.add(createProfileStates(profile, subfolder.getStatusKrameriusK4(appConfig).name(), true, false, false, false, false, false));
                        break;
                    case ConfigurationProfile.NDK_MONOGRAPH_KRAMERIUS_IMPORT:
                        states.add(createProfileStates(profile, subfolder.getStatusKrameriusNdkMonograph(appConfig).name(), true, true, false, false, false, false));
                        break;
                    case ConfigurationProfile.NDK_MONOGRAPH_TITLE_KRAMERIUS_IMPORT:
                        states.add(createProfileStates(profile, subfolder.getStatusKrameriusNdkMonographTitle(appConfig).name(), true, true, false, false, false, false));
                        break;
                    case ConfigurationProfile.NDK_PERIODICAL_KRAMERIUS_IMPORT:
                        states.add(createProfileStates(profile, subfolder.getStatusKrameriusNdkPeriodical(appConfig).name(), true, false, false, false, false, false));
                        break;
                    case ConfigurationProfile.STT_KRAMERIUS_IMPORT:
                        states.add(createProfileStates(profile, subfolder.getStatusKrameriusStt(appConfig).name(), true, false, false, false, false, false));
                        break;
                    case ConfigurationProfile.NDK_EMONOGRAPH_KRAMERIUS_IMPORT:
                        states.add(createProfileStates(profile, subfolder.getStatusKrameriusNdkEMonograph(appConfig).name(), false, false, false, false, false, false));
                        break;
                    case ConfigurationProfile.NDK_EMONOGRAPH_TITLE_KRAMERIUS_IMPORT:
                        states.add(createProfileStates(profile, subfolder.getStatusKrameriusNdkEMonographTitle(appConfig).name(), false, false, false, false, false, false));
                        break;
                    case ConfigurationProfile.NDK_EPERIODICAL_KRAMERIUS_IMPORT:
                        states.add(createProfileStates(profile, subfolder.getStatusKrameriusNdkEPeriodical(appConfig).name(), false, false, false, false, false, false));
                        break;
                    case ConfigurationProfile.REPLACE_STREAM_IMPORT:
                        states.add(createProfileStates(profile, subfolder.getStatusReplaceStream(appConfig).name(), true, true, false, false, false, false));
                        break;
                    case ConfigurationProfile.DEFAULT_SOUNDRECORDING_IMPORT:
                        states.add(createProfileStates(profile, subfolder.getStatusSoundrecording(appConfig).name(), true, true, true, false, null, false));
                        break;
                    case ConfigurationProfile.METACHECK_IMPORT:
                        states.add(createProfileStates(profile, subfolder.getStatusMetacheckImport(appConfig).name(), true, true, false, true, true, true));
                    default:
                        states.add(createProfileStates(profile, subfolder.getStatusDefault(appConfig).name(), true, true, true, false, null, false));
                }
            }
            ImportFolder folder = new ImportFolder(subfolderName, subfolderStatus, parentPath, subfolderPath, states);
            if (appConfig.isLtpCesnetExportEnabled() && hasPermission(user, PERMISSION_FUNCTION_PREPARE_BATCH)) {
                folder.setActions(Collections.singletonList(ImportResourceApi.CESNET_ACTION));
            }
            result.add(folder);
        }
        return result;
    }

    private ProfileStates createProfileStates(ConfigurationProfile profile, String state, boolean device, boolean software, boolean index, boolean metakatEngine, Boolean ocrEngine, Boolean pids) {
        return new ProfileStates(profile.getId(), state, createProfileParams(profile, device, software, index, metakatEngine, ocrEngine, pids));
    }

    private ProfileStates.Params createProfileParams(ConfigurationProfile profile, boolean device, boolean software, boolean indexAndType, boolean metakatEngine, Boolean ocrEngine, Boolean pids) {
        ImportProfile importProfile = appConfig.getImportConfiguration(profile);
        if (ocrEngine == null) {
            ocrEngine = importProfile.isOcrGenerationEnabled();
        }
        return new ProfileStates.Params(device, software, ocrEngine, metakatEngine, indexAndType, pids);
    }

    @POST
    @Path(ImportResourceApi.BATCH_PATH)
    @Produces({MediaType.APPLICATION_XML, MediaType.APPLICATION_JSON})
    public ProArcResponse<BatchView> newBatch(
            @FormParam(ImportResourceApi.IMPORT_BATCH_FOLDER) @DefaultValue("") String path,
            @FormParam(ImportResourceApi.NEWBATCH_DEVICE_PARAM) String device,
            @FormParam(ImportResourceApi.NEWBATCH_SOFTWARE_PARAM) String software,
            @FormParam(ImportResourceApi.NEWBATCH_INDICES_PARAM) @DefaultValue("true") boolean generateIndex,
            @FormParam(ImportResourceApi.NEWBATCH_PAGE_TYPE_PARAM) @DefaultValue("true") boolean generatePageType,
            @FormParam(ImportResourceApi.IMPORT_BATCH_PROFILE) String profileId,
            @FormParam(ImportResourceApi.IMPORT_BATCH_PRIORITY) @DefaultValue(Batch.PRIORITY_MEDIUM) String priority,
            @FormParam(ImportResourceApi.IMPORT_BATCH_USE_NEW_METADATA) @DefaultValue("false") boolean useNewMetadata,
            @FormParam(ImportResourceApi.IMPORT_BATCH_USE_ORIGINAL_METADATA) @DefaultValue("false") boolean useOriginalMetadata,
            @FormParam(ImportResourceApi.IMPORT_BATCH_PERO_OCR_ENGINE) Integer peroOcrEngine,
            @FormParam(ImportResourceApi.IMPORT_BATCH_METAKAT_ENGINE) String metakatEngine,
            @FormParam(ImportResourceApi.BATCH_NIGHT_ONLY) @DefaultValue("false") Boolean isNightOnly,
            @FormParam(ImportResourceApi.IMPORT_BATCH_PIDS) List<String> pids,
            @FormParam(ImportResourceApi.OCR_PROVIDER) String ocrProvider,
            @FormParam(ImportResourceApi.IMPORT_BARCH_TUZKA_OCR_ENGINE) String tuzkaOcrEngine
    ) throws URISyntaxException, IOException {

        LOG.log(Level.FINE, "import path: {0}, indices: {1}, device: {2}, software: {3}",
                new Object[]{path, generateIndex, device, software});
        String folderPath = validateParentPath(path);
        URI userRoot = user.getImportFolder();
        URI folderUri = (folderPath != null)
                // URI multi param constructor escapes input unlike single param constructor or URI.create!
                ? userRoot.resolve(new URI(null, null, folderPath, null))
                : userRoot;
        File folder = new File(folderUri);
        ConfigurationProfile profile = findImportProfile(null, profileId);
        if (ConfigurationProfile.IMPORT_WITH_CREATION_PARENT.equals(profileId)) {
            List<Batch> listBatches = new ArrayList<>();
            ImportProcess.lockImportFolder(folder);
            for (File importFile : folder.listFiles()) {
                if (importFile.exists() && importFile.isDirectory()) {
                    ImportProcess process = ImportProcess.prepare(importFile, importFile.getName(), user,
                            importManager, device, software, generateIndex, true, generatePageType, priority, useNewMetadata, useOriginalMetadata, peroOcrEngine, metakatEngine, isNightOnly, createListOfPids(pids), appConfig.getImportConfiguration(profile), appConfig, ocrProvider, tuzkaOcrEngine);
                    ImportDispatcher.getDefault().addImport(process);
                    listBatches.add(process.getBatch());
                }
            }
            return new ProArcResponse<BatchView>();
        } else {
            ImportProcess process = ImportProcess.prepare(folder, folderPath, user,
                    importManager, device, software, generateIndex, false, generatePageType, priority, useNewMetadata, useOriginalMetadata, peroOcrEngine, metakatEngine, isNightOnly, createListOfPids(pids), appConfig.getImportConfiguration(profile), appConfig, ocrProvider, tuzkaOcrEngine);
            ImportDispatcher.getDefault().addImport(process);
            Batch batch = process.getBatch();
            return new ProArcResponse<BatchView>(importManager.viewBatch(batch.getId()));
        }
    }

    @POST
    @Path(ImportResourceApi.BATCH_GENERATE_PATH)
    @Produces({MediaType.APPLICATION_XML, MediaType.APPLICATION_JSON})
    public ProArcResponse<BatchView> newBatch(
            @FormParam(ImportResourceApi.IMPORT_BATCH_FOLDER) @DefaultValue("") String path,
            @FormParam(ImportResourceApi.OCR_PROVIDER) String ocrProvider,
            @FormParam(ImportResourceApi.IMPORT_BARCH_TUZKA_OCR_ENGINE) String tuzkaOcrEngine
    ) throws URISyntaxException, IOException {
        LOG.log(Level.INFO, "generating for path: {0}", new Object[]{path});
        String folderPath = validateParentPath(path);
        URI userRoot = user.getImportFolder();
        URI folderUri = (folderPath != null)
                // URI multi param constructor escapes input unlike single param constructor or URI.create!
                ? userRoot.resolve(new URI(null, null, folderPath, null))
                : userRoot;
        File importFolder = new File(folderUri);
        ConfigurationProfile profile = findImportProfile(null, ConfigurationProfile.GENERATE_ALTO_OCR);
        ImportProcess process = ImportProcess.prepare(importFolder, folderPath, user,
                importManager, null, null, false, false, false, null, false, false, null, null, false, null, appConfig.getImportConfiguration(profile), appConfig, ocrProvider, tuzkaOcrEngine);
        ImportDispatcher.getDefault().addImport(process);
        Batch batch = process.getBatch();
        return new ProArcResponse<BatchView>(importManager.viewBatch(batch.getId()));
    }


    @POST
    @Path(ImportResourceApi.BATCHES_PATH)
    @Produces({MediaType.APPLICATION_XML, MediaType.APPLICATION_JSON})
    public ProArcResponse<BatchView> newBatches(
            @FormParam(ImportResourceApi.IMPORT_BATCH_FOLDER) @DefaultValue("") String pathes,
            @FormParam(ImportResourceApi.NEWBATCH_DEVICE_PARAM) String device,
            @FormParam(ImportResourceApi.NEWBATCH_SOFTWARE_PARAM) String software,
            @FormParam(ImportResourceApi.NEWBATCH_INDICES_PARAM) @DefaultValue("true") boolean generateIndex,
            @FormParam(ImportResourceApi.NEWBATCH_PAGE_TYPE_PARAM) @DefaultValue("true") boolean generatePageType,
            @FormParam(ImportResourceApi.IMPORT_BATCH_PROFILE) String profileId,
            @FormParam(ImportResourceApi.IMPORT_BATCH_PRIORITY) @DefaultValue(Batch.PRIORITY_MEDIUM) String priority,
            @FormParam(ImportResourceApi.IMPORT_BATCH_USE_NEW_METADATA) @DefaultValue("false") boolean useNewMetadata,
            @FormParam(ImportResourceApi.IMPORT_BATCH_USE_ORIGINAL_METADATA) @DefaultValue("false") boolean useOriginalMetadata,
            @FormParam(ImportResourceApi.IMPORT_BATCH_PERO_OCR_ENGINE) Integer peroOcrEngine,
            @FormParam(ImportResourceApi.IMPORT_BATCH_METAKAT_ENGINE) String metakatEngine,
            @FormParam(ImportResourceApi.BATCH_NIGHT_ONLY) @DefaultValue("false") Boolean isNightOnly,
            @FormParam(ImportResourceApi.IMPORT_BATCH_PIDS) List<String> pids,
            @FormParam(ImportResourceApi.OCR_PROVIDER) String ocrProvider,
            @FormParam(ImportResourceApi.IMPORT_BARCH_TUZKA_OCR_ENGINE) String tuzkaOcrEngine
    ) throws URISyntaxException, IOException {

        LOG.log(Level.FINE, "import path: {0}, indices: {1}, device: {2}",
                new Object[]{pathes, generateIndex, device});

        List<String> listFolders = createListOfPath(pathes);
        URI userRoot = user.getImportFolder();
        List<Batch> listBatches = new ArrayList<>();
        List<IOException> listExceptions = new ArrayList<>();

        for (String folderPath : listFolders) {
            try {
                URI folderUri = (folderPath != null)
                        // URI multi param constructor escapes input unlike single param constructor or URI.create!
                        ? userRoot.resolve(new URI(null, null, folderPath, null))
                        : userRoot;
                File folder = new File(folderUri);
                ConfigurationProfile profile = findImportProfile(null, profileId);
                ImportProcess process = ImportProcess.prepare(folder, folderPath, user,
                        importManager, device, software, generateIndex, false, generatePageType, priority, useNewMetadata, useOriginalMetadata, peroOcrEngine, metakatEngine, isNightOnly, createListOfPids(pids), appConfig.getImportConfiguration(profile), appConfig, ocrProvider, tuzkaOcrEngine);
                ImportDispatcher.getDefault().addImport(process);
                listBatches.add(process.getBatch());
            } catch (IOException ex) {
                listExceptions.add(ex);
            }
        }
        if (listExceptions.size() > 0) {
            throw listExceptions.get(0);
        }
        if (listBatches.size() > 0) {
            return new ProArcResponse<BatchView>(importManager.viewBatch(listBatches.get(0).getId()));
        } else {
            return new ProArcResponse<BatchView>();
        }
    }

    private List<String> createListOfPath(String path) {
        List<String> pathes = new ArrayList<>();
        path = trim(path, "{", "}");
        path = trim(path, "[", "]");

        String[] pathesArray = path.split(",");

        if (pathesArray.length > 0) {
            for (int i = 0; i < pathesArray.length; i++) {

                pathes.add(validateParentPath(pathesArray[i].trim()));
            }
        }
        return pathes;
    }

    private List<String> createListOfPids(List<String> pids) {
        if (pids == null || pids.isEmpty()) {
            return null;
        }

        List<String> result = new ArrayList<>();
        for (String pid : pids) {
            pid = trim(pid, "{", "}");
            pid = trim(pid, "[", "]");
            if (pid == null || pid.trim().isEmpty()) {
                continue;
            }
            String[] pidArray = pid.split(",");
            for (String onePid : pidArray) {
                onePid = onePid.trim();
                if (!onePid.isEmpty()) {
                    result.add(onePid);
                }
            }
        }
        return result.isEmpty() ? null : result;
    }

    private String trim(String value, String start, String end) {
        if (value != null && !value.isEmpty()) {
            if (value.startsWith(start)) {
                value = value.substring(start.length());
            }
            if (value.endsWith(end)) {
                value = value.substring(0, value.length() - end.length());
            }
        }
        return value;
    }

    @DELETE
    @Path(ImportResourceApi.BATCH_PATH)
    @Produces({MediaType.APPLICATION_XML, MediaType.APPLICATION_JSON})
    public ProArcResponse<BatchView> deleteBatch(
            @QueryParam(ImportResourceApi.IMPORT_BATCH_ID) List<Integer> batchIds,
            @QueryParam(ImportResourceApi.IMPORT_BATCH_STATE) Set<Batch.State> batchState,
            @QueryParam(ImportResourceApi.IMPORT_BATCH_PROFILE) String profileId,
            @QueryParam(ImportResourceApi.IMPORT_BATCH_USERID) Integer creatorId
    ) {
        checkPermission(user, PERMISSION_FUNCTION_SYS_ADMIN);

        if (batchIds == null && batchIds.isEmpty() && (batchState == null || batchState.isEmpty()) && profileId == null && creatorId == null) {
            throw RestException.plainText(Status.BAD_REQUEST, "Missing values in parameters.");
        }

        BatchViewFilter filterAll = new BatchViewFilter()
                .setBatchIds(batchIds)
                .setUserId(creatorId)
                .setCreatorId(creatorId)
                .setState(batchState)
                .setProfile(profileId)
                .setMaxCount(100000)
                .setSortBy("id");
        List<BatchView> batches2Delete = importManager.viewBatch(filterAll, false);

        for (BatchView batch2Delete : batches2Delete) {
            importManager.deleteBatch(batch2Delete.getId());
        }
        int batchSize = batches2Delete.size();
        int endRow = batchSize - 1;
        int total = batches2Delete.size();
        return new ProArcResponse<BatchView>(ProArcResponse.STATUS_SUCCESS, 0, endRow, total, batches2Delete);
    }

    /**
     * Gets list of batch imports. DateTime format is ISO 8601.
     *
     * @param batchId      optional batch ID to find
     * @param batchState   optional states to find
     * @param createFrom   optional create dateTime as lower bound of query
     * @param createTo     optional create dateTime as upper bound of query
     * @param modifiedFrom optional modified dateTime as lower bound of query
     * @param modifiedTo   optional modified dateTime as upper bound of query
     * @param filePattern  optional file pattern to match folder or batch item file
     * @param startRow     optional offset of the result
     * @param sortBy       optional {@link BatchView} property name to sort the result. Value syntax: {@code [-]propertyName} where
     *                     {@code '-'} stands for descending sort. Default is {@code sortBy=-create}.
     * @return the sorted list of batches.
     */
    @GET
    @Path(ImportResourceApi.BATCH_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<BatchView> listBatches(
            @QueryParam(ImportResourceApi.IMPORT_BATCH_ID) Integer batchId,
            @QueryParam(ImportResourceApi.IMPORT_BATCH_STATE) Set<Batch.State> batchState,
            @QueryParam(ImportResourceApi.IMPORT_BATCH_CREATE_FROM) DateTimeParam createFrom,
            @QueryParam(ImportResourceApi.IMPORT_BATCH_CREATE_TO) DateTimeParam createTo,
            @QueryParam(ImportResourceApi.IMPORT_BATCH_UPDATED_FROM) DateTimeParam updatedFrom,
            @QueryParam(ImportResourceApi.IMPORT_BATCH_UPDATED_TO) DateTimeParam updatedTo,
            @QueryParam(ImportResourceApi.IMPORT_BATCH_ITEM_UPDATED_FROM) DateTimeParam itemUpdatedFrom,
            @QueryParam(ImportResourceApi.IMPORT_BATCH_ITEM_UPDATED_TO) DateTimeParam itemUpdatedTo,
            @QueryParam(ImportResourceApi.IMPORT_BATCH_MODIFIED_FROM) DateTimeParam modifiedFrom,
            @QueryParam(ImportResourceApi.IMPORT_BATCH_MODIFIED_TO) DateTimeParam modifiedTo,
            @QueryParam(ImportResourceApi.IMPORT_BATCH_DESCRIPTION) String filePattern,
            @QueryParam(ImportResourceApi.IMPORT_BATCH_PROFILE) String profile,
            @QueryParam(ImportResourceApi.IMPORT_BATCH_USERID) Integer creatorId,
            @QueryParam(ImportResourceApi.IMPORT_BATCH_PRIORITY) String priority,
            @QueryParam("_startRow") int startRow,
            @QueryParam("_size") int size,
            @QueryParam("_sortBy") String sortBy
    ) throws IOException {

        if (size == 0 || size < 0 || size > 1000) {
            size = 100;
        }
        BatchViewFilter filterAll = new BatchViewFilter()
                .setBatchIds(Collections.singletonList(batchId))
                .setCreatorId(creatorId)
                .setState(batchState)
                .setCreatedFrom(createFrom == null ? null : createFrom.toTimestamp())
                .setCreatedTo(createTo == null ? null : createTo.toTimestamp())
                .setUpdatedFrom(updatedFrom == null ? null : updatedFrom.toTimestamp())
                .setUpdatedTo(updatedTo == null ? null : updatedTo.toTimestamp())
                .setItemUpdatedFrom(itemUpdatedFrom == null ? null : itemUpdatedFrom.toTimestamp())
                .setItemUpdatedTo(itemUpdatedTo == null ? null : itemUpdatedTo.toTimestamp())
                .setModifiedFrom(modifiedFrom == null ? null : modifiedFrom.toTimestamp())
                .setModifiedTo(modifiedTo == null ? null : modifiedTo.toTimestamp())
                .setFilePattern(filePattern)
                .setProfile(profile)
                .setPriority(priority)
                .setMaxCount(100000)
                .setSortBy(sortBy);
        List<BatchView> allBatches = importManager.viewBatch(filterAll, false);


        BatchViewFilter filter = new BatchViewFilter()
                .setBatchIds(Collections.singletonList(batchId))
                .setCreatorId(creatorId)
                .setState(batchState)
                .setCreatedFrom(createFrom == null ? null : createFrom.toTimestamp())
                .setCreatedTo(createTo == null ? null : createTo.toTimestamp())
                .setUpdatedFrom(updatedFrom == null ? null : updatedFrom.toTimestamp())
                .setUpdatedTo(updatedTo == null ? null : updatedTo.toTimestamp())
                .setItemUpdatedFrom(itemUpdatedFrom == null ? null : itemUpdatedFrom.toTimestamp())
                .setItemUpdatedTo(itemUpdatedTo == null ? null : itemUpdatedTo.toTimestamp())
                .setModifiedFrom(modifiedFrom == null ? null : modifiedFrom.toTimestamp())
                .setModifiedTo(modifiedTo == null ? null : modifiedTo.toTimestamp())
                .setFilePattern(filePattern)
                .setProfile(profile)
                .setPriority(priority)
                .setOffset(startRow).setMaxCount(size)
                .setSortBy(sortBy);
        List<BatchView> batches = importManager.viewBatch(filter, true);
        int batchSize = batches.size();
        int endRow = startRow + batchSize - 1;
        int total = allBatches.size();
        return new ProArcResponse<BatchView>(ProArcResponse.STATUS_SUCCESS, startRow, endRow, total, batches);
    }

    @GET
    @Path(ImportResourceApi.BATCHES_IN_PROCESS_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<BatchView> listProcessingBatches(
            @QueryParam(ImportResourceApi.IMPORT_BATCH_STATE) Set<Batch.State> batchState

    ) throws IOException {
        if (batchState.isEmpty()) {
            batchState.add(Batch.State.LOADING);
            batchState.add(Batch.State.IMPORT_PLANNED);
        }
        BatchViewFilter filterAll = new BatchViewFilter()
                .setState(batchState)
                .setMaxCount(1000)
                .setSortBy("id");

        List<BatchView> loadingBatches = importManager.viewProcessingBatches(filterAll, user);

        int endRow = 0 + loadingBatches.size() - 1;
        int total = loadingBatches.size();
        return new ProArcResponse<BatchView>(ProArcResponse.STATUS_SUCCESS, 0, endRow, total, loadingBatches);
    }

    @POST
    @Path(ImportResourceApi.BATCH_STOP_PATH)
    @Produces({MediaType.APPLICATION_XML, MediaType.APPLICATION_JSON})
    public ProArcResponse<BatchView> stopBatch(
            @FormParam(ImportResourceApi.IMPORT_BATCH_ID) Integer batchId
    ) {
        Batch batch = importManager.get(batchId);
        if (batch == null) {
            throw RestException.plainNotFound(
                    ImportResourceApi.IMPORT_BATCH_ID, String.valueOf(batchId));
        }
        if (Batch.State.LOADING.equals(batch.getState()) || Batch.State.IMPORT_PLANNED.equals(batch.getState())) {
            if (!(isBatchOwner(batch) || hasPermission(user, PERMISSION_FUNCTION_PREPARE_BATCH, PERMISSION_FUNCTION_CHECK_BATCH))) {
                LOG.info("User " + user + " (id:" + user.getId() + ") - permission prepareBatchFunction.");
                return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
            }
            ImportProcess.stopLoadingBatch(batch, importManager, appConfig);
            BatchView batchView = importManager.viewBatch(batch.getId());
            return new ProArcResponse<BatchView>(batchView);
        } else if (Batch.State.EXPORTING.equals(batch.getState())) {
            if (!(isBatchOwner(batch))) {
                LOG.info("User " + user + " (id:" + user.getId() + ") - cannot stop batch");
                return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
            }
            ExportProcess.stopExportingBatch(batch, importManager, appConfig, akubraConfiguration);
            BatchView batchView = importManager.viewBatch(batch.getId());
            return new ProArcResponse<BatchView>(batchView);
        } else if (Batch.State.EXPORT_PLANNED.equals(batch.getState())) {
            if (!(isBatchOwner(batch))) {
                LOG.info("User " + user + " (id:" + user.getId() + ") - cannot stop batch");
                return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
            }
            ExportProcess.cancelPlannedBatch(batch, importManager, appConfig, akubraConfiguration);
            BatchView batchView = importManager.viewBatch(batch.getId());
            return new ProArcResponse<BatchView>(batchView);
        } else if (Batch.State.EXTERNAL_RUNNING.equals(batch.getState())
                && batch.hasExternalProfile()) {
            if (!isBatchOwner(batch)) return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
            InternalExternalProcess.stopExternalBatch(batch, importManager, appConfig, akubraConfiguration);
            return new ProArcResponse<>(importManager.viewBatch(batch.getId()));
        } else if (Batch.State.INTERNAL_PLANNED.equals(batch.getState())
                || ((Batch.State.EXTERNAL_PLANNED.equals(batch.getState()) || Batch.State.WAITING_CESNET_TOKEN.equals(batch.getState()))
                    && batch.hasExternalProfile())) {
            if (!(isBatchOwner(batch))) {
                LOG.info("User " + user + " (id:" + user.getId() + ") - cannot stop batch");
                return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
            }
            InternalExternalProcess.cancelPlannedBatch(batch, importManager, appConfig, akubraConfiguration);
            BatchView batchView = importManager.viewBatch(batch.getId());
            return new ProArcResponse<BatchView>(batchView);
        } else {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_BATCH_CANNOT_BE_STOPED));
        }
    }

    @GET
    @Path(ImportResourceApi.BATCH_PATH + '/' + ImportResourceApi.BATCH_METACHECK_URL_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<MetaCheckUrlResult> getMetaCheckUrl(
            @QueryParam(ImportResourceApi.IMPORT_BATCH_ID) Integer batchId
    ) {
        if (batchId == null) {
            throw RestException.plainText(Status.BAD_REQUEST, "Missing parameter: " + ImportResourceApi.IMPORT_BATCH_ID);
        }
        Batch batch = importManager.get(batchId);
        if (batch == null) {
            throw RestException.plainNotFound(
                    ImportResourceApi.IMPORT_BATCH_ID, String.valueOf(batchId));
        }
        if (!(isBatchOwner(batch) || hasPermission(user, PERMISSION_FUNCTION_PREPARE_BATCH, PERMISSION_FUNCTION_SYS_ADMIN, PERMISSION_FUNCTION_CHECK_BATCH))) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (!ConfigurationProfile.METACHECK_IMPORT.equals(batch.getProfileId())) {
            throw RestException.plainText(Status.BAD_REQUEST, "Batch " + batchId + " is not a MetaCheck import batch.");
        }
        if (batch.getState() != Batch.State.EXTERNAL_EDITING) {
            throw RestException.plainText(Status.BAD_REQUEST, "Batch " + batchId + " is not ready for external editing. Unexpected state: " + batch.getState());
        }

        ConfigurationProfile profile = findImportProfile(batchId, batch.getProfileId());
        ImportProfile importProfile = appConfig.getImportConfiguration(profile);
        String url = createMetaCheckUrl(batch.getId(), importProfile);
        if (url == null) {
            url = createMetaCheckUrl(batch.getId(), appConfig.getImportConfiguration());
        }
        if (url == null) {
            throw RestException.plainText(Status.BAD_REQUEST,
                    "MetaCheck web URL is not configured. Configure " + ImportProfile.METACHECK_WEB_BATCH_URL
                            + " or " + ImportProfile.METACHECK_API_URL + ".");
        }
        return new ProArcResponse<MetaCheckUrlResult>(new MetaCheckUrlResult(url));
    }

    private static String createMetaCheckUrl(Integer proarcBatchId, ImportProfile importProfile) {
        String template = trimToNull(importProfile.getMetaCheckWebBatchUrl());
        if (template != null) {
            return template
                    .replace("{proarcBatchId}", String.valueOf(proarcBatchId));
        }

        String baseUrl = trimToNull(importProfile.getMetaCheckApiUrl());
        if (baseUrl == null) {
            return null;
        } else {
            baseUrl =  baseUrl.replace("api/", "").replace("metakat/", "");
        }
        return removeTrailingSlashes(baseUrl) + "/batches?proarcBatchId=" + proarcBatchId;
    }

    private static String trimToNull(String value) {
        if (value == null) {
            return null;
        }
        String trimmed = value.trim();
        return trimmed.isEmpty() ? null : trimmed;
    }

    private static String removeTrailingSlashes(String value) {
        while (value.endsWith("/")) {
            value = value.substring(0, value.length() - 1);
        }
        return value;
    }

    protected String returnLocalizedMessage(String key, Object... arguments) {
        Locale locale = session.getLocale(httpHeaders);
        ServerMessages msgs = ServerMessages.get(locale);
        return msgs.getFormattedMessage(key, arguments);
    }

    private boolean isBatchOwner(Batch batch) {
        return user.getId().equals(batch.getUserId());
    }

    private boolean canAccessBatch(Batch batch) {
        UserProfile owner = batch.getUserId() == null ? null : UserUtil.getDefaultManger().find(batch.getUserId());
        return canAccessImportBatch(user, owner);
    }

    private boolean isBatchOrganization(Batch batch) {
        UserProfile owner = UserUtil.getDefaultManger().find(batch.getUserId());
        return user.getOrganization().equals(owner.getOrganization());
    }

    @PUT
    @Path(ImportResourceApi.BATCH_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<BatchView> updateBatch(
            @FormParam(ImportResourceApi.IMPORT_BATCH_ID) Integer batchId,
            // empty string stands for remove
            @FormParam(ImportResourceApi.IMPORT_BATCH_PARENTPID) String parentPid,
            @FormParam(ImportResourceApi.IMPORT_BATCH_STATE) Batch.State state,
            @FormParam(ImportResourceApi.IMPORT_BATCH_PROFILE) String profileId,
            @FormParam(ImportResourceApi.IMPORT_BATCH_USE_NEW_METADATA) @DefaultValue("false") boolean useNewMetadata,
            @FormParam(ImportResourceApi.IMPORT_BATCH_USE_ORIGINAL_METADATA) @DefaultValue("false") boolean useOriginalMetadata
    ) throws IOException, DigitalObjectException {

        Batch batch = importManager.get(batchId);
        if (batch == null) {
            throw RestException.plainNotFound(
                    ImportResourceApi.IMPORT_BATCH_ID, String.valueOf(batchId));
        }
        if (!canAccessBatch(batch)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (state == Batch.State.INGESTING) {
            // ingest or reingest for INGESTING_FAILED
            batch.getFolder();
            UserManager users = UserUtil.getDefaultManger();
            UserProfile user = users.find(batch.getUserId());
            File importFolder = importManager.resolveBatchFile(batch.getFolder());
            ConfigurationProfile profile = findImportProfile(batchId, batch.getProfileId());
            ImportProcess.ImportOptions options = ImportProcess.ImportOptions.fromBatch(
                    batch, importFolder, true, false, user, appConfig.getImportConfiguration(profile));
            options.setOriginalBatchState(batch.getState());
            if (Storage.AKUBRA.equals(appConfig.getTypeOfStorage())) {
                batch = new AkubraImport(appConfig, akubraConfiguration, importManager, user, options)
                        .importBatch(batch, user.getUserName(), session.asFedoraLog());
            } else {
                throw new IllegalStateException("Unsupported type of storage: " + appConfig.getTypeOfStorage());
            }
        } else if (state == Batch.State.LOADING_FAILED || state == Batch.State.STOPPED || state == Batch.State.LOADING_CONFLICT) {
            Batch.State realState = batch.getState();
            batch.setProfileId(profileId);
            importManager.update(batch);
            batch = importManager.get(batch.getId());
            // try to reset import
            if (realState != Batch.State.LOADING_FAILED && realState != Batch.State.LOADED && realState != Batch.State.STOPPED && realState != Batch.State.LOADING_CONFLICT) {
                throw new UnsupportedOperationException("Cannot reset: " + batch);
            }
            ConfigurationProfile profile = findImportProfile(batchId, profileId);
            ImportProcess resume = ImportProcess.resume(batch, useNewMetadata, useOriginalMetadata, importManager,
                    appConfig.getImportConfiguration(profile));
            try {
                ImportDispatcher.getDefault().addImport(resume);
            } catch (IllegalStateException ex) {
                batch.setState(Batch.State.LOADING_FAILED);
                batch.setUpdated(new Timestamp(System.currentTimeMillis()));
                importManager.update(batch);
                throw ex;
            }
        } else if (parentPid != null) {
            checkBatchState(batch);
            // XXX check PID is valid and exists
            parentPid = parentPid.isEmpty() ? null : parentPid;
            batch.setParentPid(parentPid);
            batch = importManager.update(batch);
        }
        BatchView batchView = importManager.viewBatch(batch.getId());
        return new ProArcResponse<BatchView>(batchView);
    }

    @GET
    @Path(ImportResourceApi.BATCH_PATH + '/' + ImportResourceApi.BATCHITEM_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<Item> listBatchItems(
            @QueryParam(ImportResourceApi.BATCHITEM_BATCHID) Integer batchId,
            @QueryParam(ImportResourceApi.BATCHITEM_PID) String pid,
            @QueryParam("_startRow") int startRow
    ) throws DigitalObjectException {

        Locale locale = session.getLocale(httpHeaders);
        startRow = Math.max(0, startRow);
        List<BatchItemObject> imports = null;
        final boolean listLoadedItems = pid == null || pid.isEmpty();

        Batch batch = null;
        if (batchId != null) {
            batch = importManager.get(batchId);
            if (batch.getState() == Batch.State.LOADING_FAILED) {
                throw RestException.plainText(Status.BAD_REQUEST,
                        ServerMessages.get(locale).ImportResource_BatchLoadingFailed_Msg());
            }
            if (!(batch.getState() == Batch.State.LOADED || batch.getState() == Batch.State.LOADING || batch.getState() == Batch.State.IMPORT_PLANNED)) {
                String message = ServerMessages.get(locale).ImportResource_BatchNotLoaded_Msg();
                return ProArcResponse.asError(message);
            }
            if (ConfigurationProfile.DEFAULT_ARCHIVE_IMPORT.equals(batch.getProfileId()) || ConfigurationProfile.DEFAULT_NDK_IMPORT.equals(batch.getProfileId())) {
                String message = ServerMessages.get(locale).ImportResource_Batch_WrongProfileId_Msg();
                return ProArcResponse.asError(message);
            }

            if (!canAccessBatch(batch)) {
                return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
            }

            try {
                imports = listLoadedItems
                        ? importManager.findLoadedObjects(batch)
                        : importManager.findBatchObjects(batchId, pid);
            } catch (IllegalStateException ex) {
                LOG.warning(ex.getMessage());
                ex.printStackTrace();

                String messageOld = "Cannot resolve folder path:";
                if (ex.getMessage() != null && ex.getMessage().contains(messageOld)) {
                    String message = ServerMessages.get(locale).ImportResource_PathNotExisted_Msg();
                    String newMessage = ex.getMessage().replace(messageOld, message);
                    return ProArcResponse.asError(newMessage.substring(0, newMessage.indexOf(" for Batch")));
                } else {
                    return ProArcResponse.asError(ex);
                }
            }
        }
        if (imports == null) {
            throw RestException.plainText(Status.NOT_FOUND, String.format("Not found! batchId: %s, pid: %s", batchId, pid));
        }

        int totalImports = imports.size();
        if (listLoadedItems && (batch.getState() == Batch.State.LOADING || batch.getState() == Batch.State.IMPORT_PLANNED)
                && totalImports > 0 && totalImports >= batch.getEstimateItemNumber()) {

            // #fix a situation when all items are already loaded but the batch has not been closed yet.
            --totalImports;
            imports.subList(0, totalImports);
        }
        int totalRows = (batch.getState() == Batch.State.LOADING || batch.getState() == Batch.State.IMPORT_PLANNED) ? batch.getEstimateItemNumber() : totalImports;

        if (totalImports == 0 || startRow >= totalImports) {
            return new ProArcResponse<Item>(ProArcResponse.STATUS_SUCCESS, startRow, startRow, totalRows, null);
        }

        int endRow = totalImports;

        if (startRow > 0) {
            imports = imports.subList(startRow, totalImports);
        }
        List<Item> records = new PageView().list(batchId, imports, session.getLocale(httpHeaders));
        return new ProArcResponse<Item>(ProArcResponse.STATUS_SUCCESS, startRow, endRow, totalRows, records);
    }

    @DELETE
    @Path(ImportResourceApi.BATCH_PATH + '/' + ImportResourceApi.BATCHITEM_PATH)
    @Consumes({MediaType.APPLICATION_JSON})
    public ProArcResponse<Item> deleteBatchItem(
            ProArcRequest.DeleteObjectRequest deleteObjectRequest) {
        return deleteBatchItem(deleteObjectRequest.batchId, deleteObjectRequest.getPidsAsSet());
    }

    @DELETE
    @Path(ImportResourceApi.BATCH_PATH + '/' + ImportResourceApi.BATCHITEM_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<Item> deleteBatchItem(
            @QueryParam(ImportResourceApi.BATCHITEM_BATCHID) Integer batchId,
            @QueryParam(ImportResourceApi.BATCHITEM_PID) Set<String> pids
    ) {

        boolean changed = false;
        if (batchId != null && pids != null && !pids.isEmpty()) {
            Batch batch = importManager.get(batchId);
            if (batch != null) {
                if (!canAccessBatch(batch)) {
                    return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
                }
                checkBatchState(batch);
                changed = importManager.excludeBatchObject(batch, pids);
            }
        }
        if (changed) {
            ArrayList<Item> deletedItems = new ArrayList<PageView.Item>(pids.size());
            for (String pid : pids) {
                deletedItems.add(new PageView.Item(batchId, pid));
            }
            return new ProArcResponse<Item>(deletedItems);
        } else {
            throw RestException.plainText(Status.NOT_FOUND, "Batch item not found!");
        }
    }

    private static String validateParentPath(String parent) {
        if (parent == null || parent.length() == 0) {
            return null;
        }

        if ("null".equals(parent)) { // XXX fix parent param on client side
            return null;
        }

        // stop on dangerous chars; it could introduce vulnerability
        if (INVALID_PATH_CONTENT.matcher(parent).find()) {
            throw new IllegalArgumentException("Invalid 'parent' param! " + parent);
        }

        // parent must not be absolute path
        if (parent.charAt(0) == '/') {
            parent = (parent.length() == 1) ? null : parent.substring(1);
        }
        return parent;

    }

    public static void checkBatchState(Batch batch) throws RestException {
        if (batch.getState() != Batch.State.LOADED) {
            throw RestException.plainText(Status.FORBIDDEN, String.format(
                    "Batch %s is not editable! Unexpected state: %s", batch.getId(), batch.getState()));
        }
    }

    private ConfigurationProfile findImportProfile(Integer batchId, String profileId) {
        ConfigurationProfile profile = appConfig.getProfiles().getProfile(ImportProfile.PROFILES, profileId);
        if (profile == null) {
            LOG.log(Level.SEVERE, "Batch {3}: Unknown profile: {0}! Check {1} in proarc.cfg",
                    new Object[]{ImportProfile.PROFILES, profileId, batchId});
            throw RestException.plainText(Status.BAD_REQUEST, "Unknown profile: " + profileId);
        }
        return profile;
    }

    @POST
    @Path(ImportResourceApi.BATCH_PATH + '/' + ImportResourceApi.IMPORT_FUNCTION_UNLOCK_FOLDER)
    @Produces({MediaType.APPLICATION_XML, MediaType.APPLICATION_JSON})
    public ProArcResponse<BatchView> unlockFolder(
            @FormParam(ImportResourceApi.IMPORT_BATCH_FOLDER) @DefaultValue("") String path,
            @FormParam(ImportResourceApi.IMPORT_BATCH_ID) Integer batchId
    ) throws URISyntaxException {
        if ((path == null || path.isEmpty()) && batchId == null) {
            throw RestException.plainText(Status.BAD_REQUEST, "missing values in parameter \"folderPath\" or \"id\".");
        }

        BatchView batchView = null;

        if ((path == null || path.isEmpty()) && batchId != null) {
            Batch batch = importManager.get(batchId);
            batchView = importManager.viewBatch(batchId);
            path = batch.getFolder();
        }
        String folderPath = validateParentPath(path);
        URI userRoot = user.getImportFolder();
        URI folderUri = (folderPath != null)
                // URI multi param constructor escapes input unlike single param constructor or URI.create!
                ? userRoot.resolve(new URI(null, null, folderPath, null))
                : userRoot;
        File folder = new File(folderUri);
        if (!folder.exists()) {
            throw RestException.plainText(Status.BAD_REQUEST, "Folder " + folder.getAbsolutePath() + " does not exist.");
        }
        for (File file : folder.listFiles()) {
            if (IMPORT_STATE_FILENAME.equals(file.getName()) || TMP_DIR_NAME.equals(file.getName())) {
                LOG.log(Level.INFO, "Deleting file/folder " + file.getName());
                MetsUtils.deleteFolder(file);
            }
        }
        return new ProArcResponse<>(batchView);
    }

    @POST
    @Path(ImportResourceApi.GENERATE_ALTO_PATH)
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<DigitalObjectResourceV1.InternalExternalProcessResult> generateAlto(
            @FormParam(ImportResourceApi.IMPORT_BATCH_FOLDER) @DefaultValue("") String path,
            @FormParam(ImportResourceApi.BATCH_NIGHT_ONLY) @DefaultValue("false") Boolean isNightOnly,
            @FormParam(ImportResourceApi.OCR_PROVIDER) String ocrProvider,
            @FormParam(ImportResourceApi.IMPORT_BARCH_TUZKA_OCR_ENGINE) String tuzkaOcrEngine,
            @FormParam(ImportResourceApi.IMPORT_BATCH_PERO_OCR_ENGINE) Integer peroOcrEngine
    ) throws IOException, URISyntaxException {
        if (path == null || path.isEmpty()) {
            throw RestException.plainText(Status.BAD_REQUEST, "missing values in parameter \"folderPath\".");
        }
        String folderPath = validateParentPath(path);
        URI userRoot = user.getImportFolder();
        URI folderUri = (folderPath != null)
                // URI multi param constructor escapes input unlike single param constructor or URI.create!
                ? userRoot.resolve(new URI(null, null, folderPath, null))
                : userRoot;
        File folder = new File(folderUri);

        BatchParams params = new BatchParams(Collections.singletonList(folderPath));
        params.setImportFolder(folder.getAbsolutePath());
        OcrProcessorFactory.configure(params, appConfig.getImportConfiguration(), ocrProvider, tuzkaOcrEngine);
        params.setPeroOcrEngine(peroOcrEngine);
        String ocrProfile = "tuzka".equals(params.getOcrProvider()) ? Batch.EXTERNAL_TUZKA : Batch.EXTERNAL_PERO;
        Batch batch = BatchUtils.addNewExternalBatch(this.importManager, folderPath, user, ocrProfile, isNightOnly, params);

        InternalExternalProcess process = InternalExternalProcess.prepare(appConfig, akubraConfiguration, batch, importManager, user, session.asFedoraLog(), session.getLocale(httpHeaders), folder);
        InternalExternalDispatcher.getDefault().addInternalExternalProcess(process);
        DigitalObjectResourceV1.InternalExternalProcessResult result = new DigitalObjectResourceV1.InternalExternalProcessResult(batch.getId(), "Proces naplánován.");
        return new ProArcResponse<DigitalObjectResourceV1.InternalExternalProcessResult>(result);
    }

    @POST
    @Path(ImportResourceApi.CESNET_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ImportCesnetResult> uploadFoldersCesnet(
            @FormParam(ImportResourceApi.IMPORT_BATCH_FOLDER) List<String> paths,
            @FormParam("confirmCesnetUpload") @DefaultValue("false") boolean confirmed,
            @FormParam("ltpCesnetToken") String token,
            @FormParam(ImportResourceApi.IMPORT_BATCH_PRIORITY) @DefaultValue(Batch.PRIORITY_MEDIUM) String priority,
            @FormParam(ImportResourceApi.BATCH_NIGHT_ONLY) @DefaultValue("false") boolean nightOnly
    ) throws IOException {
        checkPermission(user, PERMISSION_FUNCTION_PREPARE_BATCH);
        if (!appConfig.isLtpCesnetExportEnabled()) {
            throw RestException.plainText(Status.FORBIDDEN, "Nahrávání do CESNETu není povoleno.");
        }
        if (paths == null || paths.isEmpty()) {
            throw RestException.plainText(Status.BAD_REQUEST, "Vyberte složky importu.");
        }
        if (token != null && !token.isBlank()) {
            CesnetTokenStore.getInstance().validate(appConfig, user.getId(), token);
        }
        var planner = new BagitProcess(appConfig, importManager, user);
        List<ImportCesnetResult> results = new ArrayList<>();
        for (String path : new LinkedHashSet<>(paths)) {
            ImportCesnetResult result = new ImportCesnetResult();
            result.folderPath = path;
            Batch batch = null;
            try {
                batch = planner.planImportFolder(path, confirmed, nightOnly, priority);
                result.batchId = batch.getId();
                InternalExternalDispatcher.getDefault().addInternalExternalProcess(InternalExternalProcess.prepare(
                        appConfig, akubraConfiguration, batch, importManager, user, session.asFedoraLog(), session.getLocale(httpHeaders)));
            } catch (CesnetProcess.ConfirmationRequiredException ex) {
                result.confirmationRequired = true;
                result.warnings = ex.getWarnings();
            } catch (Exception ex) {
                result.error = ex.getMessage();
                if (batch != null) {
                    BatchUtils.finishedExternalWithError(importManager, batch, batch.getFolder(), ex);
                }
            }
            results.add(result);
        }
        return new ProArcResponse<>(results);
    }

    @XmlAccessorType(XmlAccessType.FIELD)
    public static class ImportCesnetResult {
        @JsonProperty
        public String folderPath;
        @JsonProperty
        public Integer batchId;
        @JsonProperty
        public String error;
        @JsonProperty
        public boolean confirmationRequired;
        @JsonProperty
        public List<CesnetProcess.UploadWarning> warnings;
    }

    public static class MetaCheckUrlResult {

        @XmlElement(name = ImportResourceApi.IMPORT_BATCH_METACHECK_URL)
        @JsonProperty(ImportResourceApi.IMPORT_BATCH_METACHECK_URL)
        public String url;

        public MetaCheckUrlResult() {
        }

        public MetaCheckUrlResult(String url) {
            this.url = url;
        }
    }
}
