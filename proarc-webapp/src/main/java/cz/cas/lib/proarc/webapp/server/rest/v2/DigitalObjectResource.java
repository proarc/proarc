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
package cz.cas.lib.proarc.webapp.server.rest.v2;

import cz.cas.lib.proarc.common.config.AppConfigurationException;
import cz.cas.lib.proarc.common.dublincore.DcStreamEditor.DublinCoreRecord;
import cz.cas.lib.proarc.common.object.DescriptionMetadata;
import cz.cas.lib.proarc.common.object.emods.BornDigitalModsPlugin;
import cz.cas.lib.proarc.common.object.model.MetaModelRepository;
import cz.cas.lib.proarc.common.process.export.mets.Const;
import cz.cas.lib.proarc.common.storage.AtmEditor.AtmItem;
import cz.cas.lib.proarc.common.storage.BinaryEditor;
import cz.cas.lib.proarc.common.storage.DigitalObjectException;
import cz.cas.lib.proarc.common.storage.ProArcObject;
import cz.cas.lib.proarc.common.storage.SearchViewItem;
import cz.cas.lib.proarc.common.storage.StringEditor.StringRecord;
import cz.cas.lib.proarc.common.user.UserProfile;
import cz.cas.lib.proarc.common.workflow.model.WorkflowModelConsts;
import cz.cas.lib.proarc.foxml.management.DatastreamProfile;
import cz.cas.lib.proarc.webapp.server.rest.AnnotatedMetaModel;
import cz.cas.lib.proarc.webapp.server.rest.LocalDateParam;
import cz.cas.lib.proarc.webapp.server.rest.ProArcRequest;
import cz.cas.lib.proarc.webapp.server.rest.ChangeModelProgress;
import cz.cas.lib.proarc.webapp.server.rest.ProArcResponse;
import cz.cas.lib.proarc.webapp.server.rest.RestException;
import cz.cas.lib.proarc.webapp.server.rest.SessionContext;
import cz.cas.lib.proarc.webapp.server.rest.v1.DigitalObjectResourceV1;
import cz.cas.lib.proarc.webapp.shared.rest.DigitalObjectResourceApi;
import cz.cas.lib.proarc.webapp.shared.rest.DigitalObjectResourceApi.SearchSort;
import cz.cas.lib.proarc.webapp.shared.rest.DigitalObjectResourceApi.SearchType;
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
import jakarta.ws.rs.core.Request;
import jakarta.ws.rs.core.Response;
import jakarta.ws.rs.core.SecurityContext;
import jakarta.ws.rs.core.UriInfo;
import java.io.IOException;
import java.io.InputStream;
import java.math.BigDecimal;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashSet;
import java.util.Iterator;
import java.util.List;
import java.util.Set;
import java.util.logging.Level;
import java.util.logging.Logger;
import java.util.stream.Collectors;
import javax.imageio.ImageIO;
import javax.imageio.ImageReader;
import javax.imageio.stream.ImageInputStream;
import org.glassfish.jersey.media.multipart.FormDataBodyPart;
import org.glassfish.jersey.media.multipart.FormDataContentDisposition;
import org.glassfish.jersey.media.multipart.FormDataParam;

import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.ERR_DUPLICATES;
import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.ERR_IS_LOCKED;
import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.ERR_MISSING_PARAMETER;
import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.ERR_MISSING_PARAMETERS;
import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.ERR_NO_PERMISSION;
import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.ERR_SAME_PID_AND_PARENT;
import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.FIELD_MODELOBJECT;
import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.PERMISSION_FUNCTION_CHANGE_MODEL;
import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.PERMISSION_FUNCTION_CHANGE_OBJECTS_OWNER;
import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.PERMISSION_FUNCTION_CZIDLO;
import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.PERMISSION_FUNCTION_DELETE_ACTION;
import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.PERMISSION_FUNCTION_DELETE_USER;
import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.PERMISSION_FUNCTION_IMPORT_TO_CATALOG;
import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.PERMISSION_FUNCTION_LOCK_OBJECT;
import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.PERMISSION_FUNCTION_SYS_ADMIN;
import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.PERMISSION_FUNCTION_UNLOCK_OBJECT;
import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.PERMISSION_FUNCTION_UPDATE_ALL_OBJECTS;
import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.PERMISSION_FUNCTION_UPDATE_MODEL;
import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.URL_API_VERSION_2;
import static cz.cas.lib.proarc.webapp.server.rest.UserPermission.hasPermission;

/**
 * Resource to manage digital objects.
 * <p>
 * /object/{pid}/ GET - read DigObjDesc:{pid, displayname, date, owner};
 * /object/ GET - lists all DigObjDesc
 * /object/{pid}/foxml
 * /object/{pid}/scan
 * /object/{pid}/preview
 * /object/{pid}/thumb
 * /object/{pid}/ocr
 * /object/{pid}/metadata
 * /object/{pid}/relations
 * /object/metamodel/ GET - lists model:{pid, displayname, type:(TOP|LEAF)}
 *
 * @author Lukas Sykora
 */

@Path(URL_API_VERSION_2 + "/" + DigitalObjectResourceApi.PATH)
public class DigitalObjectResource extends DigitalObjectResourceV1 {

    private static final Logger LOG = Logger.getLogger(DigitalObjectResource.class.getName());

    private final UserProfile user;
    private final SessionContext session;

    public DigitalObjectResource(
            @Context Request request,
            @Context SecurityContext securityCtx,
            @Context HttpHeaders httpHeaders,
            @Context UriInfo uriInfo,
            @Context HttpServletRequest httpRequest
    ) throws AppConfigurationException {
        super(request, securityCtx, httpHeaders, uriInfo, httpRequest);
        session = SessionContext.from(httpRequest);
        user = session.getUser();
    }

    @POST
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<SearchViewItem> newObject(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_MODEL) String modelId,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @FormParam(DigitalObjectResourceApi.MEMBERS_ITEM_PARENT) String parentPid,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_SERIES_DATE_FROM_PARAM) LocalDateParam seriesDateFrom,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_SERIES_DATE_TO_PARAM) LocalDateParam seriesDateTo,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_SERIES_DAYS_INCLUDED_PARAM) List<Integer> seriesDaysIncluded,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_SERIES_DAYS_IN_RANGE_PARAM) List<Integer> seriesDaysInRange,
            @DefaultValue("false") @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_SERIES_MISSING_DAYS_INCLUDED_PARAM) boolean seriesMissingDaysIncluded,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_SERIES_PARTNUMBER_FROM_PARAM) Integer seriesPartNumberFrom,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_SERIES_SIGNATURA) String seriesSignatura,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_SERIES_SIGLA) String seriesSigla,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_SERIES_BARCODE) String seriesBarcode,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_SERIES_FREQUENCY) String seriesFrequency,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_SERIES_TOTAL_OBJECTS) Integer seriesCount,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_SERIES_DATE_FORMAT) String seriesDateFormat,
            @FormParam(DigitalObjectResourceApi.NEWOBJECT_XML_PARAM) String xmlMetadata,
            @FormParam(WorkflowModelConsts.PARAMETER_JOBID) BigDecimal workflowJobId,
            @FormParam(DigitalObjectResourceApi.MODS_CUSTOM_CATALOGID) String catalogId,
            @DefaultValue("true") @FormParam(DigitalObjectResourceApi.MODS_CUSTOM_CREATE_OBJECT) boolean createObject,
            @DefaultValue("true") @FormParam(DigitalObjectResourceApi.MODS_CUSTOM_VALIDATE_OBJECT) boolean validation
    ) {

        Set<String> models = MetaModelRepository.getInstance().find()
                .stream().map(metaModel -> metaModel.getPid()).collect(Collectors.toSet());

        if (isLocked(parentPid)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }

        if (modelId == null || !models.contains(modelId)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_MODEL));
        }
        try {
            if (!seriesMissingDaysIncluded) {
                if (seriesDaysIncluded == null || seriesDaysIncluded.isEmpty()) {
                    seriesMissingDaysIncluded = true;
                }
            }
            return super.newObject(modelId, pid, parentPid, seriesDateFrom, seriesDateTo, seriesDaysIncluded, seriesDaysInRange, seriesMissingDaysIncluded,
                    seriesPartNumberFrom, seriesSignatura, seriesSigla, seriesBarcode, seriesFrequency, seriesCount, seriesDateFormat, xmlMetadata, workflowJobId, catalogId, createObject, validation);
        } catch (DigitalObjectException ex) {
                LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
                return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @DELETE
    @Consumes({MediaType.APPLICATION_FORM_URLENCODED})
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<InternalExternalProcessResult> deleteObject(
            @QueryParam(DigitalObjectResourceApi.DELETE_PID_PARAM) List<String> pids,
            @QueryParam(DigitalObjectResourceApi.DELETE_HIERARCHY_PARAM)
            @DefaultValue("true") boolean hierarchy,
            @QueryParam(DigitalObjectResourceApi.DELETE_PURGE_PARAM)
            @DefaultValue("false") boolean purge,
            @QueryParam(DigitalObjectResourceApi.DELETE_RESTORE_PARAM)
            @DefaultValue("false") boolean restore,
            @QueryParam(DigitalObjectResourceApi.BATCH_NIGHT_ONLY) @DefaultValue("false") Boolean isNightOnly
    ) {
        if (purge || restore) {
            if (!hasPermission(user, PERMISSION_FUNCTION_DELETE_ACTION)) {
                return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
            }
        }

        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.deleteObject(pids, hierarchy, purge, restore, isNightOnly);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @DELETE
    @Consumes({MediaType.APPLICATION_JSON})
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<InternalExternalProcessResult> deleteObject(
            ProArcRequest.DeleteObjectRequest deleteObjectRequest,
            @QueryParam(DigitalObjectResourceApi.DELETE_PID_PARAM) List<String> pids,
            @QueryParam(DigitalObjectResourceApi.DELETE_HIERARCHY_PARAM)
            @DefaultValue("true") boolean hierarchy,
            @QueryParam(DigitalObjectResourceApi.DELETE_PURGE_PARAM)
            @DefaultValue("false") boolean purge,
            @QueryParam(DigitalObjectResourceApi.DELETE_RESTORE_PARAM)
            @DefaultValue("false") boolean restore,
            @QueryParam(DigitalObjectResourceApi.BATCH_NIGHT_ONLY) @DefaultValue("false") Boolean isNightOnly
    ) {
        try {
            return super.deleteObject(deleteObjectRequest, pids, hierarchy, purge, restore, isNightOnly);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @DELETE
    @Path(DigitalObjectResourceApi.PURGE_PATH)
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<InternalExternalProcessResult> purgeObjects(
            @QueryParam(DigitalObjectResourceApi.SEARCH_TYPE_PARAM)
            @DefaultValue("deleted") SearchType type,
            @QueryParam(DigitalObjectResourceApi.BATCH_NIGHT_ONLY) @DefaultValue("false") Boolean isNightOnly) {

        if (!hasPermission(user, PERMISSION_FUNCTION_DELETE_USER)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        try {
            return super.purgeObjects(type, isNightOnly);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @GET
    @Path(DigitalObjectResourceApi.SEARCH_PATH)
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<SearchViewItem> search(
            @QueryParam(DigitalObjectResourceApi.SEARCH_OWNER_PARAM) String owner,
            @DefaultValue(SearchType.DEFAULT)
            @QueryParam(DigitalObjectResourceApi.SEARCH_TYPE_PARAM) SearchType type,
            @QueryParam(DigitalObjectResourceApi.SEARCH_PID_PARAM) List<String> pids,
            @QueryParam(DigitalObjectResourceApi.SEARCH_BATCHID_PARAM) Integer batchId,
            @QueryParam(DigitalObjectResourceApi.SEARCH_PHRASE_PARAM) String phrase,
//            @QueryParam(DigitalObjectResourceApi.SEARCH_QUERY_CREATOR_PARAM) String queryCreator,
            @QueryParam(DigitalObjectResourceApi.SEARCH_QUERY_IDENTIFIER_PARAM) String queryIdentifier,
            @QueryParam(DigitalObjectResourceApi.SEARCH_QUERY_LABEL_PARAM) String queryLabel,
            @QueryParam(DigitalObjectResourceApi.SEARCH_QUERY_MODEL_PARAM) String queryModel,
            @QueryParam(DigitalObjectResourceApi.SEARCH_QUERY_TITLE_PARAM) String queryTitle,
            @QueryParam(DigitalObjectResourceApi.SEARCH_STATUS_PARAM) String queryStatus,
            @QueryParam(DigitalObjectResourceApi.SEACH_ORGANIZATION_PARAM) String queryOrganization,
            @QueryParam(DigitalObjectResourceApi.SEARCH_PROCESSOR_PARAM) String queryProcessor,
            @QueryParam(DigitalObjectResourceApi.SEARCH_START_ROW_PARAM) int startRow,
            @DefaultValue(SearchSort.DEFAULT_DESC)
            @QueryParam(DigitalObjectResourceApi.SEARCH_SORT_PARAM) SearchSort sort,
            @QueryParam(DigitalObjectResourceApi.SEARCH_SORT_FIELD_PARAM) String sortField,
            @QueryParam(DigitalObjectResourceApi.SEARCH_TYPE_OF_RESOURCE_PARAM) String typeOfResource
    ) {
        try {
            return super.search(owner, type, pids, batchId, phrase, queryIdentifier, queryLabel, queryModel,
                    queryTitle, queryStatus, queryOrganization, queryProcessor, startRow, sort, sortField, typeOfResource);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @GET
    @Path(DigitalObjectResourceApi.MEMBERS_PATH)
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<SearchViewItem> findMembers(
            @QueryParam(DigitalObjectResourceApi.MEMBERS_ITEM_PARENT) String parent,
            @QueryParam(DigitalObjectResourceApi.MEMBERS_ROOT_PARAM) String root
    ) {
        try {
            return super.findMembers(parent, root);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @PUT
    @Path(DigitalObjectResourceApi.MEMBERS_PATH)
    @Consumes({MediaType.APPLICATION_JSON})
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<SearchViewItem> setMembers(
            ProArcRequest.SetMemberRequest request
    ) {
        try {
            return super.setMembers(request);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @PUT
    @Path(DigitalObjectResourceApi.MEMBERS_PATH)
    @Consumes({MediaType.APPLICATION_FORM_URLENCODED})
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<SearchViewItem> setMembers(
            @FormParam(DigitalObjectResourceApi.MEMBERS_ITEM_PARENT) String parentPid,
            @FormParam(DigitalObjectResourceApi.MEMBERS_ITEM_BATCHID) Integer batchId,
            @FormParam(DigitalObjectResourceApi.MEMBERS_ITEM_PID) List<String> toSetPids
    ) {
        if (batchId == null && parentPid == null) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.MEMBERS_ITEM_PARENT));
        }
        if (isLocked(parentPid)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        boolean batchImportMembers = batchId != null;
        if (toSetPids == null || toSetPids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.MEMBERS_ITEM_PID));
        }
        if (!batchImportMembers && toSetPids.contains(parentPid)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_SAME_PID_AND_PARENT, DigitalObjectResourceApi.MEMBERS_ITEM_PID, DigitalObjectResourceApi.MEMBERS_ITEM_PARENT));
        }

        HashSet<String> toSetPidSet = new HashSet<String>(toSetPids);
        if (toSetPidSet.size() != toSetPids.size()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_DUPLICATES, DigitalObjectResourceApi.MEMBERS_ITEM_PID));
        }
        try {
            return super.setMembers(parentPid, batchId, toSetPids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }

    }

    @POST
    @Path(DigitalObjectResourceApi.MEMBERS_PATH)
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<SearchViewItem> addMembers(
            @FormParam(DigitalObjectResourceApi.MEMBERS_ITEM_PARENT) String parentPid,
            @FormParam(DigitalObjectResourceApi.MEMBERS_ITEM_PID) List<String> toAddPids,
            @FormParam(DigitalObjectResourceApi.MEMBERS_ITEM_BATCHID) Integer batchId
    ) {
        if (parentPid == null) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.MEMBERS_ITEM_PARENT));
        }
        if (toAddPids == null || toAddPids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.MEMBERS_ITEM_PID));
        }
        if (toAddPids.contains(parentPid)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_SAME_PID_AND_PARENT, DigitalObjectResourceApi.MEMBERS_ITEM_PID, DigitalObjectResourceApi.MEMBERS_ITEM_PARENT));
        }
        if (isLocked(parentPid) || isLocked(toAddPids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        HashSet<String> addPidSet = new HashSet<String>(toAddPids);
        if (addPidSet.size() != toAddPids.size()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_DUPLICATES, DigitalObjectResourceApi.MEMBERS_ITEM_PID));
        }
        try {
            return super.addMembers(parentPid, toAddPids, batchId);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @DELETE
    @Path(DigitalObjectResourceApi.MEMBERS_PATH)
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<SearchViewItem> deleteMembers(
            @QueryParam(DigitalObjectResourceApi.MEMBERS_ITEM_PARENT) String parentPid,
            @QueryParam(DigitalObjectResourceApi.MEMBERS_ITEM_PID) List<String> toRemovePids,
            @QueryParam(DigitalObjectResourceApi.MEMBERS_ITEM_BATCHID) Integer batchId
    ) {
        if (parentPid == null) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.MEMBERS_ITEM_PARENT));
        }
        if (toRemovePids == null || toRemovePids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.MEMBERS_ITEM_PID));
        }
        if (toRemovePids.contains(parentPid)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_SAME_PID_AND_PARENT, DigitalObjectResourceApi.MEMBERS_ITEM_PID, DigitalObjectResourceApi.MEMBERS_ITEM_PARENT));
        }
        if (isLocked(parentPid) || isLocked(toRemovePids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.deleteMembers(parentPid, toRemovePids, batchId);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @PUT
    @Path(DigitalObjectResourceApi.MEMBERS_PATH + '/' + DigitalObjectResourceApi.MEMBERS_MOVE_PATH)
    @Consumes({MediaType.APPLICATION_JSON})
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<SearchViewItem> moveMembers(
            ProArcRequest.MoveMembersRequest request
    ) {
        try {
            return super.moveMembers(request);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @PUT
    @Path(DigitalObjectResourceApi.MEMBERS_PATH + '/' + DigitalObjectResourceApi.MEMBERS_DISTRIBUTE_PATH)
    @Consumes({MediaType.APPLICATION_JSON})
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<SearchViewItem> distributeMembers(
            ProArcRequest.DistributeMembersRequest request
    ) {
        try {
            return super.distributeMembers(request);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @PUT
    @Path(DigitalObjectResourceApi.MEMBERS_PATH + '/' + DigitalObjectResourceApi.MEMBERS_MOVE_PATH)
    @Consumes({MediaType.APPLICATION_FORM_URLENCODED})
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<SearchViewItem> moveMembers(
            @FormParam(DigitalObjectResourceApi.MEMBERS_MOVE_SRCPID) String srcParentPid,
            @FormParam(DigitalObjectResourceApi.MEMBERS_MOVE_DSTPID) String dstParentPid,
            @FormParam(DigitalObjectResourceApi.MEMBERS_ITEM_BATCHID) Integer batchId,
            @FormParam(DigitalObjectResourceApi.MEMBERS_ITEM_PID) List<String> movePids
    ) {
        if (srcParentPid == null) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.MEMBERS_MOVE_SRCPID));
        }
        if (dstParentPid == null) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.MEMBERS_MOVE_DSTPID));
        }
        if (srcParentPid.equals(dstParentPid)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_SAME_PID_AND_PARENT, DigitalObjectResourceApi.MEMBERS_MOVE_SRCPID, DigitalObjectResourceApi.MEMBERS_MOVE_DSTPID));
        }
        if (movePids == null || movePids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.MEMBERS_ITEM_PID));
        }

        if (isLocked(srcParentPid) || isLocked(dstParentPid) || isLocked(movePids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }

        HashSet<String> movePidSet = new HashSet<String>(movePids);
        if (movePidSet.isEmpty()) {
            return new ProArcResponse<SearchViewItem>(Collections.<SearchViewItem>emptyList());
        } else if (movePidSet.size() != movePids.size()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_DUPLICATES, DigitalObjectResourceApi.MEMBERS_ITEM_PID));
        }
        if (movePidSet.contains(dstParentPid)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_SAME_PID_AND_PARENT, DigitalObjectResourceApi.MEMBERS_ITEM_PID, DigitalObjectResourceApi.MEMBERS_MOVE_DSTPID));
        }

        try {
            return super.moveMembers(srcParentPid, dstParentPid, batchId, movePids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @GET
    @Path(DigitalObjectResourceApi.DC_PATH)
    @Produces(MediaType.APPLICATION_XML)
    public DublinCoreRecord getDublinCore(
            @QueryParam(DigitalObjectResourceApi.DUBLINCORERECORD_PID) String pid,
            @QueryParam(DigitalObjectResourceApi.DUBLINCORERECORD_BATCHID) Integer batchId
    ) {
        try {
            return super.getDublinCore(pid, batchId);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return new DublinCoreRecord();
        }
    }

    @GET
    @Path(DigitalObjectResourceApi.CREATE_PID_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public StringRecord createPid(
    ) {
        try {
            return super.createPid();
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return new StringRecord(t);
        }
    }

    @GET
    @Path(DigitalObjectResourceApi.DC_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public DublinCoreRecord getDublinCoreJson(
            @QueryParam(DigitalObjectResourceApi.DUBLINCORERECORD_PID) String pid,
            @QueryParam(DigitalObjectResourceApi.DUBLINCORERECORD_BATCHID) Integer batchId
    ) {
        try {
            return super.getDublinCoreJson(pid, batchId);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return new DublinCoreRecord();
        }
    }

    @PUT
    @Path(DigitalObjectResourceApi.DC_PATH)
    @Consumes({MediaType.TEXT_XML, MediaType.APPLICATION_XML})
    @Produces(MediaType.APPLICATION_XML)
    public DublinCoreRecord updateDublinCore(DublinCoreRecord update
    ) {
        try {
            return super.updateDublinCore(update);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return new DublinCoreRecord();
        }
    }

    @GET
    @Path(DigitalObjectResourceApi.MODS_PATH + '/' + DigitalObjectResourceApi.MODS_CUSTOM_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<DescriptionMetadata<Object>> getDescriptionMetadata(
            @QueryParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @QueryParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId,
            @QueryParam(DigitalObjectResourceApi.MODS_CUSTOM_EDITORID) String editorId
    ) {
        if (pid == null || pid.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        try {
            return super.getDescriptionMetadata(pid, batchId, editorId);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @PUT
    @Path(DigitalObjectResourceApi.MODS_PATH + '/' + DigitalObjectResourceApi.MODS_CUSTOM_PATH)
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<DescriptionMetadata<Object>> updateDescriptionMetadata(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @FormParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId,
            @FormParam(DigitalObjectResourceApi.MODS_CUSTOM_EDITORID) String editorId,
            @FormParam(DigitalObjectResourceApi.TIMESTAMP_PARAM) Long timestamp,
            @FormParam(DigitalObjectResourceApi.MODS_CUSTOM_CUSTOMJSONDATA) String jsonData,
            @FormParam(DigitalObjectResourceApi.MODS_CUSTOM_CUSTOMXMLDATA) String xmlData,
            @FormParam(WorkflowModelConsts.PARAMETER_JOBID) BigDecimal jobId,
            @FormParam(FIELD_MODELOBJECT) String model,
            @DefaultValue("false")
            @FormParam(DigitalObjectResourceApi.MODS_CUSTOM_IGNOREVALIDATION) boolean ignoreValidation,
            @FormParam(DigitalObjectResourceApi.MODS_CUSTOM_STANDARD) String standard
    ) {
        if ((pid == null || pid.isEmpty()) && (jobId == null)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (timestamp == null) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.TIMESTAMP_PARAM));
        }
        if (isLocked(pid)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.updateDescriptionMetadata(pid, batchId, editorId, timestamp, jsonData, xmlData, jobId, model, ignoreValidation, standard);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @PUT
    @Path(DigitalObjectResourceApi.MODS_PATH + '/' + DigitalObjectResourceApi.MODS_CUSTOM_EDITOR_OBJECTS)
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<SearchViewItem> updateDescriptionMetadataObjects(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids,
            @FormParam(DigitalObjectResourceApi.MODS_OBJECT_RULES_PARTNUMBER) String partNumber,
            @FormParam(DigitalObjectResourceApi.MODS_OBJECT_RULES_SIGNATURA) String signatura,
            @FormParam(DigitalObjectResourceApi.MODS_OBJECT_RULES_SIGLA) String sigla,
            @FormParam(DigitalObjectResourceApi.MODS_OBJECT_RULES_TITLE) String title,
            @FormParam(DigitalObjectResourceApi.MODS_OBJECT_RULES_SUBTITLE) String subTitle,
            @FormParam(DigitalObjectResourceApi.MODS_OBJECT_RULES_PARTNAME) String partName,
            @FormParam(DigitalObjectResourceApi.MODS_OBJECT_RULES_NOTE) String note,
            @FormParam(DigitalObjectResourceApi.MODS_OBJECT_RULES_PUBLISHER) String publisher,
            @FormParam(DigitalObjectResourceApi.MODS_OBJECT_RULES_PLACE) String place,
            @FormParam(DigitalObjectResourceApi.MODS_OBJECT_RULES_DATE_ISSUED) String dateIssued
    ) {

        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        try {
            return super.updateDescriptionMetadataObjects(pids, partNumber, signatura, sigla, title, subTitle, partName, note, publisher, place, dateIssued);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.MODS_PATH + '/' + DigitalObjectResourceApi.MODS_VALIDATE_OBJECT_PATH)
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<DescriptionMetadata<Object>> validateObject(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @FormParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId
    ) {
        try {
            return super.validateObject(pid, batchId);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @PUT
    @Path(DigitalObjectResourceApi.MODS_PATH + '/' + DigitalObjectResourceApi.MODS_ADD_AUTHORITY)
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<DescriptionMetadata<Object>> addAuthority(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @FormParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId,
            @FormParam(DigitalObjectResourceApi.TIMESTAMP_PARAM) Long timestamp,
            @FormParam(DigitalObjectResourceApi.MODS_CUSTOM_CUSTOMJSONDATA) String jsonData,
            @FormParam(DigitalObjectResourceApi.MODS_CUSTOM_EDITORID) String editorId
    ) {
        if (pid == null || pid.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (timestamp == null) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.TIMESTAMP_PARAM));
        }
        if (isLocked(pid)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.addAuthority(pid, batchId, timestamp, jsonData, editorId);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @PUT
    @Path(DigitalObjectResourceApi.MODS_PATH + '/' + DigitalObjectResourceApi.MODS_CUSTOM_EDITOR_PAGES)
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<DescriptionMetadata<Object>> updateDescriptionMetadataPages(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PIDS) String pidsArray,
            @FormParam(DigitalObjectResourceApi.MODS_PAGE_RULES_APPLY_TO) String applyTo,
            @FormParam(DigitalObjectResourceApi.MODS_PAGE_RULES_APPLY_TO_FIRST_PAGE) String applyToFirstPage,
            @FormParam(DigitalObjectResourceApi.MODS_PAGE_RULES_NUMBER_PREFIX) String prefix,
            @FormParam(DigitalObjectResourceApi.MODS_PAGE_RULES_NUMBER_SUFFIX) String suffix,
            @FormParam(DigitalObjectResourceApi.MODS_PAGE_RULES_USE_BRACKETS) @DefaultValue("false") String useBrackets,
            @FormParam(DigitalObjectResourceApi.MODS_PAGE_RULES_NUMBER_SEQUENCE_TYPE) String sequenceType,
            @FormParam(DigitalObjectResourceApi.MODS_PAGE_RULES_NUMBER_START_NUMBER) String startNumber,
            @FormParam(DigitalObjectResourceApi.MODS_PAGE_RULES_NUMBER_INCREMENT_NUMBER) String incrementNumber,
            @FormParam(DigitalObjectResourceApi.MODS_PAGE_RULES_INDEX_START_NUMBER) String startIndex,
            @FormParam(DigitalObjectResourceApi.MODS_PAGE_RULES_TYPE_PAGE) String pageType,
            @FormParam(DigitalObjectResourceApi.MODS_PAGE_RULES_DOUBLE_COLUMNS) String doubleColumns,
            @FormParam(DigitalObjectResourceApi.MODS_PAGE_RULES_PAGE_POSITION) String pagePosition,
            @FormParam(DigitalObjectResourceApi.MODS_PAGE_RULES_REPRE_PAGE) Boolean isReprePage,
            @FormParam(DigitalObjectResourceApi.MEMBERS_ITEM_BATCHID) Integer batchId
    ) {
        if (pidsArray == null || pidsArray.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PIDS));
        }
        try {
            return super.updateDescriptionMetadataPages(pidsArray, applyTo, applyToFirstPage, prefix, suffix, useBrackets,
                    sequenceType, startNumber, incrementNumber, startIndex, pageType, doubleColumns, pagePosition, isReprePage, batchId);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.MODS_PATH + '/' + DigitalObjectResourceApi.MODS_CUSTOM_EDITOR_PAGES_COPY_METADATA)
    @Consumes({MediaType.APPLICATION_JSON})
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<DescriptionMetadata<Object>> copyDescriptionMetadataToPages(
            ProArcRequest.CopyPagesMetadataRequest request
    ) {
        try {
            return super.copyDescriptionMetadataToPages(request);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.MODS_PATH + '/' + DigitalObjectResourceApi.MODS_CUSTOM_EDITOR_PAGES_COPY_METADATA)
    @Consumes({MediaType.APPLICATION_FORM_URLENCODED})
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<DescriptionMetadata<Object>> copyDescriptionMetadataToPages(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_SOURCE_PIDS) List<String> sourcePids,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_DESTINATION_PIDS) List<String> destinationPids,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_COPY_PAGE_NUMBER) Boolean copyPageNumber,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_COPY_PAGE_TYPE) Boolean copyPageType,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_COPY_PAGE_INDEX) Boolean copyPageIndex,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_COPY_PAGE_POSITION) Boolean copyPagePosition,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_COPY_PAGE_REPRE) Boolean copyPageRepre,
            @FormParam(DigitalObjectResourceApi.MEMBERS_ITEM_BATCHID) Integer batchId
    ) {
        try {
            return super.copyDescriptionMetadataToPages(sourcePids, destinationPids, copyPageNumber, copyPageType, copyPageIndex, copyPagePosition, copyPageRepre, batchId);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.MODS_PATH + '/' + DigitalObjectResourceApi.MODS_CUSTOM_FUNCTION_ADD_BRACKETS)
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<SearchViewItem> updatePagesAddBrackets(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PIDS) String pidsArray,
            @FormParam(DigitalObjectResourceApi.MEMBERS_ITEM_BATCHID) Integer batchId
    ) {
        if (pidsArray == null || pidsArray.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PIDS));
        }
        try {
            return super.updatePagesAddBrackets(pidsArray, batchId);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.MODS_PATH + '/' + DigitalObjectResourceApi.MODS_CUSTOM_FUNCTION_REMOVE_BRACKETS)
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<SearchViewItem> updatePagesRemoveBrackets(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PIDS) String pidsArray,
            @FormParam(DigitalObjectResourceApi.MEMBERS_ITEM_BATCHID) Integer batchId
    ) {
        if (pidsArray == null || pidsArray.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PIDS));
        }
        try {
            return super.updatePagesRemoveBrackets(pidsArray, batchId);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @GET
    @Path(DigitalObjectResourceApi.METAMODEL_PATH)
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<AnnotatedMetaModel> listModels(
    ) {
        try {
            return super.listModels();
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @GET
    @Path(DigitalObjectResourceApi.STREAMPROFILE_PATH)
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<DatastreamResult> getStreamProfile(
            @QueryParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @QueryParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId,
            @QueryParam(DigitalObjectResourceApi.STREAMPROFILE_ID) String dsId
    ) {
        if (pid == null || pid.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        try {
            if (pid == null || pid.isEmpty()) {
                throw RestException.plainNotFound(DigitalObjectResourceApi.DIGITALOBJECT_PID, pid);
            }
            ProArcObject fo = findFedoraObject(pid, batchId, true);
            List<DatastreamProfile> profiles = fo.getStreamProfile(dsId);
            ArrayList<DatastreamResult> result = new ArrayList<DatastreamResult>(profiles.size());
            if (fo.getModel() != null && BornDigitalModsPlugin.MODEL_ARTICLE.equals(fo.getModel())) {
                profiles = fixProfiles(profiles);
            }
            for (DatastreamProfile profile : profiles) {
                // filter digital contents
                String profileDsId = profile.getDsID();
                if (BinaryEditor.isMediaStream(profileDsId)) {
                    if (BinaryEditor.isImageStream(profile.getDsMIME())) {
                        BinaryEditor editor = BinaryEditor.dissemination(fo, profile.getDsID(), MediaType.valueOf(profile.getDsMIME()));
                        if (editor != null) {
                            InputStream imageStream = editor.readStream();
                            int height = 0;
                            int width = 0;
                            String extension = Const.mimeToExtensionMap.get(editor.getProfile().getDsMIME());
                            if (extension == null) {
                                result.add(DatastreamResult.from(profile));
                            } else {
                                extension = extension.replace(".", "");
                                Iterator<ImageReader> readers = ImageIO.getImageReadersBySuffix(extension);
                                if (readers.hasNext()) {
                                    ImageReader reader = readers.next();
                                    ImageInputStream istream = ImageIO.createImageInputStream(imageStream);
                                    reader.setInput(istream);
                                    height = reader.getHeight(0);
                                    width = reader.getWidth(0);
                                }
                                result.add(DatastreamResult.from(profile, height, width));
                            }
                        } else {
                            result.add(DatastreamResult.from(profile));
                        }
                    } else {
                        result.add(DatastreamResult.from(profile));
                    }
                }
            }
            return new ProArcResponse<DatastreamResult>(result);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    private List<DatastreamProfile> fixProfiles(List<DatastreamProfile> profiles) {
        List<DatastreamProfile> newList = new ArrayList<>();
        for (DatastreamProfile profile : profiles) {
            if (!"PREVIEW".equals(profile.getDsID())) {
                newList.add(profile);
            }
        }
        return newList;
    }

    @GET
    @Path(DigitalObjectResourceApi.PREVIEW_PATH)
    @Produces("*/*")
    public Response getPreview(
            @QueryParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @QueryParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId
    ) {
        try {
            return super.getPreview(pid, batchId);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return Response.serverError().entity(t).build();
        }
    }

    @GET
    @Path(DigitalObjectResourceApi.FULL_PATH)
    @Produces("*/*")
    public Response getFull(
            @QueryParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @QueryParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId
    ) {
        try {
            return super.getFull(pid, batchId);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return Response.serverError().entity(t).build();
        }
    }

    @GET
    @Path(DigitalObjectResourceApi.RAW_PATH)
    @Produces("*/*")
    public Response getRaw(
            @QueryParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @QueryParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId
    ) {
        try {
            return super.getRaw(pid, batchId);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return Response.serverError().entity(t).build();
        }
    }

    @GET
    @Path(DigitalObjectResourceApi.DISSEMINATION_PATH)
    @Produces("*/*")
    public Response getDissemination(
            @QueryParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @QueryParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId,
            @QueryParam(DigitalObjectResourceApi.DISSEMINATION_DATASTREAM) String dsId
    ) {
        try {
            return super.getDissemination(pid, batchId, dsId);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return Response.serverError().entity(t).build();
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.DISSEMINATION_PATH)
    @Consumes(MediaType.MULTIPART_FORM_DATA)
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<InternalExternalProcessResult> updateDissemination(
            @FormDataParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @FormDataParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId,
            @FormDataParam(DigitalObjectResourceApi.DISSEMINATION_DATASTREAM) String dsId,
            @FormDataParam(DigitalObjectResourceApi.DISSEMINATION_FILE) InputStream file,
            @FormDataParam(DigitalObjectResourceApi.DISSEMINATION_FILE) FormDataContentDisposition fileInfo,
            @FormDataParam(DigitalObjectResourceApi.DISSEMINATION_FILE) FormDataBodyPart fileBodyPart,
            @FormDataParam(DigitalObjectResourceApi.DISSEMINATION_MIME) String mimeType,
            @FormDataParam(DigitalObjectResourceApi.DISSEMINATION_ERROR) @DefaultValue("false") boolean jsonErrors
    ) {
        if (pid == null) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (file == null) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DISSEMINATION_FILE));
        }
        if (dsId != null && !dsId.equals(BinaryEditor.RAW_ID)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DISSEMINATION_DATASTREAM));
        }
        try {
            return super.updateDissemination(pid, batchId, dsId, file, fileInfo, fileBodyPart, mimeType, jsonErrors);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @DELETE
    @Path(DigitalObjectResourceApi.DISSEMINATION_PATH)
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse deleteDissemination(
            @QueryParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @QueryParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId,
            @QueryParam(DigitalObjectResourceApi.DISSEMINATION_DATASTREAM) String dsId
    ) {
        try {
            return super.deleteDissemination(pid, batchId, dsId);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @GET
    @Path(DigitalObjectResourceApi.THUMB_PATH)
    @Produces("image/*")
    public Response getThumbnail(
            @QueryParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @QueryParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId
    ) {
        try {
            return super.getThumbnail(pid, batchId);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return Response.serverError().entity(t).build();
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.THUMB_PATH)
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<InternalExternalProcessResult> generateThumbnail(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids,
            @FormParam(DigitalObjectResourceApi.BATCH_NIGHT_ONLY) @DefaultValue("false") Boolean isNightOnly
    ) {
        if (pids == null) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        try {
            return super.generateThumbnail(pids, isNightOnly);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @GET
    @Path(DigitalObjectResourceApi.MODS_PATH + '/' + DigitalObjectResourceApi.MODS_PLAIN_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public StringRecord getDescriptionMetadataTxt(
            @QueryParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @QueryParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId
    ) {
        try {
            return super.getDescriptionMetadataTxt(pid, batchId);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return new StringRecord(t);
        }
    }

    @GET
    @Path(DigitalObjectResourceApi.OCR_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public StringRecord getOcr(
            @QueryParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @QueryParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId
    ) {
        try {
            return super.getOcr(pid, batchId);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return new StringRecord(t);
        }
    }

    @PUT
    @Path(DigitalObjectResourceApi.OCR_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public StringRecord updateOcr(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @FormParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId,
            @FormParam(DigitalObjectResourceApi.TIMESTAMP_PARAM) Long timestamp,
            @FormParam(DigitalObjectResourceApi.STRINGRECORD_CONTENT) String content
    ) {
        try {
            return super.updateOcr(pid, batchId, timestamp, content);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return new StringRecord(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.GENERATE_ALTO_PATH)
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<InternalExternalProcessResult> generateAlto(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @FormParam(DigitalObjectResourceApi.BATCH_NIGHT_ONLY) @DefaultValue("false") Boolean isNightOnly,
            @FormParam(ImportResourceApi.OCR_PROVIDER) String ocrProvider,
            @FormParam(ImportResourceApi.IMPORT_BARCH_TUZKA_OCR_ENGINE) String tuzkaOcrEngine,
            @FormParam(ImportResourceApi.IMPORT_BATCH_PERO_OCR_ENGINE) Integer peroOcrEngine
    ) {
        try {
            return super.generateAlto(pid, isNightOnly, ocrProvider, tuzkaOcrEngine, peroOcrEngine);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.GENERATE_PDFA)
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<InternalExternalProcessResult> generatePdfA(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @FormParam(DigitalObjectResourceApi.BATCH_NIGHT_ONLY) @DefaultValue("false") Boolean isNightOnly
    ) {
        try {
            return super.generatePdfA(pid, isNightOnly);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.VALIDATE_OBJECT_PATH)
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<InternalExternalProcessResult> validate(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        try {
            return super.validate(pids);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @GET
    @Path(DigitalObjectResourceApi.TECHNICALMETADATA_XML_AES_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public StringRecord getTechnicalMetadataAesTxt(
            @QueryParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @QueryParam(DigitalObjectResourceApi.DIGITALOBJECT_MODEL) String modelId,
            @QueryParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId
    ) {
        try {
            return super.getTechnicalMetadataAesTxt(pid, modelId, batchId);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return new StringRecord(t);
        }
    }

    @PUT
    @Path(DigitalObjectResourceApi.TECHNICALMETADATA_AES_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<DescriptionMetadata<Object>> updateTechnicalMetadataAes(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @FormParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId,
            @FormParam(DigitalObjectResourceApi.TIMESTAMP_PARAM) Long timestamp,
            @FormParam(DigitalObjectResourceApi.TECHNICAL_CUSTOM_XMLDATA) String xmlData,
            @FormParam(DigitalObjectResourceApi.TECHNICAL_CUSTOM_JSONDATA) String jsonData
    ) {
        if (timestamp == null) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.TIMESTAMP_PARAM));
        }
        if (pid == null) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if ((xmlData == null || xmlData.length() == 0) && (jsonData == null || jsonData.length() == 0)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETERS, DigitalObjectResourceApi.TECHNICAL_CUSTOM_XMLDATA, DigitalObjectResourceApi.TECHNICAL_CUSTOM_JSONDATA));
        }
        if (isLocked(pid)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.updateTechnicalMetadataAes(pid, batchId, timestamp, xmlData, jsonData);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @GET
    @Path(DigitalObjectResourceApi.TECHNICALMETADATA_AES_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<DescriptionMetadata<Object>> getTechnicalMetadataAes(
            @QueryParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @QueryParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId,
            @QueryParam(DigitalObjectResourceApi.MODS_CUSTOM_EDITORID) String editorId
    ) {
        if (pid == null) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        try {
            return super.getTechnicalMetadataAes(pid, batchId, editorId);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @GET
    @Path(DigitalObjectResourceApi.TECHNICALMETADATA_XML_PREMIS_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public StringRecord getTechnicalMetadataPremisTxt(
            @QueryParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @QueryParam(DigitalObjectResourceApi.DIGITALOBJECT_MODEL) String modelId,
            @QueryParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId
    ) {
        try {
            return super.getTechnicalMetadataPremisTxt(pid, modelId, batchId);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return new StringRecord(t);
        }
    }

    @PUT
    @Path(DigitalObjectResourceApi.TECHNICALMETADATA_PREMIS_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<DescriptionMetadata<Object>> updateTechnicalMetadataPremis(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @FormParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId,
            @FormParam(DigitalObjectResourceApi.TIMESTAMP_PARAM) Long timestamp,
            @FormParam(DigitalObjectResourceApi.TECHNICAL_CUSTOM_XMLDATA) String xmlData,
            @FormParam(DigitalObjectResourceApi.TECHNICAL_CUSTOM_JSONDATA) String jsonData
    ) {
        if (timestamp == null) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.TIMESTAMP_PARAM));
        }
        if (pid == null) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if ((xmlData == null || xmlData.length() == 0) && (jsonData == null || jsonData.length() == 0)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETERS, DigitalObjectResourceApi.TECHNICAL_CUSTOM_XMLDATA, DigitalObjectResourceApi.TECHNICAL_CUSTOM_JSONDATA));
        }
        if (isLocked(pid)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.updateTechnicalMetadataPremis(pid, batchId, timestamp, xmlData, jsonData);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @Override
    @GET
    @Path(DigitalObjectResourceApi.TECHNICALMETADATA_XML_COPYRIGHTMD_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public StringRecord getCopyrightMd(@QueryParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @QueryParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId) {
        try {
            return super.getCopyrightMd(pid, batchId);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return new StringRecord(t);
        }
    }

    @Override
    @PUT
    @Path(DigitalObjectResourceApi.TECHNICALMETADATA_COPYRIGHTMD_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<StringRecord> updateCopyrightMd(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @FormParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId,
            @FormParam(DigitalObjectResourceApi.TIMESTAMP_PARAM) Long timestamp,
            @FormParam(DigitalObjectResourceApi.TECHNICAL_CUSTOM_XMLDATA) String xmlData,
            @FormParam(DigitalObjectResourceApi.TECHNICAL_CUSTOM_JSONDATA) String jsonData) {
        try {
            return super.updateCopyrightMd(pid, batchId, timestamp, xmlData, jsonData);
        } catch (DigitalObjectException e) {
            LOG.log(Level.SEVERE, e.getMyMessage(), e);
            return ProArcResponse.asError(e.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @Override
    @DELETE
    @Path(DigitalObjectResourceApi.TECHNICALMETADATA_COPYRIGHTMD_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<StringRecord> deleteCopyrightMd(
            @QueryParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @QueryParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId,
            @QueryParam(DigitalObjectResourceApi.TIMESTAMP_PARAM) Long timestamp) {
        try {
            return super.deleteCopyrightMd(pid, batchId, timestamp);
        } catch (DigitalObjectException e) {
            LOG.log(Level.SEVERE, e.getMyMessage(), e);
            return ProArcResponse.asError(e.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.TECHNICALMETADATA_XML_PREMIS_GENERATE_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<SearchViewItem> generateTechnicalMetadataPremis(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids,
            @FormParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId
    ) {

        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }

        try {
            return super.generateTechnicalMetadataPremis(pids, batchId);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }


    @GET
    @Path(DigitalObjectResourceApi.TECHNICALMETADATA_XML_CODING_HISTORY_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public StringRecord getCodingHistoryTxt(
            @QueryParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @QueryParam(DigitalObjectResourceApi.DIGITALOBJECT_MODEL) String modelId,
            @QueryParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId
    ) {
        try {
            return super.getCodingHistoryTxt(pid, modelId, batchId);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return new StringRecord(t);
        }
    }

    @PUT
    @Path(DigitalObjectResourceApi.TECHNICALMETADATA_CODING_HISTORY_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<DescriptionMetadata<Object>> updateCodingHistory(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @FormParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId,
            @FormParam(DigitalObjectResourceApi.TIMESTAMP_PARAM) Long timestamp,
            @FormParam(DigitalObjectResourceApi.TECHNICAL_CUSTOM_XMLDATA) String xmlData,
            @FormParam(DigitalObjectResourceApi.TECHNICAL_CUSTOM_JSONDATA) String jsonData
    ) {
        if (timestamp == null) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.TIMESTAMP_PARAM));
        }
        if (pid == null) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if ((xmlData == null || xmlData.length() == 0) && (jsonData == null || jsonData.length() == 0)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETERS, DigitalObjectResourceApi.TECHNICAL_CUSTOM_XMLDATA, DigitalObjectResourceApi.TECHNICAL_CUSTOM_JSONDATA));
        }
        if (isLocked(pid)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.updateCodingHistory(pid, batchId, timestamp, xmlData, jsonData);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @GET
    @Path(DigitalObjectResourceApi.TECHNICALMETADATA_CODING_HISTORY_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<DescriptionMetadata<Object>> getCodingHistoryMetadata(
            @QueryParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @QueryParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId,
            @QueryParam(DigitalObjectResourceApi.MODS_CUSTOM_EDITORID) String editorId
    ) {
        if (pid == null) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        try {
            return super.getCodingHistoryMetadata(pid, batchId, editorId);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @GET
    @Path(DigitalObjectResourceApi.PRIVATENOTE_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public StringRecord getPrivateNote(
            @QueryParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @QueryParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId
    ) {
        try {
            return super.getPrivateNote(pid, batchId);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return new StringRecord(t);
        }
    }

    @PUT
    @Path(DigitalObjectResourceApi.PRIVATENOTE_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public StringRecord updatePrivateNote(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @FormParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId,
            @FormParam(DigitalObjectResourceApi.TIMESTAMP_PARAM) Long timestamp,
            @FormParam(DigitalObjectResourceApi.STRINGRECORD_CONTENT) String content
    ) {
        try {
            return super.updatePrivateNote(pid, batchId, timestamp, content);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return new StringRecord(t);
        }
    }

    @GET
    @Path(DigitalObjectResourceApi.ATM_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<AtmItem> getAtm(
            @QueryParam(DigitalObjectResourceApi.ATM_ITEM_PID) String pid,
            @QueryParam(DigitalObjectResourceApi.ATM_ITEM_BATCHID) Integer batchId
    ) {
        try {
            return super.getAtm(pid, batchId);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @PUT
    @Path(DigitalObjectResourceApi.ATM_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<AtmItem> updateAtm(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) Set<String> pids,
            @FormParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId,
            @FormParam(DigitalObjectResourceApi.MEMBERS_ITEM_OWNER) String owner,
            @FormParam(DigitalObjectResourceApi.ATM_ITEM_DEVICE) String deviceId,
            @FormParam(DigitalObjectResourceApi.ATM_ITEM_SOFTWARE) String softwareId,
            @FormParam(DigitalObjectResourceApi.ATM_ITEM_ORGANIZATION) String organization,
            @FormParam(DigitalObjectResourceApi.ATM_ITEM_STATUS) String status,
            @FormParam(DigitalObjectResourceApi.ATM_ITEM_USER) String userName,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_MODEL) String model,
            @FormParam(DigitalObjectResourceApi.ATM_ITEM_DONATOR) String donator,
            @FormParam(DigitalObjectResourceApi.ATM_ITEM_ARCHIVAL_COPIES) String archivalCopiesPath
    ) {
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        try {
            return super.updateAtm(pids, batchId, owner, deviceId, softwareId, organization, status, userName, model, donator, archivalCopiesPath);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.URNNBN_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<UrnNbnResult> registerUrnNbn(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids,
            @FormParam(DigitalObjectResourceApi.URNNBN_RESOLVER) String resolverId,
            @FormParam(DigitalObjectResourceApi.URNNBN_HIERARCHY) @DefaultValue("true") boolean hierarchy
    ) {
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.registerUrnNbn(pids, resolverId, hierarchy);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.URNNBN_PATH + "/" + DigitalObjectResourceApi.URNNBN_INVALIDATE_LOCAL_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<UrnNbnResult> invalidateLocalUrnNbn(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids,
            @FormParam(DigitalObjectResourceApi.URNNBN_HIERARCHY) @DefaultValue("true") boolean hierarchy
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CZIDLO)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }

        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.invalidateLocalUrnNbn(pids, hierarchy);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.URNNBN_PATH + "/" + DigitalObjectResourceApi.URNNBN_CREATE_SUCCESSOR_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<UrnNbnResult> createSuccessorUrnNbn(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids,
            @FormParam(DigitalObjectResourceApi.URNNBN_RESOLVER) String resolverId,
            @FormParam(DigitalObjectResourceApi.URNNBN_HIERARCHY) @DefaultValue("true") boolean hierarchy
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CZIDLO)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }

        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.createSuccessorUrnNbn(pids, resolverId, hierarchy);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.URNNBN_PATH + "/" + DigitalObjectResourceApi.URNNBN_INVALIDATE_REMOTE_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<UrnNbnResult> invalidateRemoteUrnNbn(
            @FormParam(DigitalObjectResourceApi.URNNBN_VALUE_TO_DEACTIVATE) String urnNbnValue,
            @FormParam(DigitalObjectResourceApi.URNNBN_RESOLVER) String resolverId,
            @FormParam(DigitalObjectResourceApi.URNNBN_HIERARCHY) @DefaultValue("true") boolean hierarchy
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CZIDLO)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        try {
            return super.invalidateRemoteUrnNbn(urnNbnValue, resolverId, hierarchy);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.URNNBN_PATH + "/" + DigitalObjectResourceApi.URNNBN_REGISTER_AGAIN_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<UrnNbnResult> registerAgainUrnNbn(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids,
            @FormParam(DigitalObjectResourceApi.URNNBN_RESOLVER) String resolverId,
            @FormParam(DigitalObjectResourceApi.URNNBN_HIERARCHY) @DefaultValue("true") boolean hierarchy
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CZIDLO)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.registerAgainUrnNbn(pids, resolverId, hierarchy);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.URNNBN_PATH + "/" + DigitalObjectResourceApi.URNNBN_UPDATE_IDENTIFIER_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<UrnNbnResult> updateIdentifierUrnNbn(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids,
            @FormParam(DigitalObjectResourceApi.URNNBN_IDENTIFIER) String identifier,
            @FormParam(DigitalObjectResourceApi.URNNBN_OPERATION) String operation,
            @FormParam(DigitalObjectResourceApi.URNNBN_RESOLVER) String resolverId,
            @FormParam(DigitalObjectResourceApi.URNNBN_HIERARCHY) @DefaultValue("true") boolean hierarchy
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CZIDLO)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        if (operation == null || operation.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.URNNBN_OPERATION));
        }
        if (identifier == null || identifier.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.URNNBN_IDENTIFIER));
        }

        try {
            return super.updateIdentifierUrnNbn(pids, identifier, operation, resolverId, hierarchy);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.LOCK_OBJECT_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<SearchViewItem> lockObject(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_LOCK_OBJECT)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        try {
            return super.lockObject(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.UNLOCK_OBJECT_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<SearchViewItem> unlockObject(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_UNLOCK_OBJECT)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        try {
            return super.unlockObject(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.COPYOBJECT_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<SearchViewItem> copyObject(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pidOld,
            @FormParam(DigitalObjectResourceApi.BATCHID_PARAM) Integer batchId,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_MODEL) String modelId
    ) {
        if (pidOld == null || pidOld.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pidOld)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.copyObject(pidOld, batchId, modelId);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.GENERATE_JP2_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<SearchViewItem> generateJp2(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @FormParam(DigitalObjectResourceApi.GENERATE_TYPE) String type,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_MODEL) String modelId
    ) throws DigitalObjectException {
        try {
            return super.generateJp2(pid, type, modelId);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_PAGE_TO_NDK_PAGE)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changePageToNdkPage(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changePageToNdkPage(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }


    @POST
    @Path(DigitalObjectResourceApi.CHANGE_NDK_PAGE_TO_PAGE)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeNdkPageToPage(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeNdkPageToPage(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_PAGE_TO_STT_PAGE)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changePageToSttPage(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changePageToSttPage(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_STT_PAGE_TO_PAGE)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeSttPageToPage(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeSttPageToPage(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_STT_PAGE_TO_NDK_PAGE)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeSttPageToNdkPage(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeSttPageToNdkPage(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_NDK_PAGE_TO_STT_PAGE)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeNdkPageToSttPage(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeNdkPageToSttPage(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_CLIPPINGS_VOLUME_TO_NDK_MONOGRAPH_VOLUME)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeClippingsVolumeToNdkMonographVolume(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeClippingsVolumeToNdkMonographVolume(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_NDK_MONOGRAPH_VOLUME_TO_CLIPPINGS_VOLUME)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeNdkMonographVolumeToClippingsVolume(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeNdkMonographVolumeToClippingsVolume(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_NDK_MONOGRAPH_TITLE_TO_CLIPPINGS_TITLE)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeNdkMonographTitleToClippingsTitle(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeNdkMonographTitleToClippingsTitle(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }


    @POST
    @Path(DigitalObjectResourceApi.CHANGE_CLIPPINGS_TITLE_TO_NDK_MONOGRAPH_TITLE)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeClippingsTitleToNdkMonographTitle(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeClippingsTitleToNdkMonographTitle(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_K4_PERIODICAL_TO_NDK_PERIODICAL)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeK4PeriodicalToNdkPeriodical(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeK4PeriodicalToNdkPeriodical(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_K4_PERIODICAL_VOLUME_TO_NDK_PERIODICAL_VOLUME)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeK4PeriodicalVolumeToNdkPeriodicalVolume(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeK4PeriodicalVolumeToNdkPeriodicalVolume(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_K4_PERIODICAL_ISSUE_TO_NDK_PERIODICAL_ISSUE)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeK4PeriodicalIssueToNdkPeriodicalIssue(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeK4PeriodicalIssueToNdkPeriodicalIssue(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_K4_MONOGRAPH_TO_NDK_MONOGRAPH_VOLUME)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeK4MonographToNdkMonographVolume(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeK4MonographToNdkMonographVolume(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_K4_MONOGRAPH_UNIT_TO_NDK_MONOGRAPH_VOLUME)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeK4MonographUnitToNdkMonographVolume(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeK4MonographUnitToNdkMonographVolume(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_K4_MONOGRAPH_UNIT_TO_NDK_MONOGRAPH_UNIT)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeK4MonographUnitToNdkMonographUnit(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeK4MonographUnitToNdkMonographUnit(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_NDK_MONOGRAPH_TITLE_TO_NDK_MONOGRAPH_VOLUME)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeNdkMonographTitleToNdkMonographVolume(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeNdkMonographTitleToNdkMonographVolume(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_NDK_MONOGRAPH_UNIT_TO_NDK_MONOGRAPH_VOLUME)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeNdkMonographUnitToNdkMonographVolume(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeNdkMonographUnitToNdkMonographVolume(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_NDK_MONOGRAPH_VOLUME_TO_NDK_MONOGRAPH_TITLE)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeNdkMonographVolumeToNdkMonographTitle(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeNdkMonographVolumeToNdkMonographTitle(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_NDK_MONOGRAPH_VOLUME_TO_NDK_MONOGRAPH_UNIT)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeNdkMonographVolumeToNdkMonographUnit(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeNdkMonographVolumeToNdkMonographUnit(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_NDK_EMONOGRAPH_VOLUME_TO_NDK_EMONOGRAPH_UNIT)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeNdkEMonographVolumeToNdkEMonographUnit(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeNdkEMonographVolumeToNdkEMonographUnit(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_NDK_EMONOGRAPH_UNIT_TO_NDK_EMONOGRAPH_VOLUME)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeNdkEMonographUnitToNdkEMonographVolume(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeNdkEMonographUnitToNdkEMonographVolume(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_NDK_MUSICSHEET_TO_STT_MUSICSHEET)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeNdkMusicsheetToOldprintMusicsheet(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeNdkMusicsheetToOldprintMusicsheet(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_STT_MUSICSHEET_TO_NDK_MUSICSHEET)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeSttMusicsheetToNdkMusicsheet(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeSttMusicsheetToNdkMusicsheet(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }


    @POST
    @Path(DigitalObjectResourceApi.CHANGE_NDK_CHAPTER_TO_STT_CHAPTER)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeNdkChapterToOldprintChapter(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeNdkChapterToOldprintChapter(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_STT_CHAPTER_TO_NDK_CHAPTER)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeOldprintChapterToNdkChapter(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeOldprintChapterToNdkChapter(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_NDK_PICTURE_TO_STT_GRAPHIC)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeNdkPictureToOldprintGraphic(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeNdkPictureToOldprintGraphic(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_STT_GRAPHIC_TO_NDK_PICTURE)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeOldprintGraphicToNdkPicture(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeOldprintGraphicToNdkPicture(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_NDK_CARTOGRAPHIC_TO_STT_CARTOGRAPHIC)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeNdkCartographicToOldprintCartographic(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeNdkCartographicToOldprintCartographic(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_STT_CARTOGRAPHIC_TO_NDK_CARTOGRAPHIC)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeOldprintCartographicToNdkCartographic(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeOldprintCartographicToNdkCartographic(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_NDK_MONOGRAPH_TO_STT_MONOGRAPH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeNdkMonographVolumeToOldprintMonographVolume(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeNdkMonographVolumeToOldprintMonographVolume(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_STT_MONOGRAPH_VOLUME_TO_STT_MONOGRAPH_UNIT)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeOldprintMonographVolumeToOldprintMonographUnit(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeOldprintMonographVolumeToOldprintMonographUnit(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_STT_MONOGRAPH_UNIT_TO_STT_MONOGRAPH_VOLUME)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeOldprintMonographUnitToOldprintMonographVolume(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeOldprintMonographUnitToOldprintMonographVolume(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_STT_MONOGRAPH_TO_NDK_MONOGRAPH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeOldPrintMonographVolumeToNdkMonographVolume(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeOldPrintMonographVolumeToNdkMonographVolume(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_NDK_SUPPLEMENT_TO_STT_SUPPLEMENT)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeNdkMonographSupplementToOldPrintSupplement(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeNdkMonographSupplementToOldPrintSupplement(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_STT_SUPPLEMENT_TO_NDK_SUPPLEMENT)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeOldPrintSupplementToNdkMonographSupplement(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeOldPrintSupplementToNdkMonographSupplement(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_STT_MONOGRAPH_TO_STT_GRAPHIC)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeOldPrintMonographVolumeToOldprintGraphic(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeOldPrintMonographVolumeToOldprintGraphic(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_STT_GRAPHIC_TO_STT_MONOGRAPH_VOLUME)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeOldPrintGraphicToOldPrintMonographVolume(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeOldPrintGraphicToOldPrintMonographVolume(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_STT_MONOGRAPH_TO_STT_MUSICSHEET)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeOldPrintMonographVolumeToOldprintMusicSheet(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeOldPrintMonographVolumeToOldprintMusicSheet(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_NDK_PERIODICAL_TO_NDK_EPERIODICAL)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeNdkPeriodicalToNdkEPeriodical(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) throws DigitalObjectException {

        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeNdkPeriodicalToNdkEPeriodical(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_NDK_PERIODICAL_VOLUME_TO_NDK_EPERIODICAL_VOLUME)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeNdkPeriodicalVolumeToNdkEPeriodicalVolume(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) throws DigitalObjectException {

        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeNdkPeriodicalVolumeToNdkEPeriodicalVolume(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_NDK_PERIODICAL_ISSUE_TO_NDK_EPERIODICAL_ISSUE)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeNdkPeriodicalIssueToNdkEPeriodicalIssue(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) throws DigitalObjectException {

        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeNdkPeriodicalIssueToNdkEPeriodicalIssue(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_NDK_PERIODICAL_SUPPLEMENT_TO_NDK_EPERIODICAL_SUPPLEMENT)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeNdkPeriodicalSupplementToNdkEPeriodicalSupplement(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) throws DigitalObjectException {

        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeNdkPeriodicalSupplementToNdkEPeriodicalSupplement(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_NDK_ARTICLE_TO_NDK_EARTICLE)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeNdkArticleToNdkEArticle(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) throws DigitalObjectException {

        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeNdkArticleToNdkEArticle(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_BDM_ARTICLE_TO_NDK_EARTICLE)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeBdmArticleToNdkEArticle(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) throws DigitalObjectException {

        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeBdmArticleToNdkEArticle(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_NDK_EPERIODICAL_TO_NDK_PERIODICAL)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeNdkEPeriodicalToNdkPeriodical(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) throws DigitalObjectException {

        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeNdkEPeriodicalToNdkPeriodical(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_NDK_EPERIODICAL_VOLUME_TO_NDK_PERIODICAL_VOLUME)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeNdkEPeriodicalVolumeToNdkPeriodicalVolume(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) throws DigitalObjectException {

        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeNdkEPeriodicalVolumeToNdkPeriodicalVolume(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_NDK_EPERIODICAL_ISSUE_TO_NDK_PERIODICAL_ISSUE)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeNdkEPeriodicalIssueToNdkPeriodicalIssue(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) throws DigitalObjectException {

        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeNdkEPeriodicalIssueToNdkPeriodicalIssue(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_NDK_EPERIODICAL_SUPPLEMENT_TO_NDK_PERIODICAL_SUPPLEMENT)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeNdkEPeriodicalSupplementToNdkPeriodicalSupplement(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) throws DigitalObjectException {

        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeNdkEPeriodicalSupplementToNdkPeriodicalSupplement(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_NDK_EARTICLE_TO_NDK_ARTICLE)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeNdkEArticleToNdkArticle(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) throws DigitalObjectException {

        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeNdkEArticleToNdkArticle(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_NDK_EARTICLE_TO_BDM_ARTICLE)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ChangeModelProgress> changeNdkEArticleToBdmArticle(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids
    ) throws DigitalObjectException {

        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (isLocked(pids)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_IS_LOCKED));
        }
        try {
            return super.changeNdkEArticleToBdmArticle(pids);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }


    @PUT
    @Path(DigitalObjectResourceApi.REINDEX_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<SearchViewItem> reindex(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PARENT_PID) String parentPid,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_MODEL) String modelId,
            @FormParam(ImportResourceApi.BATCHITEM_BATCHID) Integer batchId,
            @FormParam(DigitalObjectResourceApi.BATCH_NIGHT_ONLY) @DefaultValue("false") Boolean isNightOnly
    ) {
        try {
            return super.reindex(pid, parentPid, modelId, batchId, isNightOnly);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.UPDATE_ALL_OBJECTS_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<SearchViewItem> updateAllObjects(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_MODEL) String modelId
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_UPDATE_ALL_OBJECTS)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        try {
            return super.updateAllObjects(pid, modelId);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.UPGRADE_MODS_38_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<InternalExternalProcessResult> upgradeMods38() throws IOException {
        if (!hasPermission(user, PERMISSION_FUNCTION_SYS_ADMIN)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        try {
            return super.upgradeMods38();
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.UPDATE_NDK_ARTICLE)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<SearchViewItem> updateNdkArticeObjects(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_MODEL) String modelId
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_UPDATE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pid == null || pid.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        try {
            return super.updateNdkArticeObjects(pid, modelId);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.UPDATE_NDK_PAGE)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<SearchViewItem> updateNdkPageObjects(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_MODEL) String modelId
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_UPDATE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pid == null || pid.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        try {
            return super.updateNdkPageObjects(pid, modelId);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.UPDATE_NDK_PAGE + "/" + "pageType")
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<SearchViewItem> updateNdkPageObjectsWithSpecificPageType(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid
    ) {

        if (!hasPermission(user, PERMISSION_FUNCTION_UPDATE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        try {
            return super.updateNdkPageObjectsWithSpecificPageType(pid);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.UPDATE_OLDPRINT_PAGE)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<SearchViewItem> updateOldprintPageObjects(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) String pid,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_MODEL) String modelId
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_UPDATE_MODEL)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }
        if (pid == null || pid.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        try {
            return super.updateOldprintPageObjects(pid, modelId);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.UPDATE_CATALOG_RECORD)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<SearchViewItem> updateCatalogRecord(
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_PID) List<String> pids,
            @FormParam(DigitalObjectResourceApi.MODS_CUSTOM_CATALOGID) String catalogId,
            @FormParam(DigitalObjectResourceApi.BATCH_NIGHT_ONLY) @DefaultValue("false") Boolean isNightOnly
    ) {
        if (!hasPermission(user, PERMISSION_FUNCTION_IMPORT_TO_CATALOG)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }

        if (pids == null || pids.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.DIGITALOBJECT_PID));
        }
        if (catalogId == null || catalogId.isEmpty()) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_MISSING_PARAMETER, DigitalObjectResourceApi.MODS_CUSTOM_CATALOGID));
        }


        try {
            return super.updateCatalogRecord(pids, catalogId, isNightOnly);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @POST
    @Path(DigitalObjectResourceApi.CHANGE_OWNER_PATH)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<SearchViewItem> changeObjectOwner (
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_CHANGE_OWNER_OLD) String oldOwner,
            @FormParam(DigitalObjectResourceApi.DIGITALOBJECT_CHANGE_OWNER_NEW) String newOwner,
            @FormParam(DigitalObjectResourceApi.BATCH_NIGHT_ONLY) @DefaultValue("false") Boolean isNightOnly
    ) {

        if (!hasPermission(user, PERMISSION_FUNCTION_CHANGE_OBJECTS_OWNER)) {
            return ProArcResponse.asError(returnLocalizedMessage(ERR_NO_PERMISSION));
        }

        try {
            return super.changeObjectOwner(oldOwner, newOwner, isNightOnly);
        } catch (DigitalObjectException ex) {
            LOG.log(Level.SEVERE, ex.getMyMessage(), ex);
            return ProArcResponse.asError(ex.getMyMessage());
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }
}
