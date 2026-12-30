/*
 * Copyright (C) 2012 Jan Pokorsky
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
package cz.cas.lib.proarc.webapp.shared.rest;

/**
 *
 * @author Jan Pokorsky
 */
public final class ImportResourceApi {
    public static final String CESNET_PATH = "cesnet";
    public static final String CESNET_ACTION = "bagit_upload_cesnet";

    // resource /import
    public static final String PATH = "import";

    // resource /import/folder
    public static final String FOLDER_PATH = "folder";
    public static final String IMPORT_FOLDER_PARENT_PARAM = "folder";

    // ImportFolder
    public static final String IMPORT_FOLDER_ELEMENT = "folder";
    public static final String IMPORT_FOLDER_STATE = "state";
    public static final String IMPORT_FOLDER_PATH = "path";

    // resource /import/batch
    public static final String BATCH_PATH = "batch";
    public static final String BATCHES_PATH = "batches";
    public static final String BATCHES_IN_PROCESS_PATH = "processingBatches";
    public static final String BATCH_STOP_PATH = "batchStopped";
    public static final String NEWBATCH_DEVICE_PARAM = "device";
    public static final String NEWBATCH_SOFTWARE_PARAM = "software";
    public static final String NEWBATCH_INDICES_PARAM = "indices";
    public static final String NEWBATCH_PAGE_TYPE_PARAM = "generatePageType";

    public static final String BATCH_GENERATE_PATH = "generate";
    public static final String BATCH_METACHECK_URL_PATH = "metacheckUrl";

    // ImportBatch
    public static final String IMPORT_BATCH_ELEMENT = "batch";
    public static final String IMPORT_BATCH_ID = "id";
    public static final String IMPORT_BATCH_FOLDER = "folderPath";
    public static final String IMPORT_BATCH_DESCRIPTION = "description";
    public static final String IMPORT_BATCH_PARENTPID = "parentPid";
    public static final String IMPORT_BATCH_CREATE = "create";
    public static final String IMPORT_BATCH_CREATE_FROM = "createFrom";
    public static final String IMPORT_BATCH_CREATE_TO = "createTo";
    public static final String IMPORT_BATCH_TIMESTAMP = "timestamp";
    public static final String IMPORT_BATCH_MODIFIED_FROM = "modifiedFrom";
    public static final String IMPORT_BATCH_MODIFIED_TO = "modifiedTo";
    public static final String IMPORT_BATCH_UPDATED = "updated";
    public static final String IMPORT_BATCH_UPDATED_FROM = "updatedFrom";
    public static final String IMPORT_BATCH_UPDATED_TO = "updatedTo";
    public static final String IMPORT_BATCH_ITEM_UPDATED = "itemUpdated";
    public static final String IMPORT_BATCH_ITEM_UPDATED_FROM = "itemUpdatedFrom";
    public static final String IMPORT_BATCH_ITEM_UPDATED_TO = "itemUpdatedTo";
    public static final String IMPORT_BATCH_USERID = "userId";
    public static final String IMPORT_BATCH_USER = "user";
    public static final String IMPORT_BATCH_STATE = "state";
    public static final String IMPORT_BATCH_OPTIONS = "options";
    public static final String IMPORT_BATCH_ESTIMATEFILECOUNT = "estimateFileCount";
    public static final String IMPORT_BATCH_FAILURE = "failure";
    public static final String IMPORT_BATCH_ITEMS = "items";
    public static final String IMPORT_BATCH_PROFILE = "profile";
    public static final String IMPORT_BATCH_PRIORITY = "priority";
    public static final String IMPORT_BATCH_USE_NEW_METADATA = "useNewMetadata";
    public static final String IMPORT_BATCH_USE_ORIGINAL_METADATA = "useOriginalMetadata";
    public static final String OCR_PROVIDER = "ocrProvider";
    public static final String IMPORT_BARCH_TUZKA_OCR_ENGINE = "tuzkaOcrEngine";
    public static final String IMPORT_BATCH_PERO_OCR_ENGINE = "peroOcrEngine";
    public static final String IMPORT_BATCH_METAKAT_ENGINE = "metakatEngine";
    public static final String IMPORT_BATCH_PIDS = "pids";
    public static final String IMPORT_BATCH_PARAMETERS = "parameters";
    public static final String IMPORT_BATCH_PAGECOUNT = "pageCount";
    public static final String IMPORT_BATCH_METACHECK_URL = "url";
    public static final String IMPORT_START_ROW_PARAM = "_startRow";
    public static final String IMPORT_FUNCTION_UNLOCK_FOLDER = "unlockFolder";
    public static final String BATCH_NIGHT_ONLY = "nightOnly";

    // resource /import/batch/item
    public static final String BATCHITEM_PATH = "item";

    // BatchItem
    public static final String BATCHITEM_BATCHID = "batchId";
    public static final String BATCHITEM_FILENAME = "filename";
    public static final String BATCHITEM_PID = "pid";
    public static final String BATCHITEM_MODEL = "model";
    public static final String BATCHITEM_PAGEINDEX = "pageIndex";
    public static final String BATCHITEM_PAGENUMBER = "pageNumber";
    public static final String BATCHITEM_PAGETYPE = "pageType";
    public static final String BATCHITEM_PAGETYPELABEL = "pageTypeLabel";
    public static final String BATCHITEM_PAGE_POSITION = "pagePosition";
    public static final String BATCHITEM_TIMESTAMP = "timestamp";
    public static final String BATCHITEM_USER = "user";

    public static final String GENERATE_ALTO_PATH = "generateAlto";

}
