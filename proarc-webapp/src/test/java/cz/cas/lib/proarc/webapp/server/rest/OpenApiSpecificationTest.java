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
package cz.cas.lib.proarc.webapp.server.rest;

import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import org.json.JSONArray;
import org.json.JSONObject;
import org.junit.jupiter.api.DynamicTest;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.TestFactory;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

class OpenApiSpecificationTest {

    @Test
    void ocrDiscoveryDocumentsOptionalProfileForBothApiVersions() throws Exception {
        JSONObject paths = loadSpec().getJSONObject("paths");
        assertEquals("getOcrDefaults", paths.getJSONObject("/valuemap/ocr").getJSONObject("get").getString("operationId"));
        for (String endpoint : List.of("/valuemap/ocr", "/valuemap/pero", "/valuemap/tuzka")) {
            JSONObject parameter = paths.getJSONObject(endpoint).getJSONObject("get").getJSONArray("parameters").getJSONObject(0);
            assertEquals("profile", parameter.getString("name"));
            assertEquals("query", parameter.getString("in"));
            assertEquals("string", parameter.getJSONObject("schema").getString("type"));
            assertFalse(parameter.optBoolean("required"));
        }
        for (Class<?> resource : List.of(
                cz.cas.lib.proarc.webapp.server.rest.v1.ValueMapResourceV1.class,
                cz.cas.lib.proarc.webapp.server.rest.v2.ValueMapResource.class)) {
            for (String endpoint : List.of("ocr", "pero", "tuzka")) {
                var method = java.util.Arrays.stream(resource.getDeclaredMethods())
                        .filter(candidate -> candidate.isAnnotationPresent(jakarta.ws.rs.GET.class))
                        .filter(candidate -> candidate.isAnnotationPresent(jakarta.ws.rs.Path.class))
                        .filter(candidate -> endpoint.equals(candidate.getAnnotation(jakarta.ws.rs.Path.class).value()))
                        .findFirst().orElseThrow();
                assertEquals(1, method.getParameterCount(), method.toString());
                assertEquals(String.class, method.getParameterTypes()[0]);
                assertEquals("profile", method.getParameters()[0].getAnnotation(jakarta.ws.rs.QueryParam.class).value());
            }
        }
    }

    private static final Set<String> HTTP_METHODS = Set.of("get", "post", "put", "delete", "patch");

    @Test
    void archiveExportAcceptsAndDocumentsCesnetUploadConfirmation() throws Exception {
        JSONObject operation = loadSpec().getJSONObject("paths").getJSONObject("/export/archive")
                .getJSONObject("post");
        JSONObject properties = operation.getJSONObject("requestBody").getJSONObject("content")
                .getJSONObject("*/*").getJSONObject("schema").getJSONObject("properties");
        assertFalse(properties.getJSONObject("ltpCesnet").getBoolean("default"));
        assertFalse(properties.getJSONObject("confirmCesnetUpload").getBoolean("default"));
        assertTrue(operation.getString("description").contains("confirmationRequired=true"));
        assertTrue(operation.getString("description").contains("before any export batch is scheduled"));
        assertTrue(operation.getString("description").contains("Consent is persisted"));
        for (Class<?> resource : List.of(
                cz.cas.lib.proarc.webapp.server.rest.v1.ExportResourceV1.class,
                cz.cas.lib.proarc.webapp.server.rest.v2.ExportResource.class)) {
            var method = java.util.Arrays.stream(resource.getDeclaredMethods())
                    .filter(candidate -> candidate.getName().equals("newArchive"))
                    .findFirst().orElseThrow();
            var confirmation = java.util.Arrays.stream(method.getParameters())
                    .filter(parameter -> parameter.isAnnotationPresent(jakarta.ws.rs.FormParam.class))
                    .filter(parameter -> "confirmCesnetUpload".equals(
                            parameter.getAnnotation(jakarta.ws.rs.FormParam.class).value()))
                    .findFirst().orElseThrow();
            assertEquals(boolean.class, confirmation.getType());
            assertEquals("false", confirmation.getAnnotation(jakarta.ws.rs.DefaultValue.class).value());
        }
    }

    @Test
    void manualCesnetCheckAcceptsOptionalTokenWithoutCatalogPermission() throws Exception {
        JSONObject operation = loadSpec().getJSONObject("paths").getJSONObject("/export/cesnet/check")
                .getJSONObject("post");
        assertTrue(operation.getString("description").contains("Requires allObjectsFunction"));
        assertTrue(operation.getString("description").contains("importToCatalogFunction is not required"));
        assertTrue(operation.getString("description").contains("externalProfile.cesnetCheck"));
        assertTrue(operation.getString("description").contains("externalProfile.cesnetCatalog"));
        assertTrue(operation.getString("description").contains("Catalog configuration is optional"));
        assertTrue(operation.getJSONObject("responses").getJSONObject("default").getString("description").contains("exportId"));
        JSONObject body = operation.getJSONObject("requestBody");
        assertFalse(body.getBoolean("required"));
        JSONObject form = body.getJSONObject("content").getJSONObject("application/x-www-form-urlencoded")
                .getJSONObject("schema");
        assertFalse(form.has("required"));
        assertTrue(form.getJSONObject("properties").getJSONObject("ltpCesnetToken").getBoolean("writeOnly"));
        var method = cz.cas.lib.proarc.webapp.server.rest.v2.ExportResource.class
                .getMethod("checkCesnet", String.class);
        assertEquals("cesnet/check", method.getAnnotation(jakarta.ws.rs.Path.class).value());
        assertEquals("ltpCesnetToken", method.getParameters()[0].getAnnotation(jakarta.ws.rs.FormParam.class).value());
    }

    @Test
    void cesnetQueueDocumentsPreparationWithoutTokenAndPrivilegedBulkResume() throws Exception {
        JSONObject paths = loadSpec().getJSONObject("paths");
        JSONObject resume = paths.getJSONObject("/export/cesnet/resume").getJSONObject("post");
        assertEquals("resumeCesnet", resume.getString("operationId"));
        assertTrue(resume.getString("description").contains("WAITING_CESNET_TOKEN"));
        assertTrue(resume.getString("description").contains("allObjectsFunction"));
        assertTrue(resume.getString("description").contains("importToCatalogFunction"));
        assertTrue(resume.getString("description").contains("original batch owners"));
        var token = resume.getJSONObject("requestBody").getJSONObject("content")
                .getJSONObject("application/x-www-form-urlencoded").getJSONObject("schema")
                .getJSONObject("properties").getJSONObject("ltpCesnetToken");
        assertTrue(token.getBoolean("writeOnly"));
        for (String export : List.of("/export/ndk", "/export/archive")) {
            assertTrue(paths.getJSONObject(export).getJSONObject("post").getString("description")
                    .contains("without providing a token"));
        }
    }

    @Test
    void separateExportStagesDocumentRetainedArtifactsAndFreshTokenRetry() throws Exception {
        JSONObject paths = loadSpec().getJSONObject("paths");
        JSONObject bagit = paths.getJSONObject("/export/bagit").getJSONObject("post");
        JSONObject cesnet = paths.getJSONObject("/export/cesnet").getJSONObject("post");
        assertEquals("createBagit", bagit.getString("operationId"));
        assertEquals("uploadCesnet", cesnet.getString("operationId"));
        JSONObject form = cesnet.getJSONObject("requestBody").getJSONObject("content")
                .getJSONObject("application/x-www-form-urlencoded").getJSONObject("schema");
        assertEquals(Set.of("sourceBatchId"),
                new HashSet<>(form.getJSONArray("required").toList()));
        assertTrue(form.getJSONObject("properties").getJSONObject("ltpCesnetToken").getBoolean("writeOnly"));
        assertFalse(form.getJSONObject("properties").getJSONObject("confirmCesnetUpload").getBoolean("default"));
        assertTrue(cesnet.getString("description").contains("confirmationRequired=true"));
        assertTrue(cesnet.getString("description").contains("never a new version"));
        assertTrue(cesnet.getString("description").contains("not repeated"));
        assertTrue(bagit.getString("description").contains("externalProfile.bagit"));
        assertTrue(cesnet.getString("description").contains("externalProfile.cesnet"));
        assertDefaultJsonResponse(bagit, "#/components/schemas/response");
        assertDefaultJsonResponse(cesnet, "#/components/schemas/response");
    }

    @Test
    void serverUsageDocumentsRecordFieldsAndNullableMeasurements() throws Exception {
        JSONObject spec = loadSpec();
        JSONObject schemas = spec.getJSONObject("components").getJSONObject("schemas");
        Map<String, Class<?>> records = Map.of(
                "ServerUsageDisk", cz.cas.lib.proarc.common.info.ServerUsage.Disk.class,
                "ServerUsageSample", cz.cas.lib.proarc.common.info.ServerUsage.Sample.class,
                "ServerUsageCurrent", cz.cas.lib.proarc.common.info.ServerUsage.Current.class,
                "ServerUsageHistory", cz.cas.lib.proarc.common.info.ServerUsage.History.class,
                "StorageUsageSnapshot", cz.cas.lib.proarc.common.info.StorageUsage.Snapshot.class);
        for (var entry : records.entrySet()) {
            Set<String> fields = java.util.Arrays.stream(entry.getValue().getRecordComponents())
                    .map(java.lang.reflect.RecordComponent::getName).collect(java.util.stream.Collectors.toSet());
            assertEquals(fields, schemas.getJSONObject(entry.getKey()).getJSONObject("properties").keySet());
        }
        for (String suffix : List.of("", "/history")) {
            String result = suffix.isEmpty() ? "ServerUsageCurrent" : "ServerUsageHistory";
            JSONObject operation = spec.getJSONObject("paths").getJSONObject("/statistics/server-usage" + suffix)
                    .getJSONObject("get");
            assertEquals(suffix.isEmpty() ? "getServerUsage" : "getServerUsageHistory", operation.getString("operationId"));
            assertDefaultJsonResponse(operation, "#/components/schemas/" + result + "Response");
            assertEquals("#/components/schemas/" + result, schemas.getJSONObject(result + "Response")
                    .getJSONObject("properties").getJSONObject("response").getJSONObject("properties")
                    .getJSONObject("data").getJSONObject("items").getString("$ref"));
            JSONObject error = schemas.getJSONObject(result).getJSONObject("properties").getJSONObject("error");
            assertTrue(error.getBoolean("nullable"));
            assertEquals(new JSONArray().put("missing").put("invalid").put(JSONObject.NULL).toString(),
                    error.getJSONArray("enum").toString());
        }
        JSONObject disk = schemas.getJSONObject("ServerUsageDisk").getJSONObject("properties");
        for (String field : List.of("totalBytes", "usedBytes", "freeBytes")) {
            assertEquals("int64", disk.getJSONObject(field).getString("format"));
            assertTrue(disk.getJSONObject(field).getBoolean("nullable"));
        }
        assertFalse(disk.getJSONObject("freeBytes").has("minimum"));
        assertTrue(schemas.getJSONObject("ServerUsageCurrent").getJSONObject("properties")
                .getJSONObject("actual").getBoolean("nullable"));
    }

    @Test
    void statisticsParametersMatchResourceDefaultsAndPagination() throws Exception {
        JSONObject paths = loadSpec().getJSONObject("paths");
        for (var method : cz.cas.lib.proarc.webapp.server.rest.v1.StatisticsResourceV1.class.getMethods()) {
            var path = method.getAnnotation(jakarta.ws.rs.Path.class);
            if (path == null) continue;
            JSONObject operation = paths.getJSONObject("/statistics/" + path.value()).getJSONObject("get");
            Map<String, JSONObject> documented = new LinkedHashMap<>();
            for (Object entry : operation.getJSONArray("parameters")) {
                JSONObject parameter = (JSONObject) entry;
                documented.put(parameter.getString("name"), parameter.getJSONObject("schema"));
            }
            Set<String> expected = new HashSet<>();
            for (var parameter : method.getParameters()) {
                var query = parameter.getAnnotation(jakarta.ws.rs.QueryParam.class);
                if (query == null) continue;
                expected.add(query.value());
                var defaultValue = parameter.getAnnotation(jakarta.ws.rs.DefaultValue.class);
                if (defaultValue != null) {
                    assertEquals(defaultValue.value(), String.valueOf(documented.get(query.value()).get("default")),
                            path.value() + " " + query.value());
                }
                if (parameter.getType() == List.class) {
                    assertEquals("array", documented.get(query.value()).getString("type"));
                }
            }
            assertEquals(expected, documented.keySet(), path.value());
        }
        JSONObject articles = paths.getJSONObject("/statistics/exports/articles").getJSONObject("get");
        assertTrue(articles.getString("description").contains("Deduplication precedes pagination"));
        assertDefaultJsonResponse(articles, "#/components/schemas/ArticleExportStatisticsResponse");
        JSONObject schemas = loadSpec().getJSONObject("components").getJSONObject("schemas");
        assertEquals("int64", schemas.getJSONObject("ArticleExportStatistics").getJSONObject("properties")
                .getJSONObject("count").getString("format"));
        assertEquals("#/components/schemas/ArticleExportStatistics", schemas.getJSONObject("ArticleExportStatisticsResponse")
                .getJSONObject("properties").getJSONObject("response").getJSONObject("properties")
                .getJSONObject("data").getJSONObject("items").getString("$ref"));
    }

    @Test
    void packageExportStatisticsDocumentHistoricalRowsAndPagination() throws Exception {
        JSONObject spec = loadSpec();
        JSONObject operation = spec.getJSONObject("paths").getJSONObject("/statistics/exports/packages").getJSONObject("get");
        assertEquals("getPackageExportStatistics", operation.getString("operationId"));
        assertTrue(operation.getString("description").contains("Deduplication precedes pagination"));
        assertDefaultJsonResponse(operation, "#/components/schemas/PackageExportStatisticsResponse");
        Map<String, JSONObject> parameters = new LinkedHashMap<>();
        for (Object entry : operation.getJSONArray("parameters")) {
            JSONObject parameter = (JSONObject) entry;
            parameters.put(parameter.getString("name"), parameter.getJSONObject("schema"));
        }
        assertEquals(0, parameters.get("offset").getInt("minimum"));
        assertEquals(1, parameters.get("limit").getInt("minimum"));
        assertEquals(500, parameters.get("limit").getInt("maximum"));
        assertFalse(parameters.containsKey("groupBy"));
        JSONObject schemas = spec.getJSONObject("components").getJSONObject("schemas");
        JSONObject result = schemas.getJSONObject("PackageExportStatistics").getJSONObject("properties");
        assertEquals("int64", result.getJSONObject("count").getString("format"));
        assertEquals("#/components/schemas/ExportPackage", result.getJSONObject("packages")
                .getJSONObject("items").getString("$ref"));
        assertEquals("#/components/schemas/PackageExportStatistics", schemas.getJSONObject("PackageExportStatisticsResponse")
                .getJSONObject("properties").getJSONObject("response").getJSONObject("properties")
                .getJSONObject("data").getJSONObject("items").getString("$ref"));
        JSONObject row = schemas.getJSONObject("ExportPackage").getJSONObject("properties");
        Set<String> recordFields = java.util.Arrays.stream(
                cz.cas.lib.proarc.common.storage.akubra.SolrExportStatistics.PackageExport.class.getRecordComponents())
                .map(java.lang.reflect.RecordComponent::getName).collect(java.util.stream.Collectors.toSet());
        assertEquals(recordFields, row.keySet());
        assertTrue(row.getJSONObject("label").getBoolean("nullable"));
        for (String field : List.of("pageCount", "otherModelCount")) {
            assertTrue(row.getJSONObject(field).getBoolean("nullable"));
            assertEquals("int64", row.getJSONObject(field).getString("format"));
        }
        assertTrue(row.getJSONObject("urnNbns").getString("description").contains("invalid=\"yes\""));
        assertTrue(schemas.getJSONObject("ExportArticle").getJSONObject("properties").getJSONObject("dois")
                .getString("description").contains("invalid=\"yes\""));
    }

    @Test
    void loggingMetadataBackfillDocumentsSchedulingAndPermissions() throws Exception {
        JSONObject operation = loadSpec().getJSONObject("paths").getJSONObject("/indexer/logging/metadata")
                .getJSONObject("post");
        assertEquals("backfillLogMetadata", operation.getString("operationId"));
        assertTrue(operation.getString("description").contains("system administrator"));
        assertTrue(operation.getString("description").contains("UNKNOWN"));
        assertFalse(operation.has("requestBody"));
        assertDefaultJsonResponse(operation, "#/components/schemas/LogMetadataBackfillResponse");
    }

    @Test
    void proarcOpenApiDocumentsCurrentRestV2Contract() throws Exception {
        JSONObject spec = loadSpec();

        assertEquals("3.0.1", spec.getString("openapi"));
        assertEquals("ProArc REST API", spec.getJSONObject("info").getString("title"));
        assertEquals("2", spec.getJSONObject("info").getString("version"));
        assertEquals("../rest/v2", spec.getJSONArray("servers").getJSONObject(0).getString("url"));

        JSONObject paths = spec.getJSONObject("paths");
        assertEquals(189, paths.length());
        assertEquals(229, countOperations(paths));
        assertTrue(paths.has("/authorities"));
        assertTrue(paths.has("/bibliographies/query"));
        assertTrue(paths.has("/device"));
        assertTrue(paths.has("/import/batch"));
        assertTrue(paths.has("/info"));
        assertTrue(paths.has("/object"));
        assertTrue(paths.has("/object/mods/custom"));
        assertTrue(paths.has("/object/search"));
        assertTrue(paths.has("/software"));
        assertTrue(paths.has("/user"));
        assertTrue(paths.has("/workflow"));
        assertFalse(paths.has("/rest/v2/object"));
        assertFalse(paths.has("/swagger/openapi.json"));
    }

    @Test
    void copyrightMdDocumentsRepositoryXmlEditingAndConcurrency() throws Exception {
        JSONObject paths = loadSpec().getJSONObject("paths");
        JSONObject read = paths.getJSONObject("/object/technicalMetadataXmlCopyrightMD").getJSONObject("get");
        assertEquals("getCopyrightMd", read.getString("operationId"));
        assertDefaultJsonResponse(read, "#/components/schemas/StringRecord");
        JSONObject edit = paths.getJSONObject("/object/technicalCopyrightMD").getJSONObject("put");
        assertEquals("updateCopyrightMd", edit.getString("operationId"));
        JSONObject data = edit.getJSONObject("requestBody").getJSONObject("content").getJSONObject("*/*").getJSONObject("schema");
        assertTrue(data.getJSONArray("required").toString().contains("timestamp"));
        assertTrue(data.getJSONObject("properties").has("xmlData"));
        assertTrue(data.getJSONObject("properties").has("jsonData"));
        assertEquals("deleteCopyrightMd", paths.getJSONObject("/object/technicalCopyrightMD").getJSONObject("delete").getString("operationId"));
    }

    @Test
    void applicationInfoDocumentsVersionEndpointAndSchema() throws Exception {
        JSONObject get = loadSpec()
                .getJSONObject("paths")
                .getJSONObject("/info")
                .getJSONObject("get");

        assertEquals("getVersion", get.getString("operationId"));
        assertTrue(get.getJSONArray("parameters").toString().contains("loadFull"));
        assertDefaultJsonResponse(get, "#/components/schemas/response");

        JSONObject applicationInfo = loadSpec()
                .getJSONObject("components")
                .getJSONObject("schemas")
                .getJSONObject("ApplicationInfo");
        assertTrue(applicationInfo.getJSONObject("properties").has("version"));
        assertTrue(applicationInfo.getJSONObject("properties").has("revision"));
        assertTrue(applicationInfo.getJSONObject("properties").has("storage"));
        assertTrue(applicationInfo.getJSONObject("properties").has("database"));
        assertTrue(applicationInfo.getJSONObject("properties").has("configFile"));
        for (String field : List.of("datastoreSize", "objectstoreSize", "usersSize")) {
            JSONObject size = applicationInfo.getJSONObject("properties").getJSONObject(field);
            assertEquals("integer", size.getString("type"));
            assertEquals("int64", size.getString("format"));
            assertTrue(size.getBoolean("nullable"));
        }
        assertEquals("date-time", applicationInfo.getJSONObject("properties")
                .getJSONObject("storageSizeCalculatedAt").getString("format"));
        for (String field : List.of("datastoreSizeGb", "objectstoreSizeGb")) {
            assertFalse(applicationInfo.getJSONObject("properties").has(field));
        }
    }

    @Test
    void deviceDocumentsCrudParametersAndDeviceSchema() throws Exception {
        JSONObject device = loadSpec()
                .getJSONObject("paths")
                .getJSONObject("/device");

        JSONObject get = device.getJSONObject("get");
        assertEquals("getDevices", get.getString("operationId"));
        String getParameters = get.getJSONArray("parameters").toString();
        assertTrue(getParameters.contains("id"));
        assertTrue(getParameters.contains("_startRow"));
        assertDefaultJsonResponse(get, "#/components/schemas/response");

        JSONObject post = device.getJSONObject("post");
        assertEquals("newDevice", post.getString("operationId"));
        JSONObject postProperties = post.getJSONObject("requestBody")
                .getJSONObject("content")
                .getJSONObject("*/*")
                .getJSONObject("schema")
                .getJSONObject("properties");
        assertTrue(postProperties.has("id"));
        assertTrue(postProperties.has("label"));
        assertTrue(postProperties.has("model"));
        assertTrue(postProperties.has("timestamp"));

        JSONObject put = device.getJSONObject("put");
        assertEquals("updateDevice", put.getString("operationId"));
        assertTrue(put.getJSONObject("requestBody")
                .getJSONObject("content")
                .getJSONObject("*/*")
                .getJSONObject("schema")
                .getJSONObject("properties")
                .has("audiotimestamp"));

        JSONObject deviceSchema = loadSpec()
                .getJSONObject("components")
                .getJSONObject("schemas")
                .getJSONObject("Device");
        assertTrue(deviceSchema.getJSONObject("properties").has("id"));
        assertTrue(deviceSchema.getJSONObject("properties").has("audioDescription"));
        assertEquals("int64", deviceSchema.getJSONObject("properties").getJSONObject("timestamp").getString("format"));
    }

    @Test
    void objectSearchDocumentsSearchParametersAndResponse() throws Exception {
        JSONObject get = loadSpec()
                .getJSONObject("paths")
                .getJSONObject("/object/search")
                .getJSONObject("get");

        assertEquals("search", get.getString("operationId"));
        String parameters = get.getJSONArray("parameters").toString();
        assertTrue(parameters.contains("owner"));
        assertTrue(parameters.contains("type"));
        assertTrue(parameters.contains("lastCreated"));
        assertTrue(parameters.contains("pid"));
        assertTrue(parameters.contains("batchId"));
        assertTrue(parameters.contains("typeOfResource"));
        assertTrue(parameters.contains("_startRow"));
        assertTrue(parameters.contains("_sort"));
        assertDefaultJsonResponse(get, "#/components/schemas/response");

        JSONObject searchViewItem = loadSpec()
                .getJSONObject("components")
                .getJSONObject("schemas")
                .getJSONObject("SearchViewItem");
        assertTrue(searchViewItem.getJSONObject("properties").has("pid"));
        assertTrue(searchViewItem.getJSONObject("properties").has("model"));
        assertTrue(searchViewItem.getJSONObject("properties").has("label"));
    }

    @Test
    void objectModsCustomDocumentsMetadataReadAndUpdate() throws Exception {
        JSONObject modsCustom = loadSpec()
                .getJSONObject("paths")
                .getJSONObject("/object/mods/custom");

        JSONObject get = modsCustom.getJSONObject("get");
        assertEquals("getDescriptionMetadata", get.getString("operationId"));
        String getParameters = get.getJSONArray("parameters").toString();
        assertTrue(getParameters.contains("pid"));
        assertTrue(getParameters.contains("batchId"));
        assertTrue(getParameters.contains("editorId"));
        assertDefaultJsonResponse(get, "#/components/schemas/response");

        JSONObject put = modsCustom.getJSONObject("put");
        assertEquals("updateDescriptionMetadata", put.getString("operationId"));
        JSONObject properties = put.getJSONObject("requestBody")
                .getJSONObject("content")
                .getJSONObject("*/*")
                .getJSONObject("schema")
                .getJSONObject("properties");
        assertTrue(properties.has("pid"));
        assertTrue(properties.has("timestamp"));
        assertTrue(properties.has("jsonData"));
        assertTrue(properties.has("xmlData"));
        assertTrue(properties.has("ignoreValidation"));
        assertDefaultJsonResponse(put, "#/components/schemas/response");
    }

    @Test
    void objectModsEditorObjectsDocumentsBulkUpdateFields() throws Exception {
        JSONObject put = loadSpec()
                .getJSONObject("paths")
                .getJSONObject("/object/mods/editorObjects")
                .getJSONObject("put");

        assertEquals("updateDescriptionMetadataObjects", put.getString("operationId"));
        JSONObject properties = formRequestProperties(put);
        for (String property : List.of("pid", "partNumber", "signatura", "sigla", "title", "subTitle",
                "partName", "note", "publisher", "place", "dateIssued")) {
            assertTrue(properties.has(property), property);
        }
        assertDefaultJsonResponse(put, "#/components/schemas/response");
    }

    @Test
    void objectUpgradeMods38DocumentsScheduledUpgrade() throws Exception {
        JSONObject post = loadSpec()
                .getJSONObject("paths")
                .getJSONObject("/object/upgradeMods38")
                .getJSONObject("post");

        assertEquals("upgradeMods38", post.getString("operationId"));
        assertFalse(post.has("requestBody"));
        assertDefaultJsonResponse(post, "#/components/schemas/response");
    }

    @Test
    void objectDisseminationDocumentsUploadAndBinaryDownload() throws Exception {
        JSONObject dissemination = loadSpec()
                .getJSONObject("paths")
                .getJSONObject("/object/dissemination");

        JSONObject get = dissemination.getJSONObject("get");
        assertEquals("getDissemination", get.getString("operationId"));
        assertTrue(get.getJSONObject("responses")
                .getJSONObject("default")
                .getJSONObject("content")
                .has("*/*"));

        JSONObject post = dissemination.getJSONObject("post");
        assertEquals("updateDissemination", post.getString("operationId"));
        JSONObject uploadProperties = post.getJSONObject("requestBody")
                .getJSONObject("content")
                .getJSONObject("multipart/form-data")
                .getJSONObject("schema")
                .getJSONObject("properties");
        assertTrue(uploadProperties.has("pid"));
        assertTrue(uploadProperties.has("datastream"));
        assertTrue(uploadProperties.has("file"));
        assertTrue(uploadProperties.has("mime"));
        assertDefaultJsonResponse(post, "#/components/schemas/response");
    }

    @Test
    void importDocumentsMetaCheckBatchParameters() throws Exception {
        JSONObject paths = loadSpec().getJSONObject("paths");

        JSONObject newBatchProperties = formRequestProperties(paths
                .getJSONObject("/import/batch")
                .getJSONObject("post"));
        assertTrue(newBatchProperties.has("peroOcrEngine"));
        assertEquals("int32", newBatchProperties.getJSONObject("peroOcrEngine").getString("format"));
        assertTrue(newBatchProperties.has("metakatEngine"));
        assertEquals("int32", newBatchProperties.getJSONObject("metakatEngine").getString("format"));

        JSONObject newBatchesProperties = formRequestProperties(paths
                .getJSONObject("/import/batches")
                .getJSONObject("post"));
        assertTrue(newBatchesProperties.has("peroOcrEngine"));
        assertTrue(newBatchesProperties.has("metakatEngine"));

        JSONObject profileStateParams = loadSpec()
                .getJSONObject("components")
                .getJSONObject("schemas")
                .getJSONObject("ProfileStates")
                .getJSONObject("properties")
                .getJSONObject("params")
                .getJSONObject("properties");
        assertTrue(profileStateParams.has("software"));
        assertTrue(profileStateParams.has("ocrEngine"));
        assertTrue(profileStateParams.has("metakatEngine"));
    }

    @Test
    void ocrEndpointsAcceptAndDocumentProviderAndTuzkaEngine() throws Exception {
        JSONObject paths = loadSpec().getJSONObject("paths");
        for (String path : List.of("/import/batch", "/import/batches", "/import/generate",
                "/import/generateAlto", "/object/generateAlto")) {
            JSONObject properties = formRequestProperties(paths.getJSONObject(path).getJSONObject("post"));
            assertEquals(List.of("pero", "tuzka"), properties.getJSONObject("ocrProvider").getJSONArray("enum").toList());
            assertEquals("string", properties.getJSONObject("tuzkaOcrEngine").getString("type"));
            assertFalse(properties.has("tuzkaOcrDomain"));
        }
        assertEquals("getTuzkaOcrDomains", paths.getJSONObject("/valuemap/tuzka").getJSONObject("get").getString("operationId"));
        for (Class<?> resource : List.of(
                cz.cas.lib.proarc.webapp.server.rest.v1.ImportResourceV1.class,
                cz.cas.lib.proarc.webapp.server.rest.v2.ImportResource.class,
                cz.cas.lib.proarc.webapp.server.rest.v1.DigitalObjectResourceV1.class,
                cz.cas.lib.proarc.webapp.server.rest.v2.DigitalObjectResource.class)) {
            Set<String> expectedPaths = resource.getSimpleName().startsWith("Import")
                    ? Set.of("batch", "batches", "generate", "generateAlto") : Set.of("generateAlto");
            Set<String> checkedPaths = new HashSet<>();
            for (var method : resource.getDeclaredMethods()) {
                var path = method.getAnnotation(jakarta.ws.rs.Path.class);
                if (!method.isAnnotationPresent(jakarta.ws.rs.POST.class)
                        || path == null || !expectedPaths.contains(path.value())) continue;
                checkedPaths.add(path.value());
                Map<String, Class<?>> formParams = new LinkedHashMap<>();
                for (var parameter : method.getParameters()) {
                    var form = parameter.getAnnotation(jakarta.ws.rs.FormParam.class);
                    if (form != null) formParams.put(form.value(), parameter.getType());
                }
                assertEquals(String.class, formParams.get("ocrProvider"), method.toString());
                assertEquals(String.class, formParams.get("tuzkaOcrEngine"), method.toString());
                if ("generateAlto".equals(path.value())) {
                    assertEquals(Integer.class, formParams.get("peroOcrEngine"), method.toString());
                }
            }
            assertEquals(expectedPaths, checkedPaths, resource.getName());
        }
        for (String path : List.of("/import/generateAlto", "/object/generateAlto")) {
            JSONObject engine = formRequestProperties(paths.getJSONObject(path).getJSONObject("post"))
                    .getJSONObject("peroOcrEngine");
            assertEquals("integer", engine.getString("type"));
            assertEquals("int32", engine.getString("format"));
        }
    }

    @Test
    void krameriusExportDocumentsModsUpdateParameterAndCollections() throws Exception {
        JSONObject spec = loadSpec();
        JSONObject paths = spec.getJSONObject("paths");
        JSONObject properties = formRequestProperties(paths
                .getJSONObject("/export/kramerius4")
                .getJSONObject("post"));

        JSONObject updateMods = properties.getJSONObject("updateMods");
        assertEquals("boolean", updateMods.getString("type"));
        assertFalse(updateMods.getBoolean("default"));

        assertEquals("string", properties.getJSONObject("collection")
                .getJSONObject("items")
                .getString("type"));
        assertEquals("string", formRequestProperties(paths
                .getJSONObject("/export/ndk")
                .getJSONObject("post"))
                .getJSONObject("collection")
                .getJSONObject("items")
                .getString("type"));

        JSONObject schemas = spec.getJSONObject("components").getJSONObject("schemas");
        assertEquals("#/components/schemas/KrameriusCollection", schemas
                .getJSONObject("KrameriusDescriptor")
                .getJSONObject("properties")
                .getJSONObject("krameriusInstanceCollections")
                .getJSONObject("items")
                .getString("$ref"));
        JSONObject collectionProperties = schemas
                .getJSONObject("KrameriusCollection")
                .getJSONObject("properties");
        assertEquals("string", collectionProperties.getJSONObject("pid").getString("type"));
        assertEquals("string", collectionProperties
                .getJSONObject("names")
                .getJSONObject("additionalProperties")
                .getString("type"));
        assertEquals("string", collectionProperties
                .getJSONObject("descriptions")
                .getJSONObject("additionalProperties")
                .getString("type"));
    }

    @Test
    void userAndWorkflowDocumentsAdministrativeContracts() throws Exception {
        JSONObject user = loadSpec()
                .getJSONObject("paths")
                .getJSONObject("/user");

        assertEquals("find_1", user.getJSONObject("get").getString("operationId"));
        assertTrue(user.getJSONObject("get").getJSONArray("parameters").toString().contains("name"));

        JSONObject newUserProperties = user.getJSONObject("post")
                .getJSONObject("requestBody")
                .getJSONObject("content")
                .getJSONObject("*/*")
                .getJSONObject("schema")
                .getJSONObject("properties");
        assertTrue(newUserProperties.has("name"));
        assertTrue(newUserProperties.has("password"));
        assertTrue(newUserProperties.has("sysAdminFunction"));

        JSONObject workflow = loadSpec()
                .getJSONObject("paths")
                .getJSONObject("/workflow");
        assertEquals("deleteObject", workflow.getJSONObject("delete").getString("operationId"));
        assertEquals("addJob", workflow.getJSONObject("post").getString("operationId"));
        assertEquals("updateJob", workflow.getJSONObject("put").getString("operationId"));
        assertDefaultJsonResponse(workflow.getJSONObject("get"), "#/components/schemas/WorkflowJobResponse");
    }

    @Test
    void commonResponseSchemaDocumentsProArcEnvelope() throws Exception {
        JSONObject schemas = loadSpec()
                .getJSONObject("components")
                .getJSONObject("schemas");
        assertEquals(291, schemas.length());

        JSONObject response = schemas.getJSONObject("response");
        JSONObject properties = response.getJSONObject("properties");
        assertTrue(properties.has("status"));
        assertTrue(properties.has("startRow"));
        assertTrue(properties.has("endRow"));
        assertTrue(properties.has("totalRows"));
        assertTrue(properties.has("data"));
        assertTrue(properties.has("errorMessage"));
        assertTrue(properties.has("errors"));
        assertEquals("response", response.getJSONObject("xml").getString("name"));
    }

    @Test
    void modelConversionDocumentsProgressResponse() throws Exception {
        JSONObject spec = loadSpec();
        JSONObject operation = spec.getJSONObject("paths")
                .getJSONObject("/object/changePageToNdkPage")
                .getJSONObject("post");
        assertDefaultJsonResponse(operation, "#/components/schemas/ChangeModelResponse");

        JSONObject schemas = spec.getJSONObject("components").getJSONObject("schemas");
        JSONObject progress = schemas.getJSONObject("ChangeModelProgress").getJSONObject("properties");
        assertTrue(progress.has("totalObjects"));
        assertTrue(progress.has("convertedObjects"));
        assertTrue(progress.has("failedPid"));
        assertTrue(progress.has("unprocessedPids"));
        assertTrue(progress.has("unprocessedRootPids"));
        assertEquals("#/components/schemas/ChangeModelProgress",
                schemas.getJSONObject("ChangeModelResponse")
                        .getJSONObject("properties")
                        .getJSONObject("data")
                        .getJSONArray("oneOf")
                        .getJSONObject(0)
                        .getJSONObject("items")
                        .getString("$ref"));
    }

    @Test
    void catalogQueriesDocumentResultsAndStructuredErrors() throws Exception {
        JSONObject spec = loadSpec();
        JSONObject paths = spec.getJSONObject("paths");

        for (String path : List.of("/authorities/query", "/bibliographies/query")) {
            JSONObject response = paths.getJSONObject(path)
                    .getJSONObject("get")
                    .getJSONObject("responses")
                    .getJSONObject("default");
            String description = response.getString("description");
            assertTrue(description.contains("empty entry array"), path);
            assertTrue(description.contains("catalog.connection-failed"), path);
            assertTrue(description.contains("catalog.remote-error"), path);
            assertTrue(description.contains("catalog.transformation-failed"), path);
            assertTrue(description.contains("catalog.search-failed"), path);

            JSONArray alternatives = response
                    .getJSONObject("content")
                    .getJSONObject("application/json")
                    .getJSONObject("schema")
                    .getJSONArray("oneOf");
            assertEquals(2, alternatives.length(), path);
            assertEquals("#/components/schemas/metadataCatalogEntries",
                    alternatives.getJSONObject(0).getString("$ref"), path);
            assertEquals("#/components/schemas/catalogErrorResponse",
                    alternatives.getJSONObject(1).getString("$ref"), path);
        }

        JSONObject errorSchema = spec
                .getJSONObject("components")
                .getJSONObject("schemas")
                .getJSONObject("catalogErrorResponse");
        assertTrue(errorSchema.getJSONArray("required").toList().containsAll(List.of("status", "errors")));
        assertEquals(-4, errorSchema
                .getJSONObject("properties")
                .getJSONObject("status")
                .getJSONArray("enum")
                .getInt(0));
    }

    @Test
    void objectMemberDistributeDocumentsBatchDistribution() throws Exception {
        JSONObject put = loadSpec()
                .getJSONObject("paths")
                .getJSONObject("/object/member/distribute")
                .getJSONObject("put");

        assertEquals("#/components/schemas/DistributeMembersRequest", put.getJSONObject("requestBody")
                .getJSONObject("content")
                .getJSONObject("application/json")
                .getJSONObject("schema")
                .getString("$ref"));

        JSONObject requestProperties = loadSpec()
                .getJSONObject("components")
                .getJSONObject("schemas")
                .getJSONObject("DistributeMembersRequest")
                .getJSONObject("properties");
        assertTrue(requestProperties.has("targets"));
        assertTrue(requestProperties.has("runReindex"));
        assertFalse(requestProperties.has("batchId"));
        assertEquals("#/components/schemas/DistributeMembersTarget", requestProperties
                .getJSONObject("targets")
                .getJSONObject("items")
                .getString("$ref"));

        JSONObject moveProperties = loadSpec()
                .getJSONObject("components")
                .getJSONObject("schemas")
                .getJSONObject("MoveMembersRequest")
                .getJSONObject("properties");
        assertFalse(moveProperties.has("targets"));
        assertFalse(moveProperties.has("runReindex"));
    }

    @Test
    void allDocumentedEndpointsHaveOperationsAndResponses() throws Exception {
        JSONObject spec = loadSpec();
        JSONObject paths = spec.getJSONObject("paths");
        Set<String> operationIds = new HashSet<>();
        int operationCount = 0;
        int responseCount = 0;

        for (String path : paths.keySet()) {
            JSONObject pathItem = paths.getJSONObject(path);
            assertTrue(path.startsWith("/"), path);
            assertFalse(path.contains("//"), path);

            int pathOperationCount = 0;
            for (String method : pathItem.keySet()) {
                if (!HTTP_METHODS.contains(method)) {
                    continue;
                }

                String operationName = method.toUpperCase() + " " + path;
                JSONObject operation = pathItem.getJSONObject(method);
                operationCount++;
                pathOperationCount++;

                assertTrue(operation.has("operationId"), operationName);
                assertFalse(operation.getString("operationId").isBlank(), operationName);
                assertTrue(operationIds.add(operation.getString("operationId")), operationName);
                assertTrue(operation.has("responses"), operationName);

                JSONObject responses = operation.getJSONObject("responses");
                assertTrue(responses.has("default"), operationName);
                assertFalse(responses.isEmpty(), operationName);

                for (String responseStatus : responses.keySet()) {
                    String responseName = operationName + " response " + responseStatus;
                    JSONObject response = responses.getJSONObject(responseStatus);
                    if (response.has("$ref")) {
                        String name = response.getString("$ref").substring("#/components/responses/".length());
                        response = spec.getJSONObject("components").getJSONObject("responses").getJSONObject(name);
                    }
                    responseCount++;

                    assertTrue(response.has("description"), responseName);
                    assertFalse(response.getString("description").isBlank(), responseName);
                    if ("204".equals(responseStatus)) {
                        assertFalse(response.has("content"), responseName);
                        continue;
                    }
                    assertTrue(response.has("content"), responseName);

                    JSONObject content = response.getJSONObject("content");
                    assertFalse(content.isEmpty(), responseName);
                    for (String mediaType : content.keySet()) {
                        String contentName = responseName + " " + mediaType;
                        assertFalse(mediaType.isBlank(), contentName);
                        if (!"*/*".equals(mediaType) && !mediaType.startsWith("image/")) {
                            assertTrue(content.getJSONObject(mediaType).has("schema"), contentName);
                            assertFalse(content.getJSONObject(mediaType).getJSONObject("schema").isEmpty(), contentName);
                        }
                    }
                }
            }

            assertTrue(pathOperationCount > 0, path);
        }

        assertEquals(229, operationCount);
        assertTrue(responseCount > operationCount);
    }

    @Test
    void documentsAuthenticationBootstrapBearerErrorsAndLocalLoginSeparately() throws Exception {
        JSONObject spec = loadSpec();
        JSONObject paths = spec.getJSONObject("paths");
        JSONObject config = paths.getJSONObject("/auth/config").getJSONObject("get");
        assertTrue(config.getJSONArray("security").isEmpty());
        assertEquals("..", config.getJSONArray("servers").getJSONObject(0).getString("url"));
        assertEquals("http", spec.getJSONObject("components").getJSONObject("securitySchemes")
                .getJSONObject("bearerAuth").getString("type"));
        assertEquals("bearer", spec.getJSONObject("components").getJSONObject("securitySchemes")
                .getJSONObject("bearerAuth").getString("scheme"));
        JSONObject user = paths.getJSONObject("/user").getJSONObject("get");
        for (String status : List.of("401", "403", "503")) {
            assertTrue(user.getJSONObject("responses").has(status));
        }
        assertTrue(paths.getJSONObject("/proarclogin").getJSONObject("post").getJSONObject("responses").has("403"));
        assertTrue(paths.getJSONObject("/proarclogin").getJSONObject("delete").getJSONObject("responses").has("405"));
        assertFalse(spec.getJSONObject("components").getJSONObject("schemas")
                .getJSONObject("AuthenticationConfig").toString().contains("clientSecret"));
    }

    @Test
    void openApiContractSnapshotContainsSameOperationsAndSchemas() throws Exception {
        JSONObject current = loadSpec();
        JSONObject snapshot = loadSnapshot();

        assertEquals(operations(snapshot.getJSONObject("paths")).keySet(), operations(current.getJSONObject("paths")).keySet(),
                "OpenAPI operations changed. Review added/removed endpoint methods, then update the contract snapshot if the change is intentional.");
        assertEquals(snapshot.getJSONObject("components").getJSONObject("schemas").keySet(),
                current.getJSONObject("components").getJSONObject("schemas").keySet(),
                "OpenAPI schemas changed. Review added/removed DTO schemas, then update the contract snapshot if the change is intentional.");
    }

    @TestFactory
    List<DynamicTest> documentedEndpointContractsMatchSnapshot() throws Exception {
        Map<String, JSONObject> currentOperations = operations(loadSpec().getJSONObject("paths"));
        Map<String, JSONObject> expectedOperations = operations(loadSnapshot().getJSONObject("paths"));

        List<DynamicTest> tests = new ArrayList<>();
        for (Map.Entry<String, JSONObject> expected : expectedOperations.entrySet()) {
            tests.add(DynamicTest.dynamicTest(expected.getKey(), () -> assertEquals(
                    canonicalJson(expected.getValue()),
                    canonicalJson(currentOperations.get(expected.getKey())),
                    "OpenAPI operation changed: " + expected.getKey())));
        }
        return tests;
    }

    @TestFactory
    List<DynamicTest> documentedSchemaContractsMatchSnapshot() throws Exception {
        JSONObject currentSchemas = loadSpec().getJSONObject("components").getJSONObject("schemas");
        JSONObject expectedSchemas = loadSnapshot().getJSONObject("components").getJSONObject("schemas");

        List<DynamicTest> tests = new ArrayList<>();
        for (String schema : expectedSchemas.keySet()) {
            tests.add(DynamicTest.dynamicTest(schema, () -> assertEquals(
                    canonicalJson(expectedSchemas.getJSONObject(schema)),
                    canonicalJson(currentSchemas.getJSONObject(schema)),
                    "OpenAPI schema changed: " + schema)));
        }
        return tests;
    }

    private static void assertDefaultJsonResponse(JSONObject operation, String schemaRef) {
        assertEquals(schemaRef, operation.getJSONObject("responses")
                .getJSONObject("default")
                .getJSONObject("content")
                .getJSONObject("application/json")
                .getJSONObject("schema")
                .getString("$ref"));
    }

    private static JSONObject formRequestProperties(JSONObject operation) {
        return operation.getJSONObject("requestBody")
                .getJSONObject("content")
                .getJSONObject("*/*")
                .getJSONObject("schema")
                .getJSONObject("properties");
    }

    private static int countOperations(JSONObject paths) {
        int count = 0;
        for (String path : paths.keySet()) {
            JSONObject methods = paths.getJSONObject(path);
            for (String method : methods.keySet()) {
                if ("get".equals(method) || "post".equals(method) || "put".equals(method)
                        || "delete".equals(method) || "patch".equals(method)) {
                    count++;
                }
            }
        }
        return count;
    }

    private static JSONObject loadSpec() throws Exception {
        return loadJsonResource("cz/cas/lib/proarc/webapp/server/rest/proarc_openapi.json");
    }

    private static JSONObject loadSnapshot() throws Exception {
        return loadJsonResource("cz/cas/lib/proarc/webapp/server/rest/proarc_openapi_snapshot.json");
    }

    private static JSONObject loadJsonResource(String resource) throws Exception {
        try (InputStream stream = Thread.currentThread().getContextClassLoader().getResourceAsStream(resource)) {
            if (stream == null) {
                throw new IllegalStateException(resource);
            }
            return new JSONObject(new String(stream.readAllBytes(), StandardCharsets.UTF_8));
        }
    }

    private static Map<String, JSONObject> operations(JSONObject paths) {
        Map<String, JSONObject> operations = new LinkedHashMap<>();
        List<String> sortedPaths = new ArrayList<>(paths.keySet());
        sortedPaths.sort(String::compareTo);

        for (String path : sortedPaths) {
            JSONObject pathItem = paths.getJSONObject(path);
            for (String method : HTTP_METHODS) {
                if (pathItem.has(method)) {
                    operations.put(method.toUpperCase() + " " + path, pathItem.getJSONObject(method));
                }
            }
        }
        return operations;
    }

    private static String canonicalJson(Object value) {
        if (value instanceof JSONObject object) {
            List<String> keys = new ArrayList<>(object.keySet());
            keys.sort(String::compareTo);

            StringBuilder result = new StringBuilder("{");
            for (int i = 0; i < keys.size(); i++) {
                if (i > 0) {
                    result.append(',');
                }
                String key = keys.get(i);
                result.append(JSONObject.quote(key)).append(':').append(canonicalJson(object.get(key)));
            }
            return result.append('}').toString();
        }
        if (value instanceof JSONArray array) {
            StringBuilder result = new StringBuilder("[");
            for (int i = 0; i < array.length(); i++) {
                if (i > 0) {
                    result.append(',');
                }
                result.append(canonicalJson(array.get(i)));
            }
            return result.append(']').toString();
        }
        if (JSONObject.NULL.equals(value)) {
            return "null";
        }
        if (value instanceof String string) {
            return JSONObject.quote(string);
        }
        return String.valueOf(value);
    }
}
