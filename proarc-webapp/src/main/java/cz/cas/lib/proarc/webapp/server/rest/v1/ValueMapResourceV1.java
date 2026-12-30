/*
 * Copyright (C) 2014 Jan Pokorsky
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
package cz.cas.lib.proarc.webapp.server.rest.v1;

import cz.cas.lib.proarc.common.config.AppConfiguration;
import cz.cas.lib.proarc.common.config.AppConfigurationException;
import cz.cas.lib.proarc.common.config.AppConfigurationFactory;
import cz.cas.lib.proarc.common.config.ConfigurationProfile;
import cz.cas.lib.proarc.common.ocr.OcrProcessorFactory;
import cz.cas.lib.proarc.common.externalApp.metacheck.MetaCheckClient;
import cz.cas.lib.proarc.common.externalApp.tuzkaOcr.TuzkaOcrProcessor;
import cz.cas.lib.proarc.common.object.DigitalObjectPlugin;
import cz.cas.lib.proarc.common.object.ValueMap;
import cz.cas.lib.proarc.common.object.model.MetaModel;
import cz.cas.lib.proarc.common.object.model.MetaModelRepository;
import cz.cas.lib.proarc.common.externalApp.peroOcr.PeroOcrProcessor;
import cz.cas.lib.proarc.common.process.imports.ImportProfile;
import cz.cas.lib.proarc.common.workflow.profile.WorkflowProfiles;
import cz.cas.lib.proarc.webapp.server.rest.SessionContext;
import cz.cas.lib.proarc.webapp.server.rest.ProArcResponse;
import cz.cas.lib.proarc.webapp.shared.rest.ValueMapResourceApi;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.ws.rs.GET;
import jakarta.ws.rs.Path;
import jakarta.ws.rs.Produces;
import jakarta.ws.rs.QueryParam;
import jakarta.ws.rs.core.Context;
import jakarta.ws.rs.core.HttpHeaders;
import jakarta.ws.rs.core.MediaType;
import java.io.IOException;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import org.json.JSONException;

import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.URL_API_VERSION_1;

/**
 * Provides value maps used by form pick lists.
 *
 * @author Jan Pokorsky
 */
@Deprecated
@Path(URL_API_VERSION_1 + "/" + ValueMapResourceApi.PATH)
public class ValueMapResourceV1 {

    private final SessionContext session;
    private final HttpHeaders httpHeaders;
    protected final AppConfiguration appConfig;

    public ValueMapResourceV1(
            @Context HttpHeaders httpHeaders,
            @Context HttpServletRequest httpRequest
            ) throws AppConfigurationException {
        this.appConfig = AppConfigurationFactory.getInstance().defaultInstance();
        session = SessionContext.from(httpRequest);
        this.httpHeaders = httpHeaders;
    }

    @GET
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<ValueMap> getValueMaps() {
        ValueMap.Context context = new ValueMap.Context();
        context.setUser(session.getUser());
        context.setLocale(session.getLocale(httpHeaders));

        ArrayList<ValueMap> result = new ArrayList<ValueMap>();
        result.addAll(searchPlugins(context));
        result.addAll(WorkflowProfiles.getInstance().getValueMap(context));
        return new ProArcResponse<ValueMap>(result);
    }

    private List<ValueMap> searchPlugins(ValueMap.Context context) {
        ArrayList<ValueMap> result = new ArrayList<ValueMap>();
        HashMap<String, DigitalObjectPlugin> pluginCache = new HashMap<String, DigitalObjectPlugin>();
        for (MetaModel model : MetaModelRepository.getInstance().find()) {
            DigitalObjectPlugin plugin = model.getPlugin();
            pluginCache.put(plugin.getId(), plugin);
        }
        for (DigitalObjectPlugin plugin : pluginCache.values()) {
            List<ValueMap> vms = plugin.getValueMaps(context);
            result.addAll(vms);
        }
        return result;
    }

    @GET
    @Path(ValueMapResourceApi.PERO_OCR_ENGINE)
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<ValueMap> getPeroOcrEngines(@QueryParam("profile") String profileId) {
        ValueMap.Context context = new ValueMap.Context();
        context.setUser(session.getUser());
        context.setLocale(session.getLocale(httpHeaders));

        ArrayList<ValueMap> result = new ArrayList<ValueMap>();

        PeroOcrProcessor ocrProcessor = new PeroOcrProcessor(ocrProfile(profileId).getOcrGenProcessor("pero"), null);
        result.add(ocrProcessor.getEnginesList());
        return new ProArcResponse<>(result);
    }

    @GET
    @Path(ValueMapResourceApi.TUZKA_OCR_DOMAIN)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ValueMap> getTuzkaOcrEngine(@QueryParam("profile") String profileId) throws IOException {
        var processor = new TuzkaOcrProcessor(
                ocrProfile(profileId).getOcrGenProcessor("tuzka"), null, null);
        var domains = processor.getDomains().stream()
                .map(domain -> Map.of("id", domain, "label", domain)).toList();
        return new ProArcResponse<>(List.of(new ValueMap<>("tuzkaOcr.engines", domains)));
    }

    @GET
    @Path(ValueMapResourceApi.OCR_DEFAULTS)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ValueMap> getOcrDefaults(@QueryParam("profile") String profileId) {
        return new ProArcResponse<>(List.of(new ValueMap<>("ocr.defaults",
                List.of(OcrProcessorFactory.defaults(ocrProfile(profileId))))));
    }

    private ImportProfile ocrProfile(String profileId) {
        if (profileId == null || profileId.isBlank()) return appConfig.getImportConfiguration();
        ConfigurationProfile profile = appConfig.getProfiles().getProfile(ImportProfile.PROFILES, profileId);
        if (profile == null) throw new IllegalArgumentException("Unknown import profile: " + profileId);
        return appConfig.getImportConfiguration(profile);
    }

    @GET
    @Path(ValueMapResourceApi.METAKAT_ENGINE)
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<ValueMap> getMetakatEngines() throws IOException, JSONException {
        ValueMap.Context context = new ValueMap.Context();
        context.setUser(session.getUser());
        context.setLocale(session.getLocale(httpHeaders));

        ArrayList<ValueMap> result = new ArrayList<ValueMap>();
        ImportProfile importProfile = appConfig.getImportConfiguration();
        try (MetaCheckClient client = new MetaCheckClient(importProfile.getMetaCheckApiUrl())) {
            result.add(client.getEnginesList());
        }
        return new ProArcResponse<>(result);
    }

}
