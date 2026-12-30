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
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program. If not, see <http://www.gnu.org/licenses/>.
 */
package cz.cas.lib.proarc.webapp.server.rest.v2;

import cz.cas.lib.proarc.common.config.AppConfigurationException;
import cz.cas.lib.proarc.common.object.ValueMap;
import cz.cas.lib.proarc.webapp.server.rest.ProArcResponse;
import cz.cas.lib.proarc.webapp.server.rest.v1.ValueMapResourceV1;
import cz.cas.lib.proarc.webapp.shared.rest.ValueMapResourceApi;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.ws.rs.GET;
import jakarta.ws.rs.Path;
import jakarta.ws.rs.Produces;
import jakarta.ws.rs.QueryParam;
import jakarta.ws.rs.core.Context;
import jakarta.ws.rs.core.HttpHeaders;
import jakarta.ws.rs.core.MediaType;
import java.util.logging.Level;
import java.util.logging.Logger;

import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.URL_API_VERSION_2;

/**
 * Provides value maps used by form pick lists.
 *
 * @author Lukas Sykora
 */
@Path(URL_API_VERSION_2 + "/" + ValueMapResourceApi.PATH)
public class ValueMapResource extends ValueMapResourceV1 {

    private static final Logger LOG = Logger.getLogger(ValueMapResource.class.getName());

    public ValueMapResource(
            @Context HttpHeaders httpHeaders,
            @Context HttpServletRequest httpRequest
    ) throws AppConfigurationException {
    super(httpHeaders, httpRequest);
    }

    @GET
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<ValueMap> getValueMaps() {
        try {
            return super.getValueMaps();
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @GET
    @Path(ValueMapResourceApi.PERO_OCR_ENGINE)
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<ValueMap> getPeroOcrEngines(@QueryParam("profile") String profileId) {
        try {
            return super.getPeroOcrEngines(profileId);
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @GET
    @Path(ValueMapResourceApi.METAKAT_ENGINE)
    @Produces({MediaType.APPLICATION_JSON})
    public ProArcResponse<ValueMap> getMetakatEngines() {
        try {
            return super.getMetakatEngines();
        } catch (Throwable t) {
            LOG.log(Level.SEVERE, t.getMessage(), t);
            return ProArcResponse.asError(t);
        }
    }

    @GET
    @Path(ValueMapResourceApi.TUZKA_OCR_DOMAIN)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ValueMap> getTuzkaOcrDomains(@QueryParam("profile") String profileId) {
        try {
            return super.getTuzkaOcrEngine(profileId);
        } catch (Exception ex) {
            LOG.log(Level.SEVERE, ex.getMessage(), ex);
            return ProArcResponse.asError(ex);
        }
    }

    @GET
    @Path(ValueMapResourceApi.OCR_DEFAULTS)
    @Produces(MediaType.APPLICATION_JSON)
    public ProArcResponse<ValueMap> getOcrDefaults(@QueryParam("profile") String profileId) {
        try {
            return super.getOcrDefaults(profileId);
        } catch (Exception ex) {
            LOG.log(Level.SEVERE, ex.getMessage(), ex);
            return ProArcResponse.asError(ex);
        }
    }

}
