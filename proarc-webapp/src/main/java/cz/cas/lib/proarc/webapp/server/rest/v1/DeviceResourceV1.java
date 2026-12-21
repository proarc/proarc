/*
 * Copyright (C) 2013 Jan Pokorsky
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

import com.fasterxml.jackson.core.JsonParser;
import com.fasterxml.jackson.databind.DeserializationContext;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.MapperFeature;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.deser.std.StdDeserializer;
import com.fasterxml.jackson.databind.module.SimpleModule;
import com.fasterxml.jackson.databind.node.ArrayNode;
import com.fasterxml.jackson.databind.node.ObjectNode;
import cz.cas.lib.proarc.common.config.AppConfiguration;
import cz.cas.lib.proarc.common.config.AppConfigurationException;
import cz.cas.lib.proarc.common.config.AppConfigurationFactory;
import cz.cas.lib.proarc.common.device.Device;
import cz.cas.lib.proarc.common.device.DeviceException;
import cz.cas.lib.proarc.common.device.DeviceNotFoundException;
import cz.cas.lib.proarc.common.device.DeviceRepository;
import cz.cas.lib.proarc.common.json.JsonUtils;
import cz.cas.lib.proarc.common.storage.Storage;
import cz.cas.lib.proarc.common.storage.akubra.AkubraConfiguration;
import cz.cas.lib.proarc.common.storage.akubra.AkubraConfigurationFactory;
import cz.cas.lib.proarc.common.storage.akubra.AkubraStorage;
import cz.cas.lib.proarc.common.storage.fedora.FedoraStorage;
import cz.cas.lib.proarc.common.user.UserProfile;
import cz.cas.lib.proarc.mix.Mix;
import cz.cas.lib.proarc.mix.CaptureDeviceType;
import cz.cas.lib.proarc.mix.CameraSensorType;
import cz.cas.lib.proarc.mix.ScannerSensorType;
import cz.cas.lib.proarc.mix.OpticalResolutionUnitType;
import cz.cas.lib.proarc.webapp.client.ds.RestConfig;
import cz.cas.lib.proarc.webapp.client.widget.UserRole;
import cz.cas.lib.proarc.webapp.server.ServerMessages;
import cz.cas.lib.proarc.webapp.server.rest.RestException;
import cz.cas.lib.proarc.webapp.server.rest.SessionContext;
import cz.cas.lib.proarc.webapp.server.rest.SmartGwtResponse;
import cz.cas.lib.proarc.webapp.shared.rest.DeviceResourceApi;
import java.io.IOException;
import java.util.ArrayList;
import java.util.Iterator;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.logging.Logger;
import java.util.function.Function;
import javax.servlet.http.HttpServletRequest;
import javax.ws.rs.DELETE;
import javax.ws.rs.FormParam;
import javax.ws.rs.GET;
import javax.ws.rs.POST;
import javax.ws.rs.PUT;
import javax.ws.rs.Path;
import javax.ws.rs.Produces;
import javax.ws.rs.QueryParam;
import javax.ws.rs.WebApplicationException;
import javax.ws.rs.core.Context;
import javax.ws.rs.core.HttpHeaders;
import javax.ws.rs.core.MediaType;
import javax.ws.rs.core.Request;
import javax.ws.rs.core.Response.Status;
import javax.ws.rs.core.SecurityContext;
import javax.ws.rs.core.UriInfo;

import static cz.cas.lib.proarc.common.device.DeviceRepository.getModelLabel;
import static cz.cas.lib.proarc.webapp.server.rest.UserPermission.checkPermission;

/**
 * Resource to manage devices producing digital objects.
 *
 * @author Jan Pokorsky
 */
@Deprecated
@Path(RestConfig.URL_API_VERSION_1 + "/" + DeviceResourceApi.PATH)
public class DeviceResourceV1 {

    private static final Logger LOG = Logger.getLogger(DeviceResourceV1.class.getName());
    private final AppConfiguration appConfig;
    private final AkubraConfiguration akubraConfiguration;
    private final Request httpRequest;
    private final HttpHeaders httpHeaders;
    private final SessionContext session;
    private final DeviceRepository devRepo;
    protected final UserProfile user;

    public DeviceResourceV1(
            @Context Request request,
            @Context SecurityContext securityCtx,
            @Context HttpHeaders httpHeaders,
            @Context UriInfo uriInfo,
            @Context HttpServletRequest httpRequest
    ) throws AppConfigurationException, IOException {

        this.httpRequest = request;
        this.httpHeaders = httpHeaders;
        this.appConfig = AppConfigurationFactory.getInstance().defaultInstance();
        this.session = SessionContext.from(httpRequest);
        this.user = session.getUser();
        if (Storage.FEDORA.equals(appConfig.getTypeOfStorage())) {
            this.devRepo = new DeviceRepository(FedoraStorage.getInstance(appConfig));
            this.akubraConfiguration = null;
        } else if (Storage.AKUBRA.equals(appConfig.getTypeOfStorage())) {
            this.akubraConfiguration = AkubraConfigurationFactory.getInstance().defaultInstance(appConfig.getConfigHome());
            this.devRepo = new DeviceRepository(AkubraStorage.getInstance(akubraConfiguration));
        } else {
            throw new IllegalStateException("Unsupported type of storage: " + appConfig.getTypeOfStorage());
        }
    }

    @DELETE
    @Produces({MediaType.APPLICATION_JSON})
    public SmartGwtResponse<Device> deleteDevice(
            @QueryParam(DeviceResourceApi.DEVICE_ITEM_ID) String id
    ) throws DeviceException {

        checkPermission(user, UserRole.PERMISSION_FUNCTION_DEVICE);

        try {
            boolean deleted = devRepo.deleteDevice(id, session.asFedoraLog());
            if (!deleted) {
                Locale locale = session.getLocale(httpHeaders);
                throw RestException.plainText(Status.FORBIDDEN,
                        ServerMessages.get(locale).DeviceResource_Delete_InUse_Msg());
            }
            Device device = new Device();
            device.setId(id);
            return new SmartGwtResponse<Device>(device);
        } catch (DeviceNotFoundException ex) {
//            LOG.log(Level.SEVERE, id, ex);
            throw RestException.plainNotFound(DeviceResourceApi.DEVICE_ITEM_ID, id);
        }
    }

    /**
     * Gets list of devices.
     *
     * @param id device ID. If omitted all device are returned but without description.
     * @return list of devices
     */
    @GET
    @Produces({MediaType.APPLICATION_JSON})
    public SmartGwtResponse<Device> getDevices(
            @QueryParam(DeviceResourceApi.DEVICE_ITEM_ID) String id,
            @QueryParam(DeviceResourceApi.DEVICE_START_ROW_PARAM) int startRow
    ) throws DeviceException, IOException {

        int total = 0;
        boolean fetchDescription = id != null && !id.isEmpty();
        List<Device> result = new ArrayList<>();

        if (id == null) {
            total = devRepo.findAllDevices(appConfig, 0).size();
            result = devRepo.findAllDevices(appConfig, startRow);
        } else {
            result = devRepo.find(null, id, fetchDescription, startRow);
            total = result.size();
        }
        int endRow = startRow + result.size() - 1;
        return new SmartGwtResponse<Device>(SmartGwtResponse.STATUS_SUCCESS, startRow, endRow, total, result);
    }


    @POST
    @Produces({MediaType.APPLICATION_JSON})
    public SmartGwtResponse<Device> newDevice(
            @FormParam(DeviceResourceApi.DEVICE_ITEM_ID) String id,
            @FormParam(DeviceResourceApi.DEVICE_ITEM_LABEL) String label,
            @FormParam(DeviceResourceApi.DEVICE_ITEM_MODEL) String model,
            @FormParam(DeviceResourceApi.DEVICE_ITEM_DESCRIPTION) String description,
            @FormParam(DeviceResourceApi.DEVICE_ITEM_PREMIS) String premis,
            @FormParam(DeviceResourceApi.DEVICE_ITEM_TIMESTAMP) Long timestamp,
            @FormParam(DeviceResourceApi.DEVICE_ITEM_AUDIO_TIMESTAMP) Long audiotimestamp
    ) {

        checkPermission(user, UserRole.PERMISSION_FUNCTION_DEVICE);

        try {
            // Parse before creating the object so invalid metadata cannot leave an empty device.
            String owner = session.getUser().getUserName();
            String deviceLabel = label == null || label.isEmpty() ? "?" : label;
            Device metadata = new Device();
            metadata.setLabel(deviceLabel);
            metadata.setModel(model);
            readDeviceMetadata(metadata, description, premis);
            Device device;
            if (metadata.getDescription() != null || metadata.getAudioDescription() != null) {
                device = devRepo.addDeviceWithMetadata(owner, model, deviceLabel, session.asFedoraLog(),
                        metadata.getDescription(), metadata.getAudioDescription());
            } else {
                device = devRepo.addDevice(owner, model, deviceLabel, session.asFedoraLog());
            }
            return new SmartGwtResponse<Device>(device);
        } catch (DeviceException | IOException ex) {
            throw new WebApplicationException(ex);
        }
    }

    @PUT
    @Produces({MediaType.APPLICATION_JSON})
    public SmartGwtResponse<Device> updateDevice(
            @FormParam(DeviceResourceApi.DEVICE_ITEM_ID) String id,
            @FormParam(DeviceResourceApi.DEVICE_ITEM_LABEL) String label,
            @FormParam(DeviceResourceApi.DEVICE_ITEM_MODEL) String model,
            @FormParam(DeviceResourceApi.DEVICE_ITEM_DESCRIPTION) String description,
            @FormParam(DeviceResourceApi.DEVICE_ITEM_PREMIS) String premis,
            @FormParam(DeviceResourceApi.DEVICE_ITEM_TIMESTAMP) Long timestamp,
            @FormParam(DeviceResourceApi.DEVICE_ITEM_AUDIO_TIMESTAMP) Long audiotimestamp
    ) throws IOException, DeviceException {

        checkPermission(user, UserRole.PERMISSION_FUNCTION_DEVICE);

        if (id == null || label == null || label.isEmpty() || model == null || model.isEmpty()) {
            throw RestException.plainText(Status.BAD_REQUEST, "Missing device!");
        }
        Device update = new Device();
        update.setId(id);
        update.setLabel(label);
        update.setModel(model);
        readDeviceMetadata(update, description, premis);
        update.setTimestamp(timestamp);
        update.setAudioTimestamp(audiotimestamp);
        try {
            Device updated = devRepo.update(update, session.asFedoraLog());
            updated.setModel(getModelLabel(updated.getModel()));
            return new SmartGwtResponse<Device>(updated);
        } catch (DeviceException ex) {
            throw new WebApplicationException(ex);
        }
    }

    static void readDeviceMetadata(Device device, String description, String premis) throws IOException, DeviceException {
        if (description != null && !description.isEmpty()) {
            device.setDescription(parseDescription(description));
        }
        if (premis != null && !premis.isEmpty()) {
            device.create(premis);
        }
    }

    static Mix parseDescription(String description) throws IOException {
        // The Angular client uses Java property names, while JAXB uses XML names
        // (e.g. imageCaptureMetadata vs ImageCaptureMetadata), also in nested objects.
        ObjectMapper mapper = JsonUtils.defaultObjectMapper().copy();
        mapper.configure(MapperFeature.ACCEPT_CASE_INSENSITIVE_PROPERTIES, true);
        SimpleModule enums = new SimpleModule();
        addDeviceEnum(enums, CaptureDeviceType.class, CaptureDeviceType::fromValue);
        addDeviceEnum(enums, ScannerSensorType.class, ScannerSensorType::fromValue);
        addDeviceEnum(enums, CameraSensorType.class, CameraSensorType::fromValue);
        addDeviceEnum(enums, OpticalResolutionUnitType.class, OpticalResolutionUnitType::fromValue);
        mapper.registerModule(enums);
        return mapper.readValue(normalizeDescription(description), Mix.class);
    }

    private static <E extends Enum<E>> void addDeviceEnum(SimpleModule module, Class<E> type,
            Function<String, E> fromXmlValue) {
        module.addDeserializer(type, new StdDeserializer<E>(type) {
            @Override
            public E deserialize(JsonParser parser, DeserializationContext context) throws IOException {
                String value = parser.getValueAsString();
                if (value == null) {
                    throw context.mappingException(type);
                }
                try {
                    // Client 2.4.17 sends Java enum names, older clients send XML values.
                    return Enum.valueOf(type, value);
                } catch (IllegalArgumentException ex) {
                    try {
                        return fromXmlValue.apply(value);
                    } catch (IllegalArgumentException invalid) {
                        throw context.weirdStringException(value, type, "Unknown device metadata value");
                    }
                }
            }
        });
    }

    private static String normalizeDescription(String description) {
        ObjectMapper jsMapper = JsonUtils.defaultObjectMapper();
        try {
            JsonNode root = jsMapper.readTree(description);
            JsonNode cleaned = normalize(root);
            String normalizedJson = cleaned == null ? "{}" : cleaned.toString();
            return normalizedJson;
        } catch (IOException ex) {
            throw new IllegalStateException(ex);
        }
    }

    private static JsonNode normalize(JsonNode node) {
        if (node == null) {
            return null;
        }

        if (node.isObject()) {
            ObjectNode obj = (ObjectNode) node;
            Iterator<Map.Entry<String, JsonNode>> fields = obj.fields();

            List<String> toRemove = new ArrayList<String>();

            while (fields.hasNext()) {
                Map.Entry<String, JsonNode> entry = fields.next();
                JsonNode child = normalize(entry.getValue());

                if (child == null ||
                        child.isNull() ||
                        (child.isObject() && child.size() == 0) ||
                        (child.isArray() && child.size() == 0) ||
                        (child.isTextual() && isBlank(child.asText()))) {

                    toRemove.add(entry.getKey());
                } else {
                    obj.set(entry.getKey(), child);
                }
            }

            // Java 8 safe
            for (String key : toRemove) {
                obj.remove(key);
            }

            return obj.size() == 0 ? null : obj;
        }

        if (node.isArray()) {
            ArrayNode arr = (ArrayNode) node;
            ArrayNode newArr = arr.arrayNode();

            for (JsonNode item : arr) {
                JsonNode c = normalize(item);

                if (c != null &&
                        !(c.isObject() && c.size() == 0)) {

                    newArr.add(c);
                }
            }

            return newArr.size() == 0 ? null : newArr;
        }

        return node;
    }

    private static boolean isBlank(String s) {
        return s == null || s.trim().isEmpty();
    }

    protected String returnLocalizedMessage(String key, Object... arguments) {
        Locale locale = session.getLocale(httpHeaders);
        ServerMessages msgs = ServerMessages.get(locale);
        return msgs.getFormattedMessage(key, arguments);
    }

}
