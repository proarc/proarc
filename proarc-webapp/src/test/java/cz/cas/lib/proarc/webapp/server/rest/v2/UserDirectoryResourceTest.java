package cz.cas.lib.proarc.webapp.server.rest.v2;

import cz.cas.lib.proarc.common.user.UserManager;
import cz.cas.lib.proarc.common.user.UserProfile;
import cz.cas.lib.proarc.webapp.server.rest.JacksonProvider;
import cz.cas.lib.proarc.webapp.server.rest.ProArcResponse;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.ws.rs.WebApplicationException;
import java.lang.reflect.Proxy;
import java.nio.charset.StandardCharsets;
import java.util.List;
import java.util.Set;
import org.glassfish.jersey.server.ApplicationHandler;
import org.glassfish.jersey.server.ResourceConfig;
import org.json.JSONObject;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.*;

class UserDirectoryResourceTest {

    @Test
    void ordinaryUserCanResolveAuthorsFromEveryOrganization() {
        UserProfile local = user(1, "local", "library-a");
        UserProfile other = user(2, "other", "library-b");
        UserProfile independent = user(3, "independent", null);
        assertFalse(local.hasSysAdminFunction());
        var resource = resource(local, List.of(local, other, independent));
        var response = resource.getDirectory();
        assertEquals(0, response.getStatus());
        assertEquals(List.of(1, 2, 3), response.getData().stream().map(UserDirectoryResource.UserDirectoryEntry::userId).toList());
        assertEquals("other", response.getData().get(1).name());
        assertEquals("First", response.getData().get(1).forename());
        assertEquals("Last", response.getData().get(1).surname());
        assertEquals("library-a", response.getData().get(0).organization());
        assertEquals("library-b", response.getData().get(1).organization());
        assertNull(response.getData().get(2).organization());
    }

    @Test
    void exposesOnlyDisplayFieldsAndDocumentsTheSameContract() throws Exception {
        var response = resource(user(1, "local", "library-a"), List.of(user(2, "other", "library-b"))).getDirectory();
        var mapper = new JacksonProvider().getContext(ProArcResponse.class);
        JSONObject entry = new JSONObject(mapper.writeValueAsString(response))
                .getJSONObject("response").getJSONArray("data").getJSONObject(0);
        assertEquals(Set.of("userId", "name", "forename", "surname", "organization"), entry.keySet());
        assertEquals(2, entry.getInt("userId"));
        assertEquals("other", entry.getString("name"));
        assertEquals("library-b", entry.getString("organization"));
        try (var stream = getClass().getClassLoader().getResourceAsStream(
                "cz/cas/lib/proarc/webapp/server/rest/proarc_openapi.json")) {
            assertNotNull(stream);
            JSONObject spec = new JSONObject(new String(stream.readAllBytes(), StandardCharsets.UTF_8));
            JSONObject operation = spec.getJSONObject("paths").getJSONObject("/user/directory").getJSONObject("get");
            assertEquals("getDirectory", operation.getString("operationId"));
            assertEquals(entry.keySet(), spec.getJSONObject("components").getJSONObject("schemas")
                    .getJSONObject("UserDirectoryEntry").getJSONObject("properties").keySet());
            assertEquals("#/components/schemas/UserDirectoryResponse", operation.getJSONObject("responses")
                    .getJSONObject("default").getJSONObject("content").getJSONObject("application/json")
                    .getJSONObject("schema").getString("$ref"));
        }
    }

    @Test
    void anonymousRequestsCannotCreateTheDirectoryResource() {
        HttpServletRequest request = (HttpServletRequest) Proxy.newProxyInstance(
                HttpServletRequest.class.getClassLoader(), new Class<?>[]{HttpServletRequest.class},
                (target, method, args) -> null);
        assertThrows(WebApplicationException.class, () -> new UserDirectoryResource(request));
    }

    @Test
    void directoryRouteCoexistsWithTheUnchangedUserAdministrationResource() {
        ApplicationHandler handler = assertDoesNotThrow(() -> new ApplicationHandler(new ResourceConfig()
                .register(UserResource.class).register(UserDirectoryResource.class)));
        handler.onShutdown(null);
    }

    @Test
    void emptyDirectoryIsSuccessfulAndFailuresUseTheStandardEnvelope() {
        assertEquals(List.of(), resource(user(1, "local", "library-a"), List.of()).getDirectory().getData());
        UserManager unavailable = (UserManager) Proxy.newProxyInstance(UserManager.class.getClassLoader(),
                new Class<?>[]{UserManager.class}, (target, method, args) -> {
                    throw new IllegalStateException("Directory unavailable");
                });
        assertEquals(-1, new UserDirectoryResource(user(1, "local", "library-a"), unavailable).getDirectory().getStatus());
    }

    private UserDirectoryResource resource(UserProfile authenticated, List<UserProfile> profiles) {
        UserManager users = (UserManager) Proxy.newProxyInstance(UserManager.class.getClassLoader(),
                new Class<?>[]{UserManager.class}, (target, method, args) -> {
                    assertEquals("findAll", method.getName());
                    return profiles;
                });
        return new UserDirectoryResource(authenticated, users);
    }

    private UserProfile user(int id, String name, String organization) {
        UserProfile user = new UserProfile();
        user.setId(id);
        user.setUserName(name);
        user.setOrganization(organization);
        user.setForename("First");
        user.setSurname("Last");
        user.setEmail("private@example.org");
        user.setUserPassword("private-password");
        user.setUserHome("file:///private/home/");
        return user;
    }
}
