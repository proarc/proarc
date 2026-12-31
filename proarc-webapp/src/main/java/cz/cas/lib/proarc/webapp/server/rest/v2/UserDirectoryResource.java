package cz.cas.lib.proarc.webapp.server.rest.v2;

import cz.cas.lib.proarc.common.user.UserManager;
import cz.cas.lib.proarc.common.user.UserProfile;
import cz.cas.lib.proarc.common.user.UserUtil;
import cz.cas.lib.proarc.webapp.server.rest.ProArcResponse;
import cz.cas.lib.proarc.webapp.server.rest.SessionContext;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.ws.rs.GET;
import jakarta.ws.rs.Path;
import jakarta.ws.rs.Produces;
import jakarta.ws.rs.core.Context;
import jakarta.ws.rs.core.MediaType;
import java.util.Objects;
import java.util.logging.Level;
import java.util.logging.Logger;

import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.URL_API_VERSION_2;

/** Display names for conversation authors across organizations; does not expose administrative profiles. */
@Path(URL_API_VERSION_2 + "/user/directory")
@Produces(MediaType.APPLICATION_JSON)
public final class UserDirectoryResource {

    private static final Logger LOG = Logger.getLogger(UserDirectoryResource.class.getName());
    private final UserManager users;

    public UserDirectoryResource(@Context HttpServletRequest request) {
        this(SessionContext.from(request).getUser(), UserUtil.getDefaultManger());
    }

    UserDirectoryResource(UserProfile authenticatedUser, UserManager users) {
        Objects.requireNonNull(authenticatedUser, "authenticatedUser");
        this.users = Objects.requireNonNull(users, "users");
    }

    @GET
    public ProArcResponse<UserDirectoryEntry> getDirectory() {
        try {
            return new ProArcResponse<>(users.findAll().stream()
                    .map(user -> new UserDirectoryEntry(user.getId(), user.getUserName(),
                            user.getForename(), user.getSurname(), user.getOrganization()))
                    .toList());
        } catch (RuntimeException ex) {
            LOG.log(Level.WARNING, "Cannot read user directory", ex);
            return ProArcResponse.asError(ex);
        }
    }

    public record UserDirectoryEntry(Integer userId, String name, String forename, String surname,
            String organization) { }
}
