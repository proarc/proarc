package cz.cas.lib.proarc.webapp.server.rest.v2;

import cz.cas.lib.proarc.common.workflow.model.WorkflowConversation;
import cz.cas.lib.proarc.common.user.UserProfile;
import cz.cas.lib.proarc.common.workflow.WorkflowCollaborationManager;
import cz.cas.lib.proarc.common.workflow.WorkflowManager;
import cz.cas.lib.proarc.webapp.server.rest.ProArcResponse;
import cz.cas.lib.proarc.webapp.server.rest.SessionContext;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.ws.rs.Consumes;
import jakarta.ws.rs.DefaultValue;
import jakarta.ws.rs.FormParam;
import jakarta.ws.rs.GET;
import jakarta.ws.rs.POST;
import jakarta.ws.rs.Path;
import jakarta.ws.rs.Produces;
import jakarta.ws.rs.QueryParam;
import jakarta.ws.rs.core.Context;
import jakarta.ws.rs.core.MediaType;
import java.math.BigDecimal;
import java.util.Objects;
import java.util.function.Supplier;
import java.util.logging.Level;
import java.util.logging.Logger;

import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.URL_API_VERSION_2;

/** A single shared chat available to authenticated users, independent of workflow jobs. */
@Path(URL_API_VERSION_2 + "/chat")
@Produces(MediaType.APPLICATION_JSON)
public final class GeneralChatResource {

    private static final Logger LOG = Logger.getLogger(GeneralChatResource.class.getName());
    private final UserProfile user;
    private final WorkflowCollaborationManager manager;

    public GeneralChatResource(@Context HttpServletRequest request) {
        this(SessionContext.from(request).getUser(), WorkflowManager.getInstance().collaboration());
    }

    GeneralChatResource(UserProfile user, WorkflowCollaborationManager manager) {
        this.user = Objects.requireNonNull(user, "user");
        this.manager = Objects.requireNonNull(manager, "manager");
    }

    private <T> ProArcResponse<T> execute(Supplier<ProArcResponse<T>> action) {
        try {
            return action.get();
        } catch (RuntimeException ex) {
            LOG.log(Level.WARNING, ex.getMessage(), ex);
            return ProArcResponse.asError(ex);
        }
    }

    @GET
    public ProArcResponse<WorkflowConversation> getMessages(
            @QueryParam("afterId") BigDecimal afterId,
            @QueryParam("beforeId") BigDecimal beforeId,
            @QueryParam("limit") @DefaultValue("10") int limit) {
        return execute(() -> new ProArcResponse<>(manager.findChatMessages(afterId, beforeId, limit)));
    }

    @POST
    @Consumes(MediaType.APPLICATION_FORM_URLENCODED)
    public ProArcResponse<WorkflowConversation> addMessage(@FormParam("comment") String comment) {
        return execute(() -> new ProArcResponse<>(manager.appendChatMessage(user.getId(), comment)));
    }
}
