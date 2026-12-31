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
package cz.cas.lib.proarc.webapp.server.rest.v2;

import cz.cas.lib.proarc.common.notification.Notification;
import cz.cas.lib.proarc.common.notification.NotificationPreferences;
import cz.cas.lib.proarc.common.user.UserProfile;
import cz.cas.lib.proarc.common.workflow.WorkflowCollaborationManager;
import cz.cas.lib.proarc.common.workflow.WorkflowManager;
import cz.cas.lib.proarc.webapp.server.rest.ProArcResponse;
import cz.cas.lib.proarc.webapp.server.rest.SessionContext;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.ws.rs.Consumes;
import jakarta.ws.rs.FormParam;
import jakarta.ws.rs.GET;
import jakarta.ws.rs.PUT;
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

@Path(URL_API_VERSION_2 + "/notification")
@Produces(MediaType.APPLICATION_JSON)
public final class NotificationResource {

    private static final Logger LOG = Logger.getLogger(NotificationResource.class.getName());
    private final UserProfile user;
    private final WorkflowCollaborationManager manager;

    public NotificationResource(@Context HttpServletRequest request) {
        this(SessionContext.from(request).getUser(), WorkflowManager.getInstance().collaboration());
    }

    NotificationResource(UserProfile user, WorkflowCollaborationManager manager) {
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
    public ProArcResponse<Notification> getNotifications(
            @QueryParam("state") Notification.State state,
            @QueryParam("group") Notification.Group group) {
        return execute(() -> new ProArcResponse<>(manager.findNotifications(user.getId(), state, group)));
    }

    @GET
    @Path("unread")
    public ProArcResponse<Integer> getUnreadCount() {
        return execute(() -> new ProArcResponse<>(manager.countUnread(user.getId())));
    }

    @GET
    @Path("preferences")
    public ProArcResponse<NotificationPreferences> getPreferences() {
        return execute(() -> new ProArcResponse<>(manager.getNotificationPreferences(user.getId())));
    }

    @PUT
    @Path("preferences")
    @Consumes(MediaType.APPLICATION_FORM_URLENCODED)
    public ProArcResponse<NotificationPreferences> savePreferences(
            @FormParam("komentarWf") Boolean workflow,
            @FormParam("obecnyChat") Boolean chat) {
        return execute(() -> new ProArcResponse<>(manager.saveNotificationPreferences(user.getId(), workflow, chat)));
    }

    @PUT
    @Path("read")
    @Consumes(MediaType.APPLICATION_FORM_URLENCODED)
    public ProArcResponse<Boolean> markRead(
            @FormParam("id") BigDecimal id) {
        return execute(() -> new ProArcResponse<>(manager.markRead(id, user.getId())));
    }

    @PUT
    @Path("readAll")
    public ProArcResponse<Integer> markAllRead(@QueryParam("group") Notification.Group group) {
        return execute(() -> new ProArcResponse<>(manager.markAllRead(user.getId(), group)));
    }
}
