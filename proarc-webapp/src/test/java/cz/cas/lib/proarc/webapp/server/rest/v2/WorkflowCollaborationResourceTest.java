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

import cz.cas.lib.proarc.common.dao.DaoFactory;
import cz.cas.lib.proarc.common.dao.NotificationDao;
import cz.cas.lib.proarc.common.dao.Transaction;
import cz.cas.lib.proarc.common.dao.WorkflowConversationDao;
import cz.cas.lib.proarc.common.notification.Notification;
import cz.cas.lib.proarc.common.user.UserProfile;
import cz.cas.lib.proarc.common.workflow.WorkflowCollaborationManager;
import cz.cas.lib.proarc.common.workflow.model.Job;
import cz.cas.lib.proarc.common.workflow.model.WorkflowConversation;
import cz.cas.lib.proarc.common.workflow.model.WorkflowLabel;
import cz.cas.lib.proarc.common.workflow.model.WorkflowUserGroup;
import cz.cas.lib.proarc.webapp.server.rest.JacksonProvider;
import cz.cas.lib.proarc.webapp.server.rest.ProArcResponse;
import jakarta.ws.rs.FormParam;
import jakarta.ws.rs.QueryParam;
import java.lang.reflect.Method;
import java.lang.reflect.Proxy;
import java.math.BigDecimal;
import java.sql.Timestamp;
import java.util.Arrays;
import java.util.List;
import java.util.function.BiFunction;
import org.glassfish.jersey.server.ApplicationHandler;
import org.glassfish.jersey.server.ResourceConfig;
import org.json.JSONObject;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.*;

class WorkflowCollaborationResourceTest {

    private final UserProfile user = user();
    private int commits;
    private int rollbacks;

    private UserProfile user() {
        UserProfile profile = new UserProfile();
        profile.setId(42);
        return profile;
    }

    private WorkflowCollaborationManager manager(Object dao) {
        Transaction tx = new Transaction() {
            public void commit() { commits++; }
            public void rollback() { rollbacks++; }
            public void close() { }
        };
        DaoFactory factory = proxy(DaoFactory.class, (method, args) -> {
            if (method.getName().equals("createTransaction")) {
                return tx;
            }
            if (method.getName().equals("createWorkflowConversationDao")
                    || method.getName().equals("createNotificationDao")) {
                return dao;
            }
            throw new AssertionError(method.getName());
        });
        return new WorkflowCollaborationManager(factory);
    }

    @SuppressWarnings("unchecked")
    private static <T> T proxy(Class<T> type, BiFunction<Method, Object[], Object> action) {
        return (T) Proxy.newProxyInstance(type.getClassLoader(), new Class<?>[]{type},
                (target, method, args) -> action.apply(method, args));
    }

    @Test
    void commentAuthorComesFromSessionAndFailureRollsBack() {
        WorkflowConversationDao dao = proxy(WorkflowConversationDao.class, (method, args) -> {
            switch (method.getName()) {
                case "setTransaction": return null;
                case "create": return new WorkflowConversation();
                case "append":
                    WorkflowConversation message = (WorkflowConversation) args[0];
                    assertEquals(42, message.getUserId());
                    assertEquals(BigDecimal.ONE, message.getJobId());
                    if ("fail".equals(message.getComment())) {
                        throw new IllegalStateException("Insertion failed");
                    }
                    message.setId(BigDecimal.TEN);
                    return null;
                default: throw new AssertionError(method.getName());
            }
        });
        WorkflowCollaborationResource resource = new WorkflowCollaborationResource(user, manager(dao));
        var success = resource.addComment(BigDecimal.ONE, "Hello");
        assertEquals(0, success.getStatus());
        assertEquals(42, success.getData().get(0).getUserId());
        assertEquals(BigDecimal.TEN, success.getData().get(0).getId());
        assertEquals(1, commits);
        assertEquals(-1, resource.addComment(BigDecimal.ONE, "fail").getStatus());
        assertEquals(1, rollbacks);
        assertEquals(1, commits);
    }

    @Test
    void notificationOperationsAlwaysUseAuthenticatedRecipientAndManagementRequiresPermission() {
        NotificationDao dao = proxy(NotificationDao.class, (method, args) -> {
            switch (method.getName()) {
                case "setTransaction": return null;
                case "countUnread":
                case "markAllRead":
                    assertEquals(42, args[0]);
                    return 3;
                case "findByUserId":
                    assertEquals(42, args[0]);
                    assertEquals(Notification.State.UNREAD, args[1]);
                    return List.of();
                case "markRead":
                    assertEquals(BigDecimal.ONE, args[0]);
                    assertEquals(42, args[1]);
                    return false;
                default: throw new AssertionError(method.getName());
            }
        });
        var manager = manager(dao);
        NotificationResource resource = new NotificationResource(user, manager);
        assertEquals(List.of(3), resource.getUnreadCount().getData());
        assertEquals(List.of(false), resource.markRead(BigDecimal.ONE).getData());
        assertEquals(List.of(3), resource.markAllRead().getData());
        assertTrue(resource.getNotifications(Notification.State.UNREAD).getData().isEmpty());
        WorkflowCollaborationResource collaboration = new WorkflowCollaborationResource(user, manager);
        int before = commits;
        assertEquals(-1, collaboration.addGroup("Denied", null, null).getStatus());
        assertEquals(before, commits);
        user.setWfCreateJobFunction(true);
        assertEquals(-1, collaboration.updateGroup(null, null, "Invalid", null, null).getStatus());
        assertEquals(before, commits);
        for (Method method : NotificationResource.class.getDeclaredMethods()) {
            assertTrue(Arrays.stream(method.getParameters()).noneMatch(parameter ->
                    parameter.isAnnotationPresent(QueryParam.class)
                            && parameter.getAnnotation(QueryParam.class).value().equals("userId")
                    || parameter.isAnnotationPresent(FormParam.class)
                            && parameter.getAnnotation(FormParam.class).value().equals("userId")));
        }
    }

    @Test
    void resourceRoutesAreUnambiguousAndModelsSerializePublicFields() throws Exception {
        ApplicationHandler handler = assertDoesNotThrow(() -> new ApplicationHandler(new ResourceConfig()
                .register(WorkflowResource.class).register(WorkflowCollaborationResource.class)
                .register(NotificationResource.class)));
        handler.onShutdown(null);
        var mapper = new JacksonProvider().getContext(ProArcResponse.class);
        Notification notification = new Notification();
        notification.setState(Notification.State.UNREAD);
        notification.setUserId(42);
        JSONObject json = new JSONObject(mapper.writeValueAsString(new ProArcResponse<>(notification)))
                .getJSONObject("response").getJSONArray("data").getJSONObject(0);
        assertEquals("UNREAD", json.getString("state"));
        assertFalse(json.has("stateAsString"));
        WorkflowUserGroup group = new WorkflowUserGroup();
        group.setTimestamp(new Timestamp(123456789L));
        JSONObject groupJson = new JSONObject(mapper.writeValueAsString(new ProArcResponse<>(group)))
                .getJSONObject("response").getJSONArray("data").getJSONObject(0);
        assertEquals(123456789L, groupJson.getLong("timestamp"));
        assertTrue(groupJson.has("modified"));
        WorkflowLabel label = new WorkflowLabel();
        label.setTimestamp(new Timestamp(123456789L));
        JSONObject labelJson = new JSONObject(mapper.writeValueAsString(new ProArcResponse<>(label)))
                .getJSONObject("response").getJSONArray("data").getJSONObject(0);
        assertEquals(123456789L, labelJson.getLong("timestamp"));
        Job job = new Job();
        job.setGroupId(BigDecimal.ONE);
        JSONObject jobJson = new JSONObject(mapper.writeValueAsString(new ProArcResponse<>(job)))
                .getJSONObject("response").getJSONArray("data").getJSONObject(0);
        assertEquals(1, jobJson.getInt("groupId"));
    }
}
