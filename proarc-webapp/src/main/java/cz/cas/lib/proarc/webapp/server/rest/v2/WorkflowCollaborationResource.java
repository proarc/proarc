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

import cz.cas.lib.proarc.common.dao.WorkflowItemInUseException;
import cz.cas.lib.proarc.common.user.UserProfile;
import cz.cas.lib.proarc.common.workflow.WorkflowCollaborationManager;
import cz.cas.lib.proarc.common.workflow.WorkflowManager;
import cz.cas.lib.proarc.common.workflow.model.Job;
import cz.cas.lib.proarc.common.workflow.model.Task;
import cz.cas.lib.proarc.common.workflow.model.WorkflowConversation;
import cz.cas.lib.proarc.common.workflow.model.WorkflowLabel;
import cz.cas.lib.proarc.common.workflow.model.WorkflowMilestone;
import cz.cas.lib.proarc.common.workflow.model.WorkflowUserGroup;
import cz.cas.lib.proarc.webapp.server.rest.ProArcResponse;
import cz.cas.lib.proarc.webapp.server.rest.SessionContext;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.ws.rs.Consumes;
import jakarta.ws.rs.DELETE;
import jakarta.ws.rs.FormParam;
import jakarta.ws.rs.GET;
import jakarta.ws.rs.POST;
import jakarta.ws.rs.PUT;
import jakarta.ws.rs.Path;
import jakarta.ws.rs.Produces;
import jakarta.ws.rs.QueryParam;
import jakarta.ws.rs.core.Context;
import jakarta.ws.rs.core.MediaType;
import java.math.BigDecimal;
import java.sql.Date;
import java.sql.Timestamp;
import java.time.LocalDate;
import java.util.Objects;
import java.util.function.Supplier;
import java.util.logging.Level;
import java.util.logging.Logger;

import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.URL_API_VERSION_2;
import static cz.cas.lib.proarc.webapp.server.rest.RestConsts.PERMISSION_FUNCTION_WF_CREATE_JOB;
import static cz.cas.lib.proarc.webapp.server.rest.UserPermission.hasPermission;

@Path(URL_API_VERSION_2 + "/workflow/collaboration")
@Produces(MediaType.APPLICATION_JSON)
public final class WorkflowCollaborationResource {

    private static final Logger LOG = Logger.getLogger(WorkflowCollaborationResource.class.getName());
    private final UserProfile user;
    private final WorkflowCollaborationManager manager;

    public WorkflowCollaborationResource(@Context HttpServletRequest request) {
        this(SessionContext.from(request).getUser(), WorkflowManager.getInstance().collaboration());
    }

    WorkflowCollaborationResource(UserProfile user, WorkflowCollaborationManager manager) {
        this.user = Objects.requireNonNull(user, "user");
        this.manager = Objects.requireNonNull(manager, "manager");
    }

    private <T> ProArcResponse<T> execute(boolean manage, Supplier<ProArcResponse<T>> action) {
        if (manage && !hasPermission(user, PERMISSION_FUNCTION_WF_CREATE_JOB)) {
            return ProArcResponse.asError("Permission to manage workflow is required.");
        }
        try {
            return action.get();
        } catch (WorkflowItemInUseException ex) {
            return ProArcResponse.asError(ex.getMessage());
        } catch (RuntimeException ex) {
            LOG.log(Level.WARNING, ex.getMessage(), ex);
            return ProArcResponse.asError(ex);
        }
    }

    private static <T> T required(T value, String name) {
        return Objects.requireNonNull(value, name);
    }

    private static Timestamp timestamp(Long value) {
        return new Timestamp(required(value, "timestamp"));
    }

    @GET
    @Path("groups")
    public ProArcResponse<WorkflowUserGroup> getGroups(
            @QueryParam("id") BigDecimal id,
            @QueryParam("userId") Integer userId) {
        return execute(false, () -> new ProArcResponse<>(manager.findGroups(id, userId)));
    }

    @POST
    @Path("groups")
    @Consumes(MediaType.APPLICATION_FORM_URLENCODED)
    public ProArcResponse<WorkflowUserGroup> addGroup(
            @FormParam("label") String label,
            @FormParam("hint") String hint,
            @FormParam("note") String note) {
        return execute(true, () -> new ProArcResponse<>(manager.saveGroup(null, null, label, hint, note)));
    }

    @PUT
    @Path("groups")
    @Consumes(MediaType.APPLICATION_FORM_URLENCODED)
    public ProArcResponse<WorkflowUserGroup> updateGroup(
            @FormParam("id") BigDecimal id,
            @FormParam("timestamp") Long timestamp,
            @FormParam("label") String label,
            @FormParam("hint") String hint,
            @FormParam("note") String note) {
        return execute(true, () -> new ProArcResponse<>(manager.saveGroup(required(id, "id"), timestamp(timestamp), label, hint, note)));
    }

    @DELETE
    @Path("groups")
    public ProArcResponse<WorkflowUserGroup> deleteGroup(
            @QueryParam("id") BigDecimal id) {
        return execute(true, () -> new ProArcResponse<>(manager.deleteGroup(required(id, "id"))));
    }

    @GET
    @Path("groups/members")
    public ProArcResponse<Integer> getMembers(
            @QueryParam("groupId") BigDecimal groupId) {
        return execute(false, () -> new ProArcResponse<>(manager.findMembers(groupId)));
    }

    @POST
    @Path("groups/members")
    @Consumes(MediaType.APPLICATION_FORM_URLENCODED)
    public ProArcResponse<Integer> addMember(
            @FormParam("groupId") BigDecimal groupId,
            @FormParam("userId") Integer userId) {
        return execute(true, () -> new ProArcResponse<>(manager.changeMember(groupId, userId, true)));
    }

    @DELETE
    @Path("groups/members")
    public ProArcResponse<Integer> removeMember(
            @QueryParam("groupId") BigDecimal groupId,
            @QueryParam("userId") Integer userId) {
        return execute(true, () -> new ProArcResponse<>(manager.changeMember(groupId, userId, false)));
    }

    @GET
    @Path("labels")
    public ProArcResponse<WorkflowLabel> getLabels(
            @QueryParam("id") BigDecimal id) {
        return execute(false, () -> new ProArcResponse<>(manager.findLabels(id)));
    }

    @POST
    @Path("labels")
    @Consumes(MediaType.APPLICATION_FORM_URLENCODED)
    public ProArcResponse<WorkflowLabel> addLabel(
            @FormParam("label") String label,
            @FormParam("hint") String hint,
            @FormParam("color") String color) {
        return execute(true, () -> new ProArcResponse<>(manager.saveLabel(null, null, label, hint, color)));
    }

    @PUT
    @Path("labels")
    @Consumes(MediaType.APPLICATION_FORM_URLENCODED)
    public ProArcResponse<WorkflowLabel> updateLabel(
            @FormParam("id") BigDecimal id,
            @FormParam("timestamp") Long timestamp,
            @FormParam("label") String label,
            @FormParam("hint") String hint,
            @FormParam("color") String color) {
        return execute(true, () -> new ProArcResponse<>(manager.saveLabel(required(id, "id"), timestamp(timestamp), label, hint, color)));
    }

    @DELETE
    @Path("labels")
    public ProArcResponse<WorkflowLabel> deleteLabel(
            @QueryParam("id") BigDecimal id) {
        return execute(true, () -> new ProArcResponse<>(manager.deleteLabel(required(id, "id"))));
    }

    @GET
    @Path("jobs/labels")
    public ProArcResponse<WorkflowLabel> getJobLabels(
            @QueryParam("jobId") BigDecimal jobId) {
        return execute(false, () -> new ProArcResponse<>(manager.findJobLabels(jobId)));
    }

    @POST
    @Path("jobs/labels")
    @Consumes(MediaType.APPLICATION_FORM_URLENCODED)
    public ProArcResponse<WorkflowLabel> addJobLabel(
            @FormParam("jobId") BigDecimal jobId,
            @FormParam("labelId") BigDecimal labelId) {
        return execute(true, () -> new ProArcResponse<>(manager.changeJobLabel(jobId, labelId, true)));
    }

    @DELETE
    @Path("jobs/labels")
    public ProArcResponse<WorkflowLabel> removeJobLabel(
            @QueryParam("jobId") BigDecimal jobId,
            @QueryParam("labelId") BigDecimal labelId) {
        return execute(true, () -> new ProArcResponse<>(manager.changeJobLabel(jobId, labelId, false)));
    }

    @PUT
    @Path("tasks/group")
    @Consumes(MediaType.APPLICATION_FORM_URLENCODED)
    public ProArcResponse<Task> assignTaskGroup(
            @FormParam("taskId") BigDecimal taskId,
            @FormParam("groupId") BigDecimal groupId,
            @FormParam("timestamp") Long timestamp) {
        return execute(true, () -> new ProArcResponse<>(
                manager.assignTaskGroup(required(taskId, "taskId"), groupId, timestamp(timestamp))));
    }

    @PUT
    @Path("tasks/user")
    @Consumes(MediaType.APPLICATION_FORM_URLENCODED)
    public ProArcResponse<Task> assignTaskUser(
            @FormParam("taskId") BigDecimal taskId,
            @FormParam("userId") Integer userId,
            @FormParam("timestamp") Long timestamp) {
        return execute(true, () -> new ProArcResponse<>(
                manager.assignTaskUser(required(taskId, "taskId"), userId, timestamp(timestamp))));
    }

    @GET
    @Path("jobs")
    public ProArcResponse<Job> getGroupJobs(
            @QueryParam("groupId") BigDecimal groupId) {
        return execute(false, () -> new ProArcResponse<>(manager.findGroupJobs(groupId)));
    }

    @PUT
    @Path("jobs/group")
    @Consumes(MediaType.APPLICATION_FORM_URLENCODED)
    public ProArcResponse<Job> assignJobGroup(
            @FormParam("jobId") BigDecimal jobId,
            @FormParam("groupId") BigDecimal groupId,
            @FormParam("timestamp") Long timestamp) {
        return execute(true, () -> new ProArcResponse<>(manager.assignJobGroup(jobId, required(groupId, "groupId"), timestamp(timestamp))));
    }

    @DELETE
    @Path("jobs/group")
    public ProArcResponse<Job> removeJobGroup(
            @QueryParam("jobId") BigDecimal jobId,
            @QueryParam("timestamp") Long timestamp) {
        return execute(true, () -> new ProArcResponse<>(manager.assignJobGroup(jobId, null, timestamp(timestamp))));
    }

    private static Date dueDate(String value) {
        return value == null || value.isBlank() ? null
                : Date.valueOf(LocalDate.parse(value));
    }

    @GET
    @Path("milestones")
    public ProArcResponse<WorkflowMilestone> getMilestones(@QueryParam("id") BigDecimal id) {
        return execute(false, () -> new ProArcResponse<>(manager.findMilestones(id)));
    }

    @POST
    @Path("milestones")
    @Consumes(MediaType.APPLICATION_FORM_URLENCODED)
    public ProArcResponse<WorkflowMilestone> addMilestone(
            @FormParam("label") String label,
            @FormParam("hint") String hint,
            @FormParam("dueDate") String dueDate) {
        return execute(true, () -> new ProArcResponse<>(
                manager.saveMilestone(null, null, label, hint, dueDate(dueDate))));
    }

    @PUT
    @Path("milestones")
    @Consumes(MediaType.APPLICATION_FORM_URLENCODED)
    public ProArcResponse<WorkflowMilestone> updateMilestone(
            @FormParam("id") BigDecimal id,
            @FormParam("timestamp") Long timestamp,
            @FormParam("label") String label,
            @FormParam("hint") String hint,
            @FormParam("dueDate") String dueDate) {
        return execute(true, () -> new ProArcResponse<>(manager.saveMilestone(
                required(id, "id"), timestamp(timestamp), label, hint, dueDate(dueDate))));
    }

    @DELETE
    @Path("milestones")
    public ProArcResponse<WorkflowMilestone> deleteMilestone(@QueryParam("id") BigDecimal id) {
        return execute(true, () -> new ProArcResponse<>(manager.deleteMilestone(required(id, "id"))));
    }

    @GET
    @Path("milestones/jobs")
    public ProArcResponse<Job> getMilestoneJobs(@QueryParam("milestoneId") BigDecimal milestoneId) {
        return execute(false, () -> new ProArcResponse<>(manager.findMilestoneJobs(milestoneId)));
    }

    @GET
    @Path("jobs/milestone")
    public ProArcResponse<WorkflowMilestone> getJobMilestone(@QueryParam("jobId") BigDecimal jobId) {
        return execute(false, () -> new ProArcResponse<>(manager.findJobMilestone(jobId)));
    }

    @PUT
    @Path("jobs/milestone")
    @Consumes(MediaType.APPLICATION_FORM_URLENCODED)
    public ProArcResponse<Job> assignJobMilestone(
            @FormParam("jobId") BigDecimal jobId,
            @FormParam("milestoneId") BigDecimal milestoneId,
            @FormParam("timestamp") Long timestamp) {
        return execute(true, () -> new ProArcResponse<>(manager.assignJobMilestone(
                jobId, required(milestoneId, "milestoneId"), timestamp(timestamp))));
    }

    @DELETE
    @Path("jobs/milestone")
    public ProArcResponse<Job> removeJobMilestone(
            @QueryParam("jobId") BigDecimal jobId,
            @QueryParam("timestamp") Long timestamp) {
        return execute(true, () -> new ProArcResponse<>(manager.assignJobMilestone(jobId, null, timestamp(timestamp))));
    }

    @GET
    @Path("conversation")
    public ProArcResponse<WorkflowConversation> getConversation(
            @QueryParam("jobId") BigDecimal jobId) {
        return execute(false, () -> new ProArcResponse<>(manager.findConversation(jobId)));
    }

    @POST
    @Path("conversation")
    @Consumes(MediaType.APPLICATION_FORM_URLENCODED)
    public ProArcResponse<WorkflowConversation> addComment(
            @FormParam("jobId") BigDecimal jobId,
            @FormParam("comment") String comment) {
        return execute(false, () -> new ProArcResponse<>(manager.appendComment(jobId, user.getId(), comment)));
    }
}
