/*
 * Copyright (C) 2015 Jan Pokorsky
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
package cz.cas.lib.proarc.common.workflow.model;

import com.fasterxml.jackson.annotation.JsonProperty;
import com.fasterxml.jackson.annotation.JsonIgnore;
import jakarta.xml.bind.annotation.XmlAccessType;
import jakarta.xml.bind.annotation.XmlAccessorType;
import jakarta.xml.bind.annotation.XmlElement;
import java.math.BigDecimal;
import java.sql.Timestamp;

/**
 *
 * @author Jan Pokorsky
 */
@XmlAccessorType(XmlAccessType.NONE)
public class Task {

    @XmlElement(name = WorkflowModelConsts.TASK_CREATED)
    @JsonProperty(WorkflowModelConsts.TASK_CREATED)
    private Timestamp created;
    @XmlElement(name = WorkflowModelConsts.TASK_ID)
    @JsonProperty(WorkflowModelConsts.TASK_ID)
    private BigDecimal id;
    @XmlElement(name = WorkflowModelConsts.TASK_JOBID)
    @JsonProperty(WorkflowModelConsts.TASK_JOBID)
    private BigDecimal jobId;
    @XmlElement(name = WorkflowModelConsts.TASK_NOTE)
    @JsonProperty(WorkflowModelConsts.TASK_NOTE)
    private String note;
    @XmlElement(name = "assigneeUserId")
    @JsonProperty("assigneeUserId")
    private BigDecimal assigneeUserId;
    @XmlElement(name = "assigneeGroupId")
    @JsonProperty("assigneeGroupId")
    private BigDecimal assigneeGroupId;
    /** User who completed the task; independent of its assignment. */
    @XmlElement(name = WorkflowModelConsts.TASK_OWNERID)
    @JsonProperty(WorkflowModelConsts.TASK_OWNERID)
    private BigDecimal ownerId;
    @XmlElement(name = WorkflowModelConsts.TASK_PRIORITY)
    @JsonProperty(WorkflowModelConsts.TASK_PRIORITY)
    private Integer priority;
    @XmlElement(name = WorkflowModelConsts.TASK_STATE)
    @JsonProperty(WorkflowModelConsts.TASK_STATE)
    private State state;
    /**
     * The name of a task type in workflow profile.
     */
    @XmlElement(name = WorkflowModelConsts.TASK_PROFILENAME)
    @JsonProperty(WorkflowModelConsts.TASK_PROFILENAME)
    private String typeRef;
    @XmlElement(name = WorkflowModelConsts.TASK_TIMESTAMP)
    @JsonProperty(WorkflowModelConsts.TASK_TIMESTAMP)
    private Timestamp timestamp;
    @XmlElement(name = WorkflowModelConsts.TASK_ORDER)
    @JsonProperty(WorkflowModelConsts.TASK_ORDER)
    private Integer order;

    public Integer getOrder() {
        return order;
    }

    public void setOrder(Integer order) {
        this.order = order;
    }

    public Timestamp getCreated() {
        return created;
    }

    public Task addCreated(Timestamp created) {
        setCreated(created);
        return this;
    }

    public void setCreated(Timestamp created) {
        this.created = created;
    }

    public BigDecimal getId() {
        return id;
    }

    public Task addId(BigDecimal id) {
        setId(id);
        return this;
    }

    public void setId(BigDecimal id) {
        this.id = id;
    }

    public BigDecimal getJobId() {
        return jobId;
    }

    public Task addJobId(BigDecimal jobId) {
        setJobId(jobId);
        return this;
    }

    public void setJobId(BigDecimal jobId) {
        this.jobId = jobId;
    }

    public String getNote() {
        return note;
    }

    public Task addNote(String note) {
        setNote(note);
        return this;
    }

    public void setNote(String note) {
        this.note = note;
    }

    public BigDecimal getAssigneeUserId() {
        return assigneeUserId;
    }

    public void setAssigneeUserId(BigDecimal assigneeUserId) {
        this.assigneeUserId = assigneeUserId;
    }

    public Task addAssigneeUserId(BigDecimal assigneeUserId) {
        setAssigneeUserId(assigneeUserId);
        return this;
    }

    public BigDecimal getAssigneeGroupId() {
        return assigneeGroupId;
    }

    public void setAssigneeGroupId(BigDecimal assigneeGroupId) {
        this.assigneeGroupId = assigneeGroupId;
    }

    public BigDecimal getOwnerId() {
        return ownerId;
    }

    public Task addOwnerId(BigDecimal ownerId) {
        setOwnerId(ownerId);
        return this;
    }

    public void setOwnerId(BigDecimal ownerId) {
        this.ownerId = ownerId;
    }

    public Integer getPriority() {
        return priority;
    }

    public Task addPriority(Integer priority) {
        setPriority(priority);
        return this;
    }

    public void setPriority(Integer priority) {
        this.priority = priority;
    }

    public State getState() {
        return state;
    }

    public Task setState(State state) {
        this.state = state;
        return this;
    }

    @JsonIgnore
    public String getStateAsString() {
        return state == null ? null : state.name();
    }

    @JsonIgnore
    public void setStateAsString(String state) {
        setState(State.valueOf(state));
    }

    public boolean isClosed() {
        return getState() == State.CANCELED || getState() == State.FINISHED;
    }

    public String getTypeRef() {
        return typeRef;
    }

    public Task addTypeRef(String typeRef) {
        setTypeRef(typeRef);
        return this;
    }

    public void setTypeRef(String typeRef) {
        this.typeRef = typeRef;
    }

    public Timestamp getTimestamp() {
        return timestamp;
    }

    public Task addTimestamp(Timestamp timestamp) {
        setTimestamp(timestamp);
        return this;
    }

    public Task addOrder(Integer order) {
        setOrder(order);
        return this;
    }

    public void setTimestamp(Timestamp timestamp) {
        this.timestamp = timestamp;
    }

    public enum State {
        WAITING, READY, STARTED, FINISHED, CANCELED
    }

}
