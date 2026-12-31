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
import cz.cas.lib.proarc.common.device.Device;
import jakarta.xml.bind.annotation.XmlAccessType;
import jakarta.xml.bind.annotation.XmlAccessorType;
import jakarta.xml.bind.annotation.XmlElement;
import java.math.BigDecimal;
import java.sql.Timestamp;
import java.util.ArrayList;
import java.util.List;

/**
 *
 * @author Jan Pokorsky
 */
@XmlAccessorType(XmlAccessType.NONE)
public class JobView extends Job {

    @XmlElement(name = "labelIds")
    @JsonProperty("labelIds")
    private final List<BigDecimal> labelIds = new ArrayList<>();

    public List<BigDecimal> getLabelIds() {
        return labelIds;
    }

    @JsonProperty("labels")
    private final List<WorkflowLabel> labels = new ArrayList<>();

    public List<WorkflowLabel> getLabels() {
        return labels;
    }

    @JsonProperty("groupLabel")
    private String groupLabel;

    public String getGroupLabel() {
        return groupLabel;
    }

    public void setGroupLabel(String groupLabel) {
        this.groupLabel = groupLabel;
    }

    @JsonProperty("milestoneLabel")
    private String milestoneLabel;

    public String getMilestoneLabel() {
        return milestoneLabel;
    }

    public void setMilestoneLabel(String milestoneLabel) {
        this.milestoneLabel = milestoneLabel;
    }

    @XmlElement(name = WorkflowModelConsts.JOB_OWNERNAME)
    @JsonProperty(WorkflowModelConsts.JOB_OWNERNAME)
    private String userName;
    @XmlElement(name = WorkflowModelConsts.JOB_PROFILELABEL)
    @JsonProperty(WorkflowModelConsts.JOB_PROFILELABEL)
    private String profileLabel;
    @XmlElement(name = WorkflowModelConsts.JOB_PROFILEHINT)
    @JsonProperty(WorkflowModelConsts.JOB_PROFILEHINT)
    private String profileHint;
    // properties of the physical document
    @XmlElement(name = WorkflowModelConsts.JOB_FILTER_MATERIAL_BARCODE)
    @JsonProperty(WorkflowModelConsts.JOB_FILTER_MATERIAL_BARCODE)
    private String barcode;
    @XmlElement(name = WorkflowModelConsts.JOB_FILTER_MATERIAL_DETAIL)
    @JsonProperty(WorkflowModelConsts.JOB_FILTER_MATERIAL_DETAIL)
    private String detail;
    @XmlElement(name = WorkflowModelConsts.JOB_FILTER_MATERIAL_FIELD001)
    @JsonProperty(WorkflowModelConsts.JOB_FILTER_MATERIAL_FIELD001)
    private String field001;
    @XmlElement(name = WorkflowModelConsts.JOB_FILTER_MATERIAL_ISSUE)
    @JsonProperty(WorkflowModelConsts.JOB_FILTER_MATERIAL_ISSUE)
    private String issue;
    @XmlElement(name = WorkflowModelConsts.JOB_FILTER_MATERIAL_SIGLA)
    @JsonProperty(WorkflowModelConsts.JOB_FILTER_MATERIAL_SIGLA)
    private String sigla;
    @XmlElement(name = WorkflowModelConsts.JOB_FILTER_MATERIAL_SIGNATURE)
    @JsonProperty(WorkflowModelConsts.JOB_FILTER_MATERIAL_SIGNATURE)
    private String signature;
    @XmlElement(name = WorkflowModelConsts.JOB_FILTER_MATERIAL_VOLUME)
    @JsonProperty(WorkflowModelConsts.JOB_FILTER_MATERIAL_VOLUME)
    private String volume;
    @XmlElement(name = WorkflowModelConsts.JOB_FILTER_MATERIAL_YEAR)
    @JsonProperty(WorkflowModelConsts.JOB_FILTER_MATERIAL_YEAR)
    private String year;
    @XmlElement(name = WorkflowModelConsts.JOB_FILTER_DIGOBJ_PID)
    @JsonProperty(WorkflowModelConsts.JOB_FILTER_DIGOBJ_PID)
    private String pid;
    @XmlElement(name = WorkflowModelConsts.JOB_FILTER_MATERIAL_EDITION)
    @JsonProperty(WorkflowModelConsts.JOB_FILTER_MATERIAL_EDITION)
    private String edition;
    @XmlElement(name = WorkflowModelConsts.JOB_FILTER_RAW_PATH)
    @JsonProperty(WorkflowModelConsts.JOB_FILTER_RAW_PATH)
    private String rawPath;
    @XmlElement(name = WorkflowModelConsts.JOB_TASK_NAME)
    @JsonProperty(WorkflowModelConsts.JOB_TASK_NAME)
    private String taskName;
    @XmlElement(name = WorkflowModelConsts.JOB_TASK_HINT)
    @JsonProperty(WorkflowModelConsts.JOB_TASK_HINT)
    private String taskHint;
    @XmlElement(name = WorkflowModelConsts.JOB_TASK_LABEL)
    @JsonProperty(WorkflowModelConsts.JOB_TASK_LABEL)
    private String taskLabel;
    @XmlElement(name = WorkflowModelConsts.JOB_NEXT_TASK_ID)
    @JsonProperty(WorkflowModelConsts.JOB_NEXT_TASK_ID)
    private String nextTaskId;
    @XmlElement(name = "nextTaskRecordId")
    @JsonProperty("nextTaskRecordId")
    private BigDecimal nextTaskRecordId;
    /** Assigned user of the current task identified by nextTaskRecordId. */
    @XmlElement(name = "assigneeUserId")
    @JsonProperty("assigneeUserId")
    private BigDecimal assigneeUserId;
    /** Assigned group of the current task identified by nextTaskRecordId. */
    @XmlElement(name = "assigneeGroupId")
    @JsonProperty("assigneeGroupId")
    private BigDecimal assigneeGroupId;
    @XmlElement(name = WorkflowModelConsts.JOB_NEXT_TASK_LABEL)
    @JsonProperty(WorkflowModelConsts.JOB_NEXT_TASK_LABEL)
    private String nextTaskLabel;
    @XmlElement(name = WorkflowModelConsts.JOB_NEXT_TASK_HINT)
    @JsonProperty(WorkflowModelConsts.JOB_NEXT_TASK_HINT)
    private String nextTaskHint;
    @XmlElement(name = WorkflowModelConsts.JOB_TASK_CHANGE_DATE)
    @JsonProperty(WorkflowModelConsts.JOB_TASK_CHANGE_DATE)
    private Timestamp taskDate;
    @XmlElement(name = WorkflowModelConsts.JOB_TASK_CHANGE_USER)
    @JsonProperty(WorkflowModelConsts.JOB_TASK_CHANGE_USER)
    private String taskUser;
    @XmlElement(name = WorkflowModelConsts.JOB_TASK_CHANGE_USERNAME)
    @JsonProperty(WorkflowModelConsts.JOB_TASK_CHANGE_USERNAME)
    private String taskUsername;
    @XmlElement(name = WorkflowModelConsts.JOB_DEVICE_ID)
    @JsonProperty(WorkflowModelConsts.JOB_DEVICE_ID)
    private String deviceId;
    @XmlElement(name = WorkflowModelConsts.JOB_DEVICE_LABEL)
    @JsonProperty(WorkflowModelConsts.JOB_DEVICE_LABEL)
    private String deviceLabel;

    public String getRawPath() {
        return rawPath;
    }

    public void setRawPath(String rawPath) {
        this.rawPath = rawPath;
    }

    public String getEdition() {
        return edition;
    }

    public void setEdition(String edition) {
        this.edition = edition;
    }

    public String getPid() {
        return pid;
    }

    public void setPid(String pid) {
        this.pid = pid;
    }

    public String getProfileLabel() {
        return profileLabel;
    }

    public void setProfileLabel(String profileLabel) {
        this.profileLabel = profileLabel;
    }

    public String getProfileHint() {
        return profileHint;
    }

    public void setProfileHint(String profileHint) {
        this.profileHint = profileHint;
    }

    public String getUserName() {
        return userName;
    }

    public void setUserName(String userName) {
        this.userName = userName;
    }

    /**
     * The conversion to and from ISO timedate loses precision of the timestamp.
     * Use this instead of {@link #getTimestamp() } for updates.
     */
    @XmlElement(name = WorkflowModelConsts.JOB_TIMESTAMP)
    @JsonProperty(WorkflowModelConsts.JOB_TIMESTAMP)
    public long getTimestampAsLong() {
        return getTimestamp().getTime();
    }

    @JsonProperty(WorkflowModelConsts.JOB_MODIFIED)
    @Override
    public void setTimestamp(Timestamp timestamp) {
        super.setTimestamp(timestamp);
    }

    public String getBarcode() {
        return barcode;
    }

    public void setBarcode(String barcode) {
        this.barcode = barcode;
    }

    public String getDetail() {
        return detail;
    }

    public void setDetail(String detail) {
        this.detail = detail;
    }

    public String getField001() {
        return field001;
    }

    public void setField001(String field001) {
        this.field001 = field001;
    }

    public String getIssue() {
        return issue;
    }

    public void setIssue(String issue) {
        this.issue = issue;
    }

    public String getSigla() {
        return sigla;
    }

    public void setSigla(String sigla) {
        this.sigla = sigla;
    }

    public String getSignature() {
        return signature;
    }

    public void setSignature(String signature) {
        this.signature = signature;
    }

    public String getVolume() {
        return volume;
    }

    public void setVolume(String volume) {
        this.volume = volume;
    }

    public String getYear() {
        return year;
    }

    public void setYear(String year) {
        this.year = year;
    }

    public String getTaskName() {
        return taskName;
    }

    public void setTaskName(String taskName) {
        this.taskName = taskName;
    }

    public String getTaskHint() {
        return taskHint;
    }

    public void setTaskHint(String taskHint) {
        this.taskHint = taskHint;
    }

    public String getTaskLabel() {
        return taskLabel;
    }

    public void setTaskLabel(String taskLabel) {
        this.taskLabel = taskLabel;
    }

    /** The profile identifier of the completed task, matching the legacy taskName. */
    @XmlElement(name = WorkflowModelConsts.JOB_TASK_DONE_ID)
    @JsonProperty(WorkflowModelConsts.JOB_TASK_DONE_ID)
    public String getTaskDoneId() {
        return getTaskName();
    }

    @XmlElement(name = WorkflowModelConsts.JOB_TASK_DONE_LABEL)
    @JsonProperty(WorkflowModelConsts.JOB_TASK_DONE_LABEL)
    public String getTaskDoneLabel() {
        return getTaskLabel();
    }

    @XmlElement(name = WorkflowModelConsts.JOB_TASK_DONE_HINT)
    @JsonProperty(WorkflowModelConsts.JOB_TASK_DONE_HINT)
    public String getTaskDoneHint() {
        return getTaskDoneId() == null ? null : getTaskHint();
    }

    @XmlElement(name = WorkflowModelConsts.JOB_TASK_DONE_DATE)
    @JsonProperty(WorkflowModelConsts.JOB_TASK_DONE_DATE)
    public Timestamp getTaskDoneDate() {
        return getTaskDate();
    }

    @XmlElement(name = WorkflowModelConsts.JOB_TASK_DONE_USER_ID)
    @JsonProperty(WorkflowModelConsts.JOB_TASK_DONE_USER_ID)
    public String getTaskDoneUserId() {
        return getTaskUser();
    }

    @XmlElement(name = WorkflowModelConsts.JOB_TASK_DONE_USERNAME)
    @JsonProperty(WorkflowModelConsts.JOB_TASK_DONE_USERNAME)
    public String getTaskDoneUsername() {
        return getTaskUsername();
    }

    public String getNextTaskId() {
        return nextTaskId;
    }

    public void setNextTaskId(String nextTaskId) {
        this.nextTaskId = nextTaskId;
    }

    public BigDecimal getNextTaskRecordId() {
        return nextTaskRecordId;
    }

    public void setNextTaskRecordId(BigDecimal nextTaskRecordId) {
        this.nextTaskRecordId = nextTaskRecordId;
    }

    public BigDecimal getAssigneeUserId() {
        return assigneeUserId;
    }

    public void setAssigneeUserId(BigDecimal assigneeUserId) {
        this.assigneeUserId = assigneeUserId;
    }

    public BigDecimal getAssigneeGroupId() {
        return assigneeGroupId;
    }

    public void setAssigneeGroupId(BigDecimal assigneeGroupId) {
        this.assigneeGroupId = assigneeGroupId;
    }

    public String getNextTaskLabel() {
        return nextTaskLabel;
    }

    public void setNextTaskLabel(String nextTaskLabel) {
        this.nextTaskLabel = nextTaskLabel;
    }

    public String getNextTaskHint() {
        return nextTaskHint;
    }

    public void setNextTaskHint(String nextTaskHint) {
        this.nextTaskHint = nextTaskHint;
    }

    public Timestamp getTaskDate() {
        return taskDate;
    }

    public void setTaskDate(Timestamp taskDate) {
        this.taskDate = taskDate;
    }

    public String getTaskUser() {
        return taskUser;
    }

    public void setTaskUser(String taskUser) {
        this.taskUser = taskUser;
    }

    public String getTaskUsername() {
        return taskUsername;
    }

    public void setTaskUsername(String taskUsername) {
        this.taskUsername = taskUsername;
    }

    public void setDevice(Device device) {
        if (device != null) {
            this.deviceId = device.getId();
            this.deviceLabel = device.getLabel();
        }
    }

    public String getDeviceId() {
        return deviceId;
    }

    public void setDeviceId(String deviceId) {
        this.deviceId = deviceId;
    }

    public String getDeviceLabel() {
        return deviceLabel;
    }

    public void setDeviceLabel(String deviceLabel) {
        this.deviceLabel = deviceLabel;
    }
}
