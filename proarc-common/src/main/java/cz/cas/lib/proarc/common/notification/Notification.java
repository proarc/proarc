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
package cz.cas.lib.proarc.common.notification;

import com.fasterxml.jackson.annotation.JsonIgnore;
import java.math.BigDecimal;
import java.sql.Timestamp;

public class Notification {

    public enum State { UNREAD, READ }

    public enum Group { komentarWf, obecnyChat, system }

    private BigDecimal id;
    private Timestamp timestamp;
    private State state;
    private Group group;
    private String label;
    private BigDecimal jobId;
    private Integer userId;
    private BigDecimal conversationId;
    public BigDecimal getId() {
        return id;
    }

    public void setId(BigDecimal id) {
        this.id = id;
    }

    public Timestamp getTimestamp() {
        return timestamp;
    }

    public void setTimestamp(Timestamp timestamp) {
        this.timestamp = timestamp;
    }

    public State getState() {
        return state;
    }

    public void setState(State state) {
        this.state = state;
    }

    public String getLabel() {
        return label;
    }

    public Group getGroup() {
        return group;
    }

    public void setGroup(Group group) {
        this.group = group;
    }

    @JsonIgnore
    public String getGroupAsString() {
        return group == null ? null : group.name();
    }

    public void setGroupAsString(String group) {
        this.group = group == null ? null : Group.valueOf(group);
    }

    public void setLabel(String label) {
        this.label = label;
    }

    public BigDecimal getJobId() {
        return jobId;
    }

    public void setJobId(BigDecimal jobId) {
        this.jobId = jobId;
    }

    public Integer getUserId() {
        return userId;
    }

    public void setUserId(Integer userId) {
        this.userId = userId;
    }

    public BigDecimal getConversationId() {
        return conversationId;
    }

    public void setConversationId(BigDecimal conversationId) {
        this.conversationId = conversationId;
    }

    @JsonIgnore
    public String getStateAsString() {
        return state == null ? null : state.name();
    }

    public void setStateAsString(String state) {
        this.state = state == null ? null : State.valueOf(state);
    }
}
