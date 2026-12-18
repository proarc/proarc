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
package cz.cas.lib.proarc.common.dao.empiredb;

import cz.cas.lib.proarc.common.dao.WorkflowUserGroupDao;
import cz.cas.lib.proarc.common.workflow.model.WorkflowUserGroup;
import cz.cas.lib.proarc.common.dao.ConcurrentModificationException;
import java.math.BigDecimal;
import java.sql.Timestamp;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Objects;
import org.apache.empire.data.bean.BeanResult;
import org.apache.empire.db.DBCommand;
import org.apache.empire.db.DBReader;
import org.apache.empire.db.DBRecord;
import org.apache.empire.db.exceptions.RecordNotFoundException;
import org.apache.empire.db.exceptions.RecordUpdateInvalidException;

public final class EmpireWorkflowUserGroupDao extends EmpireDao implements WorkflowUserGroupDao {

    private final ProarcDatabase.WorkflowUserGroupTable table;

    public EmpireWorkflowUserGroupDao(ProarcDatabase db) {
        super(db);
        table = db.tableWorkflowUserGroup;
    }

    @Override
    public WorkflowUserGroup create() {
        return new WorkflowUserGroup();
    }

    @Override
    public void update(WorkflowUserGroup group) {
        Objects.requireNonNull(group, "group");
        if (group.getLabel() == null || group.getLabel().isBlank()) {
            throw new IllegalArgumentException("A label is required.");
        }
        DBRecord record = new DBRecord();
        try {
            Timestamp created;
            if (group.getId() == null) {
                record.create(table);
                created = new Timestamp(System.currentTimeMillis());
                group.setTimestamp(created);
            } else {
                Objects.requireNonNull(group.getTimestamp(), "timestamp");
                record.read(table, group.getId(), getConnection());
                created = (Timestamp) record.getValue(table.created);
            }
            group.setCreated(created);
            record.setRecordValues(group);
            // setRecordValues skips the read-only optimistic lock column.
            record.setValue(table.timestamp, group.getTimestamp());
            record.setModified(table.label, true);
            try {
                record.update(getConnection());
            } catch (RecordUpdateInvalidException ex) {
                throw new ConcurrentModificationException(ex);
            }
            record.setBeanProperties(group);
        } finally {
            record.close();
        }
    }

    @Override
    public WorkflowUserGroup find(BigDecimal id) {
        Objects.requireNonNull(id, "id");
        DBRecord record = new DBRecord();
        try {
            record.read(table, id, getConnection());
            WorkflowUserGroup result = new WorkflowUserGroup();
            record.setBeanProperties(result);
            return result;
        } catch (RecordNotFoundException ex) {
            return null;
        } finally {
            record.close();
        }
    }

    @Override
    public List<WorkflowUserGroup> findAll() {
        BeanResult<WorkflowUserGroup> beans = new BeanResult<>(WorkflowUserGroup.class, table);
        beans.getCommand().orderBy(table.label, table.id);
        beans.fetch(getConnection());
        return Collections.unmodifiableList(beans);
    }

    @Override
    public List<WorkflowUserGroup> findByUserId(Integer userId) {
        Objects.requireNonNull(userId, "userId");
        BeanResult<WorkflowUserGroup> beans = new BeanResult<>(WorkflowUserGroup.class, table);
        DBCommand cmd = beans.getCommand();
        cmd.join(table.id, db.tableWorkflowUserGroupMember.groupId);
        cmd.where(db.tableWorkflowUserGroupMember.userId.is(userId));
        cmd.orderBy(table.label, table.id);
        beans.fetch(getConnection());
        return Collections.unmodifiableList(beans);
    }

    @Override
    public List<Integer> findMemberIds(BigDecimal groupId) {
        Objects.requireNonNull(groupId, "groupId");
        DBCommand cmd = db.createCommand();
        cmd.select(db.tableWorkflowUserGroupMember.userId);
        cmd.where(db.tableWorkflowUserGroupMember.groupId.is(groupId));
        cmd.orderBy(db.tableWorkflowUserGroupMember.userId);
        List<Integer> ids = new ArrayList<>();
        DBReader reader = new DBReader();
        try {
            reader.open(cmd, getConnection());
            while (reader.moveNext()) {
                ids.add(reader.getInt(0));
            }
        } finally {
            reader.close();
        }
        return Collections.unmodifiableList(ids);
    }

    @Override
    public void addMember(BigDecimal groupId, Integer userId) {
        Objects.requireNonNull(groupId, "groupId");
        Objects.requireNonNull(userId, "userId");
        DBRecord record = new DBRecord();
        try {
            record.create(db.tableWorkflowUserGroupMember);
            record.setValue(db.tableWorkflowUserGroupMember.groupId, groupId);
            record.setValue(db.tableWorkflowUserGroupMember.userId, userId);
            record.update(getConnection());
        } finally {
            record.close();
        }
    }

    @Override
    public void removeMember(BigDecimal groupId, Integer userId) {
        Objects.requireNonNull(groupId, "groupId");
        Objects.requireNonNull(userId, "userId");
        DBCommand cmd = db.createCommand();
        cmd.where(db.tableWorkflowUserGroupMember.groupId.is(groupId));
        cmd.where(db.tableWorkflowUserGroupMember.userId.is(userId));
        db.executeDelete(db.tableWorkflowUserGroupMember, cmd, getConnection());
    }

    @Override
    public void delete(BigDecimal id) {
        Objects.requireNonNull(id, "id");
        requireUnused(table.id, id, db.tableWorkflowTask.assigneeGroupId,
                "Workflow group is used by a workflow task and cannot be deleted.");
        requireUnused(table.id, id, db.tableWorkflowJob.groupId,
                "Workflow group is used by a workflow job and cannot be deleted.");
        DBCommand cmd = db.createCommand();
        cmd.where(db.tableWorkflowUserGroupMember.groupId.is(id));
        db.executeDelete(db.tableWorkflowUserGroupMember, cmd, getConnection());
        cmd = db.createCommand();
        cmd.where(table.id.is(id));
        db.executeDelete(table, cmd, getConnection());
    }
}
