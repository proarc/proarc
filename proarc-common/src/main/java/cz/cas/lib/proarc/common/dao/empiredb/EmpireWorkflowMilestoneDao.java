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

import cz.cas.lib.proarc.common.dao.WorkflowMilestoneDao;
import cz.cas.lib.proarc.common.workflow.model.WorkflowMilestone;
import cz.cas.lib.proarc.common.dao.ConcurrentModificationException;
import java.math.BigDecimal;
import java.sql.Timestamp;
import java.util.Collections;
import java.util.List;
import java.util.Objects;
import org.apache.empire.data.bean.BeanResult;
import org.apache.empire.db.DBCommand;
import org.apache.empire.db.DBRecord;
import org.apache.empire.db.exceptions.RecordNotFoundException;
import org.apache.empire.db.exceptions.RecordUpdateInvalidException;

public final class EmpireWorkflowMilestoneDao extends EmpireDao implements WorkflowMilestoneDao {

    private final ProarcDatabase.WorkflowMilestoneTable table;

    public EmpireWorkflowMilestoneDao(ProarcDatabase db) {
        super(db);
        table = db.tableWorkflowMilestone;
    }

    @Override
    public WorkflowMilestone create() {
        return new WorkflowMilestone();
    }

    @Override
    public void update(WorkflowMilestone milestone) {
        Objects.requireNonNull(milestone, "milestone");
        if (milestone.getLabel() == null || milestone.getLabel().isBlank()) {
            throw new IllegalArgumentException("A milestone is required.");
        }
        DBRecord record = new DBRecord();
        try {
            Timestamp created;
            if (milestone.getId() == null) {
                record.create(table);
                created = new Timestamp(System.currentTimeMillis());
                milestone.setTimestamp(created);
            } else {
                Objects.requireNonNull(milestone.getTimestamp(), "timestamp");
                record.read(table, milestone.getId(), getConnection());
                created = (Timestamp) record.getValue(table.created);
            }
            milestone.setCreated(created);
            record.setRecordValues(milestone);
            // setRecordValues skips the read-only optimistic lock column.
            record.setValue(table.timestamp, milestone.getTimestamp());
            record.setModified(table.label, true);
            try {
                record.update(getConnection());
            } catch (RecordUpdateInvalidException ex) {
                throw new ConcurrentModificationException(ex);
            }
            record.setBeanProperties(milestone);
        } finally {
            record.close();
        }
    }

    @Override
    public WorkflowMilestone find(BigDecimal id) {
        Objects.requireNonNull(id, "id");
        DBRecord record = new DBRecord();
        try {
            record.read(table, id, getConnection());
            WorkflowMilestone result = new WorkflowMilestone();
            record.setBeanProperties(result);
            return result;
        } catch (RecordNotFoundException ex) {
            return null;
        } finally {
            record.close();
        }
    }

    @Override
    public List<WorkflowMilestone> findAll() {
        BeanResult<WorkflowMilestone> beans = new BeanResult<>(WorkflowMilestone.class, table);
        beans.getCommand().orderBy(table.label, table.id);
        beans.fetch(getConnection());
        return Collections.unmodifiableList(beans);
    }

    @Override
    public void delete(BigDecimal id) {
        Objects.requireNonNull(id, "id");
        requireUnused(table.id, id, db.tableWorkflowJob.milestoneId,
                "Milestone is used by a workflow job and cannot be deleted.");
        DBCommand cmd = db.createCommand();
        cmd.where(table.id.is(id));
        db.executeDelete(table, cmd, getConnection());
    }
}
