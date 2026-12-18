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
package cz.cas.lib.proarc.common.dao.empiredb;

import cz.cas.lib.proarc.common.dao.ConcurrentModificationException;
import cz.cas.lib.proarc.common.dao.WorkflowJobDao;
import cz.cas.lib.proarc.common.dao.empiredb.ProarcDatabase.WorkflowJobTable;
import cz.cas.lib.proarc.common.workflow.model.Job;
import cz.cas.lib.proarc.common.workflow.model.JobFilter;
import cz.cas.lib.proarc.common.workflow.model.JobView;
import cz.cas.lib.proarc.common.workflow.model.Task;
import cz.cas.lib.proarc.common.workflow.model.WorkflowLabel;
import java.math.BigDecimal;
import java.sql.Connection;
import java.sql.PreparedStatement;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.sql.Timestamp;
import java.util.Objects;
import org.apache.empire.data.bean.BeanResult;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.Comparator;
import java.util.HashMap;
import java.util.Iterator;
import java.util.List;
import java.util.Map;
import org.apache.empire.db.DBColumnExpr;
import org.apache.empire.db.DBCommand;
import org.apache.empire.db.DBJoinType;
import org.apache.empire.db.DBQuery;
import org.apache.empire.db.DBQueryColumn;
import org.apache.empire.db.DBReader;
import org.apache.empire.db.DBRecord;
import org.apache.empire.db.DBRecordData;
import org.apache.empire.db.DBTableColumn;
import org.apache.empire.db.exceptions.RecordNotFoundException;
import org.apache.empire.db.exceptions.RecordUpdateInvalidException;
import org.apache.empire.db.expr.order.DBOrderByExpr;

/**
 *
 * @author Jan Pokorsky
 */
public class EmpireWorkflowJobDao extends EmpireDao implements WorkflowJobDao {

    private static final String SCAN_TASK_PATTERN = "task.scan%";
    private static final String SCANNER_PARAM_PATTERN = "param.scan%.scanner%";

    private final WorkflowJobTable tableJob;

    public EmpireWorkflowJobDao(ProarcDatabase db) {
        super(db);
        tableJob = db.tableWorkflowJob;
    }

    @Override
    public Job create() {
        return new Job();
    }

    @Override
    public List<Job> findByGroupId(BigDecimal groupId) {
        Objects.requireNonNull(groupId, "groupId");
        BeanResult<Job> beans = new BeanResult<>(Job.class, tableJob);
        beans.getCommand().where(tableJob.groupId.is(groupId));
        beans.getCommand().orderBy(tableJob.id);
        beans.fetch(getConnection());
        return Collections.unmodifiableList(beans);
    }

    @Override
    public Job assignGroup(BigDecimal jobId, BigDecimal groupId, Timestamp timestamp) {
        Objects.requireNonNull(jobId, "jobId");
        Objects.requireNonNull(timestamp, "timestamp");
        DBRecord record = new DBRecord();
        try {
            record.read(tableJob, jobId, getConnection());
            record.setValue(tableJob.groupId, groupId);
            record.setModified(tableJob.groupId, true);
            record.setValue(tableJob.timestamp, timestamp);
            try {
                record.update(getConnection());
            } catch (RecordUpdateInvalidException ex) {
                throw new ConcurrentModificationException(ex);
            }
            Job job = new Job();
            record.setBeanProperties(job);
            return job;
        } finally {
            record.close();
        }
    }

    @Override
    public List<Job> findByMilestoneId(BigDecimal milestoneId) {
        Objects.requireNonNull(milestoneId, "milestoneId");
        BeanResult<Job> beans = new BeanResult<>(Job.class, tableJob);
        beans.getCommand().where(tableJob.milestoneId.is(milestoneId));
        beans.getCommand().orderBy(tableJob.id);
        beans.fetch(getConnection());
        return Collections.unmodifiableList(beans);
    }

    @Override
    public Job assignMilestone(BigDecimal jobId, BigDecimal milestoneId, Timestamp timestamp) {
        Objects.requireNonNull(jobId, "jobId");
        Objects.requireNonNull(timestamp, "timestamp");
        DBRecord record = new DBRecord();
        try {
            record.read(tableJob, jobId, getConnection());
            record.setValue(tableJob.milestoneId, milestoneId);
            record.setModified(tableJob.milestoneId, true);
            record.setValue(tableJob.timestamp, timestamp);
            try {
                record.update(getConnection());
            } catch (RecordUpdateInvalidException ex) {
                throw new ConcurrentModificationException(ex);
            }
            Job job = new Job();
            record.setBeanProperties(job);
            return job;
        } finally {
            record.close();
        }
    }

    @Override
    public void update(Job job) throws ConcurrentModificationException {
        Connection c = getConnection();
        DBRecord r = new DBRecord();
        if (job.getId() == null) {
            r.create(tableJob);
        } else {
            r.read(tableJob, job.getId(), c);
        }
        // Existing clients edit job fields without sending groupId or milestoneId.
        // Ordinary edits must preserve these assignments.
        if (job.getId() == null) {
            r.setRecordValues(job);
        } else {
            r.setRecordValues(job, Arrays.asList(tableJob.groupId, tableJob.milestoneId));
        }
        try {
            // this column is "always changed", because we need update timestamp of job (optimistic transactions on materials)
            r.setModified(tableJob.label, true);
            r.update(c);
        } catch (RecordUpdateInvalidException ex) {
            throw new ConcurrentModificationException(ex);
        }
        r.setBeanProperties(job);
    }

    @Override
    public Job find(BigDecimal id) {
        DBRecord record = new DBRecord();
        try {
            record.read(tableJob, id, getConnection());
            Job job = new Job();
            record.setBeanProperties(job);
            return job;
        } catch (RecordNotFoundException ex) {
            return null;
        } finally {
            record.close();
        }
    }

    @Override
    public List<JobView> view(JobFilter filter) {
        DBCommand cmd = db.createCommand();
        cmd.select(tableJob.getColumns());
        var groups = db.tableWorkflowUserGroup;
        var milestones = db.tableWorkflowMilestone;
        cmd.select(groups.label.as("group_Label"), milestones.label.as("milestone_Label"));
        cmd.join(tableJob.groupId, groups.id, DBJoinType.LEFT);
        cmd.join(tableJob.milestoneId, milestones.id, DBJoinType.LEFT);
        //cmd.select(db.tableUser.username);
        final ProarcDatabase.WorkflowPhysicalDocTable tpd = db.tableWorkflowPhysicalDoc;
        cmd.select(tpd.barcode, tpd.detail, tpd.field001, tpd.issue, tpd.sigla, tpd.signature, tpd.volume, tpd.year, tpd.edition);
        //cmd.join(tableJob.ownerId, db.tableUser.id, DBJoinType.LEFT);

        DBCommand pmatCmd = db.createCommand();
        final DBColumnExpr pmatMaterialId = db.tableWorkflowMaterial.id.min().as(db.tableWorkflowMaterial.id);
        pmatCmd.select(pmatMaterialId);
        pmatCmd.select(db.tableWorkflowTask.jobId);
        pmatCmd.join(db.tableWorkflowMaterial.id, db.tableWorkflowMaterialInTask.materialId);
        pmatCmd.join(db.tableWorkflowTask.id, db.tableWorkflowMaterialInTask.taskId);
        pmatCmd.where(db.tableWorkflowMaterial.type.is("PHYSICAL_DOCUMENT"));
        pmatCmd.groupBy(db.tableWorkflowTask.jobId);
        DBQuery pmatQuery = new DBQuery(pmatCmd);

        DBQueryColumn wmId = pmatQuery.findQueryColumn(pmatMaterialId);
        DBQueryColumn wjId = pmatQuery.findQueryColumn(db.tableWorkflowTask.jobId);
        cmd.join(tableJob.id, wjId, DBJoinType.LEFT);
        // empire db reverse the joint type so that is why RIGHT instead of LEFT
        cmd.join(tpd.materialId, wmId, DBJoinType.RIGHT);

        final ProarcDatabase.WorkflowDigObjTable tdo = db.tableWorkflowDigObj;
        cmd.select(tdo.pid);

        DBCommand digObjCmd = db.createCommand();
        final DBColumnExpr digObjMaterialId = db.tableWorkflowMaterial.id.min().as(db.tableWorkflowMaterial.id);
        digObjCmd.select(digObjMaterialId);
        digObjCmd.select(db.tableWorkflowTask.jobId);
        digObjCmd.join(db.tableWorkflowMaterial.id, db.tableWorkflowMaterialInTask.materialId);
        digObjCmd.join(db.tableWorkflowTask.id, db.tableWorkflowMaterialInTask.taskId);
        digObjCmd.where(db.tableWorkflowMaterial.type.is("DIGITAL_OBJECT"));
        digObjCmd.groupBy(db.tableWorkflowTask.jobId);
        DBQuery digObjQuery = new DBQuery(digObjCmd);

        DBQueryColumn doId = digObjQuery.findQueryColumn(digObjMaterialId);
        DBQueryColumn djId = digObjQuery.findQueryColumn(db.tableWorkflowTask.jobId);
        cmd.join(tableJob.id, djId, DBJoinType.LEFT);
        cmd.join(tdo.materialId, doId, DBJoinType.RIGHT);

        final ProarcDatabase.WorkflowFolderTable twfR = db.tableWorkflowFolder;
        final DBColumnExpr rawPath = twfR.path.as("raw_Path");
        cmd.select(rawPath);

        DBCommand rawCmd = db.createCommand();
        final DBColumnExpr rawMaterialId = db.tableWorkflowMaterial.id.min().as(db.tableWorkflowMaterial.id);
        rawCmd.select(rawMaterialId);
        rawCmd.select(db.tableWorkflowTask.jobId);
        rawCmd.join(db.tableWorkflowMaterial.id, db.tableWorkflowMaterialInTask.materialId);
        rawCmd.join(db.tableWorkflowTask.id, db.tableWorkflowMaterialInTask.taskId);
        rawCmd.where(db.tableWorkflowMaterial.name.is("material.folder.rawScan"));
        rawCmd.groupBy(db.tableWorkflowTask.jobId);
        DBQuery rawQuery = new DBQuery(rawCmd);

        DBQueryColumn rawId = rawQuery.findQueryColumn(rawMaterialId);
        DBQueryColumn rawjId = rawQuery.findQueryColumn(db.tableWorkflowTask.jobId);
        cmd.join(tableJob.id, rawjId, DBJoinType.LEFT);
        cmd.join(twfR.materialId, rawId, DBJoinType.RIGHT);


        final ProarcDatabase.WorkflowTaskTable twTt = db.tableWorkflowTask;
        final DBColumnExpr taskName = twTt.typeRef.as("task_Name");
        final DBColumnExpr taskDate = twTt.timestamp.as("task_Date");
        final DBColumnExpr taskUserId = twTt.ownerId.as("task_User");
        cmd.select(taskName, taskDate, taskUserId);
        DBCommand taskCmd = db.createCommand();
        final DBColumnExpr taskExpression = db.tableWorkflowTask.id.max().as(db.tableWorkflowTask.id);
        taskCmd.select(taskExpression);
        taskCmd.select(db.tableWorkflowTask.jobId);
//        taskCmd.join(db.tableWorkflowTask.jobId, db.tableWorkflowJob.id);
        taskCmd.where(db.tableWorkflowTask.state.is("FINISHED"));
        taskCmd.groupBy(db.tableWorkflowTask.jobId);
        DBQuery taskQuery = new DBQuery(taskCmd);
        DBQueryColumn taskJobId = taskQuery.findQueryColumn(db.tableWorkflowTask.jobId);
        DBQueryColumn taskId = taskQuery.findQueryColumn(taskExpression);
        cmd.join(tableJob.id, taskJobId, DBJoinType.LEFT);
        cmd.join(twTt.id, taskId, DBJoinType.RIGHT);


        final ProarcDatabase.UserTable tUsers = db.tableUser;
        final DBColumnExpr taskUserName = tUsers.username.as("task_Username");
        cmd.select(taskUserName);
        cmd.join(taskUserId, db.tableUser.id, DBJoinType.LEFT);

        if (filter.getIds() != null) {
            EmpireUtils.addWhereIsIn(cmd, tableJob.id, filter.getIds());
        } else {
            EmpireUtils.addWhereIs(cmd, tableJob.id, filter.getId());
        }
        EmpireUtils.addWhereLikeIgnoreCase(cmd, tableJob.label, filter.getLabel());
        EmpireUtils.addWhereLikeIgnoreCase(cmd, tableJob.financed, filter.getFinanced());
        EmpireUtils.addWhereLike(cmd, tpd.barcode, filter.getMaterialBarcode());
        EmpireUtils.addWhereLike(cmd, tpd.detail, filter.getMaterialDetail());
        EmpireUtils.addWhereLike(cmd, tpd.field001, filter.getMaterialField001());
        EmpireUtils.addWhereLike(cmd, tpd.issue, filter.getMaterialIssue());
        EmpireUtils.addWhereLike(cmd, tpd.sigla, filter.getMaterialSigla());
        EmpireUtils.addWhereLikeIgnoreCase(cmd, tpd.signature, filter.getMaterialSignature());
        EmpireUtils.addWhereLike(cmd, tpd.volume, filter.getMaterialVolume());
        EmpireUtils.addWhereLike(cmd, tpd.year, filter.getMaterialYear());
        EmpireUtils.addWhereLike(cmd, tpd.edition, filter.getMaterialEdition());
        EmpireUtils.addWhereIs(cmd, tableJob.parentId, filter.getParentId());
        if (filter.isRootOnly()) {
            cmd.where(tableJob.parentId.is(null));
        }
        EmpireUtils.addWhereIs(cmd, tableJob.groupId, filter.getGroupId());
        EmpireUtils.addWhereIs(cmd, tableJob.milestoneId, filter.getMilestoneId());
        if (filter.getLabelId() != null) {
            var links = db.tableWorkflowJobLabel;
            cmd.join(tableJob.id, links.jobId);
            cmd.where(links.labelId.is(filter.getLabelId()));
        }
        EmpireUtils.addWhereIs(cmd, tableJob.profileName, filter.getProfileName());
        EmpireUtils.addWhereIs(cmd, tableJob.state, filter.getState() == null ? null : filter.getState().name());
        EmpireUtils.addWhereIs(cmd, tableJob.ownerId, filter.getUserId());
        EmpireUtils.addWhereIs(cmd, tableJob.priority, filter.getPriority());
        EmpireUtils.addWhereLike(cmd, tableJob.model, filter.getModel());
        EmpireUtils.addWhereLike(cmd, taskName, filter.getTaskName());
        EmpireUtils.addWhereDate(cmd, db.tableWorkflowJob.timestamp, filter.getTaskDate());
        EmpireUtils.addWhereIs(cmd, taskUserId, filter.getTaskUser());
        EmpireUtils.addWhereLike(cmd, rawPath, filter.getRawPath());
        EmpireUtils.addWhereLike(cmd, tdo.pid, filter.getPid());
        EmpireUtils.addWhereLike(cmd, tableJob.note, filter.getNote());

        EmpireUtils.addWhereDate(cmd, tableJob.created, filter.getCreated());
        EmpireUtils.addWhereDate(cmd, tableJob.timestamp, filter.getModified());

        String sortBy = filter.getSortBy();
        if ("groupId".equals(sortBy) || "-groupId".equals(sortBy)) {
            cmd.orderBy(groups.label, sortBy.startsWith("-"));
        } else if ("milestoneId".equals(sortBy) || "-milestoneId".equals(sortBy)) {
            cmd.orderBy(milestones.label, sortBy.startsWith("-"));
        } else {
            addOrderBy(cmd, sortBy, tableJob.timestamp, true);
        }
        if (cmd.getOrderBy().stream().noneMatch(order -> tableJob.id.equals(order.getColumnExpr()))) {
            cmd.orderBy(tableJob.id);
        }

        ArrayList<JobView> viewItems = new ArrayList<JobView>(filter.getMaxCount());
        DBReader reader = new DBReader();
        try {
            reader.open(cmd, getConnection());
            if (!reader.skipRows(filter.getOffset())) {
                return Collections.emptyList();
            }
            for (Iterator<DBRecordData> it = reader.iterator(filter.getMaxCount()); it.hasNext();) {
                DBRecordData rec = it.next();
                JobView view = new JobView();
                rec.setBeanProperties(view);
                viewItems.add(view);
            }
        } finally {
            reader.close();
        }
        populateNextTasks(viewItems);
        populateLabels(viewItems);
        return viewItems;
    }

    private void populateLabels(List<JobView> jobs) {
        if (jobs.isEmpty()) {
            return;
        }
        Map<BigDecimal, List<JobView>> byId = new HashMap<>();
        for (JobView job : jobs) {
            byId.computeIfAbsent(job.getId(), id -> new ArrayList<>()).add(job);
        }
        var links = db.tableWorkflowJobLabel;
        var labels = db.tableWorkflowLabel;
        DBCommand cmd = db.createCommand();
        cmd.select(links.jobId);
        cmd.select(labels.getColumns());
        cmd.join(links.labelId, labels.id);
        cmd.where(links.jobId.in(byId.keySet()));
        cmd.orderBy(labels.label, labels.id);
        DBReader reader = new DBReader();
        try {
            reader.open(cmd, getConnection());
            for (Iterator<DBRecordData> it = reader.iterator(Integer.MAX_VALUE); it.hasNext();) {
                WorkflowLabel label = new WorkflowLabel();
                DBRecordData record = it.next();
                record.setBeanProperties(label);
                for (JobView job : byId.get(record.getDecimal(links.jobId))) {
                    job.getLabelIds().add(label.getId());
                    job.getLabels().add(label);
                }
            }
        } finally {
            reader.close();
        }
    }

    /** Resolve the next task for the entire result page in one query. */
    private void populateNextTasks(List<JobView> jobs) {
        if (jobs.isEmpty()) {
            return;
        }
        ProarcDatabase.WorkflowTaskTable tasks = db.tableWorkflowTask;
        DBCommand cmd = db.createCommand();
        cmd.select(tasks.id, tasks.jobId, tasks.typeRef, tasks.state, tasks.order,
                tasks.assigneeUserId, tasks.assigneeGroupId);
        cmd.where(tasks.jobId.in(jobs.stream().map(JobView::getId).toList()));
        cmd.where(tasks.state.in(Task.State.STARTED.name(), Task.State.READY.name()));
        Comparator<Task> order = Comparator
                .comparingInt((Task task) -> task.getState() == Task.State.STARTED ? 0 : 1)
                .thenComparing(Task::getOrder, Comparator.nullsLast(Comparator.naturalOrder()))
                .thenComparing(Task::getId);
        Map<BigDecimal, Task> nextTasks = new HashMap<>();
        DBReader reader = new DBReader();
        try {
            reader.open(cmd, getConnection());
            for (Iterator<DBRecordData> it = reader.iterator(Integer.MAX_VALUE); it.hasNext();) {
                Task task = new Task();
                it.next().setBeanProperties(task);
                nextTasks.merge(task.getJobId(), task,
                        (first, second) -> order.compare(first, second) <= 0 ? first : second);
            }
        } finally {
            reader.close();
        }
        for (JobView job : jobs) {
            Task next = nextTasks.get(job.getId());
            if (next != null) {
                job.setNextTaskId(next.getTypeRef());
                job.setNextTaskRecordId(next.getId());
                job.setAssigneeUserId(next.getAssigneeUserId());
                job.setAssigneeGroupId(next.getAssigneeGroupId());
            }
        }
    }

    @Override
    public String getDevice(BigDecimal jobId) {
        String device = "";
        String sql = "select p1.value_string as device "
                + "from proarc_wf_job j1 "
                + "join proarc_wf_task t1 on j1.id = t1.job_id "
                + "join proarc_wf_parameter p1 on t1.id = p1.task_id "
                + "where t1.type_ref like ? and p1.param_ref like ? and j1.id = ? "
                + "order by case when t1.type_ref = 'task.scan' then 0 else 1 end, t1.id";
        try (PreparedStatement scanner = getConnection().prepareStatement(sql)) {
            scanner.setString(1, SCAN_TASK_PATTERN);
            scanner.setString(2, SCANNER_PARAM_PATTERN);
            scanner.setBigDecimal(3, jobId);
            try (ResultSet resultSet = scanner.executeQuery()) {
                if (resultSet.next()) {
                    device = resultSet.getString("device");
                }
            }
        } catch (SQLException e) {
            e.printStackTrace();
        }
        return device;
    }

    @Override
    public List<BigDecimal> getJobIdFromDevice(String deviceId) {
        if (deviceId == null || deviceId.isEmpty()) {
            return Collections.emptyList();
        }
        List<BigDecimal> jobIds = new ArrayList<>();
        String sql = "select distinct j1.id as jobId "
                + "from proarc_wf_job j1 "
                + "join proarc_wf_task t1 on j1.id = t1.job_id "
                + "join proarc_wf_parameter p1 on t1.id = p1.task_id "
                + "where t1.type_ref like ? and p1.param_ref like ? and p1.value_string = ?";
        try (PreparedStatement scanner = getConnection().prepareStatement(sql)) {
            scanner.setString(1, SCAN_TASK_PATTERN);
            scanner.setString(2, SCANNER_PARAM_PATTERN);
            scanner.setString(3, deviceId);
            try (ResultSet resultSet = scanner.executeQuery()) {
                while (resultSet.next()) {
                    jobIds.add(resultSet.getBigDecimal("jobId"));
                }
            }
        } catch (SQLException e) {
            e.printStackTrace();
        }
        return jobIds;
    }

    @Override
    public void delete(BigDecimal jobId) {
        if (jobId == null) {
            throw new IllegalArgumentException("Unsupported missing jobId!");
        }
        Connection c = getConnection();
        DBCommand cmd = db.createCommand();
        cmd.where(db.tableNotification.jobId.is(jobId));
        db.executeDelete(db.tableNotification, cmd, c);
        cmd = db.createCommand();
        cmd.where(db.tableWorkflowConversation.jobId.is(jobId));
        db.executeDelete(db.tableWorkflowConversation, cmd, c);
        cmd = db.createCommand();
        cmd.where(db.tableWorkflowJobLabel.jobId.is(jobId));
        db.executeDelete(db.tableWorkflowJobLabel, cmd, c);
        cmd = db.createCommand();
        cmd.where(db.tableWorkflowJob.id.is(jobId));
        db.executeDelete(db.tableWorkflowJob, cmd, c);
    }

    private void addOrderBy(DBCommand cmd,
                                  String columnBeanPropertyName, DBTableColumn defaultSortByColumn,
                                  boolean defaultDescending
    ) {
        DBColumnExpr[] selectExprList = cmd.getSelectExprList();
        List<? extends DBColumnExpr> selections = Arrays.asList(selectExprList);
        addOrderBy(cmd, selections, columnBeanPropertyName, defaultSortByColumn, defaultDescending);
    }

    private void addOrderBy(DBCommand cmd, List<? extends DBColumnExpr> selections,
                                   String columnBeanPropertyName, DBTableColumn defaultSortByColumn,
                                   boolean defaultDescending
    ) {
        DBColumnExpr sortByCol = EmpireUtils.findSelection(selections, columnBeanPropertyName);
        boolean descending;
        if (sortByCol != null) {
            descending = EmpireUtils.isDescendingSort(columnBeanPropertyName);
        } else if (defaultSortByColumn != null) {
            sortByCol = defaultSortByColumn;
            descending = defaultDescending;
        } else {
            return ;
        }
        if (db.tableWorkflowPhysicalDoc.volume.getBeanPropertyName().equals(sortByCol.getBeanPropertyName())) {
            cmd.orderBy(new DBOrderByExpr(db.tableWorkflowPhysicalDoc.volumeInt, descending), new DBOrderByExpr(sortByCol, descending));
        } else if (db.tableWorkflowPhysicalDoc.issue.getBeanPropertyName().equals(sortByCol.getBeanPropertyName())) {
            cmd.orderBy(new DBOrderByExpr(db.tableWorkflowPhysicalDoc.issueInt, descending), new DBOrderByExpr(sortByCol, descending));
        } else {
            cmd.orderBy(sortByCol, descending);
        }
    }
}
