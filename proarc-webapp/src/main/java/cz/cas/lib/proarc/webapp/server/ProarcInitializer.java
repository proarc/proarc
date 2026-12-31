/*
 * Copyright (C) 2014 Jan Pokorsky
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
package cz.cas.lib.proarc.webapp.server;

import cz.cas.lib.proarc.authentication.Authenticators;
import cz.cas.lib.proarc.common.config.AppConfiguration;
import cz.cas.lib.proarc.common.config.AppConfigurationException;
import cz.cas.lib.proarc.common.config.AppConfigurationFactory;
import cz.cas.lib.proarc.common.dao.BatchUtils;
import cz.cas.lib.proarc.common.dao.DaoFactory;
import cz.cas.lib.proarc.common.dao.empiredb.EmpireConfiguration;
import cz.cas.lib.proarc.common.dao.empiredb.EmpireDaoFactory;
import cz.cas.lib.proarc.common.jobs.JobHandler;
import cz.cas.lib.proarc.common.info.StorageUsage;
import cz.cas.lib.proarc.common.notification.DiskNotificationMonitor;
import cz.cas.lib.proarc.common.object.DigitalObjectManager;
import cz.cas.lib.proarc.common.object.model.MetaModelRepository;
import cz.cas.lib.proarc.common.process.BatchManager;
import cz.cas.lib.proarc.common.process.InternalExternalDispatcher;
import cz.cas.lib.proarc.common.process.InternalExternalProcess;
import cz.cas.lib.proarc.common.process.export.ExportDispatcher;
import cz.cas.lib.proarc.common.process.export.ExportProcess;
import cz.cas.lib.proarc.common.process.imports.ImportDispatcher;
import cz.cas.lib.proarc.common.process.imports.ImportProcess;
import cz.cas.lib.proarc.common.sql.DbUtils;
import cz.cas.lib.proarc.common.storage.Storage;
import cz.cas.lib.proarc.common.storage.akubra.AkubraConfiguration;
import cz.cas.lib.proarc.common.storage.akubra.AkubraConfigurationFactory;
import cz.cas.lib.proarc.common.user.UserManager;
import cz.cas.lib.proarc.common.user.UserUtil;
import cz.cas.lib.proarc.common.workflow.WorkflowManager;
import cz.cas.lib.proarc.common.workflow.profile.WorkflowProfiles;
import java.io.File;
import java.io.IOException;
import java.util.Map;
import java.util.concurrent.Callable;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import java.util.logging.Level;
import java.util.logging.Logger;
import javax.naming.NamingException;
import javax.sql.DataSource;
import org.quartz.SchedulerException;

/**
 * Initializes the application.
 *
 * @author Jan Pokorsky
 */
public final class ProarcInitializer {

    private static final Logger LOG = Logger.getLogger(ProarcInitializer.class.getName());
    private static final ProarcInitializer INSTANCE = new ProarcInitializer();

    private final ExecutorService executor;
    private Future<Void> asyncTask;
    private DaoFactory daoFactory;
    private DiskNotificationMonitor diskNotificationMonitor;
    private boolean destroyed;

    public static ProarcInitializer getInstance() {
        return INSTANCE;
    }

    private ProarcInitializer() {
        executor = Executors.newSingleThreadExecutor();
    }

    /**
     * Passes when the initialization is done.
     */
    public void isReady() throws Exception {
        asyncTask.get(2, TimeUnit.MINUTES);
    }

    /**
     * Starts the initialization.
     *
     * @param env config params
     */
    public void start(Map<String, String> env) {
//        LOG.info("Starting " + AppConfiguration.FULL_VERSION);
        AppConfiguration config = initConfig(env);
        AkubraConfiguration akubraConfiguration = null;
        if (Storage.AKUBRA.equals(config.getTypeOfStorage())) {
            akubraConfiguration = initAkubraConfig(env, config);
        }
        initProarcModel(config);
        DataSource proarcSource = initProarcDb();
        initUsers(config, proarcSource, daoFactory);
        finishedExportingBatch(config, daoFactory);
        finishUploadingBatch(config, daoFactory);
        finishedInternalRunningBatch(config, daoFactory);
        initImport(config, daoFactory);
        initExport(config, akubraConfiguration, daoFactory);
        initInternal(config, akubraConfiguration, daoFactory);
        DigitalObjectManager.setDefault(new DigitalObjectManager(
                config, akubraConfiguration, BatchManager.getInstance(),
                MetaModelRepository.getInstance(), UserUtil.getDefaultManger()));
        Authenticators.setInstance(new Authenticators(config.getAuthenticators()));
        initWorkflow(config, daoFactory, UserUtil.getDefaultManger());
        initSchedulers(config);
        if (akubraConfiguration != null) {
            try {
                StorageUsage.getInstance().start(
                        new File(akubraConfiguration.getDatastreamStorePath()).toPath(),
                        new File(akubraConfiguration.getObjectStorePath()).toPath(),
                        config.getDefaultUsersHome().toPath());
            } catch (IOException ex) {
                throw new IllegalStateException(ex);
            }
        }
        asyncTask = executor.submit(new Callable<Void>() {

            @Override
            public Void call() throws Exception {
                asyncInitialization(config.getTypeOfStorage());
                synchronized (ProarcInitializer.this) {
                    if (destroyed) {
                        return null;
                    }
                    diskNotificationMonitor = new DiskNotificationMonitor(config.getServerUsageActualFile().toPath(),
                            config.getDiskNotificationThreshold(), UserUtil.getDefaultManger(),
                            WorkflowManager.getInstance().collaboration());
                    diskNotificationMonitor.start();
                }
                return null;
            }
        });
        executor.shutdown();
    }

    /**
     * Releases referenced resources.
     */
    public synchronized void destroy() {
        destroyed = true;
        if (diskNotificationMonitor != null) {
            diskNotificationMonitor.close();
            diskNotificationMonitor = null;
        }
        StorageUsage.getInstance().close();
//        LOG.info("Destroing " + AppConfiguration.FULL_VERSION);
//        HazelcastServerNode hazelcastServerNode = new HazelcastServerNode();
//        hazelcastServerNode.contextDestroyed(null);
        ImportDispatcher importDispatcher = ImportDispatcher.getDefault();
        importDispatcher.stop();
        ExportDispatcher exportDispatcher = ExportDispatcher.getDefault();
        exportDispatcher.stop();
        daoFactory = null;
    }

    /**
     * The asynchronous initialization. It helps to access the Fedora without
     * blocking the servlet context initialization in case
     * it runs in the same container.
     */
    private void asyncInitialization(Storage storage) {
        UserUtil.initDefaultAdmin();
    }

    /**
     * Creates configuration of the application. The lookup of default properties
     * searches servlet init parameters, system properties and system environment.
     **/
     private AkubraConfiguration initAkubraConfig(Map<String, String> env, AppConfiguration appConfiguration) {
         try {
             AkubraConfigurationFactory configFactory = AkubraConfigurationFactory.getInstance();
             AkubraConfiguration config = configFactory.create(env, appConfiguration.getConfigHome());
             configFactory.setDefaultInstance(config);
             config.copyConfigTemplate();
             return configFactory.defaultInstance(appConfiguration.getConfigHome());
         } catch (AppConfigurationException ex) {
             throw new IllegalStateException(ex);
         }
     }

    /**
     * Creates configuration of the application. The lookup of default properties
     * searches servlet init parameters, system properties and system environment.
     *
     * @param env servlet params
     * @return the configuration
     */
    private AppConfiguration initConfig(Map<String, String> env) {
        try {
            AppConfigurationFactory configFactory = AppConfigurationFactory.getInstance();
            AppConfiguration config = configFactory.create(env);
            configFactory.setDefaultInstance(config);

            config.copyConfigTemplate(config.getConfigHome());

            return configFactory.defaultInstance();
        } catch (AppConfigurationException ex) {
            throw new IllegalStateException(ex);
        }
    }

    private void initProarcModel(AppConfiguration config) {
        MetaModelRepository.setInstance(config.getPlugins());
    }

    private DataSource initProarcDb() {
        try {
            DataSource proarcSource = DbUtils.getProarcSource();
            daoFactory = new EmpireDaoFactory(EmpireConfiguration.postgres(proarcSource));
            daoFactory.init();
            return proarcSource;
        } catch (NamingException ex) {
            throw new IllegalStateException(ex);
        }
    }

    private void initUsers(AppConfiguration config, DataSource source, DaoFactory daoFactory) {
        try {
            UserManager manager = UserUtil.createUserManagerPostgressImpl(config, source, daoFactory);
            UserUtil.setDefaultManger(manager);
        } catch (IOException ex) {
            throw new IllegalStateException(ex);
        }
    }

    private void initImport(AppConfiguration config, DaoFactory daoFactory) {
        BatchManager.setInstance(config, daoFactory);
        BatchManager ibm = BatchManager.getInstance();
        ImportDispatcher importDispatcher = new ImportDispatcher();
        ImportDispatcher.setDefault(importDispatcher);
        importDispatcher.init();
        ImportProcess.resumeAll(ibm, importDispatcher, config);
    }

    private void initExport(AppConfiguration config, AkubraConfiguration akubraConfiguration, DaoFactory daoFactory) {
        BatchManager.setInstance(config, daoFactory);
        BatchManager ibm = BatchManager.getInstance();
        ExportDispatcher exportDispatcher = new ExportDispatcher();
        ExportDispatcher.setDefault(exportDispatcher);
        exportDispatcher.init();
        ExportProcess.resumeAll(ibm, exportDispatcher, config, akubraConfiguration);
    }

    private void initInternal(AppConfiguration config, AkubraConfiguration akubraConfiguration, DaoFactory daoFactory) {
        BatchManager.setInstance(config, daoFactory);
        BatchManager ibm = BatchManager.getInstance();
        InternalExternalDispatcher internalExternalDispatcher = new InternalExternalDispatcher();
        InternalExternalDispatcher.setDefault(internalExternalDispatcher);
        internalExternalDispatcher.init();
        InternalExternalProcess.resumeAll(ibm, internalExternalDispatcher, config, akubraConfiguration);
    }

    private void finishedExportingBatch(AppConfiguration config, DaoFactory daoFactory) {
        BatchManager.setInstance(config, daoFactory);
        BatchManager ibm = BatchManager.getInstance();
        BatchUtils.finishedExportingBatch(ibm, config);
    }

    private void finishUploadingBatch(AppConfiguration config, DaoFactory daoFactory) {
        BatchManager.setInstance(config, daoFactory);
        BatchManager ibm = BatchManager.getInstance();
        BatchUtils.finishedUploadingBatch(ibm, config);
    }

    private void finishedInternalRunningBatch(AppConfiguration config, DaoFactory daoFactory) {
        BatchManager.setInstance(config, daoFactory);
        BatchManager ibm = BatchManager.getInstance();
        BatchUtils.finishedInternalExternalRunningBatch(ibm, config);
    }

    private void initWorkflow(AppConfiguration config, DaoFactory daoFactory, UserManager users) {
        try {
            File workflowFile = config.getWorkflowConfiguration();
            WorkflowProfiles.copyDefaultFile(config.getWorkflowConfiguration());
            WorkflowProfiles.setInstance(new WorkflowProfiles(workflowFile));
            WorkflowManager.setInstance(new WorkflowManager(WorkflowProfiles.getInstance(), daoFactory, users, config));
        } catch (Exception ex) {
            throw new IllegalStateException("The workflow initialization failed!", ex);
        }
    }

    private void initSchedulers(AppConfiguration config) {
        try {
            JobHandler.getInstance().init(config);
        } catch (SchedulerException e) {
            LOG.log(Level.SEVERE,"Scheduler initializing failed");
            e.printStackTrace();
        }
    }

}
