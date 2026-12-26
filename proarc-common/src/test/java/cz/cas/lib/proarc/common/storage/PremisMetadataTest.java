package cz.cas.lib.proarc.common.storage;

import com.yourmediashelf.fedora.foxml.DatastreamVersionType;
import cz.cas.lib.proarc.common.process.export.mets.Const;
import cz.cas.lib.proarc.common.process.export.mets.FileMD5Info;
import cz.cas.lib.proarc.common.process.export.mets.MetsExportException;
import cz.cas.lib.proarc.common.process.export.mets.MetsUtils;
import cz.cas.lib.proarc.common.software.SoftwareRepository;
import cz.cas.lib.proarc.common.software.SoftwareUtils;
import cz.cas.lib.proarc.mets.AmdSecType;
import cz.cas.lib.proarc.mets.FileType;
import cz.cas.lib.proarc.mets.Mets;
import cz.cas.lib.proarc.mets.MetsType;
import cz.cas.lib.proarc.premis.PremisUtils;
import java.io.StringReader;
import java.util.HashMap;
import java.util.Map;
import javax.xml.datatype.DatatypeFactory;
import javax.xml.parsers.DocumentBuilderFactory;
import org.junit.jupiter.api.Test;
import org.w3c.dom.Document;
import org.xml.sax.InputSource;

import static org.junit.jupiter.api.Assertions.*;

class PremisMetadataTest {

    private static final String RAW_DATE = "2020-01-02T03:04:05Z";
    private static final String JP2_DATE = "2020-02-03T04:05:06Z";

    @Test
    void readsActualSizeAndDigestWhenDatastreamMetadataIsIncomplete() throws Exception {
        ProArcObject object = new LocalStorage().create();
        XmlStreamEditor editor = object.getEditor(FoxmlUtils.managedProfile("RAW", "image/tiff", "RAW"));
        editor.write(new byte[] {97, 98, 99}, 0, "test");
        DatastreamVersionType version = new DatastreamVersionType();
        version.setMIMETYPE("image/tiff");
        version.setSIZE(0L);
        version.setCREATED(DatatypeFactory.newInstance().newXMLGregorianCalendar(RAW_DATE));
        FileMD5Info file = PremisEditor.readFileInfo(object, "RAW", version);
        assertEquals(3L, file.getSize());
        assertEquals("900150983cd24fb0d6963f7d28e17f72", file.getMd5());
        assertEquals(RAW_DATE, file.getCreated().toXMLFormat());
    }

    @Test
    void fillsDatesAndTechnicalMetadataPerStreamAndIsIdempotent() throws Exception {
        String xml = combine(template("objectDeletionTif"), template("objectPreservationArchival"),
                template("eventDigitalization"), template("eventCreation"));
        Map<String, FileMD5Info> files = Map.of(Const.RAW_GRP_ID, file(123, "abc", RAW_DATE),
                Const.MC_GRP_ID, file(456, "def", JP2_DATE));
        Mets filled = PremisMetadata.fill(xml, files, Map.of("uuid", "info:fedora/uuid:page", "proarcVersion", "5",
                "filenameTif", "page.tif", "filenameNdkArchival", "page.jp2"));
        String result = MetsUtils.toXml(filled, true);
        Document doc = parse(result);
        assertEquals(2, doc.getElementsByTagNameNS(PremisUtils.NS, "size").getLength());
        assertEquals("123", value(doc, "size", 0));
        assertEquals("456", value(doc, "size", 1));
        assertEquals("abc", value(doc, "messageDigest", 0));
        assertEquals("def", value(doc, "messageDigest", 1));
        assertEquals(RAW_DATE, value(doc, "eventDateTime", 0));
        assertEquals(JP2_DATE, value(doc, "eventDateTime", 1));
        assertEquals(RAW_DATE, value(doc, "dateCreatedByApplication", 0));
        assertEquals(JP2_DATE, value(doc, "dateCreatedByApplication", 1));
        assertFalse(result.contains("${{"));
        assertEquals(result, MetsUtils.toXml(PremisMetadata.fill(result, files, Map.of()), true));
    }

    @Test
    void keepsExplicitDatesAndDoesNotMatchFilesByMimeType() throws Exception {
        String xml = combine(template("objectDeletionTif"), template("objectPreservationSource"),
                template("eventDigitalization").replace("${{date}}", "1999-01-01"));
        Mets filled = PremisMetadata.fill(xml, Map.of(Const.RAW_GRP_ID, file(1, "raw", RAW_DATE),
                "SOURCE", file(2, "source", JP2_DATE)), Map.of("uuid", "uuid:page"));
        Document doc = parse(MetsUtils.toXml(filled, true));
        assertEquals("1", value(doc, "size", 0));
        assertEquals("2", value(doc, "size", 1));
        assertEquals("1999-01-01", value(doc, "eventDateTime", 0));
    }

    @Test
    void repairsDuplicateSizesAndPreservesOtherFixityAlgorithms() throws Exception {
        String xml = template("objectPreservationArchival")
                .replace("<premis:size>${{sizeNdkArchival}}</premis:size>", "<premis:size>0</premis:size><premis:size>0</premis:size>")
                .replace("<premis:messageDigestAlgorithm>MD5</premis:messageDigestAlgorithm>",
                        "<premis:messageDigestAlgorithm>SHA-256</premis:messageDigestAlgorithm><premis:messageDigest>original</premis:messageDigest>");
        Document doc = parse(MetsUtils.toXml(PremisMetadata.fill(xml,
                Map.of(Const.MC_GRP_ID, file(42, "new", JP2_DATE)), Map.of()), true));
        assertEquals(1, doc.getElementsByTagNameNS(PremisUtils.NS, "size").getLength());
        assertEquals("42", value(doc, "size", 0));
        assertEquals("original", value(doc, "messageDigest", 0));
        assertEquals("new", value(doc, "messageDigest", 1));
    }

    @Test
    void failsForUnresolvedDatesInsteadOfWritingTemplateToPremis() throws Exception {
        assertThrows(MetsExportException.class, () -> PremisMetadata.fill(
                template("eventDigitalization"), Map.of(), Map.of()));
    }

    @Test
    void linksCustomIdsAndMultipleEventsToFilesWithoutDuplicates() throws Exception {
        Mets mets = PremisMetadata.fill(combine(template("objectDeletionTif"), template("eventDigitalization"),
                template("eventDeletion")), Map.of(Const.RAW_GRP_ID, file(123, "abc", RAW_DATE)), Map.of("uuid", "uuid:page"));
        AmdSecType amd = mets.getAmdSec().get(0);
        amd.getTechMD().get(0).setID("MY_TIFF");
        amd.getDigiprovMD().get(0).setID("MY_CAPTURE");
        amd.getDigiprovMD().get(1).setID("MY_DELETION");
        MetsType.FileSec.FileGrp group = new MetsType.FileSec.FileGrp();
        FileType file = new FileType();
        file.setID("file_1");
        group.getFile().add(file);
        HashMap<String, MetsType.FileSec.FileGrp> groups = new HashMap<>();
        groups.put(Const.RAW_GRP_ID, group);
        PremisMetadata.linkFiles(amd, groups);
        PremisMetadata.linkFiles(amd, groups);
        assertEquals(3, file.getADMID().size());
        assertSame(amd.getTechMD().get(0), file.getADMID().get(0));
        MetsType.FileSec fileSec = new MetsType.FileSec();
        fileSec.getFileGrp().add(group);
        mets.setFileSec(fileSec);
        String xml = MetsUtils.toXml(mets, true);
        assertTrue(xml.contains("ADMID=\"MY_TIFF MY_CAPTURE MY_DELETION\""), xml);
    }

    @Test
    void linksArchivalImageAndAltoIndependentlyOfSectionOrder() throws Exception {
        Mets mets = PremisMetadata.fill(combine(template("objectPreservationAlto"), template("objectPreservationArchival"),
                template("eventCreation"), template("eventXmlCreation")),
                Map.of(Const.MC_GRP_ID, file(1, "jp2", JP2_DATE), Const.ALTO_GRP_ID, file(2, "alto", RAW_DATE)),
                Map.of("uuid", "uuid:page"));
        AmdSecType amd = mets.getAmdSec().get(0);
        MetsType.FileSec.FileGrp archival = new MetsType.FileSec.FileGrp();
        MetsType.FileSec.FileGrp alto = new MetsType.FileSec.FileGrp();
        archival.getFile().add(new FileType());
        alto.getFile().add(new FileType());
        PremisMetadata.linkFiles(amd, Map.of(Const.MC_GRP_ID, archival, Const.ALTO_GRP_ID, alto));
        assertEquals(java.util.List.of(amd.getTechMD().get(1), amd.getDigiprovMD().get(0)), archival.getFile().get(0).getADMID());
        assertEquals(java.util.List.of(amd.getTechMD().get(0), amd.getDigiprovMD().get(1)), alto.getFile().get(0).getADMID());
        assertNotNull(amd.getTechMD().get(0).getID());
        assertNotEquals(amd.getTechMD().get(0).getID(), amd.getTechMD().get(1).getID());
    }

    @Test
    void postprocessingDateUsesOutcomeEvenWhenSourceIsListedFirst() throws Exception {
        Document template = parse(template("eventPostprocessing"));
        org.w3c.dom.NodeList links = template.getElementsByTagNameNS(PremisUtils.NS, "linkingObjectIdentifier");
        links.item(0).getParentNode().insertBefore(links.item(1), links.item(0));
        javax.xml.transform.Transformer transformer = javax.xml.transform.TransformerFactory.newInstance().newTransformer();
        java.io.StringWriter writer = new java.io.StringWriter();
        transformer.transform(new javax.xml.transform.dom.DOMSource(template), new javax.xml.transform.stream.StreamResult(writer));
        Mets filled = PremisMetadata.fill(writer.toString(), Map.of(Const.RAW_GRP_ID, file(2, "raw", JP2_DATE),
                "SOURCE", file(1, "source", RAW_DATE)), Map.of("uuid", "uuid:page"));
        assertEquals(JP2_DATE, value(parse(MetsUtils.toXml(filled, true)), "eventDateTime", 0));
    }

    @Test
    void agentNameIsEscapedAndPostprocessingUsesDistinctObjects() throws Exception {
        String agent = SoftwareUtils.createDefaultDescription(SoftwareRepository.METAMODEL_AGENT_ID, "default", "LIMB & <scanner>");
        Document doc = parse(agent);
        assertEquals("LIMB & <scanner>", value(doc, "agentName", 0));
        assertEquals("LIMB & <scanner>", value(doc, "agentIdentifierValue", 0));
        String postprocessing = template("eventPostprocessing");
        doc = parse(postprocessing);
        assertEquals("derivation", value(doc, "eventType", 0));
        assertEquals("derivation/POSTPROCESSING_creation", value(doc, "eventDetail", 0));
        assertEquals("${{uuid}}/RAW", value(doc, "linkingObjectIdentifierValue", 0));
        assertEquals("${{uuid}}/SOURCE", value(doc, "linkingObjectIdentifierValue", 1));
    }

    private static FileMD5Info file(long size, String digest, String date) throws Exception {
        FileMD5Info file = new FileMD5Info(digest, size);
        file.setCreated(DatatypeFactory.newInstance().newXMLGregorianCalendar(date));
        file.setMimeType("image/tiff");
        return file;
    }

    private static String template(String type) throws Exception {
        return SoftwareUtils.createDefaultDescription(type.startsWith("object")
                ? SoftwareRepository.METAMODEL_OBJECT_ID : SoftwareRepository.METAMODEL_EVENT_ID, type);
    }

    private static String combine(String... templates) {
        StringBuilder xml = new StringBuilder("<mets:mets xmlns:mets=\"http://www.loc.gov/METS/\" xmlns:premis=\"info:lc/xmlns/premis-v2\"><mets:amdSec>");
        for (String template : templates) {
            xml.append(template, template.indexOf("<mets:amdSec>") + "<mets:amdSec>".length(), template.indexOf("</mets:amdSec>"));
        }
        return xml.append("</mets:amdSec></mets:mets>").toString();
    }

    private static Document parse(String xml) throws Exception {
        DocumentBuilderFactory factory = DocumentBuilderFactory.newInstance();
        factory.setNamespaceAware(true);
        return factory.newDocumentBuilder().parse(new InputSource(new StringReader(xml)));
    }

    private static String value(Document doc, String name, int index) {
        return doc.getElementsByTagNameNS(PremisUtils.NS, name).item(index).getTextContent();
    }
}
