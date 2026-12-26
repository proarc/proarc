package cz.cas.lib.proarc.common.storage;

import cz.cas.lib.proarc.common.process.export.mets.Const;
import cz.cas.lib.proarc.common.process.export.mets.FileMD5Info;
import cz.cas.lib.proarc.common.process.export.mets.MetsExportException;
import cz.cas.lib.proarc.common.process.export.mets.MetsUtils;
import cz.cas.lib.proarc.mets.AmdSecType;
import cz.cas.lib.proarc.mets.MdSecType;
import cz.cas.lib.proarc.mets.Mets;
import cz.cas.lib.proarc.mets.MetsConstants;
import cz.cas.lib.proarc.mets.MetsType;
import cz.cas.lib.proarc.premis.PremisUtils;
import java.io.StringReader;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import javax.xml.parsers.DocumentBuilderFactory;
import javax.xml.transform.dom.DOMSource;
import org.w3c.dom.Document;
import org.w3c.dom.Element;
import org.w3c.dom.Node;
import org.w3c.dom.NodeList;
import org.xml.sax.InputSource;

/** Resolves software templates using the file identified by each PREMIS object or event. */
public final class PremisMetadata {

    private PremisMetadata() {
    }

    public static Mets fill(String xml, Map<String, FileMD5Info> files, Map<String, String> values)
            throws MetsExportException {
        try {
            Document document = parse(xml);
            replace(document, values);
            for (Element object : descendants(document, "object")) {
                FileMD5Info file = fileFor(object, "objectIdentifierValue", files);
                if (file == null) {
                    continue;
                }
                for (Element characteristics : descendants(object, "objectCharacteristics")) {
                    setChild(characteristics, "size", Long.toString(file.getSize()), "format");
                    if (file.getMd5() != null && !file.getMd5().isBlank()) {
                        Element fixity = descendants(characteristics, "fixity").stream()
                                .filter(f -> "MD5".equalsIgnoreCase(text(f, "messageDigestAlgorithm")))
                                .findFirst().orElse(null);
                        if (fixity == null) {
                            fixity = document.createElementNS(PremisUtils.NS, "premis:fixity");
                            characteristics.insertBefore(fixity, child(characteristics, "size"));
                        }
                        setChild(fixity, "messageDigestAlgorithm", "MD5", "messageDigest");
                        setChild(fixity, "messageDigest", file.getMd5(), "messageDigestOriginator");
                    }
                }
                replaceDate(object, file);
            }
            for (Element event : descendants(document, "event")) {
                FileMD5Info file = fileFor(event, "linkingObjectIdentifierValue", files);
                if (file != null) {
                    replaceDate(event, file);
                }
            }
            // A template left in a date or size is not usable preservation metadata.
            for (String name : List.of("eventDateTime", "dateCreatedByApplication", "size")) {
                for (Element element : descendants(document, name)) {
                    if (element.getTextContent().contains("${{")) {
                        throw new IllegalArgumentException("Cannot resolve PREMIS " + name + ": " + element.getTextContent());
                    }
                }
            }
            return MetsUtils.unmarshalMets(new DOMSource(document));
        } catch (Exception ex) {
            throw new MetsExportException("Cannot fill PREMIS file metadata", false, ex);
        }
    }

    private static void replaceDate(Element owner, FileMD5Info file) {
        if (file.getCreated() != null) {
            // Explicit dates supplied by the user remain authoritative. CREATED is a stable fallback.
            String date = file.getCreated().toXMLFormat();
            replace(owner, Map.of("date", date, "timestamp", date, "proarcTimestamp", date));
        }
    }

    private static FileMD5Info fileFor(Element owner, String identifier, Map<String, FileMD5Info> files) {
        // A derivation can name its input before its output. Its date belongs to the output file.
        if ("linkingObjectIdentifierValue".equals(identifier)) {
            for (Element value : descendants(owner, identifier)) {
                Element link = (Element) value.getParentNode();
                if (descendants(link, "linkingObjectRole").stream().anyMatch(role -> "outcome".equals(role.getTextContent()))) {
                    return files.get(stream(value.getTextContent()));
                }
            }
        }
        for (Element value : descendants(owner, identifier)) {
            FileMD5Info file = files.get(stream(value.getTextContent()));
            if (file != null) {
                return file;
            }
        }
        return null;
    }

    private static String stream(String identifier) {
        identifier = identifier.trim();
        String id = identifier.substring(identifier.lastIndexOf('/') + 1);
        if ("RAW".equals(id)) {
            return Const.RAW_GRP_ID;
        }
        for (Map.Entry<String, List<String>> entry : Const.streamMapping.entrySet()) {
            if (entry.getValue().contains(id)) {
                return entry.getKey();
            }
        }
        return id;
    }

    private static Document parse(String xml) throws Exception {
        DocumentBuilderFactory factory = DocumentBuilderFactory.newInstance();
        factory.setNamespaceAware(true);
        factory.setFeature("http://apache.org/xml/features/disallow-doctype-decl", true);
        return factory.newDocumentBuilder().parse(new InputSource(new StringReader(xml)));
    }

    private static void replace(Node node, Map<String, String> values) {
        if (node.getNodeType() == Node.TEXT_NODE || node.getNodeType() == Node.CDATA_SECTION_NODE) {
            String text = node.getNodeValue();
            for (Map.Entry<String, String> value : values.entrySet()) {
                if (value.getValue() != null) {
                    text = text.replace("${{" + value.getKey() + "}}", value.getValue());
                }
            }
            node.setNodeValue(text);
        }
        for (Node child = node.getFirstChild(); child != null; child = child.getNextSibling()) {
            replace(child, values);
        }
    }

    private static List<Element> descendants(Node node, String name) {
        NodeList nodes = node instanceof Document
                ? ((Document) node).getElementsByTagNameNS(PremisUtils.NS, name)
                : ((Element) node).getElementsByTagNameNS(PremisUtils.NS, name);
        List<Element> result = new ArrayList<>();
        for (int i = 0; i < nodes.getLength(); i++) {
            result.add((Element) nodes.item(i));
        }
        return result;
    }

    private static Element child(Element parent, String name) {
        for (Node node = parent.getFirstChild(); node != null; node = node.getNextSibling()) {
            if (node instanceof Element && PremisUtils.NS.equals(node.getNamespaceURI()) && name.equals(node.getLocalName())) {
                return (Element) node;
            }
        }
        return null;
    }

    private static String text(Element parent, String name) {
        Element element = child(parent, name);
        return element == null ? "" : element.getTextContent();
    }

    private static void setChild(Element parent, String name, String value, String before) {
        Element element = child(parent, name);
        if (element == null) {
            element = parent.getOwnerDocument().createElementNS(PremisUtils.NS, "premis:" + name);
            parent.insertBefore(element, child(parent, before));
        }
        element.setTextContent(value);
        // Remove duplicates produced by older versions of insertFileSize.
        for (Node next = element.getNextSibling(); next != null;) {
            Node following = next.getNextSibling();
            if (next instanceof Element && PremisUtils.NS.equals(next.getNamespaceURI()) && name.equals(next.getLocalName())) {
                parent.removeChild(next);
            }
            next = following;
        }
    }

    /** Adds JAXB IDREFs to the actual sections, independently of their generated IDs or order. */
    public static void linkFiles(AmdSecType amdSec, Map<String, MetsType.FileSec.FileGrp> groups)
            throws MetsExportException {
        if (groups == null) {
            return;
        }
        List<MdSecType> sections = new ArrayList<>(amdSec.getTechMD());
        sections.addAll(amdSec.getDigiprovMD());
        Map<String, Set<String>> objectFiles = new HashMap<>();
        Map<MdSecType, Element> roots = new HashMap<>();
        try {
            Mets wrapper = new Mets();
            wrapper.getAmdSec().add(amdSec);
            Document document = parse(MetsUtils.toXml(wrapper, false));
            int index = 0;
            for (String name : List.of("techMD", "digiprovMD")) {
                NodeList nodes = document.getElementsByTagNameNS(MetsConstants.NS_METS, name);
                for (int i = 0; i < nodes.getLength(); i++) {
                    roots.put(sections.get(index++), (Element) nodes.item(i));
                }
            }
        } catch (Exception ex) {
            throw new MetsExportException("Cannot link PREMIS to METS files", false, ex);
        }
        for (MdSecType section : sections) {
            Element root = roots.get(section);
            Set<String> streams = new LinkedHashSet<>();
            for (Element id : descendants(root, "objectIdentifierValue")) {
                streams.add(stream(id.getTextContent()));
            }
            for (Element id : descendants(root, "linkingEventIdentifierValue")) {
                objectFiles.computeIfAbsent(id.getTextContent(), key -> new LinkedHashSet<>()).addAll(streams);
            }
        }
        Set<String> ids = new LinkedHashSet<>();
        for (MdSecType section : sections) {
            if (section.getID() != null) {
                ids.add(section.getID());
            }
        }
        int index = 1;
        for (MdSecType section : sections) {
            Element root = roots.get(section);
            Set<String> streams = new LinkedHashSet<>();
            for (String name : List.of("objectIdentifierValue", "linkingObjectIdentifierValue")) {
                for (Element id : descendants(root, name)) {
                    streams.add(stream(id.getTextContent()));
                }
            }
            for (Element id : descendants(root, "eventIdentifierValue")) {
                streams.addAll(objectFiles.getOrDefault(id.getTextContent(), Set.of()));
            }
            for (String stream : streams) {
                MetsType.FileSec.FileGrp group = groups.get(stream);
                if (group == null) {
                    continue;
                }
                if (section.getID() == null || section.getID().isBlank()) {
                    String id;
                    do {
                        id = "PREMIS_" + String.format("%03d", index++);
                    } while (!ids.add(id));
                    section.setID(id);
                }
                group.getFile().forEach(file -> {
                    if (!file.getADMID().contains(section)) {
                        file.getADMID().add(section);
                    }
                });
            }
        }
    }
}
