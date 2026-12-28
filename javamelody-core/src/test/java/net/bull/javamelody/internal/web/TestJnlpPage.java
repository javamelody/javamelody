/*
 * Copyright 2008-2026 by Emeric Vernat
 *
 *     This file is part of Java Melody.
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */
package net.bull.javamelody.internal.web;

import static org.junit.jupiter.api.Assertions.assertEquals;

import java.io.ByteArrayInputStream;
import java.io.StringWriter;
import java.nio.charset.StandardCharsets;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

import javax.xml.parsers.DocumentBuilderFactory;

import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.w3c.dom.Document;
import org.w3c.dom.Element;
import org.w3c.dom.NodeList;

import net.bull.javamelody.Utils;
import net.bull.javamelody.internal.model.Collector;
import net.bull.javamelody.internal.model.CollectorServer;
import net.bull.javamelody.internal.model.Counter;
import net.bull.javamelody.internal.model.Period;

/**
 * Test unitaire de la classe JnlpPage.
 */
public class TestJnlpPage {
	@BeforeEach
	public void setUp() {
		Utils.initialize();
	}

	@Test
	public void testApplicationNameWithApostrophe() throws Exception {
		final String application = "O'Brien & Co <test>";
		final Map<String, String> properties = toJnlpProperties(application, null,
				"http://localhost/monitoring?a='b'&c=d", "x='1'; y=\"2\"");
		assertEquals(application, properties.get("jnlp.javamelody.application"));
		assertEquals("x='1'; y=\"2\"", properties.get("jnlp.cookies"));
		assertEquals("http://localhost/monitoring?a='b'&c=d?format=serialized",
				properties.get("jnlp.javamelody.url"));
	}

	@Test
	public void testApplicationNameInCollectorServerUrl() throws Exception {
		final String application = "O'Brien";
		final CollectorServer collectorServer = new CollectorServer();
		try {
			final Map<String, String> properties = toJnlpProperties(application, collectorServer,
					"http://localhost/monitoring", null);
			assertEquals(application, properties.get("jnlp.javamelody.application"));
			assertEquals("http://localhost/monitoring?format=serialized&application=O'Brien",
					properties.get("jnlp.javamelody.url"));
		} finally {
			collectorServer.stop();
		}
	}

	private static Map<String, String> toJnlpProperties(String application,
			CollectorServer collectorServer, String codebase, String cookies) throws Exception {
		final Collector collector = new Collector(application,
				List.of(new Counter(Counter.HTTP_COUNTER_NAME, null)));
		final StringWriter writer = new StringWriter();
		new JnlpPage(collector, collectorServer, codebase, cookies, Period.JOUR.getRange(),
				writer).toJnlp();
		final Document document = DocumentBuilderFactory.newInstance().newDocumentBuilder()
				.parse(new ByteArrayInputStream(writer.toString().getBytes(StandardCharsets.UTF_8)));
		assertEquals(codebase, document.getDocumentElement().getAttribute("codebase"));
		final NodeList nodes = document.getElementsByTagName("property");
		final Map<String, String> properties = new HashMap<>();
		for (int i = 0; i < nodes.getLength(); i++) {
			final Element property = (Element) nodes.item(i);
			properties.put(property.getAttribute("name"), property.getAttribute("value"));
		}
		return properties;
	}
}
