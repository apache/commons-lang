/*
 * Licensed to the Apache Software Foundation (ASF) under one or more
 * contributor license agreements.  See the NOTICE file distributed with
 * this work for additional information regarding copyright ownership.
 * The ASF licenses this file to You under the Apache License, Version 2.0
 * (the "License"); you may not use this file except in compliance with
 * the License.  You may obtain a copy of the License at
 *
 *      https://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package org.apache.commons.lang3;

import java.nio.file.Path;
import java.nio.file.Paths;
import java.security.Security;
import java.util.function.BooleanSupplier;
import java.util.function.IntSupplier;
import java.util.function.LongSupplier;
import java.util.function.Supplier;

import org.apache.commons.lang3.function.Suppliers;

/**
 * Accesses system properties and the Java security properties for address caching.
 * <p>
 * The table lists property keys in alphabetical order, ignoring case. Follow a key to its source or a getter to its Javadoc.
 * Getters return the configured values. The runtime may use a default even when the getter returns {@code null}.
 * </p>
 * <p>
 * The ranges cover Java 8 (the minimum for this release of Commons Lang) through Java 27. A range includes both endpoints.
 * A single version denotes one release line. For example, 11.0.17+ means Java 11 starting with update 11.0.17.
 * The notation 8u indicates support in a Java 8 update when the first such update is uncertain. Backports vary by vendor.
 * For entries marked "documented only", the range shows when the key appeared in documentation. The implementation may ignore it.
 * </p>
 * <p>
 * See the Oracle JDK release notes for
 * <a href="https://www.oracle.com/java/technologies/javase/8all-relnotes.html">8</a>,
 * <a href="https://www.oracle.com/java/technologies/javase/11all-relnotes.html">11</a>,
 * <a href="https://www.oracle.com/java/technologies/javase/17all-relnotes.html">17</a>,
 * <a href="https://www.oracle.com/java/technologies/javase/21all-relnotes.html">21</a> and
 * <a href="https://www.oracle.com/java/technologies/javase/25all-relnotes.html">25</a> for details about backports.
 * </p>
 * <table class="striped" style="overflow-wrap: anywhere;">
 * <caption>System and security properties by key</caption>
 * <thead>
 * <tr>
 * <th scope="col" style="text-align: left;">Property key</th>
 * <th scope="col">Getter</th>
 * <th scope="col">Java versions</th>
 * <th scope="col">Description</th>
 * </tr>
 * </thead>
 * <tbody>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.desktop/java/awt/TrayIcon.html#apple.awt.enableTemplateImages">
 *       <code>apple.awt.enableTemplateImages</code></a></th>
 *   <td>{@link #getAppleAwtEnableTemplateImages()}</td>
 *   <td>17&ndash;27</td>
 *   <td>Use template images for macOS tray icons.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/javase/8/docs/api/java/awt/Toolkit.html">
 *       <code>awt.toolkit</code></a></th>
 *   <td>{@link #getAwtToolkit()}</td>
 *   <td>8&ndash;12</td>
 *   <td>Legacy AWT toolkit implementation class.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.naming/module-summary.html#com.sun.jndi.ldap.object.trustSerialData">
 *       <code>com.sun.jndi.ldap.object.trustSerialData</code></a></th>
 *   <td>{@link #getComSunJndiLdapObjectTrustSerialData()}</td>
 *   <td>8u291+, 11.0.11+, 16.0.1+, 17&ndash;27</td>
 *   <td>Allow deserialization of Java objects from LDAP.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/jdk.httpserver/com/sun/net/httpserver/spi/HttpServerProvider.html#com.sun.net.httpserver.HttpServerProvider">
 *       <code>com.sun.net.httpserver.HttpServerProvider</code></a></th>
 *   <td>{@link #getComSunNetHttpServerHttpServerProvider()}</td>
 *   <td>8&ndash;27</td>
 *   <td>HTTP server provider class.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>com.sun.net.ssl.checkRevocation</code></a></th>
 *   <td>{@link #getComSunNetSslCheckRevocation()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Check certificate revocation in JSSE.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-ED23411A-B4AA-4E46-A5E9-619A0CF30151">
 *       <code>com.sun.security.enableCRLDP</code></a></th>
 *   <td>{@link #getComSunSecurityEnableCrldp()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Enable CRL distribution points in the PKIX provider.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#file.encoding">
 *       <code>file.encoding</code></a></th>
 *   <td>{@link #getFileEncoding()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Default character encoding.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#file.separator">
 *       <code>file.separator</code></a></th>
 *   <td>{@link #getFileSeparator()}</td>
 *   <td>8&ndash;27</td>
 *   <td>File name separator.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#ftp.nonProxyHosts">
 *       <code>ftp.nonProxyHosts</code></a></th>
 *   <td>{@link #getFtpNonProxyHost()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Hosts that bypass the FTP proxy.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#ftp.proxyHost">
 *       <code>ftp.proxyHost</code></a></th>
 *   <td>{@link #getFtpProxyHost()}</td>
 *   <td>8&ndash;27</td>
 *   <td>FTP proxy host.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#ftp.proxyPort">
 *       <code>ftp.proxyPort</code></a></th>
 *   <td>{@link #getFtpProxyPort()}</td>
 *   <td>8&ndash;27</td>
 *   <td>FTP proxy port.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#http.agent">
 *       <code>http.agent</code></a></th>
 *   <td>{@link #getHttpAgent()}</td>
 *   <td>8&ndash;27</td>
 *   <td>User agent prefix for HTTP requests.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/22/docs/api/java.base/java/net/doc-files/net-properties.html#http.auth.digest.cnonceRepeat">
 *       <code>http.auth.digest.cnonceRepeat</code></a></th>
 *   <td>{@link #getHttpAuthDigestCnonceRepeat()}</td>
 *   <td>8&ndash;22</td>
 *   <td>Legacy Digest nonce reuse count (documented only).</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#http.auth.digest.reEnabledAlgorithms">
 *       <code>http.auth.digest.reEnabledAlgorithms</code></a></th>
 *   <td>{@link #getHttpAuthDigestReenabledAlgorithms()}</td>
 *   <td>19&ndash;27</td>
 *   <td>Disabled algorithms to allow for HTTP Digest authentication.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#http.auth.digest.validateProxy">
 *       <code>http.auth.digest.validateProxy</code></a></th>
 *   <td>{@link #getHttpAuthDigestValidateProxy()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Validate HTTP Digest responses from proxies.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#http.auth.digest.validateServer">
 *       <code>http.auth.digest.validateServer</code></a></th>
 *   <td>{@link #getHttpAuthDigestValidateServer()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Validate HTTP Digest responses from servers.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#http.auth.ntlm.domain">
 *       <code>http.auth.ntlm.domain</code></a></th>
 *   <td>{@link #getHttpAuthNtlmDomain()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Default domain for NTLM authentication.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#http.keepAlive">
 *       <code>http.keepAlive</code></a></th>
 *   <td>{@link #getHttpKeepAlive()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Reuse HTTP connections.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#http.keepAlive.time.proxy">
 *       <code>http.keepAlive.time.proxy</code></a></th>
 *   <td>{@link #getHttpKeepAliveTimeProxy()}</td>
 *   <td>8u361+, 11.0.17+, 17.0.5+, 19&ndash;27</td>
 *   <td>HTTP proxy connection idle timeout in seconds.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#http.keepAlive.time.server">
 *       <code>http.keepAlive.time.server</code></a></th>
 *   <td>{@link #getHttpKeepAliveTimeServer()}</td>
 *   <td>8u361+, 11.0.17+, 17.0.5+, 19&ndash;27</td>
 *   <td>HTTP server connection idle timeout in seconds.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#http.maxConnections">
 *       <code>http.maxConnections</code></a></th>
 *   <td>{@link #getHttpMaxConnections()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Maximum idle HTTP connections per destination.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#http.maxRedirects">
 *       <code>http.maxRedirects</code></a></th>
 *   <td>{@link #getHttpMaxRedirects()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Maximum automatic HTTP redirects.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#http.nonProxyHosts">
 *       <code>http.nonProxyHosts</code></a></th>
 *   <td>{@link #getHttpNonProxyHosts()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Hosts that bypass the HTTP and HTTPS proxy.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#http.proxyHost">
 *       <code>http.proxyHost</code></a></th>
 *   <td>{@link #getHttpProxyHost()}</td>
 *   <td>8&ndash;27</td>
 *   <td>HTTP proxy host.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#http.proxyPort">
 *       <code>http.proxyPort</code></a></th>
 *   <td>{@link #getHttpProxyPort()}</td>
 *   <td>8&ndash;27</td>
 *   <td>HTTP proxy port.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>https.cipherSuites</code></a></th>
 *   <td>{@link #getHttpsCipherSuites()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Default HTTPS cipher suites.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>https.protocols</code></a></th>
 *   <td>{@link #getHttpsProtocols()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Default HTTPS handshake protocols.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#https.proxyHost">
 *       <code>https.proxyHost</code></a></th>
 *   <td>{@link #getHttpsProxyHost()}</td>
 *   <td>8&ndash;27</td>
 *   <td>HTTPS proxy host.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#https.proxyPort">
 *       <code>https.proxyPort</code></a></th>
 *   <td>{@link #getHttpsProxyPort()}</td>
 *   <td>8&ndash;27</td>
 *   <td>HTTPS proxy port.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://www.ibm.com/docs/en/sdk-java-technology/8?topic=reference-environment-variables">
 *       <code>java.awt.fonts</code></a></th>
 *   <td>{@link #getJavaAwtFonts()}</td>
 *   <td>8</td>
 *   <td>Font directory on Windows (IBM SDK).</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://github.com/openjdk/jdk8u/blob/master/jdk/src/share/classes/java/awt/GraphicsEnvironment.java#L96">
 *       <code>java.awt.graphicsenv</code></a></th>
 *   <td>{@link #getJavaAwtGraphicsenv()}</td>
 *   <td>8&ndash;12</td>
 *   <td>Legacy AWT graphics environment class.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/javase/8/docs/api/java/awt/Toolkit.html">
 *       <code>java.awt.headless</code></a></th>
 *   <td>{@link #getJavaAwtHeadless()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Run AWT without a display, keyboard or mouse.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://github.com/openjdk/jdk8u/blob/master/jdk/src/share/classes/java/awt/print/PrinterJob.java#L80">
 *       <code>java.awt.printerjob</code></a></th>
 *   <td>{@link #getJavaAwtPrinterjob()}</td>
 *   <td>8&ndash;11</td>
 *   <td>Legacy AWT printer job class.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#java.class.path">
 *       <code>java.class.path</code></a></th>
 *   <td>{@link #getJavaClassPath()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Application class path.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#java.class.version">
 *       <code>java.class.version</code></a></th>
 *   <td>{@link #getJavaClassVersion()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Class file format version.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/20/docs/api/java.base/java/lang/System.html#java.compiler">
 *       <code>java.compiler</code></a></th>
 *   <td>{@link #getJavaCompiler()}</td>
 *   <td>8&ndash;20</td>
 *   <td>Legacy JIT compiler setting. In HotSpot, {@code NONE} or an empty value requested interpreted execution.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/ContentHandler.html#java.content.handler.pkgs">
 *       <code>java.content.handler.pkgs</code></a></th>
 *   <td>{@link #getJavaContentHandlerPkgs()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Packages searched for content handlers.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/javase/8/docs/technotes/guides/standards/index.html">
 *       <code>java.endorsed.dirs</code></a></th>
 *   <td>{@link #getJavaEndorsedDirs()}</td>
 *   <td>8</td>
 *   <td>Directories for endorsed standards overrides.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/javase/8/docs/api/java/lang/System.html">
 *       <code>java.ext.dirs</code></a></th>
 *   <td>{@link #getJavaExtDirs()}</td>
 *   <td>8</td>
 *   <td>Installed extension directories.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#java.home">
 *       <code>java.home</code></a></th>
 *   <td>{@link #getJavaHome()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Java installation directory.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#java.io.tmpdir">
 *       <code>java.io.tmpdir</code></a></th>
 *   <td>{@link #getJavaIoTmpdir()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Default temporary directory.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#java.library.path">
 *       <code>java.library.path</code></a></th>
 *   <td>{@link #getJavaLibraryPath()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Search path for native libraries.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/util/spi/LocaleServiceProvider.html#java.locale.providers">
 *       <code>java.locale.providers</code></a></th>
 *   <td>{@link #getJavaLocaleProviders()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Locale service provider search order.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/26/docs/api/java.base/java/util/Locale.html#java.locale.useOldISOCodes">
 *       <code>java.locale.useOldISOCodes</code></a></th>
 *   <td>{@link #getJavaLocaleUseOldIsoCodes()}</td>
 *   <td>17&ndash;26</td>
 *   <td>Use legacy language codes for Hebrew, Indonesian and Yiddish.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#java.net.preferIPv4Stack">
 *       <code>java.net.preferIPv4Stack</code></a></th>
 *   <td>{@link #getJavaNetPreferIpv4Stack()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Use IPv4 sockets only.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#java.net.preferIPv6Addresses">
 *       <code>java.net.preferIPv6Addresses</code></a></th>
 *   <td>{@link #getJavaNetPreferIpv6Addresses()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Prefer IPv6 addresses when resolving host names.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/22/docs/api/java.base/java/net/doc-files/net-properties.html#java.net.socks.password">
 *       <code>java.net.socks.password</code></a></th>
 *   <td>{@link #getJavaNetSocksPassword()}</td>
 *   <td>8&ndash;22</td>
 *   <td>Fallback SOCKS password (documented only).</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/22/docs/api/java.base/java/net/doc-files/net-properties.html#java.net.socks.username">
 *       <code>java.net.socks.username</code></a></th>
 *   <td>{@link #getJavaNetSocksUserName()}</td>
 *   <td>8&ndash;22</td>
 *   <td>Fallback SOCKS user name (documented only).</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#java.net.useSystemProxies">
 *       <code>java.net.useSystemProxies</code></a></th>
 *   <td>{@link #getJavaNetUseSystemProxies()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Use operating system proxy settings.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/nio/channels/AsynchronousChannelGroup.html#java.nio.channels.DefaultThreadPool.initialSize">
 *       <code>java.nio.channels.DefaultThreadPool.initialSize</code></a></th>
 *   <td>{@link #getJavaNioChannelsDefaultThreadPoolInitialSize()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Initial size of the default asynchronous channel thread pool.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/nio/channels/AsynchronousChannelGroup.html#java.nio.channels.DefaultThreadPool.threadFactory">
 *       <code>java.nio.channels.DefaultThreadPool.threadFactory</code></a></th>
 *   <td>{@link #getJavaNioChannelsDefaultThreadPoolThreadFactory()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Thread factory for the default asynchronous channel group.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/nio/channels/spi/AsynchronousChannelProvider.html#java.nio.channels.spi.AsynchronousChannelProvider">
 *       <code>java.nio.channels.spi.AsynchronousChannelProvider</code></a></th>
 *   <td>{@link #getJavaNioChannelsSpiAsynchronousChannelProvider()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Asynchronous channel provider class.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/nio/channels/spi/SelectorProvider.html#java.nio.channels.spi.SelectorProvider">
 *       <code>java.nio.channels.spi.SelectorProvider</code></a></th>
 *   <td>{@link #getJavaNioChannelsSpiSelectorProvider()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Selector provider class.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/nio/file/spi/FileSystemProvider.html#java.nio.file.spi.DefaultFileSystemProvider">
 *       <code>java.nio.file.spi.DefaultFileSystemProvider</code></a></th>
 *   <td>{@link #getJavaNioFileSpiDefaultFileSystemProvider()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Default file system provider classes.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/util/Properties.html#java.properties.date">
 *       <code>java.properties.date</code></a></th>
 *   <td>{@link #getJavaPropertiesDate()}</td>
 *   <td>18&ndash;27</td>
 *   <td>Date comment written by {@code Properties.store}.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/URL.html#java.protocol.handler.pkgs">
 *       <code>java.protocol.handler.pkgs</code></a></th>
 *   <td>{@link #getJavaProtocolHandlerPkgs()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Packages searched for URL protocol handlers.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.rmi/java/rmi/server/RMIClassLoader.html#java.rmi.server.codebase">
 *       <code>java.rmi.server.codebase</code></a></th>
 *   <td>{@link #getJavaRmiServerCodebase()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Codebase for classes exported through RMI.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.rmi/java/rmi/server/RMISocketFactory.html#java.rmi.server.hostname">
 *       <code>java.rmi.server.hostname</code></a></th>
 *   <td>{@link #getJavaRmiServerHostName()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Host name advertised in remote references.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.rmi/java/rmi/server/ObjID.html#java.rmi.server.randomIDs">
 *       <code>java.rmi.server.randomIDs</code></a></th>
 *   <td>{@link #getJavaRmiServerRandomIds()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Generate random RMI object identifiers.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.rmi/java/rmi/server/RMIClassLoader.html#java.rmi.server.RMIClassLoaderSpi">
 *       <code>java.rmi.server.RMIClassLoaderSpi</code></a></th>
 *   <td>{@link #getJavaRmiServerRmiClassLoaderSpi()}</td>
 *   <td>8&ndash;27</td>
 *   <td>RMI class loader provider class.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://github.com/openjdk/jdk/blob/jdk-27-ga/src/java.base/share/classes/java/lang/VersionProps.java.template#L105">
 *       <code>java.runtime.name</code></a></th>
 *   <td>{@link #getJavaRuntimeName()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Runtime environment name.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://github.com/openjdk/jdk/blob/jdk-27-ga/src/java.base/share/classes/java/lang/VersionProps.java.template#L104">
 *       <code>java.runtime.version</code></a></th>
 *   <td>{@link #getJavaRuntimeVersion()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Runtime environment version.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/jdk.security.auth/com/sun/security/auth/login/ConfigFile.html#java.security.auth.login.config">
 *       <code>java.security.auth.login.config</code></a></th>
 *   <td>{@link #getJavaSecurityAuthLoginConfig()}</td>
 *   <td>8&ndash;27</td>
 *   <td>JAAS login configuration location.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/security/doc-files/debug-system-property.html#java.security.debug">
 *       <code>java.security.debug</code></a></th>
 *   <td>{@link #getJavaSecurityDebug()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Security debug options.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.security.jgss/javax/security/auth/kerberos/package-summary.html#java.security.krb5.conf">
 *       <code>java.security.krb5.conf</code></a></th>
 *   <td>{@link #getJavaSecurityKerberosConf()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Kerberos configuration file.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.security.jgss/javax/security/auth/kerberos/package-summary.html#java.security.krb5.kdc">
 *       <code>java.security.krb5.kdc</code></a></th>
 *   <td>{@link #getJavaSecurityKerberosKdc()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Default Kerberos key distribution center.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.security.jgss/javax/security/auth/kerberos/package-summary.html#java.security.krb5.realm">
 *       <code>java.security.krb5.realm</code></a></th>
 *   <td>{@link #getJavaSecurityKerberosRealm()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Default Kerberos realm.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/23/docs/api/java.base/java/lang/SecurityManager.html#java.security.manager">
 *       <code>java.security.manager</code></a></th>
 *   <td>{@link #getJavaSecurityManager()}</td>
 *   <td>8&ndash;23</td>
 *   <td>Security manager selection and installation policy.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#java.specification.maintenance.version">
 *       <code>java.specification.maintenance.version</code></a></th>
 *   <td>{@link #getJavaSpecificationMaintenanceVersion()}</td>
 *   <td>8u351+, 11.0.20+, 17.0.13+, 19&ndash;27</td>
 *   <td>Optional Java SE maintenance release number.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#java.specification.name">
 *       <code>java.specification.name</code></a></th>
 *   <td>{@link #getJavaSpecificationName()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Runtime specification name.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#java.specification.vendor">
 *       <code>java.specification.vendor</code></a></th>
 *   <td>{@link #getJavaSpecificationVendor()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Runtime specification vendor.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#java.specification.version">
 *       <code>java.specification.version</code></a></th>
 *   <td>{@link #getJavaSpecificationVersion()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Runtime specification version.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/ClassLoader.html#java.system.class.loader">
 *       <code>java.system.class.loader</code></a></th>
 *   <td>{@link #getJavaSystemClassLoader()}</td>
 *   <td>8&ndash;27</td>
 *   <td>System class loader implementation.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/time/zone/ZoneRulesProvider.html#java.time.zone.DefaultZoneRulesProvider">
 *       <code>java.time.zone.DefaultZoneRulesProvider</code></a></th>
 *   <td>{@link #getJavaTimeZoneDefaultZoneRulesProvider()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Default time zone rules provider.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/util/concurrent/ForkJoinPool.html#java.util.concurrent.ForkJoinPool.common.exceptionHandler">
 *       <code>java.util.concurrent.ForkJoinPool.common.exceptionHandler</code></a></th>
 *   <td>{@link #getJavaUtilConcurrentForkJoinPoolCommonExceptionHandler()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Uncaught exception handler for the common fork/join pool.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/util/concurrent/ForkJoinPool.html#java.util.concurrent.ForkJoinPool.common.maximumSpares">
 *       <code>java.util.concurrent.ForkJoinPool.common.maximumSpares</code></a></th>
 *   <td>{@link #getJavaUtilConcurrentForkJoinPoolCommonMaximumSpares()}</td>
 *   <td>9&ndash;27</td>
 *   <td>Maximum spare threads in the common fork/join pool.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/util/concurrent/ForkJoinPool.html#java.util.concurrent.ForkJoinPool.common.parallelism">
 *       <code>java.util.concurrent.ForkJoinPool.common.parallelism</code></a></th>
 *   <td>{@link #getJavaUtilConcurrentForkJoinPoolCommonParallelism()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Target parallelism of the common fork/join pool.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/util/concurrent/ForkJoinPool.html#java.util.concurrent.ForkJoinPool.common.threadFactory">
 *       <code>java.util.concurrent.ForkJoinPool.common.threadFactory</code></a></th>
 *   <td>{@link #getJavaUtilConcurrentForkJoinPoolCommonThreadFactory()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Worker thread factory for the common fork/join pool.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/util/Currency.html#java.util.currency.data">
 *       <code>java.util.currency.data</code></a></th>
 *   <td>{@link #getJavaUtilCurrencyData()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Currency data override file.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.logging/java/util/logging/LogManager.html#java.util.logging.config.class">
 *       <code>java.util.logging.config.class</code></a></th>
 *   <td>{@link #getJavaUtilLoggingConfigClass()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Logging configuration class.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.logging/java/util/logging/LogManager.html#java.util.logging.config.file">
 *       <code>java.util.logging.config.file</code></a></th>
 *   <td>{@link #getJavaUtilLoggingConfigFile()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Logging configuration file.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.logging/java/util/logging/SimpleFormatter.html#java.util.logging.SimpleFormatter.format">
 *       <code>java.util.logging.SimpleFormatter.format</code></a></th>
 *   <td>{@link #getJavaUtilLoggingSimpleFormatterFormat()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Format string for log records.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.prefs/java/util/prefs/Preferences.html#java.util.prefs.PreferencesFactory">
 *       <code>java.util.prefs.PreferencesFactory</code></a></th>
 *   <td>{@link #getJavaUtilPrefsPreferencesFactory()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Preferences factory class.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/util/PropertyResourceBundle.html#java.util.PropertyResourceBundle.encoding">
 *       <code>java.util.PropertyResourceBundle.encoding</code></a></th>
 *   <td>{@link #getJavaUtilPropertyResourceBundleEncoding()}</td>
 *   <td>9&ndash;27</td>
 *   <td>Encoding for property resource bundles.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#java.vendor">
 *       <code>java.vendor</code></a></th>
 *   <td>{@link #getJavaVendor()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Runtime vendor.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#java.vendor.url">
 *       <code>java.vendor.url</code></a></th>
 *   <td>{@link #getJavaVendorUrl()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Runtime vendor URL.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#java.vendor.version">
 *       <code>java.vendor.version</code></a></th>
 *   <td>{@link #getJavaVendorVersion()}</td>
 *   <td>10&ndash;27</td>
 *   <td>Vendor-specific runtime version.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#java.version">
 *       <code>java.version</code></a></th>
 *   <td>{@link #getJavaVersion()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Java runtime version.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#java.version.date">
 *       <code>java.version.date</code></a></th>
 *   <td>{@link #getJavaVersionDate()}</td>
 *   <td>10&ndash;27</td>
 *   <td>Runtime release date.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://github.com/openjdk/jdk/blob/jdk-27-ga/src/java.base/share/classes/java/lang/VersionProps.java.template#L228">
 *       <code>java.vm.info</code></a></th>
 *   <td>{@link #getJavaVmInfo()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Virtual machine mode and configuration.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#java.vm.name">
 *       <code>java.vm.name</code></a></th>
 *   <td>{@link #getJavaVmName()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Virtual machine name.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#java.vm.specification.name">
 *       <code>java.vm.specification.name</code></a></th>
 *   <td>{@link #getJavaVmSpecificationName()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Virtual machine specification name.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#java.vm.specification.vendor">
 *       <code>java.vm.specification.vendor</code></a></th>
 *   <td>{@link #getJavaVmSpecificationVendor()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Virtual machine specification vendor.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#java.vm.specification.version">
 *       <code>java.vm.specification.version</code></a></th>
 *   <td>{@link #getJavaVmSpecificationVersion()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Virtual machine specification version.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#java.vm.vendor">
 *       <code>java.vm.vendor</code></a></th>
 *   <td>{@link #getJavaVmVendor()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Virtual machine vendor.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#java.vm.version">
 *       <code>java.vm.version</code></a></th>
 *   <td>{@link #getJavaVmVersion()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Virtual machine version.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.xml/module-summary.html#java.xml.config.file">
 *       <code>java.xml.config.file</code></a></th>
 *   <td>{@link #getJavaXmlConfigFile()}</td>
 *   <td>21&ndash;27</td>
 *   <td>JAXP configuration file.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.desktop/java/awt/Toolkit.html#javax.accessibility.assistive_technologies">
 *       <code>javax.accessibility.assistive_technologies</code></a></th>
 *   <td>{@link #getJavaxAccessibilityAssistiveTechnologies()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Assistive technologies loaded by AWT.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-31B7E142-B874-46E9-8DD0-4E18EC0EB2CF">
 *       <code>javax.net.debug</code></a></th>
 *   <td>{@link #getJavaxNetDebug()}</td>
 *   <td>8&ndash;27</td>
 *   <td>JSSE debug options.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>javax.net.ssl.keyStore</code></a></th>
 *   <td>{@link #getJavaxNetSslKeyStore()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Default key store location.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>javax.net.ssl.keyStorePassword</code></a></th>
 *   <td>{@link #getJavaxNetSslKeyStorePassword()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Default key store password (sensitive).</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>javax.net.ssl.keyStoreProvider</code></a></th>
 *   <td>{@link #getJavaxNetSslKeyStoreProvider()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Default key store provider.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>javax.net.ssl.keyStoreType</code></a></th>
 *   <td>{@link #getJavaxNetSslKeyStoreType()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Default key store type.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/javax/net/ssl/SSLSessionContext.html#javax.net.ssl.sessionCacheSize">
 *       <code>javax.net.ssl.sessionCacheSize</code></a></th>
 *   <td>{@link #getJavaxNetSslSessionCacheSize()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Maximum cached SSL sessions.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>javax.net.ssl.trustStore</code></a></th>
 *   <td>{@link #getJavaxNetSslTrustStore()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Default trust store location.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>javax.net.ssl.trustStorePassword</code></a></th>
 *   <td>{@link #getJavaxNetSslTrustStorePassword()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Default trust store password (sensitive).</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>javax.net.ssl.trustStoreProvider</code></a></th>
 *   <td>{@link #getJavaxNetSslTrustStoreProvider()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Default trust store provider.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>javax.net.ssl.trustStoreType</code></a></th>
 *   <td>{@link #getJavaxNetSslTrustStoreType()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Default trust store type.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.rmi/javax/rmi/ssl/SslRMIClientSocketFactory.html#javax.rmi.ssl.client.enabledCipherSuites">
 *       <code>javax.rmi.ssl.client.enabledCipherSuites</code></a></th>
 *   <td>{@link #getJavaxRmiSslClientEnabledCipherSuites()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Cipher suites enabled for RMI SSL client sockets.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.rmi/javax/rmi/ssl/SslRMIClientSocketFactory.html#javax.rmi.ssl.client.enabledProtocols">
 *       <code>javax.rmi.ssl.client.enabledProtocols</code></a></th>
 *   <td>{@link #getJavaxRmiSslClientEnabledProtocols()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Protocols enabled for RMI SSL client sockets.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.security.jgss/org/ietf/jgss/package-summary.html#javax.security.auth.useSubjectCredsOnly">
 *       <code>javax.security.auth.useSubjectCredsOnly</code></a></th>
 *   <td>{@link #getJavaxSecurityAuthUseSubjectCredsOnly()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Restrict GSS credential lookup to the current subject.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.smartcardio/javax/smartcardio/TerminalFactory.html#javax.smartcardio.TerminalFactory.DefaultType">
 *       <code>javax.smartcardio.TerminalFactory.DefaultType</code></a></th>
 *   <td>{@link #getJavaxSmartCardIoTerminalFactoryDefaultType()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Default smart card terminal factory type.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.sql/java/sql/DriverManager.html#jdbc.drivers">
 *       <code>jdbc.drivers</code></a></th>
 *   <td>{@link #getJdbcDrivers()}</td>
 *   <td>8&ndash;27</td>
 *   <td>JDBC driver classes to load.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/security/KeyStore.html#jdk.crypto.disabledAlgorithms-4">
 *       <code>jdk.crypto.disabledAlgorithms</code></a></th>
 *   <td>{@link #getJdkCryptoDisabledAlgorithms()}</td>
 *   <td>8u491+, 11.0.31+, 17.0.19+, 21.0.11+, 25.0.3+, 26&ndash;27</td>
 *   <td>System property overriding the list of disabled cryptographic algorithms.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.http.auth.proxying.disabledSchemes">
 *       <code>jdk.http.auth.proxying.disabledSchemes</code></a></th>
 *   <td>{@link #getJdkHttpAuthProxyingDisabledSchemes()}</td>
 *   <td>8u111+, 9&ndash;27</td>
 *   <td>Authentication schemes disabled for HTTP proxies.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.http.auth.tunneling.disabledSchemes">
 *       <code>jdk.http.auth.tunneling.disabledSchemes</code></a></th>
 *   <td>{@link #getJdkHttpAuthTunnelingDisabledSchemes()}</td>
 *   <td>8u111+, 9&ndash;27</td>
 *   <td>Authentication schemes disabled for HTTP proxy tunnels.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.http.maxHeaderSize">
 *       <code>jdk.http.maxHeaderSize</code></a></th>
 *   <td>{@link #getJdkHttpMaxHeaderSize()}</td>
 *   <td>8u431+, 11.0.25+, 17.0.13+, 21.0.5+, 23.0.1+, 24&ndash;27</td>
 *   <td>Maximum HTTP response header size in bytes.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.allowRestrictedHeaders">
 *       <code>jdk.httpclient.allowRestrictedHeaders</code></a></th>
 *   <td>{@link #getJdkHttpClientAllowRestrictedHeaders()}</td>
 *   <td>11.0.14+, 12&ndash;27</td>
 *   <td>Restricted request headers the HTTP client may set.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.auth.retrylimit">
 *       <code>jdk.httpclient.auth.retrylimit</code></a></th>
 *   <td>{@link #getJdkHttpClientAuthRetryLimit()}</td>
 *   <td>9&ndash;27</td>
 *   <td>HTTP Basic authentication retry limit.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.bufsize">
 *       <code>jdk.httpclient.bufsize</code></a></th>
 *   <td>{@link #getJdkHttpClientBufSize()}</td>
 *   <td>9&ndash;27</td>
 *   <td>HTTP client transfer buffer size in bytes.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.connectionPoolSize">
 *       <code>jdk.httpclient.connectionPoolSize</code></a></th>
 *   <td>{@link #getJdkHttpClientConnectionPoolSize()}</td>
 *   <td>11&ndash;27</td>
 *   <td>Maximum cached HTTP/1.1 connections.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.connectionWindowSize">
 *       <code>jdk.httpclient.connectionWindowSize</code></a></th>
 *   <td>{@link #getJdkHttpClientConnectionWindowSize()}</td>
 *   <td>9&ndash;27</td>
 *   <td>HTTP/2 connection flow control window in bytes.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.disableRetryConnect">
 *       <code>jdk.httpclient.disableRetryConnect</code></a></th>
 *   <td>{@link #getJdkHttpClientDisableRetryConnect()}</td>
 *   <td>11&ndash;27</td>
 *   <td>Disable automatic retries after connection failures.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.enableAllMethodRetry">
 *       <code>jdk.httpclient.enableAllMethodRetry</code></a></th>
 *   <td>{@link #getJdkHttpClientEnableAllMethodRetry()}</td>
 *   <td>11&ndash;27</td>
 *   <td>Allow retries of non-idempotent requests.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.enablepush">
 *       <code>jdk.httpclient.enablepush</code></a></th>
 *   <td>{@link #getJdkHttpClientEnablePush()}</td>
 *   <td>9&ndash;27</td>
 *   <td>Enable HTTP/2 server push.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.hpack.maxheadertablesize">
 *       <code>jdk.httpclient.hpack.maxheadertablesize</code></a></th>
 *   <td>{@link #getJdkHttpClientHpackMaxHeaderTableSize()}</td>
 *   <td>9&ndash;27</td>
 *   <td>Maximum HPACK header table size in bytes.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.HttpClient.log">
 *       <code>jdk.httpclient.HttpClient.log</code></a></th>
 *   <td>{@link #getJdkHttpClientHttpClientLog()}</td>
 *   <td>9&ndash;27</td>
 *   <td>HTTP client events to log.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.keepalive.timeout">
 *       <code>jdk.httpclient.keepalive.timeout</code></a></th>
 *   <td>{@link #getJdkHttpClientKeepAliveTimeout()}</td>
 *   <td>9&ndash;27</td>
 *   <td>HTTP client idle connection timeout in seconds.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.keepalive.timeout.h2">
 *       <code>jdk.httpclient.keepalive.timeout.h2</code></a></th>
 *   <td>{@link #getJdkHttpClientKeepAliveTimeoutH2()}</td>
 *   <td>20&ndash;27</td>
 *   <td>HTTP/2 idle connection timeout in seconds.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.keepalive.timeout.h3">
 *       <code>jdk.httpclient.keepalive.timeout.h3</code></a></th>
 *   <td>{@link #getJdkHttpClientKeepAliveTimeoutH3()}</td>
 *   <td>26&ndash;27</td>
 *   <td>HTTP/3 idle connection timeout in seconds.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.maxframesize">
 *       <code>jdk.httpclient.maxframesize</code></a></th>
 *   <td>{@link #getJdkHttpClientMaxFrameSize()}</td>
 *   <td>9&ndash;27</td>
 *   <td>Maximum HTTP/2 frame size in bytes.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.maxLiteralWithIndexing">
 *       <code>jdk.httpclient.maxLiteralWithIndexing</code></a></th>
 *   <td>{@link #getJdkHttpClientMaxLiteralWithIndexing()}</td>
 *   <td>11.0.25+, 17.0.13+, 21.0.5+, 23.0.1+, 24&ndash;27</td>
 *   <td>Maximum header fields with incremental indexing.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.maxNonFinalResponses">
 *       <code>jdk.httpclient.maxNonFinalResponses</code></a></th>
 *   <td>{@link #getJdkHttpClientMaxNonFinalResponses()}</td>
 *   <td>11.0.25+, 17.0.13+, 21.0.5+, 23.0.1+, 24&ndash;27</td>
 *   <td>Maximum interim responses per request.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.maxstreams">
 *       <code>jdk.httpclient.maxstreams</code></a></th>
 *   <td>{@link #getJdkHttpClientMaxStreams()}</td>
 *   <td>9&ndash;27</td>
 *   <td>Maximum concurrent push streams.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.qpack.decoderMaxTableCapacity">
 *       <code>jdk.httpclient.qpack.decoderMaxTableCapacity</code></a></th>
 *   <td>{@link #getJdkHttpClientQpackDecoderMaxTableCapacity()}</td>
 *   <td>26&ndash;27</td>
 *   <td>Maximum QPACK decoder table size in bytes.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.qpack.encoderTableCapacityLimit">
 *       <code>jdk.httpclient.qpack.encoderTableCapacityLimit</code></a></th>
 *   <td>{@link #getJdkHttpClientQpackEncoderTableCapacityLimit()}</td>
 *   <td>26&ndash;27</td>
 *   <td>QPACK encoder table size limit in bytes.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.quic.defaultMTU">
 *       <code>jdk.httpclient.quic.defaultMTU</code></a></th>
 *   <td>{@link #getJdkHttpClientQuicDefaultMtu()}</td>
 *   <td>26&ndash;27</td>
 *   <td>Default QUIC maximum transmission unit in bytes.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.quic.maxBytesInFlight">
 *       <code>jdk.httpclient.quic.maxBytesInFlight</code></a></th>
 *   <td>{@link #getJdkHttpClientQuicMaxBytesInFlight()}</td>
 *   <td>26&ndash;27</td>
 *   <td>Maximum unacknowledged QUIC bytes.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.quic.maxInitialData">
 *       <code>jdk.httpclient.quic.maxInitialData</code></a></th>
 *   <td>{@link #getJdkHttpClientQuicMaxInitialData()}</td>
 *   <td>26&ndash;27</td>
 *   <td>Initial QUIC connection flow control limit in bytes.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.quic.maxInitialTimeout">
 *       <code>jdk.httpclient.quic.maxInitialTimeout</code></a></th>
 *   <td>{@link #getJdkHttpClientQuicMaxInitialTimeout()}</td>
 *   <td>26&ndash;27</td>
 *   <td>Initial QUIC response timeout in seconds.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.quic.maxStreamInitialData">
 *       <code>jdk.httpclient.quic.maxStreamInitialData</code></a></th>
 *   <td>{@link #getJdkHttpClientQuicMaxStreamInitialData()}</td>
 *   <td>26&ndash;27</td>
 *   <td>Initial QUIC stream flow control limit in bytes.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.quic.receiveBufferSize">
 *       <code>jdk.httpclient.quic.receiveBufferSize</code></a></th>
 *   <td>{@link #getJdkHttpClientQuicReceiveBufferSize()}</td>
 *   <td>26&ndash;27</td>
 *   <td>QUIC UDP receive buffer size in bytes.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.quic.sendBufferSize">
 *       <code>jdk.httpclient.quic.sendBufferSize</code></a></th>
 *   <td>{@link #getJdkHttpClientQuicSendBufferSize()}</td>
 *   <td>26&ndash;27</td>
 *   <td>QUIC UDP send buffer size in bytes.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.receiveBufferSize">
 *       <code>jdk.httpclient.receiveBufferSize</code></a></th>
 *   <td>{@link #getJdkHttpClientReceiveBufferSize()}</td>
 *   <td>10&ndash;27</td>
 *   <td>HTTP client socket receive buffer size in bytes.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.redirects.retrylimit">
 *       <code>jdk.httpclient.redirects.retrylimit</code></a></th>
 *   <td>{@link #getJdkHttpClientRedirectsRetryLimit()}</td>
 *   <td>9&ndash;27</td>
 *   <td>Request attempt limit for redirects and failures.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.sendBufferSize">
 *       <code>jdk.httpclient.sendBufferSize</code></a></th>
 *   <td>{@link #getJdkHttpClientSendBufferSize()}</td>
 *   <td>17&ndash;27</td>
 *   <td>HTTP client socket send buffer size in bytes.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.websocket.writeBufferSize">
 *       <code>jdk.httpclient.websocket.writeBufferSize</code></a></th>
 *   <td>{@link #getJdkHttpClientWebSocketWriteBufferSize()}</td>
 *   <td>11&ndash;27</td>
 *   <td>WebSocket write buffer size in bytes.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.windowsize">
 *       <code>jdk.httpclient.windowsize</code></a></th>
 *   <td>{@link #getJdkHttpClientWindowSize()}</td>
 *   <td>9&ndash;27</td>
 *   <td>HTTP/2 stream flow control window in bytes.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#jdk.https.negotiate.cbt">
 *       <code>jdk.https.negotiate.cbt</code></a></th>
 *   <td>{@link #getJdkHttpsNegotiateCbt()}</td>
 *   <td>8u341+, 11.0.16+, 17.0.4+, 19&ndash;27</td>
 *   <td>Channel binding policy for HTTPS Negotiate authentication.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/jdk.httpserver/module-summary.html#jdk.httpserver.attributes">
 *       <code>jdk.httpserver.attributes</code></a></th>
 *   <td>{@link #getJdkHttpServerAttributes()}</td>
 *   <td>26&ndash;27</td>
 *   <td>Use request or context scope for HTTP server attributes.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/jdk.httpserver/module-summary.html#jdk.httpserver.maxConnections">
 *       <code>jdk.httpserver.maxConnections</code></a></th>
 *   <td>{@link #getJdkHttpServerMaxConnections()}</td>
 *   <td>8u351+, 11.0.17+, 17.0.5+, 19.0.1+, 20&ndash;27</td>
 *   <td>Maximum open HTTP server connections.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#jdk.includeInExceptions">
 *       <code>jdk.includeInExceptions</code></a></th>
 *   <td>{@link #getJdkIncludeInExceptions()}</td>
 *   <td>8u232+, 11.0.5+, 12&ndash;27</td>
 *   <td>Additional details to include in exception messages.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.internal.httpclient.disableHostnameVerification">
 *       <code>jdk.internal.httpclient.disableHostnameVerification</code></a></th>
 *   <td>{@link #getJdkInternalHttpClientDisableHostNameVerification()}</td>
 *   <td>11&ndash;27</td>
 *   <td>Disable HTTP client hostname verification for testing.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/io/FilePermission.html#jdk.io.permissionsUseCanonicalPath">
 *       <code>jdk.io.permissionsUseCanonicalPath</code></a></th>
 *   <td>{@link #getJdkIoPermissionsUseCanonicalPath()}</td>
 *   <td>9&ndash;27</td>
 *   <td>Use canonical paths in file permission checks.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.naming/module-summary.html#jdk.jndi.ldap.object.factoriesFilter">
 *       <code>jdk.jndi.ldap.object.factoriesFilter</code></a></th>
 *   <td>{@link #getJdkJndiLdapObjectFactoriesFilter()}</td>
 *   <td>8u471+, 11.0.29+, 17.0.17+, 20&ndash;27</td>
 *   <td>Filter for JNDI object factories used with LDAP.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.naming/module-summary.html#jdk.jndi.object.factoriesFilter">
 *       <code>jdk.jndi.object.factoriesFilter</code></a></th>
 *   <td>{@link #getJdkJndiObjectFactoriesFilter()}</td>
 *   <td>8u291+, 11.0.11+, 16.0.1+, 17&ndash;27</td>
 *   <td>Filter for JNDI object factories.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/jdk.naming.rmi/module-summary.html#jdk.jndi.rmi.object.factoriesFilter">
 *       <code>jdk.jndi.rmi.object.factoriesFilter</code></a></th>
 *   <td>{@link #getJdkJndiRmiObjectFactoriesFilter()}</td>
 *   <td>8u471+, 11.0.29+, 17.0.17+, 20&ndash;27</td>
 *   <td>Filter for JNDI object factories used with RMI.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#jdk.module.main">
 *       <code>jdk.module.main</code></a></th>
 *   <td>{@link #getJdkModuleMain()}</td>
 *   <td>9&ndash;27</td>
 *   <td>Main module name.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#jdk.module.main.class">
 *       <code>jdk.module.main.class</code></a></th>
 *   <td>{@link #getJdkModuleMainClass()}</td>
 *   <td>9&ndash;27</td>
 *   <td>Main class of the initial module.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#jdk.module.path">
 *       <code>jdk.module.path</code></a></th>
 *   <td>{@link #getJdkModulePath()}</td>
 *   <td>9&ndash;27</td>
 *   <td>Application module path.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#jdk.module.upgrade.path">
 *       <code>jdk.module.upgrade.path</code></a></th>
 *   <td>{@link #getJdkModuleUpgradePath()}</td>
 *   <td>9&ndash;27</td>
 *   <td>Upgrade module path.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#jdk.net.file.ftpfallback">
 *       <code>jdk.net.file.ftpfallback</code></a></th>
 *   <td>{@link #getJdkNetFileFtpFallback()}</td>
 *   <td>25&ndash;27</td>
 *   <td>Allow FTP fallback for remote file URLs.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#jdk.net.unixdomain.tmpdir">
 *       <code>jdk.net.unixdomain.tmpdir</code></a></th>
 *   <td>{@link #getJdkNetUnixDomainTmpDir()}</td>
 *   <td>16&ndash;27</td>
 *   <td>Temporary directory for Unix domain sockets.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/ClassLoader.html#jdk.net.URLClassPath.showIgnoredClassPathEntries">
 *       <code>jdk.net.URLClassPath.showIgnoredClassPathEntries</code></a></th>
 *   <td>{@link #getJdkNetUrlClassPathShowIgnoredClassPathEntries()}</td>
 *   <td>13&ndash;27</td>
 *   <td>Report ignored class path entries.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/nio/file/WatchService.html#jdk.nio.file.WatchService.maxEventsPerPoll">
 *       <code>jdk.nio.file.WatchService.maxEventsPerPoll</code></a></th>
 *   <td>{@link #getJdkNioFileWatchServiceMaxEventsPerPoll()}</td>
 *   <td>23&ndash;27</td>
 *   <td>Maximum watch events buffered before overflow.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/io/ObjectInputFilter.Config.html#jdk.serialFilter">
 *       <code>jdk.serialFilter</code></a></th>
 *   <td>{@link #getJdkSerialFilter()}</td>
 *   <td>8u121+, 9&ndash;27</td>
 *   <td>Process-wide deserialization filter.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/io/ObjectInputFilter.Config.html#jdk.serialFilterFactory">
 *       <code>jdk.serialFilterFactory</code></a></th>
 *   <td>{@link #getJdkSerialFilterFactory()}</td>
 *   <td>8u311+, 11.0.13+, 17&ndash;27</td>
 *   <td>Deserialization filter factory class.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>jdk.tls.acknowledgeCloseNotify</code></a></th>
 *   <td>{@link #getJdkTlsAcknowledgeCloseNotify()}</td>
 *   <td>8u261+, 11&ndash;27</td>
 *   <td>Reply to a TLS close notification with a matching alert.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>jdk.tls.allowLegacyMasterSecret</code></a></th>
 *   <td>{@link #getJdkTlsAllowLegacyMasterSecret()}</td>
 *   <td>8u161+, 9.0.4+, 10&ndash;27</td>
 *   <td>Allow TLS handshakes without an extended master secret.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>jdk.tls.allowLegacyResumption</code></a></th>
 *   <td>{@link #getJdkTlsAllowLegacyResumption()}</td>
 *   <td>8u161+, 9.0.4+, 10&ndash;27</td>
 *   <td>Resume sessions established without an extended master secret.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>jdk.tls.allowUnsafeServerCertChange</code></a></th>
 *   <td>{@link #getJdkTlsAllowUnsafeServerCertChange()}</td>
 *   <td>8u25+, 9&ndash;27</td>
 *   <td>Allow unsafe server certificate changes during renegotiation.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>jdk.tls.client.cipherSuites</code></a></th>
 *   <td>{@link #getJdkTlsClientCipherSuites()}</td>
 *   <td>8u192+, 9&ndash;27</td>
 *   <td>Default TLS client cipher suites.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>jdk.tls.client.disableExtensions</code></a></th>
 *   <td>{@link #getJdkTlsClientDisableExtensions()}</td>
 *   <td>8u321+, 11.0.14+, 17&ndash;27</td>
 *   <td>TLS extensions disabled on the client.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>jdk.tls.client.enableCAExtension</code></a></th>
 *   <td>{@link #getJdkTlsClientEnableCaExtension()}</td>
 *   <td>8u281+, 11.0.10+, 15&ndash;27</td>
 *   <td>Send certificate authorities in the TLS client hello.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>jdk.tls.client.enableSessionTicketExtension</code></a></th>
 *   <td>{@link #getJdkTlsClientEnableSessionTicketExtension()}</td>
 *   <td>13&ndash;27</td>
 *   <td>Enable session tickets on the TLS client.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-F15D190D-85A1-4012-8FE3-060DBD90E579">
 *       <code>jdk.tls.client.enableStatusRequestExtension</code></a></th>
 *   <td>{@link #getJdkTlsClientEnableStatusRequestExtension()}</td>
 *   <td>8u261+, 9&ndash;27</td>
 *   <td>Request stapled OCSP responses from the server.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>jdk.tls.client.maxInboundCertificateChainLength</code></a></th>
 *   <td>{@link #getJdkTlsClientMaxInboundCertificateChainLength()}</td>
 *   <td>22&ndash;27</td>
 *   <td>Maximum server certificate chain length accepted by a client.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>jdk.tls.client.protocols</code></a></th>
 *   <td>{@link #getJdkTlsClientProtocols()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Default TLS client handshake protocols.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/javax/net/ssl/SSLParameters.html#jdk.tls.client.SignatureSchemes">
 *       <code>jdk.tls.client.SignatureSchemes</code></a></th>
 *   <td>{@link #getJdkTlsClientSignatureSchemes()}</td>
 *   <td>8u261+, 11.0.8+, 15&ndash;27</td>
 *   <td>TLS client signature schemes.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>jdk.tls.ephemeralDHKeySize</code></a></th>
 *   <td>{@link #getJdkTlsEphemeralDhKeySize()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Ephemeral Diffie-Hellman key size.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>jdk.tls.maxCertificateChainLength</code></a></th>
 *   <td>{@link #getJdkTlsMaxCertificateChainLength()}</td>
 *   <td>8u271+, 11.0.9+, 15.0.1+, 16&ndash;27</td>
 *   <td>Maximum certificate chain length during a TLS handshake.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>jdk.tls.maxHandshakeMessageSize</code></a></th>
 *   <td>{@link #getJdkTlsMaxHandshakeMessageSize()}</td>
 *   <td>8u271+, 11.0.9+, 15.0.1+, 16&ndash;27</td>
 *   <td>Maximum TLS handshake message size in bytes.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/javax/net/ssl/SSLParameters.html#jdk.tls.namedGroups">
 *       <code>jdk.tls.namedGroups</code></a></th>
 *   <td>{@link #getJdkTlsNamedGroups()}</td>
 *   <td>8u121+, 9&ndash;27</td>
 *   <td>Named groups for TLS key exchange.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>jdk.tls.rejectClientInitiatedRenegotiation</code></a></th>
 *   <td>{@link #getJdkTlsRejectClientInitiatedRenegotiation()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Reject client-initiated TLS renegotiation.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>jdk.tls.server.cipherSuites</code></a></th>
 *   <td>{@link #getJdkTlsServerCipherSuites()}</td>
 *   <td>8u192+, 9&ndash;27</td>
 *   <td>Default TLS server cipher suites.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>jdk.tls.server.disableExtensions</code></a></th>
 *   <td>{@link #getJdkTlsServerDisableExtensions()}</td>
 *   <td>8u321+, 11.0.14+, 17&ndash;27</td>
 *   <td>TLS extensions disabled on the server.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>jdk.tls.server.enableSessionTicketExtension</code></a></th>
 *   <td>{@link #getJdkTlsServerEnableSessionTicketExtension()}</td>
 *   <td>13&ndash;27</td>
 *   <td>Enable session tickets on the TLS server.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-3A540C8F-5EB7-4E96-9051-92A1E2D8AF37">
 *       <code>jdk.tls.server.enableStatusRequestExtension</code></a></th>
 *   <td>{@link #getJdkTlsServerEnableStatusRequestExtension()}</td>
 *   <td>8u261+, 9&ndash;27</td>
 *   <td>Send stapled OCSP responses to clients.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>jdk.tls.server.maxInboundCertificateChainLength</code></a></th>
 *   <td>{@link #getJdkTlsServerMaxInboundCertificateChainLength()}</td>
 *   <td>22&ndash;27</td>
 *   <td>Maximum client certificate chain length accepted by a server.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>jdk.tls.server.newSessionTicket</code></a></th>
 *   <td>{@link #getJdkTlsServerNewSessionTicket()}</td>
 *   <td>24&ndash;27</td>
 *   <td>TLS 1.3 ticket count (documented only). OpenJDK uses {@code jdk.tls.server.newSessionTicketCount}.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>jdk.tls.server.protocols</code></a></th>
 *   <td>{@link #getJdkTlsServerProtocols()}</td>
 *   <td>8u261+, 11&ndash;27</td>
 *   <td>Default TLS server handshake protocols.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>jdk.tls.server.sessionTicketTimeout</code></a></th>
 *   <td>{@link #getJdkTlsServerSessionTicketTimeout()}</td>
 *   <td>13&ndash;27</td>
 *   <td>Lifetime of cached sessions and tickets in seconds.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/javax/net/ssl/SSLParameters.html#jdk.tls.server.SignatureSchemes">
 *       <code>jdk.tls.server.SignatureSchemes</code></a></th>
 *   <td>{@link #getJdkTlsServerSignatureSchemes()}</td>
 *   <td>8u261+, 11.0.8+, 15&ndash;27</td>
 *   <td>TLS server signature schemes.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-3A540C8F-5EB7-4E96-9051-92A1E2D8AF37">
 *       <code>jdk.tls.stapling.cacheLifetime</code></a></th>
 *   <td>{@link #getJdkTlsStaplingCacheLifetime()}</td>
 *   <td>8u261+, 9&ndash;27</td>
 *   <td>Maximum lifetime of cached OCSP responses.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-3A540C8F-5EB7-4E96-9051-92A1E2D8AF37">
 *       <code>jdk.tls.stapling.cacheSize</code></a></th>
 *   <td>{@link #getJdkTlsStaplingCacheSize()}</td>
 *   <td>8u261+, 9&ndash;27</td>
 *   <td>Maximum number of cached OCSP responses.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-3A540C8F-5EB7-4E96-9051-92A1E2D8AF37">
 *       <code>jdk.tls.stapling.ignoreExtensions</code></a></th>
 *   <td>{@link #getJdkTlsStaplingIgnoreExtensions()}</td>
 *   <td>8u261+, 9&ndash;27</td>
 *   <td>Ignore client OCSP extensions when contacting the responder.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-3A540C8F-5EB7-4E96-9051-92A1E2D8AF37">
 *       <code>jdk.tls.stapling.responderOverride</code></a></th>
 *   <td>{@link #getJdkTlsStaplingResponderOverride()}</td>
 *   <td>8u261+, 9&ndash;27</td>
 *   <td>Override the responder URI in the certificate.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-3A540C8F-5EB7-4E96-9051-92A1E2D8AF37">
 *       <code>jdk.tls.stapling.responderURI</code></a></th>
 *   <td>{@link #getJdkTlsStaplingResponderUri()}</td>
 *   <td>8u261+, 9&ndash;27</td>
 *   <td>Default OCSP responder URI.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-3A540C8F-5EB7-4E96-9051-92A1E2D8AF37">
 *       <code>jdk.tls.stapling.responseTimeout</code></a></th>
 *   <td>{@link #getJdkTlsStaplingResponseTimeout()}</td>
 *   <td>8u261+, 9&ndash;27</td>
 *   <td>Time limit for obtaining OCSP responses.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>jdk.tls.useExtendedMasterSecret</code></a></th>
 *   <td>{@link #getJdkTlsUseExtendedMasterSecret()}</td>
 *   <td>8u161+, 9.0.4+, 10&ndash;27</td>
 *   <td>Enable the TLS extended master secret extension.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/util/zip/GZIPInputStream.html#jdk.util.gzip.tryReadAheadAfterTrailer">
 *       <code>jdk.util.gzip.tryReadAheadAfterTrailer</code></a></th>
 *   <td>{@link #getJdkUtilGzipTryReadAheadAfterTrailer()}</td>
 *   <td>27</td>
 *   <td>Read ahead after a GZIP trailer without checking {@code available()}.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/Thread.html#jdk.virtualThreadScheduler.maxPoolSize">
 *       <code>jdk.virtualThreadScheduler.maxPoolSize</code></a></th>
 *   <td>{@link #getJdkVirtualThreadSchedulerMaxPoolSize()}</td>
 *   <td>19&ndash;27</td>
 *   <td>Maximum worker threads for the virtual thread scheduler.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/Thread.html#jdk.virtualThreadScheduler.parallelism">
 *       <code>jdk.virtualThreadScheduler.parallelism</code></a></th>
 *   <td>{@link #getJdkVirtualThreadSchedulerParallelism()}</td>
 *   <td>19&ndash;27</td>
 *   <td>Target parallelism of the virtual thread scheduler.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.xml/module-summary.html#jdk.xml.cdataChunkSize">
 *       <code>jdk.xml.cdataChunkSize</code></a></th>
 *   <td>{@link #getJdkXmlCdataChunkSize()}</td>
 *   <td>9&ndash;27</td>
 *   <td>Chunk size for XML character data.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.xml/module-summary.html#jdk.xml.dtd.support">
 *       <code>jdk.xml.dtd.support</code></a></th>
 *   <td>{@link #getJdkXmlDtdSupport()}</td>
 *   <td>22&ndash;27</td>
 *   <td>Policy for processing document type definitions.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.xml/module-summary.html#jdk.xml.elementAttributeLimit">
 *       <code>jdk.xml.elementAttributeLimit</code></a></th>
 *   <td>{@link #getJdkXmlElementAttributeLimit()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Maximum attributes per XML element.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.xml/module-summary.html#jdk.xml.enableExtensionFunctions">
 *       <code>jdk.xml.enableExtensionFunctions</code></a></th>
 *   <td>{@link #getJdkXmlEnableExtensionFunctions()}</td>
 *   <td>8u161+, 9&ndash;27</td>
 *   <td>Allow XML extension functions.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.xml/module-summary.html#jdk.xml.entityExpansionLimit">
 *       <code>jdk.xml.entityExpansionLimit</code></a></th>
 *   <td>{@link #getJdkXmlEntityExpansionLimit()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Maximum XML entity expansions.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.xml/module-summary.html#jdk.xml.entityReplacementLimit">
 *       <code>jdk.xml.entityReplacementLimit</code></a></th>
 *   <td>{@link #getJdkXmlEntityReplacementLimit()}</td>
 *   <td>8u101+, 9&ndash;27</td>
 *   <td>Maximum nodes in XML entity replacements.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.xml/module-summary.html#jdk.xml.isStandalone">
 *       <code>jdk.xml.isStandalone</code></a></th>
 *   <td>{@link #getJdkXmlIsStandalone()}</td>
 *   <td>8u, 11.0.11+, 17&ndash;27</td>
 *   <td>Standalone output for the DOM serializer.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.xml/module-summary.html#jdk.xml.jdkcatalog.resolve">
 *       <code>jdk.xml.jdkcatalog.resolve</code></a></th>
 *   <td>{@link #getJdkXmlJdkCatalogResolve()}</td>
 *   <td>22&ndash;27</td>
 *   <td>Resolution policy for the built-in XML catalog.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.xml/module-summary.html#jdk.xml.maxElementDepth">
 *       <code>jdk.xml.maxElementDepth</code></a></th>
 *   <td>{@link #getJdkXmlMaxElementDepth()}</td>
 *   <td>8u11+, 9&ndash;27</td>
 *   <td>Maximum nesting depth of XML elements.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.xml/module-summary.html#jdk.xml.maxGeneralEntitySizeLimit">
 *       <code>jdk.xml.maxGeneralEntitySizeLimit</code></a></th>
 *   <td>{@link #getJdkXmlMaxGeneralEntitySizeLimit()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Maximum size of a general XML entity.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.xml/module-summary.html#jdk.xml.maxOccurLimit">
 *       <code>jdk.xml.maxOccurLimit</code></a></th>
 *   <td>{@link #getJdkXmlMaxOccurLimit()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Maximum content model nodes in XML schema validation.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.xml/module-summary.html#jdk.xml.maxParameterEntitySizeLimit">
 *       <code>jdk.xml.maxParameterEntitySizeLimit</code></a></th>
 *   <td>{@link #getJdkXmlMaxParameterEntitySizeLimit()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Maximum size of a parameter entity.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.xml/module-summary.html#jdk.xml.maxXMLNameLimit">
 *       <code>jdk.xml.maxXMLNameLimit</code></a></th>
 *   <td>{@link #getJdkXmlMaxXmlNameLimit()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Maximum XML name length.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.xml/module-summary.html#jdk.xml.overrideDefaultParser">
 *       <code>jdk.xml.overrideDefaultParser</code></a></th>
 *   <td>{@link #getJdkXmlOverrideDefaultParser()}</td>
 *   <td>8u161+, 9.0.4+, 10&ndash;27</td>
 *   <td>Allow third-party XML parser implementations.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.xml/module-summary.html#jdk.xml.resetSymbolTable">
 *       <code>jdk.xml.resetSymbolTable</code></a></th>
 *   <td>{@link #getJdkXmlResetSymbolTable()}</td>
 *   <td>9&ndash;27</td>
 *   <td>Reset the XML symbol table between parses.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.xml/module-summary.html#jdk.xml.totalEntitySizeLimit">
 *       <code>jdk.xml.totalEntitySizeLimit</code></a></th>
 *   <td>{@link #getJdkXmlTotalEntitySizeLimit()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Maximum combined size of XML entities.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.xml/module-summary.html#jdk.xml.xsltcIsStandalone">
 *       <code>jdk.xml.xsltcIsStandalone</code></a></th>
 *   <td>{@link #getJdkXmlXsltcIsStandalone()}</td>
 *   <td>17&ndash;27</td>
 *   <td>Standalone output for the XSLTC serializer.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>jsse.enableFFDHE</code></a></th>
 *   <td>{@link #getJsseEnableFfdhe()}</td>
 *   <td>8u261+, 9.0.4+, 10&ndash;27</td>
 *   <td>Negotiate finite field Diffie-Hellman groups.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>jsse.enableMFLNExtension</code></a></th>
 *   <td>{@link #getJsseEnableMflnExtension()}</td>
 *   <td>8u261+, 11.0.8+, 14&ndash;27</td>
 *   <td>Enable TLS maximum fragment length negotiation.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>jsse.enableSNIExtension</code></a></th>
 *   <td>{@link #getJsseEnableSniExtension()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Enable TLS server name indication.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>jsse.SSLEngine.acceptLargeFragments</code></a></th>
 *   <td>{@link #getJsseSslEngineAcceptLargeFragments()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Size SSL engine buffers for large TLS fragments.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#line.separator">
 *       <code>line.separator</code></a></th>
 *   <td>{@link #getLineSeparator()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Platform line separator.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#native.encoding">
 *       <code>native.encoding</code></a></th>
 *   <td>{@link #getNativeEncoding()}</td>
 *   <td>17&ndash;27</td>
 *   <td>Encoding derived from the host environment.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#address-cache-heading">
 *       <code>networkaddress.cache.negative.ttl</code></a></th>
 *   <td>{@link #getNetworkAddressCacheNegativeTtl()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Security property for caching failed name lookups, in seconds.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#address-cache-heading">
 *       <code>networkaddress.cache.stale.ttl</code></a></th>
 *   <td>{@link #getNetworkAddressCacheStaleTtl()}</td>
 *   <td>21&ndash;27</td>
 *   <td>Security property for retaining stale name lookups, in seconds.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#address-cache-heading">
 *       <code>networkaddress.cache.ttl</code></a></th>
 *   <td>{@link #getNetworkAddressCacheTtl()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Security property for caching successful name lookups, in seconds.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.xml.crypto/javax/xml/crypto/dsig/dom/DOMValidateContext.html#org.jcp.xml.dsig.secureValidation">
 *       <code>org.jcp.xml.dsig.secureValidation</code></a></th>
 *   <td>{@link #getOrgJcpXmlDsigSecureValidation()}</td>
 *   <td>8u401+, 11.0.22+, 17.0.10+, 21&ndash;27</td>
 *   <td>System override for XML signature secure validation.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/util/Spliterator.html#org.openjdk.java.util.stream.tripwire">
 *       <code>org.openjdk.java.util.stream.tripwire</code></a></th>
 *   <td>{@link #getOrgOpenJdkJavaUtilStreamTripwire()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Report boxing in primitive stream operations.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#os.arch">
 *       <code>os.arch</code></a></th>
 *   <td>{@link #getOsArch()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Operating system architecture.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#os.name">
 *       <code>os.name</code></a></th>
 *   <td>{@link #getOsName()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Operating system name.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#os.version">
 *       <code>os.version</code></a></th>
 *   <td>{@link #getOsVersion()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Operating system version.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#path.separator">
 *       <code>path.separator</code></a></th>
 *   <td>{@link #getPathSeparator()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Separator between entries in a path list.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#socksNonProxyHosts">
 *       <code>socksNonProxyHosts</code></a></th>
 *   <td>{@link #getSocksNonProxyHosts()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Hosts that bypass the SOCKS proxy.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#socksProxyHost">
 *       <code>socksProxyHost</code></a></th>
 *   <td>{@link #getSocksProxyHost()}</td>
 *   <td>8&ndash;27</td>
 *   <td>SOCKS proxy host.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#socksProxyPort">
 *       <code>socksProxyPort</code></a></th>
 *   <td>{@link #getSocksProxyPort()}</td>
 *   <td>8&ndash;27</td>
 *   <td>SOCKS proxy port.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#socksProxyVersion">
 *       <code>socksProxyVersion</code></a></th>
 *   <td>{@link #getSocksProxyVersion()}</td>
 *   <td>8&ndash;27</td>
 *   <td>SOCKS protocol version.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#stderr.encoding">
 *       <code>stderr.encoding</code></a></th>
 *   <td>{@link #getStdErrEncoding()}</td>
 *   <td>19&ndash;27</td>
 *   <td>Standard error encoding.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#stdin.encoding">
 *       <code>stdin.encoding</code></a></th>
 *   <td>{@link #getStdInEncoding()}</td>
 *   <td>25&ndash;27</td>
 *   <td>Standard input encoding.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#stdout.encoding">
 *       <code>stdout.encoding</code></a></th>
 *   <td>{@link #getStdOutEncoding()}</td>
 *   <td>19&ndash;27</td>
 *   <td>Standard output encoding.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/jdk.httpserver/module-summary.html#sun.net.httpserver.drainAmount">
 *       <code>sun.net.httpserver.drainAmount</code></a></th>
 *   <td>{@link #getSunNetHttpServerDrainAmount()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Maximum unread request bytes to discard for connection reuse.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/jdk.httpserver/module-summary.html#sun.net.httpserver.idleInterval">
 *       <code>sun.net.httpserver.idleInterval</code></a></th>
 *   <td>{@link #getSunNetHttpServerIdleInterval()}</td>
 *   <td>8&ndash;27</td>
 *   <td>HTTP server idle connection timeout.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/jdk.httpserver/module-summary.html#sun.net.httpserver.maxIdleConnections">
 *       <code>sun.net.httpserver.maxIdleConnections</code></a></th>
 *   <td>{@link #getSunNetHttpServerMaxIdleConnections()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Maximum idle HTTP server connections.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/jdk.httpserver/module-summary.html#sun.net.httpserver.maxReqHeaders">
 *       <code>sun.net.httpserver.maxReqHeaders</code></a></th>
 *   <td>{@link #getSunNetHttpServerMaxReqHeaders()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Maximum request header count.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/jdk.httpserver/module-summary.html#sun.net.httpserver.maxReqHeaderSize">
 *       <code>sun.net.httpserver.maxReqHeaderSize</code></a></th>
 *   <td>{@link #getSunNetHttpServerMaxReqHeaderSize()}</td>
 *   <td>8u431+, 11.0.25+, 17.0.13+, 21.0.5+, 23.0.1+, 24&ndash;27</td>
 *   <td>Maximum request header size in bytes.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/jdk.httpserver/module-summary.html#sun.net.httpserver.maxReqTime">
 *       <code>sun.net.httpserver.maxReqTime</code></a></th>
 *   <td>{@link #getSunNetHttpServerMaxReqTime()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Time limit for receiving a request.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/jdk.httpserver/module-summary.html#sun.net.httpserver.maxRspTime">
 *       <code>sun.net.httpserver.maxRspTime</code></a></th>
 *   <td>{@link #getSunNetHttpServerMaxRspTime()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Time limit for sending a response.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/jdk.httpserver/module-summary.html#sun.net.httpserver.nodelay">
 *       <code>sun.net.httpserver.nodelay</code></a></th>
 *   <td>{@link #getSunNetHttpServerNoDelay()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Disable Nagle's algorithm on HTTP server sockets.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/jdk.httpserver/module-summary.html#sun.net.httpserver.pathMatcher">
 *       <code>sun.net.httpserver.pathMatcher</code></a></th>
 *   <td>{@link #getSunNetHttpServerPathMatcher()}</td>
 *   <td>27</td>
 *   <td>Request path matching policy for HTTP server contexts.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/jdk.security.auth/com/sun/security/auth/module/Krb5LoginModule.html#sun.security.krb5.principal">
 *       <code>sun.security.krb5.principal</code></a></th>
 *   <td>{@link #getSunSecurityKrb5Principal()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Kerberos principal used by the login module.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>sun.security.ssl.allowLegacyHelloMessages</code></a></th>
 *   <td>{@link #getSunSecuritySslAllowLegacyHelloMessages()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Accept legacy TLS hello messages.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html#GUID-A41282C3-19A3-400A-A40F-86F4DA22ABA9__SYSTEMPROPERTIESANDCUSTOMIZEITEMSIN-DCEEB591">
 *       <code>sun.security.ssl.allowUnsafeRenegotiation</code></a></th>
 *   <td>{@link #getSunSecuritySslAllowUnsafeRenegotiation()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Allow unsafe TLS renegotiation.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/util/Locale.html#user.country">
 *       <code>user.country</code></a></th>
 *   <td>{@link #getUserCountry()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Default locale country or region.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#user.dir">
 *       <code>user.dir</code></a></th>
 *   <td>{@link #getUserDir()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Current working directory.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/util/Locale.html#user.extensions">
 *       <code>user.extensions</code></a></th>
 *   <td>{@link #getUserExtensions()}</td>
 *   <td>10&ndash;27</td>
 *   <td>Default locale extensions.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#user.home">
 *       <code>user.home</code></a></th>
 *   <td>{@link #getUserHome()}</td>
 *   <td>8&ndash;27</td>
 *   <td>User home directory.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/util/Locale.html#user.language">
 *       <code>user.language</code></a></th>
 *   <td>{@link #getUserLanguage()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Default locale language.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#user.name">
 *       <code>user.name</code></a></th>
 *   <td>{@link #getUserName()}</td>
 *   <td>8&ndash;27</td>
 *   <td>User account name.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://github.com/openjdk/jdk/blob/jdk-27-ga/src/java.base/share/classes/jdk/internal/util/StaticProperty.java#L103">
 *       <code>user.region</code></a></th>
 *   <td>{@link #getUserRegion()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Legacy override for locale country and variant.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/util/Locale.html#user.script">
 *       <code>user.script</code></a></th>
 *   <td>{@link #getUserScript()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Default locale script.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/util/TimeZone.html#user.timezone">
 *       <code>user.timezone</code></a></th>
 *   <td>{@link #getUserTimezone()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Default time zone identifier.</td>
 * </tr>
 * <tr>
 *   <th scope="row" style="text-align: left;"><a href=
 *       "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/util/Locale.html#user.variant">
 *       <code>user.variant</code></a></th>
 *   <td>{@link #getUserVariant()}</td>
 *   <td>8&ndash;27</td>
 *   <td>Default locale variant.</td>
 * </tr>
 * </tbody>
 * </table>
 *
 * @see <a href="https://docs.oracle.com/en/java/javase/27/docs/api/system-properties.html">Java 27 system properties</a>
 * @since 3.13.0
 */
public final class SystemProperties {

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.desktop/java/awt/TrayIcon.html#apple.awt.enableTemplateImages">apple.awt.enableTemplateImages</a>
     * @since 3.15.0
     */
    public static final String APPLE_AWT_ENABLE_TEMPLATE_IMAGES = "apple.awt.enableTemplateImages";

    /**
     * The System property name {@value}.
     * <p>
     * Not in Java 17 and above according to <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a> Javadoc.
     * </p>
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @deprecated Deprecated without replacement.
     */
    @Deprecated
    public static final String AWT_TOOLKIT = "awt.toolkit";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.naming/module-summary.html#com.sun.jndi.ldap.object.trustSerialData">com.sun.jndi.ldap.object.trustSerialData</a>
     * @since 3.15.0
     */
    public static final String COM_SUN_JNDI_LDAP_OBJECT_TRUST_SERIAL_DATA = "com.sun.jndi.ldap.object.trustSerialData";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/jdk.httpserver/com/sun/net/httpserver/spi/HttpServerProvider.html#com.sun.net.httpserver.HttpServerProvider">com.sun.net.httpserver.HttpServerProvider</a>
     * @since 3.15.0
     */
    public static final String COM_SUN_NET_HTTP_SERVER_HTTP_SERVER_PROVIDER = "com.sun.net.httpserver.HttpServerProvider";

    /**
     * The JDK-specific system property name {@value} for enabling certificate revocation checks.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String COM_SUN_NET_SSL_CHECK_REVOCATION = "com.sun.net.ssl.checkRevocation";

    /**
     * The JDK-specific system property name {@value} for enabling the PKIX provider to use CRL distribution points.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String COM_SUN_SECURITY_ENABLE_CRLDP = "com.sun.security.enableCRLDP";

    /**
     * The System property name {@value}.
     */
    public static final String FILE_ENCODING = "file.encoding";

    /**
     * The System property name {@value}.
     */
    public static final String FILE_SEPARATOR = "file.separator";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/net/doc-files/net-properties.html#ftp.nonProxyHosts">ftp.nonProxyHosts</a>
     * @since 3.15.0
     */
    public static final String FTP_NON_PROXY_HOST = "ftp.nonProxyHosts";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/net/doc-files/net-properties.html#ftp.proxyHost">ftp.proxyHost</a>
     * @since 3.15.0
     */
    public static final String FTP_PROXY_HOST = "ftp.proxyHost";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/net/doc-files/net-properties.html#ftp.proxyPort">ftp.proxyPort</a>
     * @since 3.15.0
     */
    public static final String FTP_PROXY_PORT = "ftp.proxyPort";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/net/doc-files/net-properties.html#http.agent">http.agent</a>
     * @since 3.15.0
     */
    public static final String HTTP_AGENT = "http.agent";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/net/doc-files/net-properties.html#auth.digest.cnonceRepeat">auth.digest.cnonceRepeat</a>
     * @since 3.15.0
     */
    public static final String HTTP_AUTH_DIGEST_CNONCE_REPEAT = "http.auth.digest.cnonceRepeat";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/net/doc-files/net-properties.html#reEnabledAlgorithms">http.auth.digest.reEnabledAlgorithms</a>
     * @since 3.15.0
     */
    public static final String HTTP_AUTH_DIGEST_RE_ENABLED_ALGORITHMS = "http.auth.digest.reEnabledAlgorithms";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/net/doc-files/net-properties.html#http.auth.digest.validateProxy">http.auth.digest.validateProxy</a>
     * @since 3.15.0
     */
    public static final String HTTP_AUTH_DIGEST_VALIDATE_PROXY = "http.auth.digest.validateProxy";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/net/doc-files/net-properties.html#http.auth.digest.validateServer">http.auth.digest.validateServer</a>
     * @since 3.15.0
     */
    public static final String HTTP_AUTH_DIGEST_VALIDATE_SERVER = "http.auth.digest.validateServer";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/net/doc-files/net-properties.html#http.auth.ntlm.domain">http.auth.ntlm.domain</a>
     * @since 3.15.0
     */
    public static final String HTTP_AUTH_NTLM_DOMAIN = "http.auth.ntlm.domain";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/net/doc-files/net-properties.html#http.keepAlive">http.keepAlive</a>
     * @since 3.15.0
     */
    public static final String HTTP_KEEP_ALIVE = "http.keepAlive";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/net/doc-files/net-properties.html#http.keepAlive.time.proxy">http.keepAlive.time.proxy</a>
     * @since 3.15.0
     */
    public static final String HTTP_KEEP_ALIVE_TIME_PROXY = "http.keepAlive.time.proxy";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/net/doc-files/net-properties.html#http.keepAlive.time.server">http.keepAlive.time.server</a>
     * @since 3.15.0
     */
    public static final String HTTP_KEEP_ALIVE_TIME_SERVER = "http.keepAlive.time.server";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/net/doc-files/net-properties.html#http.maxConnections">http.maxConnections</a>
     * @since 3.15.0
     */
    public static final String HTTP_MAX_CONNECTIONS = "http.maxConnections";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/net/doc-files/net-properties.html#http.maxRedirects">http.maxRedirects</a>
     * @since 3.15.0
     */
    public static final String HTTP_MAX_REDIRECTS = "http.maxRedirects";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/net/doc-files/net-properties.html#http.nonProxyHosts">http.nonProxyHosts</a>
     * @since 3.15.0
     */
    public static final String HTTP_NON_PROXY_HOSTS = "http.nonProxyHosts";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/net/doc-files/net-properties.html#http.proxyHost">http.proxyHost</a>
     * @since 3.15.0
     */
    public static final String HTTP_PROXY_HOST = "http.proxyHost";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/net/doc-files/net-properties.html#http.proxyPort">http.proxyPort</a>
     * @since 3.15.0
     */
    public static final String HTTP_PROXY_PORT = "http.proxyPort";

    /**
     * The system property name {@value} for the default HTTPS cipher suites.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String HTTPS_CIPHER_SUITES = "https.cipherSuites";

    /**
     * The system property name {@value} for the default HTTPS handshake protocols.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String HTTPS_PROTOCOLS = "https.protocols";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/net/doc-files/net-properties.html#https.proxyHost">https.proxyHost</a>
     * @since 3.15.0
     */
    public static final String HTTPS_PROXY_HOST = "https.proxyHost";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/net/doc-files/net-properties.html#https.proxyPort">https.proxyPort</a>
     * @since 3.15.0
     */
    public static final String HTTPS_PROXY_PORT = "https.proxyPort";

    /**
     * The System property name {@value}.
     * <p>
     * Not in Java 17 and above according to <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a> Javadoc.
     * </p>
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @deprecated Deprecated without replacement.
     */
    @Deprecated
    public static final String JAVA_AWT_FONTS = "java.awt.fonts";

    /**
     * The System property name {@value}.
     * <p>
     * Not in Java 17 and above according to <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a> Javadoc.
     * </p>
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @deprecated Deprecated without replacement.
     */
    @Deprecated
    public static final String JAVA_AWT_GRAPHICSENV = "java.awt.graphicsenv";

    /**
     * The System property name {@value}.
     * <p>
     * Not in Java 17 and above according to <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a> Javadoc.
     * </p>
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @deprecated Deprecated without replacement.
     */
    @Deprecated
    public static final String JAVA_AWT_HEADLESS = "java.awt.headless";

    /**
     * The System property name {@value}.
     * <p>
     * Not in Java 17 and above according to <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a> Javadoc.
     * </p>
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @deprecated Deprecated without replacement.
     */
    @Deprecated
    public static final String JAVA_AWT_PRINTERJOB = "java.awt.printerjob";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">java.class.path</a>
     */
    public static final String JAVA_CLASS_PATH = "java.class.path";

    /**
     * The System property name {@value}.
     */
    public static final String JAVA_CLASS_VERSION = "java.class.version";

    /**
     * The System property name {@value}.
     * <p>
     * Not in Java 17 and above according to <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a> Javadoc.
     * </p>
     *
     * @see <a href="https://bugs.openjdk.org/browse/JDK-8305998">JDK-8305998</a>
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @deprecated Deprecated without replacement.
     */
    @Deprecated
    public static final String JAVA_COMPILER = "java.compiler";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/net/ContentHandler.html#java.content.handler.pkgs">java.content.handler.pkgs</a>
     * @since 3.15.0
     */
    public static final String JAVA_CONTENT_HANDLER_PKGS = "java.content.handler.pkgs";

    /**
     * The System property name {@value}.
     * <p>
     * Not in Java 17 and above according to <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a> Javadoc.
     * </p>
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @deprecated Deprecated without replacement.
     */
    @Deprecated
    public static final String JAVA_ENDORSED_DIRS = "java.endorsed.dirs";

    /**
     * The System property name {@value}.
     * <p>
     * Not in Java 17 and above according to <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a> Javadoc.
     * </p>
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @deprecated Deprecated without replacement.
     */
    @Deprecated
    public static final String JAVA_EXT_DIRS = "java.ext.dirs";

    /**
     * The System property name {@value}.
     */
    public static final String JAVA_HOME = "java.home";

    /**
     * The System property name {@value}.
     */
    public static final String JAVA_IO_TMPDIR = "java.io.tmpdir";

    /**
     * The System property name {@value}.
     */
    public static final String JAVA_LIBRARY_PATH = "java.library.path";

    /**
     * The System property name {@value}.
     */
    public static final String JAVA_LOCALE_PROVIDERS = "java.locale.providers";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/util/Locale.html#java.locale.useOldISOCodes">java.locale.useOldISOCodes</a>
     * @since 3.15.0
     */
    public static final String JAVA_LOCALE_USE_OLD_ISO_CODES = "java.locale.useOldISOCodes";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/net/doc-files/net-properties.html#java.net.preferIPv4Stack">java.net.preferIPv4Stack</a>
     * @since 3.15.0
     */
    public static final String JAVA_NET_PREFER_IPV4_STACK = "java.net.preferIPv4Stack";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/net/doc-files/net-properties.html#java.net.preferIPv6Addresses">java.net.preferIPv6Addresses</a>
     * @since 3.15.0
     */
    public static final String JAVA_NET_PREFER_IPV6_ADDRESSES = "java.net.preferIPv6Addresses";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/net/doc-files/net-properties.html#java.net.socks.password">java.net.socks.password</a>
     * @since 3.15.0
     */
    public static final String JAVA_NET_SOCKS_PASSWORD = "java.net.socks.password";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/net/doc-files/net-properties.html#java.net.socks.username">java.net.socks.username</a>
     * @since 3.15.0
     */
    public static final String JAVA_NET_SOCKS_USER_NAME = "java.net.socks.username";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/net/doc-files/net-properties.html#java.net.useSystemProxies">java.net.useSystemProxies</a>
     * @since 3.15.0
     */
    public static final String JAVA_NET_USE_SYSTEM_PROXIES = "java.net.useSystemProxies";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/nio/channels/AsynchronousChannelGroup.html#java.nio.channels.DefaultThreadPool.initialSize">java.nio.channels.DefaultThreadPool.initialSize</a>
     * @since 3.15.0
     */
    public static final String JAVA_NIO_CHANNELS_DEFAULT_THREAD_POOL_INITIAL_SIZE = "java.nio.channels.DefaultThreadPool.initialSize";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/nio/channels/AsynchronousChannelGroup.html#java.nio.channels.DefaultThreadPool.threadFactory">java.nio.channels.DefaultThreadPool.threadFactory</a>
     * @since 3.15.0
     */
    public static final String JAVA_NIO_CHANNELS_DEFAULT_THREAD_POOL_THREAD_FACTORY = "java.nio.channels.DefaultThreadPool.threadFactory";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/nio/channels/spi/AsynchronousChannelProvider.html#java.nio.channels.spi.AsynchronousChannelProvider">java.nio.channels.spi.AsynchronousChannelProvider</a>
     * @since 3.15.0
     */
    public static final String JAVA_NIO_CHANNELS_SPI_ASYNCHRONOUS_CHANNEL_PROVIDER = "java.nio.channels.spi.AsynchronousChannelProvider";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/nio/channels/spi/SelectorProvider.html#java.nio.channels.spi.SelectorProvider">java.nio.channels.spi.SelectorProvider</a>
     * @since 3.15.0
     */
    public static final String JAVA_NIO_CHANNELS_SPI_SELECTOR_PROVIDER = "java.nio.channels.spi.SelectorProvider";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/nio/file/spi/FileSystemProvider.html#java.nio.file.spi.DefaultFileSystemProvider">java.nio.file.spi.DefaultFileSystemProvider</a>
     * @since 3.15.0
     */
    public static final String JAVA_NIO_FILE_SPI_DEFAULT_FILE_SYSTEM_PROVIDER = "java.nio.file.spi.DefaultFileSystemProvider";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/util/Properties.html#java.properties.date">java.properties.date</a>
     * @since 3.15.0
     */
    public static final String JAVA_PROPERTIES_DATE = "java.properties.date";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/net/URL.html#java.protocol.handler.pkgs">java.protocol.handler.pkgs</a>
     * @since 3.15.0
     */
    public static final String JAVA_PROTOCOL_HANDLER_PKGS = "java.protocol.handler.pkgs";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.rmi/java/rmi/server/RMIClassLoader.html#java.rmi.server.codebase">java.rmi.server.codebase</a>
     * @since 3.15.0
     */
    public static final String JAVA_RMI_SERVER_CODEBASE = "java.rmi.server.codebase";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.rmi/java/rmi/server/RMISocketFactory.html#java.rmi.server.hostname">java.rmi.server.hostname</a>
     * @since 3.15.0
     */
    public static final String JAVA_RMI_SERVER_HOST_NAME = "java.rmi.server.hostname";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.rmi/java/rmi/server/ObjID.html#java.rmi.server.randomIDs">java.rmi.server.randomIDs</a>
     * @since 3.15.0
     */
    public static final String JAVA_RMI_SERVER_RANDOM_IDS = "java.rmi.server.randomIDs";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.rmi/java/rmi/server/RMIClassLoader.html#java.rmi.server.RMIClassLoaderSpi">java.rmi.server.RMIClassLoaderSpi</a>
     * @since 3.15.0
     */
    public static final String JAVA_RMI_SERVER_RMI_CLASS_LOADER_SPI = "java.rmi.server.RMIClassLoaderSpi";

    /**
     * The System property name {@value}.
     */
    public static final String JAVA_RUNTIME_NAME = "java.runtime.name";

    /**
     * The System property name {@value}.
     */
    public static final String JAVA_RUNTIME_VERSION = "java.runtime.version";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/jdk.security.auth/com/sun/security/auth/login/ConfigFile.html#java.security.auth.login.config">java.security.auth.login.config</a>
     * @since 3.15.0
     */
    public static final String JAVA_SECURITY_AUTH_LOGIN_CONFIG = "java.security.auth.login.config";

    /**
     * The System property name {@value}.
     *
     * @see <a href= "https://docs.oracle.com/en/java/javase/24/docs/api/system-properties.html">java.security.krb5.conf</a>
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/24/docs/api/java.security.jgss/javax/security/auth/kerberos/package-summary.html#java.security.krb5.conf">package
     *      javax.security.auth.kerberos conf</a>
     * @since 3.18.0
     */
    public static final String JAVA_SECURITY_KERBEROS_CONF = "java.security.krb5.conf";

    /**
     * The System property name {@value}.
     *
     * @see <a href= "https://docs.oracle.com/en/java/javase/24/docs/api/system-properties.html">java.security.krb5.kdc</a>
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/24/docs/api/java.security.jgss/javax/security/auth/kerberos/package-summary.html#java.security.krb5.kdc">package
     *      javax.security.auth.kerberos KDC</a>
     * @since 3.18.0
     */
    public static final String JAVA_SECURITY_KERBEROS_KDC = "java.security.krb5.kdc";

    /**
     * The System property name {@value}.
     *
     * @see <a href= "https://docs.oracle.com/en/java/javase/24/docs/api/system-properties.html">java.security.krb5.realm</a>
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/24/docs/api/java.security.jgss/javax/security/auth/kerberos/package-summary.html#java.security.krb5.realm">package
     *      javax.security.auth.kerberos realm</a>
     * @since 3.18.0
     */
    public static final String JAVA_SECURITY_KERBEROS_REALM = "java.security.krb5.realm";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/24/security/troubleshooting-security.html">java.security.debug</a>
     * @since 3.18.0
     */
    public static final String JAVA_SECURITY_DEBUG = "java.security.debug";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/lang/SecurityManager.html#java.security.manager">java.security.manager</a>
     * @since 3.15.0
     */
    public static final String JAVA_SECURITY_MANAGER = "java.security.manager";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/lang/System.html#java.specification.maintenance.version">java.specification.maintenance.version</a>
     * @since 3.15.0
     */
    public static final String JAVA_SPECIFICATION_MAINTENANCE_VERSION = "java.specification.maintenance.version";

    /**
     * The System property name {@value}.
     */
    public static final String JAVA_SPECIFICATION_NAME = "java.specification.name";

    /**
     * The System property name {@value}.
     */
    public static final String JAVA_SPECIFICATION_VENDOR = "java.specification.vendor";

    /**
     * The System property name {@value}.
     */
    public static final String JAVA_SPECIFICATION_VERSION = "java.specification.version";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/lang/ClassLoader.html#java.system.class.loader">java.system.class.loader</a>
     * @since 3.15.0
     */
    public static final String JAVA_SYSTEM_CLASS_LOADER = "java.system.class.loader";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/time/zone/ZoneRulesProvider.html#java.time.zone.DefaultZoneRulesProvider">java.time.zone.DefaultZoneRulesProvider</a>
     * @since 3.15.0
     */
    public static final String JAVA_TIME_ZONE_DEFAULT_ZONE_RULES_PROVIDER = "java.time.zone.DefaultZoneRulesProvider";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/util/concurrent/ForkJoinPool.html#java.util.concurrent.ForkJoinPool.common.exceptionHandler">java.util.concurrent.ForkJoinPool.common.exceptionHandler</a>
     * @since 3.15.0
     */
    public static final String JAVA_UTIL_CONCURRENT_FORK_JOIN_POOL_COMMON_EXCEPTION_HANDLER = "java.util.concurrent.ForkJoinPool.common.exceptionHandler";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/util/concurrent/ForkJoinPool.html#java.util.concurrent.ForkJoinPool.common.maximumSpares">java.util.concurrent.ForkJoinPool.common.maximumSpares</a>
     * @since 3.15.0
     */
    public static final String JAVA_UTIL_CONCURRENT_FORK_JOIN_POOL_COMMON_MAXIMUM_SPARES = "java.util.concurrent.ForkJoinPool.common.maximumSpares";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/util/concurrent/ForkJoinPool.html#java.util.concurrent.ForkJoinPool.common.parallelism">java.util.concurrent.ForkJoinPool.common.parallelism</a>
     * @since 3.15.0
     */
    public static final String JAVA_UTIL_CONCURRENT_FORK_JOIN_POOL_COMMON_PARALLELISM = "java.util.concurrent.ForkJoinPool.common.parallelism";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/util/concurrent/ForkJoinPool.html#java.util.concurrent.ForkJoinPool.common.threadFactory">java.util.concurrent.ForkJoinPool.common.threadFactory</a>
     * @since 3.15.0
     */
    public static final String JAVA_UTIL_CONCURRENT_FORK_JOIN_POOL_COMMON_THREAD_FACTORY = "java.util.concurrent.ForkJoinPool.common.threadFactory";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/util/Currency.html#java.util.currency.data">java.util.currency.data</a>
     * @since 3.15.0
     */
    public static final String JAVA_UTIL_CURRENCY_DATA = "java.util.currency.data";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.logging/java/util/logging/LogManager.html#java.util.logging.config.class">java.util.logging.config.class</a>
     * @since 3.15.0
     */
    public static final String JAVA_UTIL_LOGGING_CONFIG_CLASS = "java.util.logging.config.class";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.logging/java/util/logging/LogManager.html#java.util.logging.config.file">java.util.logging.config.file</a>
     * @since 3.15.0
     */
    public static final String JAVA_UTIL_LOGGING_CONFIG_FILE = "java.util.logging.config.file";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.logging/java/util/logging/SimpleFormatter.html#java.util.logging.SimpleFormatter.format">java.util.logging.SimpleFormatter.format</a>
     * @since 3.15.0
     */
    public static final String JAVA_UTIL_LOGGING_SIMPLE_FORMATTER_FORMAT = "java.util.logging.SimpleFormatter.format";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.prefs/java/util/prefs/Preferences.html#java.util.prefs.PreferencesFactory">java.util.prefs.PreferencesFactory</a>
     */
    public static final String JAVA_UTIL_PREFS_PREFERENCES_FACTORY = "java.util.prefs.PreferencesFactory";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/util/PropertyResourceBundle.html#java.util.PropertyResourceBundle.encoding">java.util.PropertyResourceBundle.encoding</a>
     * @since 3.15.0
     */
    public static final String JAVA_UTIL_PROPERTY_RESOURCE_BUNDLE_ENCODING = "java.util.PropertyResourceBundle.encoding";

    /**
     * The System property name {@value}.
     */
    public static final String JAVA_VENDOR = "java.vendor";

    /**
     * The System property name {@value}.
     */
    public static final String JAVA_VENDOR_URL = "java.vendor.url";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/lang/System.html#java.vendor.version">java.vendor.version</a>
     * @since 3.15.0
     */
    public static final String JAVA_VENDOR_VERSION = "java.vendor.version";

    /**
     * The System property name {@value}.
     */
    public static final String JAVA_VERSION = "java.version";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.base/java/lang/System.html#java.version.date">java.version.date</a>
     * @since 3.15.0
     */
    public static final String JAVA_VERSION_DATE = "java.version.date";

    /**
     * The System property name {@value}.
     */
    public static final String JAVA_VM_INFO = "java.vm.info";

    /**
     * The System property name {@value}.
     */
    public static final String JAVA_VM_NAME = "java.vm.name";

    /**
     * The System property name {@value}.
     */
    public static final String JAVA_VM_SPECIFICATION_NAME = "java.vm.specification.name";

    /**
     * The System property name {@value}.
     */
    public static final String JAVA_VM_SPECIFICATION_VENDOR = "java.vm.specification.vendor";

    /**
     * The System property name {@value}.
     */
    public static final String JAVA_VM_SPECIFICATION_VERSION = "java.vm.specification.version";

    /**
     * The System property name {@value}.
     */
    public static final String JAVA_VM_VENDOR = "java.vm.vendor";

    /**
     * The System property name {@value}.
     */
    public static final String JAVA_VM_VERSION = "java.vm.version";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.xml/module-summary.html#java.xml.config.file">java.xml</a>
     * @since 3.15.0
     */
    public static final String JAVA_XML_CONFIG_FILE = "java.xml.config.file";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.desktop/java/awt/Toolkit.html#javax.accessibility.assistive_technologies">javax.accessibility.assistive_technologies</a>
     * @since 3.15.0
     */
    public static final String JAVAX_ACCESSIBILITY_ASSISTIVE_TECHNOLOGIES = "javax.accessibility.assistive_technologies";

    /**
     * The system property name {@value} for JSSE debug tracing.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JAVAX_NET_DEBUG = "javax.net.debug";

    /**
     * The system property name {@value} for the default key store location.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JAVAX_NET_SSL_KEY_STORE = "javax.net.ssl.keyStore";

    /**
     * The system property name {@value} for the default key store password.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JAVAX_NET_SSL_KEY_STORE_PASSWORD = "javax.net.ssl.keyStorePassword";

    /**
     * The system property name {@value} for the default key store provider.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JAVAX_NET_SSL_KEY_STORE_PROVIDER = "javax.net.ssl.keyStoreProvider";

    /**
     * The system property name {@value} for the default key store type.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JAVAX_NET_SSL_KEY_STORE_TYPE = "javax.net.ssl.keyStoreType";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/java.base/javax/net/ssl/SSLSessionContext.html#javax.net.ssl.sessionCacheSize">javax.net.ssl.sessionCacheSize</a>
     * @since 3.15.0
     */
    public static final String JAVAX_NET_SSL_SESSION_CACHE_SIZE = "javax.net.ssl.sessionCacheSize";

    /**
     * The system property name {@value} for the default trust store location.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JAVAX_NET_SSL_TRUST_STORE = "javax.net.ssl.trustStore";

    /**
     * The system property name {@value} for the default trust store password.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JAVAX_NET_SSL_TRUST_STORE_PASSWORD = "javax.net.ssl.trustStorePassword";

    /**
     * The system property name {@value} for the default trust store provider.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JAVAX_NET_SSL_TRUST_STORE_PROVIDER = "javax.net.ssl.trustStoreProvider";

    /**
     * The system property name {@value} for the default trust store type.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JAVAX_NET_SSL_TRUST_STORE_TYPE = "javax.net.ssl.trustStoreType";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.rmi/javax/rmi/ssl/SslRMIClientSocketFactory.html#javax.rmi.ssl.client.enabledCipherSuites">javax.rmi.ssl.client.enabledCipherSuites</a>
     * @since 3.15.0
     */
    public static final String JAVAX_RMI_SSL_CLIENT_ENABLED_CIPHER_SUITES = "javax.rmi.ssl.client.enabledCipherSuites";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.rmi/javax/rmi/ssl/SslRMIClientSocketFactory.html#javax.rmi.ssl.client.enabledProtocols">javax.rmi.ssl.client.enabledProtocols</a>
     * @since 3.15.0
     */
    public static final String JAVAX_RMI_SSL_CLIENT_ENABLED_PROTOCOLS = "javax.rmi.ssl.client.enabledProtocols";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.security.jgss/org/ietf/jgss/package-summary.html#javax.security.auth.useSubjectCredsOnly">javax.security.auth.useSubjectCredsOnly</a>
     * @since 3.15.0
     */
    public static final String JAVAX_SECURITY_AUTH_USE_SUBJECT_CREDS_ONLY = "javax.security.auth.useSubjectCredsOnly";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.smartcardio/javax/smartcardio/TerminalFactory.html#javax.smartcardio.TerminalFactory.DefaultType">javax.smartcardio.TerminalFactory.DefaultType</a>
     * @since 3.15.0
     */
    public static final String JAVAX_SMART_CARD_IO_TERMINAL_FACTORY_DEFAULT_TYPE = "javax.smartcardio.TerminalFactory.DefaultType";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/java.sql/java/sql/DriverManager.html#jdbc.drivers">jdbc.drivers</a>
     * @since 3.15.0
     */
    public static final String JDBC_DRIVERS = "jdbc.drivers";

    /**
     * The system property {@value} that overrides the security property of the same name.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/security/MessageDigest.html#jdk.crypto.disabledAlgorithms">
     *      jdk.crypto.disabledAlgorithms</a>
     * @since 3.23.0
     */
    public static final String JDK_CRYPTO_DISABLED_ALGORITHMS = "jdk.crypto.disabledAlgorithms";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.http.auth.proxying.disabledSchemes</a>
     * @since 3.15.0
     */
    public static final String JDK_HTTP_AUTH_PROXYING_DISABLED_SCHEMES = "jdk.http.auth.proxying.disabledSchemes";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.http.auth.tunneling.disabledSchemes</a>
     * @since 3.15.0
     */
    public static final String JDK_HTTP_AUTH_TUNNELING_DISABLED_SCHEMES = "jdk.http.auth.tunneling.disabledSchemes";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.httpclient.allowRestrictedHeaders</a>
     * @since 3.15.0
     */
    public static final String JDK_HTTP_CLIENT_ALLOW_RESTRICTED_HEADERS = "jdk.httpclient.allowRestrictedHeaders";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.httpclient.auth.retrylimit</a>
     * @since 3.15.0
     */
    public static final String JDK_HTTP_CLIENT_AUTH_RETRY_LIMIT = "jdk.httpclient.auth.retrylimit";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.httpclient.bufsize</a>
     * @since 3.15.0
     */
    public static final String JDK_HTTP_CLIENT_BUF_SIZE = "jdk.httpclient.bufsize";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.httpclient.connectionPoolSize</a>
     * @since 3.15.0
     */
    public static final String JDK_HTTP_CLIENT_CONNECTION_POOL_SIZE = "jdk.httpclient.connectionPoolSize";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.httpclient.connectionWindowSize</a>
     * @since 3.15.0
     */
    public static final String JDK_HTTP_CLIENT_CONNECTION_WINDOW_SIZE = "jdk.httpclient.connectionWindowSize";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.httpclient.disableRetryConnect</a>
     * @since 3.15.0
     */
    public static final String JDK_HTTP_CLIENT_DISABLE_RETRY_CONNECT = "jdk.httpclient.disableRetryConnect";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.httpclient.enableAllMethodRetry</a>
     * @since 3.15.0
     */
    public static final String JDK_HTTP_CLIENT_ENABLE_ALL_METHOD_RETRY = "jdk.httpclient.enableAllMethodRetry";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.httpclient.enablepush</a>
     * @since 3.15.0
     */
    public static final String JDK_HTTP_CLIENT_ENABLE_PUSH = "jdk.httpclient.enablepush";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.httpclient.hpack.maxheadertablesize</a>
     * @since 3.15.0
     */
    public static final String JDK_HTTP_CLIENT_HPACK_MAX_HEADER_TABLE_SIZE = "jdk.httpclient.hpack.maxheadertablesize";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.httpclient.HttpClient.log</a>
     * @since 3.15.0
     */
    public static final String JDK_HTTP_CLIENT_HTTP_CLIENT_LOG = "jdk.httpclient.HttpClient.log";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.httpclient.keepalive.timeout</a>
     * @since 3.15.0
     */
    public static final String JDK_HTTP_CLIENT_KEEP_ALIVE_TIMEOUT = "jdk.httpclient.keepalive.timeout";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.httpclient.keepalive.timeout.h2</a>
     * @since 3.15.0
     */
    public static final String JDK_HTTP_CLIENT_KEEP_ALIVE_TIMEOUT_H2 = "jdk.httpclient.keepalive.timeout.h2";

    /**
     * The system property name {@value} for the HTTP/3 idle connection timeout in seconds.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.keepalive.timeout.h3">
     *      jdk.httpclient.keepalive.timeout.h3</a>
     * @since 3.23.0
     */
    public static final String JDK_HTTP_CLIENT_KEEP_ALIVE_TIMEOUT_H3 = "jdk.httpclient.keepalive.timeout.h3";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.httpclient.maxframesize</a>
     * @since 3.15.0
     */
    public static final String JDK_HTTP_CLIENT_MAX_FRAME_SIZE = "jdk.httpclient.maxframesize";

    /**
     * The system property name {@value} for the limit on HTTP header fields added to the HPACK dynamic table.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.maxLiteralWithIndexing">
     *      jdk.httpclient.maxLiteralWithIndexing</a>
     * @since 3.23.0
     */
    public static final String JDK_HTTP_CLIENT_MAX_LITERAL_WITH_INDEXING = "jdk.httpclient.maxLiteralWithIndexing";

    /**
     * The system property name {@value} for the maximum number of interim HTTP responses.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.maxNonFinalResponses">
     *      jdk.httpclient.maxNonFinalResponses</a>
     * @since 3.23.0
     */
    public static final String JDK_HTTP_CLIENT_MAX_NON_FINAL_RESPONSES = "jdk.httpclient.maxNonFinalResponses";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.httpclient.maxstreams</a>
     * @since 3.15.0
     */
    public static final String JDK_HTTP_CLIENT_MAX_STREAMS = "jdk.httpclient.maxstreams";

    /**
     * The system property name {@value} for the maximum QPACK decoder table size in bytes.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.qpack.decoderMaxTableCapacity">
     *      jdk.httpclient.qpack.decoderMaxTableCapacity</a>
     * @since 3.23.0
     */
    public static final String JDK_HTTP_CLIENT_QPACK_DECODER_MAX_TABLE_CAPACITY = "jdk.httpclient.qpack.decoderMaxTableCapacity";

    /**
     * The system property name {@value} for the maximum QPACK encoder table size in bytes.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.qpack.encoderTableCapacityLimit">
     *      jdk.httpclient.qpack.encoderTableCapacityLimit</a>
     * @since 3.23.0
     */
    public static final String JDK_HTTP_CLIENT_QPACK_ENCODER_TABLE_CAPACITY_LIMIT = "jdk.httpclient.qpack.encoderTableCapacityLimit";

    /**
     * The system property name {@value} for the default maximum transmission unit for QUIC connections.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.quic.defaultMTU">
     *      jdk.httpclient.quic.defaultMTU</a>
     * @since 3.23.0
     */
    public static final String JDK_HTTP_CLIENT_QUIC_DEFAULT_MTU = "jdk.httpclient.quic.defaultMTU";

    /**
     * The system property name {@value} for the maximum number of unacknowledged QUIC bytes in flight.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.quic.maxBytesInFlight">
     *      jdk.httpclient.quic.maxBytesInFlight</a>
     * @since 3.23.0
     */
    public static final String JDK_HTTP_CLIENT_QUIC_MAX_BYTES_IN_FLIGHT = "jdk.httpclient.quic.maxBytesInFlight";

    /**
     * The system property name {@value} for the initial QUIC connection flow control limit in bytes.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.quic.maxInitialData">
     *      jdk.httpclient.quic.maxInitialData</a>
     * @since 3.23.0
     */
    public static final String JDK_HTTP_CLIENT_QUIC_MAX_INITIAL_DATA = "jdk.httpclient.quic.maxInitialData";

    /**
     * The system property name {@value} for the initial QUIC response timeout in seconds.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.quic.maxInitialTimeout">
     *      jdk.httpclient.quic.maxInitialTimeout</a>
     * @since 3.23.0
     */
    public static final String JDK_HTTP_CLIENT_QUIC_MAX_INITIAL_TIMEOUT = "jdk.httpclient.quic.maxInitialTimeout";

    /**
     * The system property name {@value} for the initial QUIC stream flow control limit in bytes.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.quic.maxStreamInitialData">
     *      jdk.httpclient.quic.maxStreamInitialData</a>
     * @since 3.23.0
     */
    public static final String JDK_HTTP_CLIENT_QUIC_MAX_STREAM_INITIAL_DATA = "jdk.httpclient.quic.maxStreamInitialData";

    /**
     * The system property name {@value} for the QUIC client socket receive buffer size in bytes.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.quic.receiveBufferSize">
     *      jdk.httpclient.quic.receiveBufferSize</a>
     * @since 3.23.0
     */
    public static final String JDK_HTTP_CLIENT_QUIC_RECEIVE_BUFFER_SIZE = "jdk.httpclient.quic.receiveBufferSize";

    /**
     * The system property name {@value} for the QUIC client socket send buffer size in bytes.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.httpclient.quic.sendBufferSize">
     *      jdk.httpclient.quic.sendBufferSize</a>
     * @since 3.23.0
     */
    public static final String JDK_HTTP_CLIENT_QUIC_SEND_BUFFER_SIZE = "jdk.httpclient.quic.sendBufferSize";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.httpclient.receiveBufferSize</a>
     * @since 3.15.0
     */
    public static final String JDK_HTTP_CLIENT_RECEIVE_BUFFER_SIZE = "jdk.httpclient.receiveBufferSize";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.httpclient.redirects.retrylimit</a>
     * @since 3.15.0
     */
    public static final String JDK_HTTP_CLIENT_REDIRECTS_RETRY_LIMIT = "jdk.httpclient.redirects.retrylimit";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.httpclient.sendBufferSize</a>
     * @since 3.15.0
     */
    public static final String JDK_HTTP_CLIENT_SEND_BUFFER_SIZE = "jdk.httpclient.sendBufferSize";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.httpclient.websocket.writeBufferSize</a>
     * @since 3.15.0
     */
    public static final String JDK_HTTP_CLIENT_WEB_SOCKET_WRITE_BUFFER_SIZE = "jdk.httpclient.websocket.writeBufferSize";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.httpclient.windowsize</a>
     * @since 3.15.0
     */
    public static final String JDK_HTTP_CLIENT_WINDOW_SIZE = "jdk.httpclient.windowsize";

    /**
     * The system property name {@value} for the maximum HTTP response header section size.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/27/docs/api/java.net.http/module-summary.html#jdk.http.maxHeaderSize">
     *      jdk.http.maxHeaderSize</a>
     * @since 3.23.0
     */
    public static final String JDK_HTTP_MAX_HEADER_SIZE = "jdk.http.maxHeaderSize";

    /**
     * The system property name {@value} for the scope of HTTP server exchange attributes.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/27/docs/api/jdk.httpserver/module-summary.html#jdk.httpserver.attributes">
     *      jdk.httpserver.attributes</a>
     * @since 3.23.0
     */
    public static final String JDK_HTTP_SERVER_ATTRIBUTES = "jdk.httpserver.attributes";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.httpserver.maxConnections</a>
     * @since 3.15.0
     */
    public static final String JDK_HTTP_SERVER_MAX_CONNECTIONS = "jdk.httpserver.maxConnections";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.https.negotiate.cbt</a>
     * @since 3.15.0
     */
    public static final String JDK_HTTPS_NEGOTIATE_CBT = "jdk.https.negotiate.cbt";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.includeInExceptions</a>
     * @since 3.15.0
     */
    public static final String JDK_INCLUDE_IN_EXCEPTIONS = "jdk.includeInExceptions";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.internal.httpclient.disableHostnameVerification</a>
     * @since 3.15.0
     */
    public static final String JDK_INTERNAL_HTTP_CLIENT_DISABLE_HOST_NAME_VERIFICATION = "jdk.internal.httpclient.disableHostnameVerification";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.io.permissionsUseCanonicalPath</a>
     * @since 3.15.0
     */
    public static final String JDK_IO_PERMISSIONS_USE_CANONICAL_PATH = "jdk.io.permissionsUseCanonicalPath";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.jndi.ldap.object.factoriesFilter</a>
     * @since 3.15.0
     */
    public static final String JDK_JNDI_LDAP_OBJECT_FACTORIES_FILTER = "jdk.jndi.ldap.object.factoriesFilter";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.jndi.object.factoriesFilter</a>
     * @since 3.15.0
     */
    public static final String JDK_JNDI_OBJECT_FACTORIES_FILTER = "jdk.jndi.object.factoriesFilter";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.jndi.rmi.object.factoriesFilter</a>
     * @since 3.15.0
     */
    public static final String JDK_JNDI_RMI_OBJECT_FACTORIES_FILTER = "jdk.jndi.rmi.object.factoriesFilter";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.module.main</a>
     * @since 3.15.0
     */
    public static final String JDK_MODULE_MAIN = "jdk.module.main";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.module.main.class</a>
     * @since 3.15.0
     */
    public static final String JDK_MODULE_MAIN_CLASS = "jdk.module.main.class";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.module.path</a>
     * @since 3.15.0
     */
    public static final String JDK_MODULE_PATH = "jdk.module.path";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.module.upgrade.path</a>
     * @since 3.15.0
     */
    public static final String JDK_MODULE_UPGRADE_PATH = "jdk.module.upgrade.path";

    /**
     * The system property name {@value} for the FTP fallback when opening non-local file URLs.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#jdk.net.file.ftpfallback">
     *      jdk.net.file.ftpfallback</a>
     * @since 3.23.0
     */
    public static final String JDK_NET_FILE_FTP_FALLBACK = "jdk.net.file.ftpfallback";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.net.unixdomain.tmpdir</a>
     * @since 3.15.0
     */
    public static final String JDK_NET_UNIX_DOMAIN_TMPDIR = "jdk.net.unixdomain.tmpdir";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @since 3.15.0
     */
    public static final String JDK_NET_URL_CLASS_PATH_SHOW_IGNORED_CLASS_PATH_ENTRIES = "jdk.net.URLClassPath.showIgnoredClassPathEntries";

    /**
     * The system property name {@value} for the maximum number of pending events per watch key.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/nio/file/WatchService.html#jdk.nio.file.WatchService.maxEventsPerPoll">
     *      jdk.nio.file.WatchService.maxEventsPerPoll</a>
     * @since 3.23.0
     */
    public static final String JDK_NIO_FILE_WATCH_SERVICE_MAX_EVENTS_PER_POLL = "jdk.nio.file.WatchService.maxEventsPerPoll";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.serialFilter</a>
     * @since 3.15.0
     */
    public static final String JDK_SERIAL_FILTER = "jdk.serialFilter";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.serialFilterFactory</a>
     * @since 3.15.0
     */
    public static final String JDK_SERIAL_FILTER_FACTORY = "jdk.serialFilterFactory";

    /**
     * The JDK-specific system property name {@value} for acknowledging a received {@code close_notify} alert.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_ACKNOWLEDGE_CLOSE_NOTIFY = "jdk.tls.acknowledgeCloseNotify";

    /**
     * The JDK-specific system property name {@value} for allowing TLS handshakes without the extended master secret extension.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_ALLOW_LEGACY_MASTER_SECRET = "jdk.tls.allowLegacyMasterSecret";

    /**
     * The JDK-specific system property name {@value} for allowing resumption of TLS sessions without an extended master secret.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_ALLOW_LEGACY_RESUMPTION = "jdk.tls.allowLegacyResumption";

    /**
     * The JDK-specific system property name {@value} for allowing unsafe server certificate changes during TLS renegotiation.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_ALLOW_UNSAFE_SERVER_CERT_CHANGE = "jdk.tls.allowUnsafeServerCertChange";

    /**
     * The JDK-specific system property name {@value} for the default TLS client cipher suites.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_CLIENT_CIPHER_SUITES = "jdk.tls.client.cipherSuites";

    /**
     * The JDK-specific system property name {@value} for the TLS extensions disabled on the client.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_CLIENT_DISABLE_EXTENSIONS = "jdk.tls.client.disableExtensions";

    /**
     * The JDK-specific system property name {@value} for sending the certificate authorities extension in the TLS client hello.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_CLIENT_ENABLE_CA_EXTENSION = "jdk.tls.client.enableCAExtension";

    /**
     * The JDK-specific system property name {@value} for enabling TLS session tickets on the client.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_CLIENT_ENABLE_SESSION_TICKET_EXTENSION = "jdk.tls.client.enableSessionTicketExtension";

    /**
     * The JDK-specific system property name {@value} for enabling OCSP stapling on the client.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_CLIENT_ENABLE_STATUS_REQUEST_EXTENSION = "jdk.tls.client.enableStatusRequestExtension";

    /**
     * The JDK-specific system property name {@value} for the maximum server certificate chain length a client accepts.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_CLIENT_MAX_INBOUND_CERTIFICATE_CHAIN_LENGTH = "jdk.tls.client.maxInboundCertificateChainLength";

    /**
     * The JDK-specific system property name {@value} for the default TLS client handshake protocols.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_CLIENT_PROTOCOLS = "jdk.tls.client.protocols";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.tls.client.SignatureSchemes</a>
     * @since 3.15.0
     */
    public static final String JDK_TLS_CLIENT_SIGNATURE_SCHEMES = "jdk.tls.client.SignatureSchemes";

    /**
     * The JDK-specific system property name {@value} for the ephemeral Diffie-Hellman key size.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_EPHEMERAL_DH_KEY_SIZE = "jdk.tls.ephemeralDHKeySize";

    /**
     * The JDK-specific system property name {@value} for the maximum certificate chain length accepted during a TLS handshake.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_MAX_CERTIFICATE_CHAIN_LENGTH = "jdk.tls.maxCertificateChainLength";

    /**
     * The JDK-specific system property name {@value} for the maximum TLS handshake message size in bytes.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_MAX_HANDSHAKE_MESSAGE_SIZE = "jdk.tls.maxHandshakeMessageSize";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.tls.namedGroups</a>
     * @since 3.15.0
     */
    public static final String JDK_TLS_NAMED_GROUPS = "jdk.tls.namedGroups";

    /**
     * The JDK-specific system property name {@value} for rejecting client-initiated TLS renegotiation.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_REJECT_CLIENT_INITIATED_RENEGOTIATION = "jdk.tls.rejectClientInitiatedRenegotiation";

    /**
     * The JDK-specific system property name {@value} for the default TLS server cipher suites.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_SERVER_CIPHER_SUITES = "jdk.tls.server.cipherSuites";

    /**
     * The JDK-specific system property name {@value} for the TLS extensions disabled on the server.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_SERVER_DISABLE_EXTENSIONS = "jdk.tls.server.disableExtensions";

    /**
     * The JDK-specific system property name {@value} for enabling TLS session tickets on the server.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_SERVER_ENABLE_SESSION_TICKET_EXTENSION = "jdk.tls.server.enableSessionTicketExtension";

    /**
     * The JDK-specific system property name {@value} for enabling OCSP stapling on the server.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_SERVER_ENABLE_STATUS_REQUEST_EXTENSION = "jdk.tls.server.enableStatusRequestExtension";

    /**
     * The JDK-specific system property name {@value} for the maximum client certificate chain length a server accepts.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_SERVER_MAX_INBOUND_CERTIFICATE_CHAIN_LENGTH = "jdk.tls.server.maxInboundCertificateChainLength";

    /**
     * The JDK-specific system property name {@value} for the number of TLS 1.3 resumption tickets issued per session.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_SERVER_NEW_SESSION_TICKET = "jdk.tls.server.newSessionTicket";

    /**
     * The JDK-specific system property name {@value} for the default TLS server handshake protocols.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_SERVER_PROTOCOLS = "jdk.tls.server.protocols";

    /**
     * The JDK-specific system property name {@value} for the lifetime of cached TLS sessions and resumption tickets in seconds.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_SERVER_SESSION_TICKET_TIMEOUT = "jdk.tls.server.sessionTicketTimeout";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.tls.server.SignatureSchemes</a>
     * @since 3.15.0
     */
    public static final String JDK_TLS_SERVER_SIGNATURE_SCHEMES = "jdk.tls.server.SignatureSchemes";

    /**
     * The JDK-specific system property name {@value} for the maximum lifetime of a cached OCSP response.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_STAPLING_CACHE_LIFETIME = "jdk.tls.stapling.cacheLifetime";

    /**
     * The JDK-specific system property name {@value} for the maximum number of cached OCSP responses.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_STAPLING_CACHE_SIZE = "jdk.tls.stapling.cacheSize";

    /**
     * The JDK-specific system property name {@value} for suppressing the forwarding of client OCSP extensions.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_STAPLING_IGNORE_EXTENSIONS = "jdk.tls.stapling.ignoreExtensions";

    /**
     * The JDK-specific system property name {@value} for overriding the OCSP responder URI in a certificate.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_STAPLING_RESPONDER_OVERRIDE = "jdk.tls.stapling.responderOverride";

    /**
     * The JDK-specific system property name {@value} for the default OCSP responder URI.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_STAPLING_RESPONDER_URI = "jdk.tls.stapling.responderURI";

    /**
     * The JDK-specific system property name {@value} for the time limit for obtaining OCSP responses.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_STAPLING_RESPONSE_TIMEOUT = "jdk.tls.stapling.responseTimeout";

    /**
     * The JDK-specific system property name {@value} for enabling the TLS extended master secret extension.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JDK_TLS_USE_EXTENDED_MASTER_SECRET = "jdk.tls.useExtendedMasterSecret";

    /**
     * The system property name {@value} for reading ahead after a GZIP member trailer.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/util/zip/GZIPInputStream.html#jdk.util.gzip.tryReadAheadAfterTrailer">
     *      jdk.util.gzip.tryReadAheadAfterTrailer</a>
     * @since 3.23.0
     */
    public static final String JDK_UTIL_GZIP_TRY_READ_AHEAD_AFTER_TRAILER = "jdk.util.gzip.tryReadAheadAfterTrailer";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.virtualThreadScheduler.maxPoolSize</a>
     * @since 3.15.0
     */
    public static final String JDK_VIRTUAL_THREAD_SCHEDULER_MAXPOOLSIZE = "jdk.virtualThreadScheduler.maxPoolSize";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.virtualThreadScheduler.parallelism</a>
     * @since 3.15.0
     */
    public static final String JDK_VIRTUAL_THREAD_SCHEDULER_PARALLELISM = "jdk.virtualThreadScheduler.parallelism";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.xml.cdataChunkSize</a>
     * @since 3.15.0
     */
    public static final String JDK_XML_CDATA_CHUNK_SIZE = "jdk.xml.cdataChunkSize";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.xml.dtd.support</a>
     * @since 3.15.0
     */
    public static final String JDK_XML_DTD_SUPPORT = "jdk.xml.dtd.support";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.xml.elementAttributeLimit</a>
     * @since 3.15.0
     */
    public static final String JDK_XML_ELEMENT_ATTRIBUTE_LIMIT = "jdk.xml.elementAttributeLimit";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.xml.enableExtensionFunctions</a>
     * @since 3.15.0
     */
    public static final String JDK_XML_ENABLE_EXTENSION_FUNCTIONS = "jdk.xml.enableExtensionFunctions";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.xml.entityExpansionLimit</a>
     * @since 3.15.0
     */
    public static final String JDK_XML_ENTITY_EXPANSION_LIMIT = "jdk.xml.entityExpansionLimit";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.xml.entityReplacementLimit</a>
     * @since 3.15.0
     */
    public static final String JDK_XML_ENTITY_REPLACEMENT_LIMIT = "jdk.xml.entityReplacementLimit";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.xml.isStandalone</a>
     * @since 3.15.0
     */
    public static final String JDK_XML_IS_STANDALONE = "jdk.xml.isStandalone";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.xml.jdkcatalog.resolve</a>
     * @since 3.15.0
     */
    public static final String JDK_XML_JDK_CATALOG_RESOLVE = "jdk.xml.jdkcatalog.resolve";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.xml.maxElementDepth</a>
     * @since 3.15.0
     */
    public static final String JDK_XML_MAX_ELEMENT_DEPTH = "jdk.xml.maxElementDepth";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.xml.maxGeneralEntitySizeLimit</a>
     * @since 3.15.0
     */
    public static final String JDK_XML_MAX_GENERAL_ENTITY_SIZE_LIMIT = "jdk.xml.maxGeneralEntitySizeLimit";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.xml.maxOccurLimit</a>
     * @since 3.15.0
     */
    public static final String JDK_XML_MAX_OCCUR_LIMIT = "jdk.xml.maxOccurLimit";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.xml.maxParameterEntitySizeLimit</a>
     * @since 3.15.0
     */
    public static final String JDK_XML_MAX_PARAMETER_ENTITY_SIZE_LIMIT = "jdk.xml.maxParameterEntitySizeLimit";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.xml.maxXMLNameLimit</a>
     * @since 3.15.0
     */
    public static final String JDK_XML_MAX_XML_NAME_LIMIT = "jdk.xml.maxXMLNameLimit";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.xml.overrideDefaultParser</a>
     * @since 3.15.0
     */
    public static final String JDK_XML_OVERRIDE_DEFAULT_PARSER = "jdk.xml.overrideDefaultParser";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.xml.resetSymbolTable</a>
     * @since 3.15.0
     */
    public static final String JDK_XML_RESET_SYMBOL_TABLE = "jdk.xml.resetSymbolTable";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.xml.totalEntitySizeLimit</a>
     * @since 3.15.0
     */
    public static final String JDK_XML_TOTAL_ENTITY_SIZE_LIMIT = "jdk.xml.totalEntitySizeLimit";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">jdk.xml.xsltcIsStandalone</a>
     * @since 3.15.0
     */
    public static final String JDK_XML_XSLTC_IS_STANDALONE = "jdk.xml.xsltcIsStandalone";

    /**
     * The JDK-specific system property name {@value} for enabling finite field Diffie-Hellman ephemeral group negotiation.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JSSE_ENABLE_FFDHE = "jsse.enableFFDHE";

    /**
     * The JDK-specific system property name {@value} for enabling the maximum fragment length negotiation extension.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JSSE_ENABLE_MFLN_EXTENSION = "jsse.enableMFLNExtension";

    /**
     * The JDK-specific system property name {@value} for enabling the server name indication extension.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JSSE_ENABLE_SNI_EXTENSION = "jsse.enableSNIExtension";

    /**
     * The JDK-specific system property name {@value} for sizing SSL engine buffers to accommodate large TLS fragments.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String JSSE_SSL_ENGINE_ACCEPT_LARGE_FRAGMENTS = "jsse.SSLEngine.acceptLargeFragments";

    /**
     * The System property name {@value}.
     */
    public static final String LINE_SEPARATOR = "line.separator";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">native.encoding</a>
     * @since 3.15.0
     */
    public static final String NATIVE_ENCODING = "native.encoding";

    /**
     * The Java security property name {@value} for the time to live of unsuccessful host name lookups.
     *
     * @see java.net.InetAddress
     * @see Security#getProperty(String)
     * @since 3.15.0
     */
    public static final String NETWORK_ADDRESS_CACHE_NEGATIVE_TTL = "networkaddress.cache.negative.ttl";

    /**
     * The Java security property name {@value} for the time to live of stale host name cache entries.
     *
     * @see java.net.InetAddress
     * @see Security#getProperty(String)
     * @since 3.15.0
     */
    public static final String NETWORK_ADDRESS_CACHE_STALE_TTL = "networkaddress.cache.stale.ttl";

    /**
     * The Java security property name {@value} for the time to live of successful host name lookups.
     *
     * @see java.net.InetAddress
     * @see Security#getProperty(String)
     * @since 3.15.0
     */
    public static final String NETWORK_ADDRESS_CACHE_TTL = "networkaddress.cache.ttl";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">org.jcp.xml.dsig.secureValidation</a>
     * @since 3.15.0
     */
    public static final String ORG_JCP_XML_DSIG_SECURE_VALIDATION = "org.jcp.xml.dsig.secureValidation";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">org.openjdk.java.util.stream.tripwire</a>
     * @since 3.15.0
     */
    public static final String ORG_OPENJDK_JAVA_UTIL_STREAM_TRIPWIRE = "org.openjdk.java.util.stream.tripwire";

    /**
     * The System property name {@value}.
     */
    public static final String OS_ARCH = "os.arch";

    /**
     * The System property name {@value}.
     */
    public static final String OS_NAME = "os.name";

    /**
     * The System property name {@value}.
     */
    public static final String OS_VERSION = "os.version";

    /**
     * The System property name {@value}.
     */
    public static final String PATH_SEPARATOR = "path.separator";

    /**
     * The system property name {@value} for hosts that bypass the SOCKS proxy.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/net/doc-files/net-properties.html#socksNonProxyHosts">
     *      socksNonProxyHosts</a>
     * @since 3.23.0
     */
    public static final String SOCKS_NON_PROXY_HOSTS = "socksNonProxyHosts";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @since 3.15.0
     */
    public static final String SOCKS_PROXY_HOST = "socksProxyHost";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @since 3.15.0
     */
    public static final String SOCKS_PROXY_PORT = "socksProxyPort";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @since 3.15.0
     */
    public static final String SOCKS_PROXY_VERSION = "socksProxyVersion";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @since 3.15.0
     */
    public static final String STDERR_ENCODING = "stderr.encoding";

    /**
     * The system property name {@value} for the standard input encoding.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/27/docs/api/java.base/java/lang/System.html#stdin.encoding">
     *      stdin.encoding</a>
     * @since 3.23.0
     */
    public static final String STDIN_ENCODING = "stdin.encoding";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @since 3.15.0
     */
    public static final String STDOUT_ENCODING = "stdout.encoding";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/jdk.httpserver/module-summary.html#sun.net.httpserver.drainAmount">sun.net.httpserver.drainAmount</a>
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @since 3.15.0
     */
    public static final String SUN_NET_HTTP_SERVER_DRAIN_AMOUNT = "sun.net.httpserver.drainAmount";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/jdk.httpserver/module-summary.html#sun.net.httpserver.idleInterval">sun.net.httpserver.idleInterval</a>
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @since 3.15.0
     */
    public static final String SUN_NET_HTTP_SERVER_IDLE_INTERVAL = "sun.net.httpserver.idleInterval";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/jdk.httpserver/module-summary.html#sun.net.httpserver.maxIdleConnections">sun.net.httpserver.maxIdleConnections</a>
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @since 3.15.0
     */
    public static final String SUN_NET_HTTP_SERVER_MAX_IDLE_CONNECTIONS = "sun.net.httpserver.maxIdleConnections";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/jdk.httpserver/module-summary.html#sun.net.httpserver.maxReqHeaders">sun.net.httpserver.maxReqHeaders</a>
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @since 3.15.0
     */
    public static final String SUN_NET_HTTP_SERVER_MAX_REQ_HEADERS = "sun.net.httpserver.maxReqHeaders";

    /**
     * The system property name {@value} for the maximum HTTP request header section size.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/27/docs/api/jdk.httpserver/module-summary.html#sun.net.httpserver.maxReqHeaderSize">
     *      sun.net.httpserver.maxReqHeaderSize</a>
     * @since 3.23.0
     */
    public static final String SUN_NET_HTTP_SERVER_MAX_REQ_HEADER_SIZE = "sun.net.httpserver.maxReqHeaderSize";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/jdk.httpserver/module-summary.html#sun.net.httpserver.maxReqTime">sun.net.httpserver.maxReqTime</a>
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @since 3.15.0
     */
    public static final String SUN_NET_HTTP_SERVER_MAX_REQ_TIME = "sun.net.httpserver.maxReqTime";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/jdk.httpserver/module-summary.html#sun.net.httpserver.maxRspTime">sun.net.httpserver.maxRspTime</a>
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @since 3.15.0
     */
    public static final String SUN_NET_HTTP_SERVER_MAX_RSP_TIME = "sun.net.httpserver.maxRspTime";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/jdk.httpserver/module-summary.html#sun.net.httpserver.nodelay">sun.net.httpserver.nodelay</a>
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @since 3.15.0
     */
    public static final String SUN_NET_HTTP_SERVER_NO_DELAY = "sun.net.httpserver.nodelay";

    /**
     * The system property name {@value} for the HTTP server path matching scheme.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/27/docs/api/jdk.httpserver/module-summary.html#sun.net.httpserver.pathMatcher">
     *      sun.net.httpserver.pathMatcher</a>
     * @since 3.23.0
     */
    public static final String SUN_NET_HTTP_SERVER_PATH_MATCHER = "sun.net.httpserver.pathMatcher";

    /**
     * The System property name {@value}.
     *
     * @see <a href=
     *      "https://docs.oracle.com/en/java/javase/25/docs/api/jdk.httpserver/module-summary.html#sun.security.krb5.principal">sun.security.krb5.principal</a>
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @since 3.15.0
     */
    public static final String SUN_SECURITY_KRB5_PRINCIPAL = "sun.security.krb5.principal";

    /**
     * The JDK-specific system property name {@value} for allowing legacy TLS hello messages.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String SUN_SECURITY_SSL_ALLOW_LEGACY_HELLO_MESSAGES = "sun.security.ssl.allowLegacyHelloMessages";

    /**
     * The JDK-specific system property name {@value} for allowing unsafe TLS renegotiation.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/27/security/java-secure-socket-extension-jsse-reference-guide.html">JSSE Reference Guide</a>
     * @since 3.23.0
     */
    public static final String SUN_SECURITY_SSL_ALLOW_UNSAFE_RENEGOTIATION = "sun.security.ssl.allowUnsafeRenegotiation";

    /**
     * The System property name {@value}.
     */
    public static final String USER_COUNTRY = "user.country";

    /**
     * The System property name {@value}.
     */
    public static final String USER_DIR = "user.dir";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @since 3.15.0
     */
    public static final String USER_EXTENSIONS = "user.extensions";

    /**
     * The System property name {@value}.
     */
    public static final String USER_HOME = "user.home";

    /**
     * The System property name {@value}.
     */
    public static final String USER_LANGUAGE = "user.language";

    /**
     * The System property name {@value}.
     */
    public static final String USER_NAME = "user.name";

    /**
     * The System property name {@value}.
     */
    public static final String USER_REGION = "user.region";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @since 3.15.0
     */
    public static final String USER_SCRIPT = "user.script";

    /**
     * The System property name {@value}.
     */
    public static final String USER_TIMEZONE = "user.timezone";

    /**
     * The System property name {@value}.
     *
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @since 3.15.0
     */
    public static final String USER_VARIANT = "user.variant";

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getAppleAwtEnableTemplateImages() {
        return getProperty(APPLE_AWT_ENABLE_TEMPLATE_IMAGES);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @see #AWT_TOOLKIT
     * @deprecated Deprecated without replacement.
     */
    @Deprecated
    public static String getAwtToolkit() {
        return getProperty(AWT_TOOLKIT);
    }

    /**
     * Gets the current value for the property named {@code "SimpleClassName.Key"} as a {@code boolean}.
     *
     * <p>
     * If the property is absent, empty, or inaccessible, this method returns the supplied default.
     * Otherwise, it parses the value using {@link Boolean#parseBoolean(String)}.
     * </p>
     *
     * @param clazz           The class whose simple name prefixes the key.
     * @param key             The subkey.
     * @param defaultIfAbsent The default value supplier, or {@code null} to use {@code false}.
     * @return The parsed property value or the default.
     * @see Boolean#parseBoolean(String)
     * @see Class#getSimpleName()
     * @since 3.19.0
     */
    public static boolean getBoolean(final Class<?> clazz, final String key, final BooleanSupplier defaultIfAbsent) {
        return getBoolean(toKey(clazz, key, true), defaultIfAbsent);
    }

    /**
     * Gets the current value for the property named {@code key} as a {@code boolean}.
     *
     * <p>
     * If the property is absent, empty, or inaccessible, this method returns the supplied default.
     * Otherwise, it parses the value using {@link Boolean#parseBoolean(String)}.
     * </p>
     *
     * @param key             The system property name.
     * @param defaultIfAbsent The default value supplier, or {@code null} to use {@code false}.
     * @return The parsed property value or the default.
     * @see Boolean#parseBoolean(String)
     */
    public static boolean getBoolean(final String key, final BooleanSupplier defaultIfAbsent) {
        final String str = getProperty(key);
        return str == null ? defaultIfAbsent != null && defaultIfAbsent.getAsBoolean() : Boolean.parseBoolean(str);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getComSunJndiLdapObjectTrustSerialData() {
        return getProperty(COM_SUN_JNDI_LDAP_OBJECT_TRUST_SERIAL_DATA);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getComSunNetHttpServerHttpServerProvider() {
        return getProperty(COM_SUN_NET_HTTP_SERVER_HTTP_SERVER_PROVIDER);
    }

    /**
     * Gets the current value of the {@value #COM_SUN_NET_SSL_CHECK_REVOCATION} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #COM_SUN_NET_SSL_CHECK_REVOCATION
     * @since 3.23.0
     */
    public static String getComSunNetSslCheckRevocation() {
        return getProperty(COM_SUN_NET_SSL_CHECK_REVOCATION);
    }

    /**
     * Gets the current value of the {@value #COM_SUN_SECURITY_ENABLE_CRLDP} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #COM_SUN_SECURITY_ENABLE_CRLDP
     * @since 3.23.0
     */
    public static String getComSunSecurityEnableCrldp() {
        return getProperty(COM_SUN_SECURITY_ENABLE_CRLDP);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getFileEncoding() {
        return getProperty(FILE_ENCODING);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getFileSeparator() {
        return getProperty(FILE_SEPARATOR);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getFtpNonProxyHost() {
        return getProperty(FTP_NON_PROXY_HOST);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getFtpProxyHost() {
        return getProperty(FTP_PROXY_HOST);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getFtpProxyPort() {
        return getProperty(FTP_PROXY_PORT);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getHttpAgent() {
        return getProperty(HTTP_AGENT);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getHttpAuthDigestCnonceRepeat() {
        return getProperty(HTTP_AUTH_DIGEST_CNONCE_REPEAT);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getHttpAuthDigestReenabledAlgorithms() {
        return getProperty(HTTP_AUTH_DIGEST_RE_ENABLED_ALGORITHMS);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getHttpAuthDigestValidateProxy() {
        return getProperty(HTTP_AUTH_DIGEST_VALIDATE_PROXY);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getHttpAuthDigestValidateServer() {
        return getProperty(HTTP_AUTH_DIGEST_VALIDATE_SERVER);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getHttpAuthNtlmDomain() {
        return getProperty(HTTP_AUTH_NTLM_DOMAIN);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getHttpKeepAlive() {
        return getProperty(HTTP_KEEP_ALIVE);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getHttpKeepAliveTimeProxy() {
        return getProperty(HTTP_KEEP_ALIVE_TIME_PROXY);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getHttpKeepAliveTimeServer() {
        return getProperty(HTTP_KEEP_ALIVE_TIME_SERVER);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getHttpMaxConnections() {
        return getProperty(HTTP_MAX_CONNECTIONS);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getHttpMaxRedirects() {
        return getProperty(HTTP_MAX_REDIRECTS);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getHttpNonProxyHosts() {
        return getProperty(HTTP_NON_PROXY_HOSTS);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getHttpProxyHost() {
        return getProperty(HTTP_PROXY_HOST);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getHttpProxyPort() {
        return getProperty(HTTP_PROXY_PORT);
    }

    /**
     * Gets the current value of the {@value #HTTPS_CIPHER_SUITES} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #HTTPS_CIPHER_SUITES
     * @since 3.23.0
     */
    public static String getHttpsCipherSuites() {
        return getProperty(HTTPS_CIPHER_SUITES);
    }

    /**
     * Gets the current value of the {@value #HTTPS_PROTOCOLS} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #HTTPS_PROTOCOLS
     * @since 3.23.0
     */
    public static String getHttpsProtocols() {
        return getProperty(HTTPS_PROTOCOLS);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getHttpsProxyHost() {
        return getProperty(HTTPS_PROXY_HOST);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getHttpsProxyPort() {
        return getProperty(HTTPS_PROXY_PORT);
    }

    /**
     * Gets the current value for the property named {@code "SimpleClassName.Key"} as an {@code int}.
     *
     * <p>
     * If the property is absent, empty, or inaccessible, this method returns the supplied default.
     * Otherwise, it parses the value using {@link Integer#parseInt(String)}.
     * </p>
     *
     * @param clazz           The class whose simple name prefixes the key.
     * @param key             The subkey.
     * @param defaultIfAbsent The default value supplier, or {@code null} to use {@code 0}.
     * @return The parsed property value or the default.
     * @throws NumberFormatException if the non-empty property value cannot be parsed as an {@code int}.
     * @see Integer#parseInt(String)
     * @see Class#getSimpleName()
     * @since 3.19.0
     */
    public static int getInt(final Class<?> clazz, final String key, final IntSupplier defaultIfAbsent) {
        return getInt(toKey(clazz, key, true), defaultIfAbsent);
    }

    /**
     * Gets the current value for the property named {@code key} as an {@code int}.
     *
     * <p>
     * If the property is absent, empty, or inaccessible, this method returns the supplied default.
     * Otherwise, it parses the value using {@link Integer#parseInt(String)}.
     * </p>
     *
     * @param key             The system property name.
     * @param defaultIfAbsent The default value supplier, or {@code null} to use {@code 0}.
     * @return The parsed property value or the default.
     * @throws NumberFormatException if the non-empty property value cannot be parsed as an {@code int}.
     * @see Integer#parseInt(String)
     */
    public static int getInt(final String key, final IntSupplier defaultIfAbsent) {
        final String str = getProperty(key);
        return str == null ? defaultIfAbsent != null ? defaultIfAbsent.getAsInt() : 0 : Integer.parseInt(str);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @see #JAVA_AWT_FONTS
     * @deprecated Deprecated without replacement.
     */
    @Deprecated
    public static String getJavaAwtFonts() {
        return getProperty(JAVA_AWT_FONTS);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @deprecated Deprecated without replacement.
     */
    @Deprecated
    public static String getJavaAwtGraphicsenv() {
        return getProperty(JAVA_AWT_GRAPHICSENV);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @see #JAVA_AWT_HEADLESS
     * @deprecated Deprecated without replacement.
     */
    @Deprecated
    public static String getJavaAwtHeadless() {
        return getProperty(JAVA_AWT_HEADLESS);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @see #JAVA_AWT_PRINTERJOB
     * @deprecated Deprecated without replacement.
     */
    @Deprecated
    public static String getJavaAwtPrinterjob() {
        return getProperty(JAVA_AWT_PRINTERJOB);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">java.class.path</a>
     * @see #JAVA_CLASS_PATH
     */
    public static String getJavaClassPath() {
        return getProperty(JAVA_CLASS_PATH);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getJavaClassVersion() {
        return getProperty(JAVA_CLASS_VERSION);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @see <a href="https://bugs.openjdk.org/browse/JDK-8305998">JDK-8305998</a>
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @deprecated Deprecated without replacement.
     */
    @Deprecated
    public static String getJavaCompiler() {
        return getProperty(JAVA_COMPILER);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaContentHandlerPkgs() {
        return getProperty(JAVA_CONTENT_HANDLER_PKGS);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @deprecated Deprecated without replacement.
     */
    @Deprecated
    public static String getJavaEndorsedDirs() {
        return getProperty(JAVA_ENDORSED_DIRS);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @see <a href="https://docs.oracle.com/en/java/javase/25/docs/api/system-properties.html">System Properties</a>
     * @see #JAVA_EXT_DIRS
     * @deprecated Deprecated without replacement.
     */
    @Deprecated
    public static String getJavaExtDirs() {
        return getProperty(JAVA_EXT_DIRS);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getJavaHome() {
        return getProperty(JAVA_HOME);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getJavaIoTmpdir() {
        return getProperty(JAVA_IO_TMPDIR);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getJavaLibraryPath() {
        return getProperty(JAVA_LIBRARY_PATH);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     * <p>
     * Java 9 and above.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getJavaLocaleProviders() {
        return getProperty(JAVA_LOCALE_PROVIDERS);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaLocaleUseOldIsoCodes() {
        return getProperty(JAVA_LOCALE_USE_OLD_ISO_CODES);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaNetPreferIpv4Stack() {
        return getProperty(JAVA_NET_PREFER_IPV4_STACK);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaNetPreferIpv6Addresses() {
        return getProperty(JAVA_NET_PREFER_IPV6_ADDRESSES);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaNetSocksPassword() {
        return getProperty(JAVA_NET_SOCKS_PASSWORD);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaNetSocksUserName() {
        return getProperty(JAVA_NET_SOCKS_USER_NAME);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaNetUseSystemProxies() {
        return getProperty(JAVA_NET_USE_SYSTEM_PROXIES);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaNioChannelsDefaultThreadPoolInitialSize() {
        return getProperty(JAVA_NIO_CHANNELS_DEFAULT_THREAD_POOL_INITIAL_SIZE);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaNioChannelsDefaultThreadPoolThreadFactory() {
        return getProperty(JAVA_NIO_CHANNELS_DEFAULT_THREAD_POOL_THREAD_FACTORY);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaNioChannelsSpiAsynchronousChannelProvider() {
        return getProperty(JAVA_NIO_CHANNELS_SPI_ASYNCHRONOUS_CHANNEL_PROVIDER);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaNioChannelsSpiSelectorProvider() {
        return getProperty(JAVA_NIO_CHANNELS_SPI_SELECTOR_PROVIDER);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaNioFileSpiDefaultFileSystemProvider() {
        return getProperty(JAVA_NIO_FILE_SPI_DEFAULT_FILE_SYSTEM_PROVIDER);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaPropertiesDate() {
        return getProperty(JAVA_PROPERTIES_DATE);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaProtocolHandlerPkgs() {
        return getProperty(JAVA_PROTOCOL_HANDLER_PKGS);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaRmiServerCodebase() {
        return getProperty(JAVA_RMI_SERVER_CODEBASE);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaRmiServerHostName() {
        return getProperty(JAVA_RMI_SERVER_HOST_NAME);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaRmiServerRandomIds() {
        return getProperty(JAVA_RMI_SERVER_RANDOM_IDS);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaRmiServerRmiClassLoaderSpi() {
        return getProperty(JAVA_RMI_SERVER_RMI_CLASS_LOADER_SPI);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getJavaRuntimeName() {
        return getProperty(JAVA_RUNTIME_NAME);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getJavaRuntimeVersion() {
        return getProperty(JAVA_RUNTIME_VERSION);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaSecurityAuthLoginConfig() {
        return getProperty(JAVA_SECURITY_AUTH_LOGIN_CONFIG);
    }

    /**
     * Gets the current value of the {@value #JAVA_SECURITY_DEBUG} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @since 3.23.0
     */
    public static String getJavaSecurityDebug() {
        return getProperty(JAVA_SECURITY_DEBUG);
    }

    /**
     * Gets the current value of the {@value #JAVA_SECURITY_KERBEROS_CONF} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @since 3.23.0
     */
    public static String getJavaSecurityKerberosConf() {
        return getProperty(JAVA_SECURITY_KERBEROS_CONF);
    }

    /**
     * Gets the current value of the {@value #JAVA_SECURITY_KERBEROS_KDC} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @since 3.23.0
     */
    public static String getJavaSecurityKerberosKdc() {
        return getProperty(JAVA_SECURITY_KERBEROS_KDC);
    }

    /**
     * Gets the current value of the {@value #JAVA_SECURITY_KERBEROS_REALM} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @since 3.23.0
     */
    public static String getJavaSecurityKerberosRealm() {
        return getProperty(JAVA_SECURITY_KERBEROS_REALM);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaSecurityManager() {
        return getProperty(JAVA_SECURITY_MANAGER);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaSpecificationMaintenanceVersion() {
        return getProperty(JAVA_SPECIFICATION_MAINTENANCE_VERSION);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getJavaSpecificationName() {
        return getProperty(JAVA_SPECIFICATION_NAME);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getJavaSpecificationVendor() {
        return getProperty(JAVA_SPECIFICATION_VENDOR);
    }

    /**
     * Gets the current value from the system properties map.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getJavaSpecificationVersion() {
        return getProperty(JAVA_SPECIFICATION_VERSION);
    }

    /**
     * Gets the current value of the {@value #JAVA_SPECIFICATION_VERSION} system property.
     *
     * @param defaultValue The default value, which may be {@code null}.
     * @return The system property value, or {@code defaultValue} if the property is absent, empty, or inaccessible.
     * @since 3.15.0
     */
    public static String getJavaSpecificationVersion(final String defaultValue) {
        return getProperty(JAVA_SPECIFICATION_VERSION, defaultValue);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVA_SYSTEM_CLASS_LOADER}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaSystemClassLoader() {
        return getProperty(JAVA_SYSTEM_CLASS_LOADER);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVA_TIME_ZONE_DEFAULT_ZONE_RULES_PROVIDER}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaTimeZoneDefaultZoneRulesProvider() {
        return getProperty(JAVA_TIME_ZONE_DEFAULT_ZONE_RULES_PROVIDER);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVA_UTIL_CONCURRENT_FORK_JOIN_POOL_COMMON_EXCEPTION_HANDLER}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaUtilConcurrentForkJoinPoolCommonExceptionHandler() {
        return getProperty(JAVA_UTIL_CONCURRENT_FORK_JOIN_POOL_COMMON_EXCEPTION_HANDLER);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVA_UTIL_CONCURRENT_FORK_JOIN_POOL_COMMON_MAXIMUM_SPARES}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaUtilConcurrentForkJoinPoolCommonMaximumSpares() {
        return getProperty(JAVA_UTIL_CONCURRENT_FORK_JOIN_POOL_COMMON_MAXIMUM_SPARES);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVA_UTIL_CONCURRENT_FORK_JOIN_POOL_COMMON_PARALLELISM}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaUtilConcurrentForkJoinPoolCommonParallelism() {
        return getProperty(JAVA_UTIL_CONCURRENT_FORK_JOIN_POOL_COMMON_PARALLELISM);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVA_UTIL_CONCURRENT_FORK_JOIN_POOL_COMMON_THREAD_FACTORY}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaUtilConcurrentForkJoinPoolCommonThreadFactory() {
        return getProperty(JAVA_UTIL_CONCURRENT_FORK_JOIN_POOL_COMMON_THREAD_FACTORY);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVA_UTIL_CURRENCY_DATA}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaUtilCurrencyData() {
        return getProperty(JAVA_UTIL_CURRENCY_DATA);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVA_UTIL_LOGGING_CONFIG_CLASS}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaUtilLoggingConfigClass() {
        return getProperty(JAVA_UTIL_LOGGING_CONFIG_CLASS);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVA_UTIL_LOGGING_CONFIG_FILE}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaUtilLoggingConfigFile() {
        return getProperty(JAVA_UTIL_LOGGING_CONFIG_FILE);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVA_UTIL_LOGGING_SIMPLE_FORMATTER_FORMAT}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaUtilLoggingSimpleFormatterFormat() {
        return getProperty(JAVA_UTIL_LOGGING_SIMPLE_FORMATTER_FORMAT);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVA_UTIL_PREFS_PREFERENCES_FACTORY}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getJavaUtilPrefsPreferencesFactory() {
        return getProperty(JAVA_UTIL_PREFS_PREFERENCES_FACTORY);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVA_UTIL_PROPERTY_RESOURCE_BUNDLE_ENCODING}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaUtilPropertyResourceBundleEncoding() {
        return getProperty(JAVA_UTIL_PROPERTY_RESOURCE_BUNDLE_ENCODING);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVA_VENDOR}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getJavaVendor() {
        return getProperty(JAVA_VENDOR);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVA_VENDOR_URL}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getJavaVendorUrl() {
        return getProperty(JAVA_VENDOR_URL);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVA_VENDOR_VERSION}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaVendorVersion() {
        return getProperty(JAVA_VENDOR_VERSION);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVA_VERSION}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getJavaVersion() {
        return getProperty(JAVA_VERSION);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVA_VERSION_DATE}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaVersionDate() {
        return getProperty(JAVA_VERSION_DATE);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVA_VM_INFO}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getJavaVmInfo() {
        return getProperty(JAVA_VM_INFO);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVA_VM_NAME}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getJavaVmName() {
        return getProperty(JAVA_VM_NAME);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVA_VM_SPECIFICATION_NAME}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getJavaVmSpecificationName() {
        return getProperty(JAVA_VM_SPECIFICATION_NAME);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVA_VM_SPECIFICATION_VENDOR}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getJavaVmSpecificationVendor() {
        return getProperty(JAVA_VM_SPECIFICATION_VENDOR);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVA_VM_SPECIFICATION_VERSION}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getJavaVmSpecificationVersion() {
        return getProperty(JAVA_VM_SPECIFICATION_VERSION);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVA_VM_VENDOR}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getJavaVmVendor() {
        return getProperty(JAVA_VM_VENDOR);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVA_VM_VERSION}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getJavaVmVersion() {
        return getProperty(JAVA_VM_VERSION);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVAX_ACCESSIBILITY_ASSISTIVE_TECHNOLOGIES}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaxAccessibilityAssistiveTechnologies() {
        return getProperty(JAVAX_ACCESSIBILITY_ASSISTIVE_TECHNOLOGIES);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVA_XML_CONFIG_FILE}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaXmlConfigFile() {
        return getProperty(JAVA_XML_CONFIG_FILE);
    }

    /**
     * Gets the current value of the {@value #JAVAX_NET_DEBUG} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JAVAX_NET_DEBUG
     * @since 3.23.0
     */
    public static String getJavaxNetDebug() {
        return getProperty(JAVAX_NET_DEBUG);
    }

    /**
     * Gets the current value of the {@value #JAVAX_NET_SSL_KEY_STORE} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JAVAX_NET_SSL_KEY_STORE
     * @since 3.23.0
     */
    public static String getJavaxNetSslKeyStore() {
        return getProperty(JAVAX_NET_SSL_KEY_STORE);
    }

    /**
     * Gets the current value of the {@value #JAVAX_NET_SSL_KEY_STORE_PASSWORD} system property.
     * <p>
     * The returned password is sensitive and should not be logged.
     * </p>
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JAVAX_NET_SSL_KEY_STORE_PASSWORD
     * @since 3.23.0
     */
    public static String getJavaxNetSslKeyStorePassword() {
        return getProperty(JAVAX_NET_SSL_KEY_STORE_PASSWORD);
    }

    /**
     * Gets the current value of the {@value #JAVAX_NET_SSL_KEY_STORE_PROVIDER} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JAVAX_NET_SSL_KEY_STORE_PROVIDER
     * @since 3.23.0
     */
    public static String getJavaxNetSslKeyStoreProvider() {
        return getProperty(JAVAX_NET_SSL_KEY_STORE_PROVIDER);
    }

    /**
     * Gets the current value of the {@value #JAVAX_NET_SSL_KEY_STORE_TYPE} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JAVAX_NET_SSL_KEY_STORE_TYPE
     * @since 3.23.0
     */
    public static String getJavaxNetSslKeyStoreType() {
        return getProperty(JAVAX_NET_SSL_KEY_STORE_TYPE);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVAX_NET_SSL_SESSION_CACHE_SIZE}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaxNetSslSessionCacheSize() {
        return getProperty(JAVAX_NET_SSL_SESSION_CACHE_SIZE);
    }

    /**
     * Gets the current value of the {@value #JAVAX_NET_SSL_TRUST_STORE} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JAVAX_NET_SSL_TRUST_STORE
     * @since 3.23.0
     */
    public static String getJavaxNetSslTrustStore() {
        return getProperty(JAVAX_NET_SSL_TRUST_STORE);
    }

    /**
     * Gets the current value of the {@value #JAVAX_NET_SSL_TRUST_STORE_PASSWORD} system property.
     * <p>
     * The returned password is sensitive and should not be logged.
     * </p>
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JAVAX_NET_SSL_TRUST_STORE_PASSWORD
     * @since 3.23.0
     */
    public static String getJavaxNetSslTrustStorePassword() {
        return getProperty(JAVAX_NET_SSL_TRUST_STORE_PASSWORD);
    }

    /**
     * Gets the current value of the {@value #JAVAX_NET_SSL_TRUST_STORE_PROVIDER} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JAVAX_NET_SSL_TRUST_STORE_PROVIDER
     * @since 3.23.0
     */
    public static String getJavaxNetSslTrustStoreProvider() {
        return getProperty(JAVAX_NET_SSL_TRUST_STORE_PROVIDER);
    }

    /**
     * Gets the current value of the {@value #JAVAX_NET_SSL_TRUST_STORE_TYPE} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JAVAX_NET_SSL_TRUST_STORE_TYPE
     * @since 3.23.0
     */
    public static String getJavaxNetSslTrustStoreType() {
        return getProperty(JAVAX_NET_SSL_TRUST_STORE_TYPE);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVAX_RMI_SSL_CLIENT_ENABLED_CIPHER_SUITES}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaxRmiSslClientEnabledCipherSuites() {
        return getProperty(JAVAX_RMI_SSL_CLIENT_ENABLED_CIPHER_SUITES);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVAX_RMI_SSL_CLIENT_ENABLED_PROTOCOLS}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaxRmiSslClientEnabledProtocols() {
        return getProperty(JAVAX_RMI_SSL_CLIENT_ENABLED_PROTOCOLS);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVAX_SECURITY_AUTH_USE_SUBJECT_CREDS_ONLY}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaxSecurityAuthUseSubjectCredsOnly() {
        return getProperty(JAVAX_SECURITY_AUTH_USE_SUBJECT_CREDS_ONLY);
    }

    /**
     * Gets the current value from the system properties map for {@value #JAVAX_SMART_CARD_IO_TERMINAL_FACTORY_DEFAULT_TYPE}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJavaxSmartCardIoTerminalFactoryDefaultType() {
        return getProperty(JAVAX_SMART_CARD_IO_TERMINAL_FACTORY_DEFAULT_TYPE);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDBC_DRIVERS}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdbcDrivers() {
        return getProperty(JDBC_DRIVERS);
    }

    /**
     * Gets the current value of the {@value #JDK_CRYPTO_DISABLED_ALGORITHMS} system property.
     *
     * <p>
     * This method reads only the system property override. Use {@link Security#getProperty(String)} to read the underlying security property.
     * </p>
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_CRYPTO_DISABLED_ALGORITHMS
     * @since 3.23.0
     */
    public static String getJdkCryptoDisabledAlgorithms() {
        return getProperty(JDK_CRYPTO_DISABLED_ALGORITHMS);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_HTTP_AUTH_PROXYING_DISABLED_SCHEMES}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkHttpAuthProxyingDisabledSchemes() {
        return getProperty(JDK_HTTP_AUTH_PROXYING_DISABLED_SCHEMES);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_HTTP_AUTH_TUNNELING_DISABLED_SCHEMES}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkHttpAuthTunnelingDisabledSchemes() {
        return getProperty(JDK_HTTP_AUTH_TUNNELING_DISABLED_SCHEMES);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_HTTP_CLIENT_ALLOW_RESTRICTED_HEADERS}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkHttpClientAllowRestrictedHeaders() {
        return getProperty(JDK_HTTP_CLIENT_ALLOW_RESTRICTED_HEADERS);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_HTTP_CLIENT_AUTH_RETRY_LIMIT}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkHttpClientAuthRetryLimit() {
        return getProperty(JDK_HTTP_CLIENT_AUTH_RETRY_LIMIT);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_HTTP_CLIENT_BUF_SIZE}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkHttpClientBufSize() {
        return getProperty(JDK_HTTP_CLIENT_BUF_SIZE);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_HTTP_CLIENT_CONNECTION_POOL_SIZE}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkHttpClientConnectionPoolSize() {
        return getProperty(JDK_HTTP_CLIENT_CONNECTION_POOL_SIZE);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_HTTP_CLIENT_CONNECTION_WINDOW_SIZE}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkHttpClientConnectionWindowSize() {
        return getProperty(JDK_HTTP_CLIENT_CONNECTION_WINDOW_SIZE);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_HTTP_CLIENT_DISABLE_RETRY_CONNECT}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkHttpClientDisableRetryConnect() {
        return getProperty(JDK_HTTP_CLIENT_DISABLE_RETRY_CONNECT);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_HTTP_CLIENT_ENABLE_ALL_METHOD_RETRY}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkHttpClientEnableAllMethodRetry() {
        return getProperty(JDK_HTTP_CLIENT_ENABLE_ALL_METHOD_RETRY);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_HTTP_CLIENT_ENABLE_PUSH}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkHttpClientEnablePush() {
        return getProperty(JDK_HTTP_CLIENT_ENABLE_PUSH);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_HTTP_CLIENT_HPACK_MAX_HEADER_TABLE_SIZE}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkHttpClientHpackMaxHeaderTableSize() {
        return getProperty(JDK_HTTP_CLIENT_HPACK_MAX_HEADER_TABLE_SIZE);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_HTTP_CLIENT_HTTP_CLIENT_LOG}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkHttpClientHttpClientLog() {
        return getProperty(JDK_HTTP_CLIENT_HTTP_CLIENT_LOG);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_HTTP_CLIENT_KEEP_ALIVE_TIMEOUT}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkHttpClientKeepAliveTimeout() {
        return getProperty(JDK_HTTP_CLIENT_KEEP_ALIVE_TIMEOUT);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_HTTP_CLIENT_KEEP_ALIVE_TIMEOUT_H2}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkHttpClientKeepAliveTimeoutH2() {
        return getProperty(JDK_HTTP_CLIENT_KEEP_ALIVE_TIMEOUT_H2);
    }

    /**
     * Gets the current value of the {@value #JDK_HTTP_CLIENT_KEEP_ALIVE_TIMEOUT_H3} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_HTTP_CLIENT_KEEP_ALIVE_TIMEOUT_H3
     * @since 3.23.0
     */
    public static String getJdkHttpClientKeepAliveTimeoutH3() {
        return getProperty(JDK_HTTP_CLIENT_KEEP_ALIVE_TIMEOUT_H3);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_HTTP_CLIENT_MAX_FRAME_SIZE}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkHttpClientMaxFrameSize() {
        return getProperty(JDK_HTTP_CLIENT_MAX_FRAME_SIZE);
    }

    /**
     * Gets the current value of the {@value #JDK_HTTP_CLIENT_MAX_LITERAL_WITH_INDEXING} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_HTTP_CLIENT_MAX_LITERAL_WITH_INDEXING
     * @since 3.23.0
     */
    public static String getJdkHttpClientMaxLiteralWithIndexing() {
        return getProperty(JDK_HTTP_CLIENT_MAX_LITERAL_WITH_INDEXING);
    }

    /**
     * Gets the current value of the {@value #JDK_HTTP_CLIENT_MAX_NON_FINAL_RESPONSES} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_HTTP_CLIENT_MAX_NON_FINAL_RESPONSES
     * @since 3.23.0
     */
    public static String getJdkHttpClientMaxNonFinalResponses() {
        return getProperty(JDK_HTTP_CLIENT_MAX_NON_FINAL_RESPONSES);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_HTTP_CLIENT_MAX_STREAMS}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkHttpClientMaxStreams() {
        return getProperty(JDK_HTTP_CLIENT_MAX_STREAMS);
    }

    /**
     * Gets the current value of the {@value #JDK_HTTP_CLIENT_QPACK_DECODER_MAX_TABLE_CAPACITY} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_HTTP_CLIENT_QPACK_DECODER_MAX_TABLE_CAPACITY
     * @since 3.23.0
     */
    public static String getJdkHttpClientQpackDecoderMaxTableCapacity() {
        return getProperty(JDK_HTTP_CLIENT_QPACK_DECODER_MAX_TABLE_CAPACITY);
    }

    /**
     * Gets the current value of the {@value #JDK_HTTP_CLIENT_QPACK_ENCODER_TABLE_CAPACITY_LIMIT} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_HTTP_CLIENT_QPACK_ENCODER_TABLE_CAPACITY_LIMIT
     * @since 3.23.0
     */
    public static String getJdkHttpClientQpackEncoderTableCapacityLimit() {
        return getProperty(JDK_HTTP_CLIENT_QPACK_ENCODER_TABLE_CAPACITY_LIMIT);
    }

    /**
     * Gets the current value of the {@value #JDK_HTTP_CLIENT_QUIC_DEFAULT_MTU} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_HTTP_CLIENT_QUIC_DEFAULT_MTU
     * @since 3.23.0
     */
    public static String getJdkHttpClientQuicDefaultMtu() {
        return getProperty(JDK_HTTP_CLIENT_QUIC_DEFAULT_MTU);
    }

    /**
     * Gets the current value of the {@value #JDK_HTTP_CLIENT_QUIC_MAX_BYTES_IN_FLIGHT} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_HTTP_CLIENT_QUIC_MAX_BYTES_IN_FLIGHT
     * @since 3.23.0
     */
    public static String getJdkHttpClientQuicMaxBytesInFlight() {
        return getProperty(JDK_HTTP_CLIENT_QUIC_MAX_BYTES_IN_FLIGHT);
    }

    /**
     * Gets the current value of the {@value #JDK_HTTP_CLIENT_QUIC_MAX_INITIAL_DATA} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_HTTP_CLIENT_QUIC_MAX_INITIAL_DATA
     * @since 3.23.0
     */
    public static String getJdkHttpClientQuicMaxInitialData() {
        return getProperty(JDK_HTTP_CLIENT_QUIC_MAX_INITIAL_DATA);
    }

    /**
     * Gets the current value of the {@value #JDK_HTTP_CLIENT_QUIC_MAX_INITIAL_TIMEOUT} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_HTTP_CLIENT_QUIC_MAX_INITIAL_TIMEOUT
     * @since 3.23.0
     */
    public static String getJdkHttpClientQuicMaxInitialTimeout() {
        return getProperty(JDK_HTTP_CLIENT_QUIC_MAX_INITIAL_TIMEOUT);
    }

    /**
     * Gets the current value of the {@value #JDK_HTTP_CLIENT_QUIC_MAX_STREAM_INITIAL_DATA} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_HTTP_CLIENT_QUIC_MAX_STREAM_INITIAL_DATA
     * @since 3.23.0
     */
    public static String getJdkHttpClientQuicMaxStreamInitialData() {
        return getProperty(JDK_HTTP_CLIENT_QUIC_MAX_STREAM_INITIAL_DATA);
    }

    /**
     * Gets the current value of the {@value #JDK_HTTP_CLIENT_QUIC_RECEIVE_BUFFER_SIZE} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_HTTP_CLIENT_QUIC_RECEIVE_BUFFER_SIZE
     * @since 3.23.0
     */
    public static String getJdkHttpClientQuicReceiveBufferSize() {
        return getProperty(JDK_HTTP_CLIENT_QUIC_RECEIVE_BUFFER_SIZE);
    }

    /**
     * Gets the current value of the {@value #JDK_HTTP_CLIENT_QUIC_SEND_BUFFER_SIZE} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_HTTP_CLIENT_QUIC_SEND_BUFFER_SIZE
     * @since 3.23.0
     */
    public static String getJdkHttpClientQuicSendBufferSize() {
        return getProperty(JDK_HTTP_CLIENT_QUIC_SEND_BUFFER_SIZE);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_HTTP_CLIENT_RECEIVE_BUFFER_SIZE}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkHttpClientReceiveBufferSize() {
        return getProperty(JDK_HTTP_CLIENT_RECEIVE_BUFFER_SIZE);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_HTTP_CLIENT_REDIRECTS_RETRY_LIMIT}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkHttpClientRedirectsRetryLimit() {
        return getProperty(JDK_HTTP_CLIENT_REDIRECTS_RETRY_LIMIT);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_HTTP_CLIENT_SEND_BUFFER_SIZE}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkHttpClientSendBufferSize() {
        return getProperty(JDK_HTTP_CLIENT_SEND_BUFFER_SIZE);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_HTTP_CLIENT_WEB_SOCKET_WRITE_BUFFER_SIZE}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkHttpClientWebSocketWriteBufferSize() {
        return getProperty(JDK_HTTP_CLIENT_WEB_SOCKET_WRITE_BUFFER_SIZE);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_HTTP_CLIENT_WINDOW_SIZE}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkHttpClientWindowSize() {
        return getProperty(JDK_HTTP_CLIENT_WINDOW_SIZE);
    }

    /**
     * Gets the current value of the {@value #JDK_HTTP_MAX_HEADER_SIZE} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_HTTP_MAX_HEADER_SIZE
     * @since 3.23.0
     */
    public static String getJdkHttpMaxHeaderSize() {
        return getProperty(JDK_HTTP_MAX_HEADER_SIZE);
    }

    /**
     * Gets the current value of the {@value #JDK_HTTP_SERVER_ATTRIBUTES} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_HTTP_SERVER_ATTRIBUTES
     * @since 3.23.0
     */
    public static String getJdkHttpServerAttributes() {
        return getProperty(JDK_HTTP_SERVER_ATTRIBUTES);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_HTTP_SERVER_MAX_CONNECTIONS}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkHttpServerMaxConnections() {
        return getProperty(JDK_HTTP_SERVER_MAX_CONNECTIONS);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_HTTPS_NEGOTIATE_CBT}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkHttpsNegotiateCbt() {
        return getProperty(JDK_HTTPS_NEGOTIATE_CBT);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_INCLUDE_IN_EXCEPTIONS}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkIncludeInExceptions() {
        return getProperty(JDK_INCLUDE_IN_EXCEPTIONS);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_INTERNAL_HTTP_CLIENT_DISABLE_HOST_NAME_VERIFICATION}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkInternalHttpClientDisableHostNameVerification() {
        return getProperty(JDK_INTERNAL_HTTP_CLIENT_DISABLE_HOST_NAME_VERIFICATION);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_IO_PERMISSIONS_USE_CANONICAL_PATH}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkIoPermissionsUseCanonicalPath() {
        return getProperty(JDK_IO_PERMISSIONS_USE_CANONICAL_PATH);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_JNDI_LDAP_OBJECT_FACTORIES_FILTER}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkJndiLdapObjectFactoriesFilter() {
        return getProperty(JDK_JNDI_LDAP_OBJECT_FACTORIES_FILTER);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_JNDI_OBJECT_FACTORIES_FILTER}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkJndiObjectFactoriesFilter() {
        return getProperty(JDK_JNDI_OBJECT_FACTORIES_FILTER);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_JNDI_RMI_OBJECT_FACTORIES_FILTER}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkJndiRmiObjectFactoriesFilter() {
        return getProperty(JDK_JNDI_RMI_OBJECT_FACTORIES_FILTER);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_MODULE_MAIN}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkModuleMain() {
        return getProperty(JDK_MODULE_MAIN);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_MODULE_MAIN_CLASS}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkModuleMainClass() {
        return getProperty(JDK_MODULE_MAIN_CLASS);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_MODULE_PATH}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkModulePath() {
        return getProperty(JDK_MODULE_PATH);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_MODULE_UPGRADE_PATH}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkModuleUpgradePath() {
        return getProperty(JDK_MODULE_UPGRADE_PATH);
    }

    /**
     * Gets the current value of the {@value #JDK_NET_FILE_FTP_FALLBACK} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_NET_FILE_FTP_FALLBACK
     * @since 3.23.0
     */
    public static String getJdkNetFileFtpFallback() {
        return getProperty(JDK_NET_FILE_FTP_FALLBACK);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_NET_UNIX_DOMAIN_TMPDIR}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkNetUnixDomainTmpDir() {
        return getProperty(JDK_NET_UNIX_DOMAIN_TMPDIR);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_NET_URL_CLASS_PATH_SHOW_IGNORED_CLASS_PATH_ENTRIES}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkNetUrlClassPathShowIgnoredClassPathEntries() {
        return getProperty(JDK_NET_URL_CLASS_PATH_SHOW_IGNORED_CLASS_PATH_ENTRIES);
    }

    /**
     * Gets the current value of the {@value #JDK_NIO_FILE_WATCH_SERVICE_MAX_EVENTS_PER_POLL} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_NIO_FILE_WATCH_SERVICE_MAX_EVENTS_PER_POLL
     * @since 3.23.0
     */
    public static String getJdkNioFileWatchServiceMaxEventsPerPoll() {
        return getProperty(JDK_NIO_FILE_WATCH_SERVICE_MAX_EVENTS_PER_POLL);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_SERIAL_FILTER}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkSerialFilter() {
        return getProperty(JDK_SERIAL_FILTER);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_SERIAL_FILTER_FACTORY}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkSerialFilterFactory() {
        return getProperty(JDK_SERIAL_FILTER_FACTORY);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_ACKNOWLEDGE_CLOSE_NOTIFY} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_ACKNOWLEDGE_CLOSE_NOTIFY
     * @since 3.23.0
     */
    public static String getJdkTlsAcknowledgeCloseNotify() {
        return getProperty(JDK_TLS_ACKNOWLEDGE_CLOSE_NOTIFY);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_ALLOW_LEGACY_MASTER_SECRET} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_ALLOW_LEGACY_MASTER_SECRET
     * @since 3.23.0
     */
    public static String getJdkTlsAllowLegacyMasterSecret() {
        return getProperty(JDK_TLS_ALLOW_LEGACY_MASTER_SECRET);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_ALLOW_LEGACY_RESUMPTION} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_ALLOW_LEGACY_RESUMPTION
     * @since 3.23.0
     */
    public static String getJdkTlsAllowLegacyResumption() {
        return getProperty(JDK_TLS_ALLOW_LEGACY_RESUMPTION);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_ALLOW_UNSAFE_SERVER_CERT_CHANGE} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_ALLOW_UNSAFE_SERVER_CERT_CHANGE
     * @since 3.23.0
     */
    public static String getJdkTlsAllowUnsafeServerCertChange() {
        return getProperty(JDK_TLS_ALLOW_UNSAFE_SERVER_CERT_CHANGE);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_CLIENT_CIPHER_SUITES} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_CLIENT_CIPHER_SUITES
     * @since 3.23.0
     */
    public static String getJdkTlsClientCipherSuites() {
        return getProperty(JDK_TLS_CLIENT_CIPHER_SUITES);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_CLIENT_DISABLE_EXTENSIONS} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_CLIENT_DISABLE_EXTENSIONS
     * @since 3.23.0
     */
    public static String getJdkTlsClientDisableExtensions() {
        return getProperty(JDK_TLS_CLIENT_DISABLE_EXTENSIONS);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_CLIENT_ENABLE_CA_EXTENSION} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_CLIENT_ENABLE_CA_EXTENSION
     * @since 3.23.0
     */
    public static String getJdkTlsClientEnableCaExtension() {
        return getProperty(JDK_TLS_CLIENT_ENABLE_CA_EXTENSION);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_CLIENT_ENABLE_SESSION_TICKET_EXTENSION} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_CLIENT_ENABLE_SESSION_TICKET_EXTENSION
     * @since 3.23.0
     */
    public static String getJdkTlsClientEnableSessionTicketExtension() {
        return getProperty(JDK_TLS_CLIENT_ENABLE_SESSION_TICKET_EXTENSION);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_CLIENT_ENABLE_STATUS_REQUEST_EXTENSION} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_CLIENT_ENABLE_STATUS_REQUEST_EXTENSION
     * @since 3.23.0
     */
    public static String getJdkTlsClientEnableStatusRequestExtension() {
        return getProperty(JDK_TLS_CLIENT_ENABLE_STATUS_REQUEST_EXTENSION);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_CLIENT_MAX_INBOUND_CERTIFICATE_CHAIN_LENGTH} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_CLIENT_MAX_INBOUND_CERTIFICATE_CHAIN_LENGTH
     * @since 3.23.0
     */
    public static String getJdkTlsClientMaxInboundCertificateChainLength() {
        return getProperty(JDK_TLS_CLIENT_MAX_INBOUND_CERTIFICATE_CHAIN_LENGTH);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_CLIENT_PROTOCOLS} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_CLIENT_PROTOCOLS
     * @since 3.23.0
     */
    public static String getJdkTlsClientProtocols() {
        return getProperty(JDK_TLS_CLIENT_PROTOCOLS);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_TLS_CLIENT_SIGNATURE_SCHEMES}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkTlsClientSignatureSchemes() {
        return getProperty(JDK_TLS_CLIENT_SIGNATURE_SCHEMES);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_EPHEMERAL_DH_KEY_SIZE} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_EPHEMERAL_DH_KEY_SIZE
     * @since 3.23.0
     */
    public static String getJdkTlsEphemeralDhKeySize() {
        return getProperty(JDK_TLS_EPHEMERAL_DH_KEY_SIZE);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_MAX_CERTIFICATE_CHAIN_LENGTH} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_MAX_CERTIFICATE_CHAIN_LENGTH
     * @since 3.23.0
     */
    public static String getJdkTlsMaxCertificateChainLength() {
        return getProperty(JDK_TLS_MAX_CERTIFICATE_CHAIN_LENGTH);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_MAX_HANDSHAKE_MESSAGE_SIZE} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_MAX_HANDSHAKE_MESSAGE_SIZE
     * @since 3.23.0
     */
    public static String getJdkTlsMaxHandshakeMessageSize() {
        return getProperty(JDK_TLS_MAX_HANDSHAKE_MESSAGE_SIZE);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_TLS_NAMED_GROUPS}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkTlsNamedGroups() {
        return getProperty(JDK_TLS_NAMED_GROUPS);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_REJECT_CLIENT_INITIATED_RENEGOTIATION} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_REJECT_CLIENT_INITIATED_RENEGOTIATION
     * @since 3.23.0
     */
    public static String getJdkTlsRejectClientInitiatedRenegotiation() {
        return getProperty(JDK_TLS_REJECT_CLIENT_INITIATED_RENEGOTIATION);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_SERVER_CIPHER_SUITES} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_SERVER_CIPHER_SUITES
     * @since 3.23.0
     */
    public static String getJdkTlsServerCipherSuites() {
        return getProperty(JDK_TLS_SERVER_CIPHER_SUITES);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_SERVER_DISABLE_EXTENSIONS} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_SERVER_DISABLE_EXTENSIONS
     * @since 3.23.0
     */
    public static String getJdkTlsServerDisableExtensions() {
        return getProperty(JDK_TLS_SERVER_DISABLE_EXTENSIONS);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_SERVER_ENABLE_SESSION_TICKET_EXTENSION} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_SERVER_ENABLE_SESSION_TICKET_EXTENSION
     * @since 3.23.0
     */
    public static String getJdkTlsServerEnableSessionTicketExtension() {
        return getProperty(JDK_TLS_SERVER_ENABLE_SESSION_TICKET_EXTENSION);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_SERVER_ENABLE_STATUS_REQUEST_EXTENSION} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_SERVER_ENABLE_STATUS_REQUEST_EXTENSION
     * @since 3.23.0
     */
    public static String getJdkTlsServerEnableStatusRequestExtension() {
        return getProperty(JDK_TLS_SERVER_ENABLE_STATUS_REQUEST_EXTENSION);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_SERVER_MAX_INBOUND_CERTIFICATE_CHAIN_LENGTH} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_SERVER_MAX_INBOUND_CERTIFICATE_CHAIN_LENGTH
     * @since 3.23.0
     */
    public static String getJdkTlsServerMaxInboundCertificateChainLength() {
        return getProperty(JDK_TLS_SERVER_MAX_INBOUND_CERTIFICATE_CHAIN_LENGTH);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_SERVER_NEW_SESSION_TICKET} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_SERVER_NEW_SESSION_TICKET
     * @since 3.23.0
     */
    public static String getJdkTlsServerNewSessionTicket() {
        return getProperty(JDK_TLS_SERVER_NEW_SESSION_TICKET);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_SERVER_PROTOCOLS} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_SERVER_PROTOCOLS
     * @since 3.23.0
     */
    public static String getJdkTlsServerProtocols() {
        return getProperty(JDK_TLS_SERVER_PROTOCOLS);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_SERVER_SESSION_TICKET_TIMEOUT} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_SERVER_SESSION_TICKET_TIMEOUT
     * @since 3.23.0
     */
    public static String getJdkTlsServerSessionTicketTimeout() {
        return getProperty(JDK_TLS_SERVER_SESSION_TICKET_TIMEOUT);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_TLS_SERVER_SIGNATURE_SCHEMES}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkTlsServerSignatureSchemes() {
        return getProperty(JDK_TLS_SERVER_SIGNATURE_SCHEMES);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_STAPLING_CACHE_LIFETIME} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_STAPLING_CACHE_LIFETIME
     * @since 3.23.0
     */
    public static String getJdkTlsStaplingCacheLifetime() {
        return getProperty(JDK_TLS_STAPLING_CACHE_LIFETIME);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_STAPLING_CACHE_SIZE} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_STAPLING_CACHE_SIZE
     * @since 3.23.0
     */
    public static String getJdkTlsStaplingCacheSize() {
        return getProperty(JDK_TLS_STAPLING_CACHE_SIZE);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_STAPLING_IGNORE_EXTENSIONS} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_STAPLING_IGNORE_EXTENSIONS
     * @since 3.23.0
     */
    public static String getJdkTlsStaplingIgnoreExtensions() {
        return getProperty(JDK_TLS_STAPLING_IGNORE_EXTENSIONS);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_STAPLING_RESPONDER_OVERRIDE} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_STAPLING_RESPONDER_OVERRIDE
     * @since 3.23.0
     */
    public static String getJdkTlsStaplingResponderOverride() {
        return getProperty(JDK_TLS_STAPLING_RESPONDER_OVERRIDE);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_STAPLING_RESPONDER_URI} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_STAPLING_RESPONDER_URI
     * @since 3.23.0
     */
    public static String getJdkTlsStaplingResponderUri() {
        return getProperty(JDK_TLS_STAPLING_RESPONDER_URI);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_STAPLING_RESPONSE_TIMEOUT} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_STAPLING_RESPONSE_TIMEOUT
     * @since 3.23.0
     */
    public static String getJdkTlsStaplingResponseTimeout() {
        return getProperty(JDK_TLS_STAPLING_RESPONSE_TIMEOUT);
    }

    /**
     * Gets the current value of the {@value #JDK_TLS_USE_EXTENDED_MASTER_SECRET} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_TLS_USE_EXTENDED_MASTER_SECRET
     * @since 3.23.0
     */
    public static String getJdkTlsUseExtendedMasterSecret() {
        return getProperty(JDK_TLS_USE_EXTENDED_MASTER_SECRET);
    }

    /**
     * Gets the current value of the {@value #JDK_UTIL_GZIP_TRY_READ_AHEAD_AFTER_TRAILER} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JDK_UTIL_GZIP_TRY_READ_AHEAD_AFTER_TRAILER
     * @since 3.23.0
     */
    public static String getJdkUtilGzipTryReadAheadAfterTrailer() {
        return getProperty(JDK_UTIL_GZIP_TRY_READ_AHEAD_AFTER_TRAILER);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_VIRTUAL_THREAD_SCHEDULER_MAXPOOLSIZE}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkVirtualThreadSchedulerMaxPoolSize() {
        return getProperty(JDK_VIRTUAL_THREAD_SCHEDULER_MAXPOOLSIZE);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_VIRTUAL_THREAD_SCHEDULER_PARALLELISM}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkVirtualThreadSchedulerParallelism() {
        return getProperty(JDK_VIRTUAL_THREAD_SCHEDULER_PARALLELISM);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_XML_CDATA_CHUNK_SIZE}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkXmlCdataChunkSize() {
        return getProperty(JDK_XML_CDATA_CHUNK_SIZE);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_XML_DTD_SUPPORT}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkXmlDtdSupport() {
        return getProperty(JDK_XML_DTD_SUPPORT);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_XML_ELEMENT_ATTRIBUTE_LIMIT}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkXmlElementAttributeLimit() {
        return getProperty(JDK_XML_ELEMENT_ATTRIBUTE_LIMIT);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_XML_ENABLE_EXTENSION_FUNCTIONS}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkXmlEnableExtensionFunctions() {
        return getProperty(JDK_XML_ENABLE_EXTENSION_FUNCTIONS);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_XML_ENTITY_EXPANSION_LIMIT}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkXmlEntityExpansionLimit() {
        return getProperty(JDK_XML_ENTITY_EXPANSION_LIMIT);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_XML_ENTITY_REPLACEMENT_LIMIT}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkXmlEntityReplacementLimit() {
        return getProperty(JDK_XML_ENTITY_REPLACEMENT_LIMIT);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_XML_IS_STANDALONE}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkXmlIsStandalone() {
        return getProperty(JDK_XML_IS_STANDALONE);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_XML_JDK_CATALOG_RESOLVE}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkXmlJdkCatalogResolve() {
        return getProperty(JDK_XML_JDK_CATALOG_RESOLVE);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_XML_MAX_ELEMENT_DEPTH}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkXmlMaxElementDepth() {
        return getProperty(JDK_XML_MAX_ELEMENT_DEPTH);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_XML_MAX_GENERAL_ENTITY_SIZE_LIMIT}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkXmlMaxGeneralEntitySizeLimit() {
        return getProperty(JDK_XML_MAX_GENERAL_ENTITY_SIZE_LIMIT);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_XML_MAX_OCCUR_LIMIT}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkXmlMaxOccurLimit() {
        return getProperty(JDK_XML_MAX_OCCUR_LIMIT);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_XML_MAX_PARAMETER_ENTITY_SIZE_LIMIT}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkXmlMaxParameterEntitySizeLimit() {
        return getProperty(JDK_XML_MAX_PARAMETER_ENTITY_SIZE_LIMIT);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_XML_MAX_XML_NAME_LIMIT}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkXmlMaxXmlNameLimit() {
        return getProperty(JDK_XML_MAX_XML_NAME_LIMIT);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_XML_OVERRIDE_DEFAULT_PARSER}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkXmlOverrideDefaultParser() {
        return getProperty(JDK_XML_OVERRIDE_DEFAULT_PARSER);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_XML_RESET_SYMBOL_TABLE}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkXmlResetSymbolTable() {
        return getProperty(JDK_XML_RESET_SYMBOL_TABLE);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_XML_TOTAL_ENTITY_SIZE_LIMIT}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkXmlTotalEntitySizeLimit() {
        return getProperty(JDK_XML_TOTAL_ENTITY_SIZE_LIMIT);
    }

    /**
     * Gets the current value from the system properties map for {@value #JDK_XML_XSLTC_IS_STANDALONE}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getJdkXmlXsltcIsStandalone() {
        return getProperty(JDK_XML_XSLTC_IS_STANDALONE);
    }

    /**
     * Gets the current value of the {@value #JSSE_ENABLE_FFDHE} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JSSE_ENABLE_FFDHE
     * @since 3.23.0
     */
    public static String getJsseEnableFfdhe() {
        return getProperty(JSSE_ENABLE_FFDHE);
    }

    /**
     * Gets the current value of the {@value #JSSE_ENABLE_MFLN_EXTENSION} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JSSE_ENABLE_MFLN_EXTENSION
     * @since 3.23.0
     */
    public static String getJsseEnableMflnExtension() {
        return getProperty(JSSE_ENABLE_MFLN_EXTENSION);
    }

    /**
     * Gets the current value of the {@value #JSSE_ENABLE_SNI_EXTENSION} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JSSE_ENABLE_SNI_EXTENSION
     * @since 3.23.0
     */
    public static String getJsseEnableSniExtension() {
        return getProperty(JSSE_ENABLE_SNI_EXTENSION);
    }

    /**
     * Gets the current value of the {@value #JSSE_SSL_ENGINE_ACCEPT_LARGE_FRAGMENTS} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #JSSE_SSL_ENGINE_ACCEPT_LARGE_FRAGMENTS
     * @since 3.23.0
     */
    public static String getJsseSslEngineAcceptLargeFragments() {
        return getProperty(JSSE_SSL_ENGINE_ACCEPT_LARGE_FRAGMENTS);
    }

    /**
     * Gets the current value from the system properties map for {@value #LINE_SEPARATOR}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getLineSeparator() {
        return getProperty(LINE_SEPARATOR);
    }

    /**
     * Gets the current value of {@value #LINE_SEPARATOR}.
     * The default supplier is invoked at most once.
     *
     * @param defaultIfAbsent Supplies the default if the property is absent, empty, or cannot be read. May be {@code null}.
     * @return The property value, the supplied default, or {@code null} if a default is needed and the supplier is {@code null}.
     * @throws SecurityException if the default supplier throws one.
     * @since 3.15.0
     */
    public static String getLineSeparator(final Supplier<String> defaultIfAbsent) {
        return getProperty(LINE_SEPARATOR, defaultIfAbsent);
    }

    /**
     * Gets the current value for the property named {@code "SimpleClassName.Key"} as a {@code long}.
     *
     * <p>
     * If the property is absent, empty, or inaccessible, this method returns the supplied default.
     * Otherwise, it parses the value using {@link Long#parseLong(String)}.
     * </p>
     *
     * @param clazz           The class whose simple name prefixes the key.
     * @param key             The subkey.
     * @param defaultIfAbsent The default value supplier, or {@code null} to use {@code 0L}.
     * @return The parsed property value or the default.
     * @throws NumberFormatException if the non-empty property value cannot be parsed as a {@code long}.
     * @see Long#parseLong(String)
     * @see Class#getSimpleName()
     * @since 3.19.0
     */
    public static long getLong(final Class<?> clazz, final String key, final LongSupplier defaultIfAbsent) {
        return getLong(toKey(clazz, key, true), defaultIfAbsent);
    }

    /**
     * Gets the current value for the property named {@code key} as a {@code long}.
     *
     * <p>
     * If the property is absent, empty, or inaccessible, this method returns the supplied default.
     * Otherwise, it parses the value using {@link Long#parseLong(String)}.
     * </p>
     *
     * @param key             The system property name.
     * @param defaultIfAbsent The default value supplier, or {@code null} to use {@code 0L}.
     * @return The parsed property value or the default.
     * @throws NumberFormatException if the non-empty property value cannot be parsed as a {@code long}.
     * @see Long#parseLong(String)
     */
    public static long getLong(final String key, final LongSupplier defaultIfAbsent) {
        final String str = getProperty(key);
        return str == null ? defaultIfAbsent != null ? defaultIfAbsent.getAsLong() : 0 : Long.parseLong(str);
    }

    /**
     * Gets the current value from the system properties map for {@value #NATIVE_ENCODING}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getNativeEncoding() {
        return getProperty(NATIVE_ENCODING);
    }

    /**
     * Gets the current value of the Java security property {@value #NETWORK_ADDRESS_CACHE_NEGATIVE_TTL}.
     *
     * @return The configured value, or {@code null} if the security property is absent, empty, or inaccessible.
     * @see Security#getProperty(String)
     * @since 3.15.0
     */
    public static String getNetworkAddressCacheNegativeTtl() {
        return getSecurityProperty(NETWORK_ADDRESS_CACHE_NEGATIVE_TTL);
    }

    /**
     * Gets the current value of the Java security property {@value #NETWORK_ADDRESS_CACHE_STALE_TTL}.
     *
     * @return The configured value, or {@code null} if the security property is absent, empty, or inaccessible.
     * @see Security#getProperty(String)
     * @since 3.15.0
     */
    public static String getNetworkAddressCacheStaleTtl() {
        return getSecurityProperty(NETWORK_ADDRESS_CACHE_STALE_TTL);
    }

    /**
     * Gets the current value of the Java security property {@value #NETWORK_ADDRESS_CACHE_TTL}.
     *
     * @return The configured value, or {@code null} if the security property is absent, empty, or inaccessible.
     * @see Security#getProperty(String)
     * @since 3.15.0
     */
    public static String getNetworkAddressCacheTtl() {
        return getSecurityProperty(NETWORK_ADDRESS_CACHE_TTL);
    }

    /**
     * Gets the current value from the system properties map for {@value #ORG_JCP_XML_DSIG_SECURE_VALIDATION}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getOrgJcpXmlDsigSecureValidation() {
        return getProperty(ORG_JCP_XML_DSIG_SECURE_VALIDATION);
    }

    /**
     * Gets the current value from the system properties map for {@value #ORG_OPENJDK_JAVA_UTIL_STREAM_TRIPWIRE}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getOrgOpenJdkJavaUtilStreamTripwire() {
        return getProperty(ORG_OPENJDK_JAVA_UTIL_STREAM_TRIPWIRE);
    }

    /**
     * Gets the current value from the system properties map for {@value #OS_ARCH}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getOsArch() {
        return getProperty(OS_ARCH);
    }

    /**
     * Gets the current value from the system properties map for {@value #OS_NAME}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getOsName() {
        return getProperty(OS_NAME);
    }

    /**
     * Gets the current value from the system properties map for {@value #OS_VERSION}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getOsVersion() {
        return getProperty(OS_VERSION);
    }

    /**
     * Gets the current value for the property named {@code key} as a {@link Path}.
     * <p>
     * If a {@link SecurityException} is caught, the return value is {@code null}.
     * </p>
     *
     * @param key             The key.
     * @param defaultIfAbsent The default value.
     * @return A {@link Path} or {@code defaultIfAbsent}'s value.
     * @since 3.20.0
     */
    public static Path getPath(final String key, final Supplier<Path> defaultIfAbsent) {
        final String str = getProperty(key);
        return str == null ? Suppliers.get(defaultIfAbsent) : Paths.get(str);
    }

    /**
     * Gets the current value from the system properties map for {@value #PATH_SEPARATOR}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getPathSeparator() {
        return getProperty(PATH_SEPARATOR);
    }

    /**
     * Gets a System property, defaulting to {@code null} if the property cannot be read.
     * <p>
     * If a {@link SecurityException} is caught, the return value is {@code null}.
     * </p>
     *
     * @param property The system property name.
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getProperty(final String property) {
        return getProperty(property, Suppliers.nul());
    }

    /**
     * Gets a system property with a default value.
     *
     * @param property        The system property name.
     * @param defaultIfAbsent The default value, which may be {@code null}.
     * @return The property value, or {@code defaultIfAbsent} if the name is {@code null} or empty, or the property is absent, empty, or inaccessible.
     */
    static String getProperty(final String property, final String defaultIfAbsent) {
        return getProperty(property, () -> defaultIfAbsent);
    }

    /**
     * Gets a system property with a fallback for missing, empty, or inaccessible values.
     * The default supplier is invoked at most once.
     *
     * @param property The system property name.
     * @param defaultIfAbsent Supplies the default if the name or value is empty or the property cannot be read. May be {@code null}.
     * @return The property value, the supplied default, or {@code null} if a default is needed and the supplier is {@code null}.
     * @throws SecurityException if the default supplier throws one.
     */
    static String getProperty(final String property, final Supplier<String> defaultIfAbsent) {
        if (StringUtils.isEmpty(property)) {
            return Suppliers.get(defaultIfAbsent);
        }
        final String value;
        try {
            value = System.getProperty(property);
        } catch (final SecurityException ignore) {
            return Suppliers.get(defaultIfAbsent);
        }
        return StringUtils.getIfEmpty(value, defaultIfAbsent);
    }

    /**
     * Gets a Java security property.
     *
     * @param key The security property name.
     * @return The configured value, or {@code null} if the security property is absent, empty, or inaccessible.
     */
    private static String getSecurityProperty(final String key) {
        try {
            return StringUtils.defaultIfEmpty(Security.getProperty(key), null);
        } catch (final SecurityException ignore) {
            return null;
        }
    }

    /**
     * Gets the current value of the {@value #SOCKS_NON_PROXY_HOSTS} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #SOCKS_NON_PROXY_HOSTS
     * @since 3.23.0
     */
    public static String getSocksNonProxyHosts() {
        return getProperty(SOCKS_NON_PROXY_HOSTS);
    }

    /**
     * Gets the current value from the system properties map for {@value #SOCKS_PROXY_HOST}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getSocksProxyHost() {
        return getProperty(SOCKS_PROXY_HOST);
    }

    /**
     * Gets the current value from the system properties map for {@value #SOCKS_PROXY_PORT}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getSocksProxyPort() {
        return getProperty(SOCKS_PROXY_PORT);
    }

    /**
     * Gets the current value from the system properties map for {@value #SOCKS_PROXY_VERSION}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getSocksProxyVersion() {
        return getProperty(SOCKS_PROXY_VERSION);
    }

    /**
     * Gets the current value from the system properties map for {@value #STDERR_ENCODING}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getStdErrEncoding() {
        return getProperty(STDERR_ENCODING);
    }

    /**
     * Gets the current value of the {@value #STDIN_ENCODING} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #STDIN_ENCODING
     * @since 3.23.0
     */
    public static String getStdInEncoding() {
        return getProperty(STDIN_ENCODING);
    }

    /**
     * Gets the current value from the system properties map for {@value #STDOUT_ENCODING}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getStdOutEncoding() {
        return getProperty(STDOUT_ENCODING);
    }

    /**
     * Gets the current value from the system properties map for {@value #SUN_NET_HTTP_SERVER_DRAIN_AMOUNT}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getSunNetHttpServerDrainAmount() {
        return getProperty(SUN_NET_HTTP_SERVER_DRAIN_AMOUNT);
    }

    /**
     * Gets the current value from the system properties map for {@value #SUN_NET_HTTP_SERVER_IDLE_INTERVAL}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getSunNetHttpServerIdleInterval() {
        return getProperty(SUN_NET_HTTP_SERVER_IDLE_INTERVAL);
    }

    /**
     * Gets the current value from the system properties map for {@value #SUN_NET_HTTP_SERVER_MAX_IDLE_CONNECTIONS}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getSunNetHttpServerMaxIdleConnections() {
        return getProperty(SUN_NET_HTTP_SERVER_MAX_IDLE_CONNECTIONS);
    }

    /**
     * Gets the current value from the system properties map for {@value #SUN_NET_HTTP_SERVER_MAX_REQ_HEADERS}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getSunNetHttpServerMaxReqHeaders() {
        return getProperty(SUN_NET_HTTP_SERVER_MAX_REQ_HEADERS);
    }

    /**
     * Gets the current value of the {@value #SUN_NET_HTTP_SERVER_MAX_REQ_HEADER_SIZE} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #SUN_NET_HTTP_SERVER_MAX_REQ_HEADER_SIZE
     * @since 3.23.0
     */
    public static String getSunNetHttpServerMaxReqHeaderSize() {
        return getProperty(SUN_NET_HTTP_SERVER_MAX_REQ_HEADER_SIZE);
    }

    /**
     * Gets the current value from the system properties map for {@value #SUN_NET_HTTP_SERVER_MAX_REQ_TIME}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getSunNetHttpServerMaxReqTime() {
        return getProperty(SUN_NET_HTTP_SERVER_MAX_REQ_TIME);
    }

    /**
     * Gets the current value from the system properties map for {@value #SUN_NET_HTTP_SERVER_MAX_RSP_TIME}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getSunNetHttpServerMaxRspTime() {
        return getProperty(SUN_NET_HTTP_SERVER_MAX_RSP_TIME);
    }

    /**
     * Gets the current value from the system properties map for {@value #SUN_NET_HTTP_SERVER_NO_DELAY}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getSunNetHttpServerNoDelay() {
        return getProperty(SUN_NET_HTTP_SERVER_NO_DELAY);
    }

    /**
     * Gets the current value of the {@value #SUN_NET_HTTP_SERVER_PATH_MATCHER} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #SUN_NET_HTTP_SERVER_PATH_MATCHER
     * @since 3.23.0
     */
    public static String getSunNetHttpServerPathMatcher() {
        return getProperty(SUN_NET_HTTP_SERVER_PATH_MATCHER);
    }

    /**
     * Gets the current value from the system properties map for {@value #SUN_SECURITY_KRB5_PRINCIPAL}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getSunSecurityKrb5Principal() {
        return getProperty(SUN_SECURITY_KRB5_PRINCIPAL);
    }

    /**
     * Gets the current value of the {@value #SUN_SECURITY_SSL_ALLOW_LEGACY_HELLO_MESSAGES} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #SUN_SECURITY_SSL_ALLOW_LEGACY_HELLO_MESSAGES
     * @since 3.23.0
     */
    public static String getSunSecuritySslAllowLegacyHelloMessages() {
        return getProperty(SUN_SECURITY_SSL_ALLOW_LEGACY_HELLO_MESSAGES);
    }

    /**
     * Gets the current value of the {@value #SUN_SECURITY_SSL_ALLOW_UNSAFE_RENEGOTIATION} system property.
     *
     * @return The system property value, or {@code null} if the property is absent, empty, or inaccessible.
     * @see #SUN_SECURITY_SSL_ALLOW_UNSAFE_RENEGOTIATION
     * @since 3.23.0
     */
    public static String getSunSecuritySslAllowUnsafeRenegotiation() {
        return getProperty(SUN_SECURITY_SSL_ALLOW_UNSAFE_RENEGOTIATION);
    }

    /**
     * Gets the current value from the system properties map for {@value #USER_COUNTRY}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getUserCountry() {
        return getProperty(USER_COUNTRY);
    }

    /**
     * Gets the current value from the system properties map for {@value #USER_DIR}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getUserDir() {
        return getProperty(USER_DIR);
    }

    /**
     * Gets the current value from the system properties map for {@value #USER_EXTENSIONS}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getUserExtensions() {
        return getProperty(USER_EXTENSIONS);
    }

    /**
     * Gets the current value from the system properties map for {@value #USER_HOME}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getUserHome() {
        return getProperty(USER_HOME);
    }

    /**
     * Gets the current value from the system properties map for {@value #USER_LANGUAGE}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getUserLanguage() {
        return getProperty(USER_LANGUAGE);
    }

    /**
     * Gets the current value from the system properties map for {@value #USER_NAME}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getUserName() {
        return getProperty(USER_NAME);
    }

    /**
     * Gets the current value of the {@value #USER_NAME} system property.
     *
     * @param defaultValue The default value, which may be {@code null}.
     * @return The system property value, or {@code defaultValue} if the property is absent, empty, or inaccessible.
     * @since 3.15.0
     */
    public static String getUserName(final String defaultValue) {
        return getProperty(USER_NAME, defaultValue);
    }

    /**
     * Gets the current value from the system properties map for {@value #USER_REGION}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getUserRegion() {
        return getProperty(USER_REGION);
    }

    /**
     * Gets the current value from the system properties map for {@value #USER_SCRIPT}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getUserScript() {
        return getProperty(USER_SCRIPT);
    }

    /**
     * Gets the current value from the system properties map for {@value #USER_TIMEZONE}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     */
    public static String getUserTimezone() {
        return getProperty(USER_TIMEZONE);
    }

    /**
     * Gets the current value from the system properties map for {@value #USER_VARIANT}.
     * <p>
     * Returns {@code null} if the property cannot be read due to a {@link SecurityException}.
     * </p>
     *
     * @return The system property value or {@code null} if the property is absent or a security problem occurs.
     * @since 3.15.0
     */
    public static String getUserVariant() {
        return getProperty(USER_VARIANT);
    }

    /**
     * Tests whether the system property has a readable, non-empty value.
     *
     * <p>
     * An explicitly empty value ({@code ""}) counts as unset. A value containing only whitespace counts as set.
     * </p>
     *
     * @param property The system property name.
     * @return {@code false} if the name is {@code null} or empty, or if the property is absent, empty, or inaccessible. Otherwise, returns {@code true}.
     * @see #getProperty(String)
     * @since 3.18.0
     */
    public static boolean isPropertySet(final String property) {
        return getProperty(property) != null;
    }

    private static String toKey(final Class<?> clazz, final String key, final boolean simpleKey) {
        return ClassUtils.getName(clazz, StringUtils.EMPTY, simpleKey) + "." + key;
    }

    /**
     * Make private in 4.0.
     *
     * @deprecated TODO Make private in 4.0.
     */
    @Deprecated
    public SystemProperties() {
        // empty
    }
}
