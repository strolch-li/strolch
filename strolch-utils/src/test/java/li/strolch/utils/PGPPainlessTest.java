/*
 * Copyright (c) 2013-2025 Robert von Burg <eitch@eitchnet.ch>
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

package li.strolch.utils;

import org.bouncycastle.openpgp.api.MessageEncryptionMechanism;
import org.bouncycastle.openpgp.api.OpenPGPCertificate;
import org.bouncycastle.openpgp.api.OpenPGPKey;
import org.bouncycastle.util.io.Streams;
import org.junit.jupiter.api.Test;
import org.pgpainless.PGPainless;
import org.pgpainless.algorithm.DocumentSignatureType;
import org.pgpainless.algorithm.HashAlgorithm;
import org.pgpainless.algorithm.SymmetricKeyAlgorithm;
import org.pgpainless.encryption_signing.EncryptionOptions;
import org.pgpainless.encryption_signing.EncryptionResult;
import org.pgpainless.encryption_signing.EncryptionStream;
import org.pgpainless.encryption_signing.ProducerOptions;
import org.pgpainless.encryption_signing.SigningOptions;
import org.pgpainless.key.protection.SecretKeyRingProtector;
import org.pgpainless.util.Passphrase;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.FileInputStream;
import java.nio.charset.StandardCharsets;

public class PGPPainlessTest {

	private static final Logger logger = LoggerFactory.getLogger(PGPPainlessTest.class);
	public static final String RECIPIENT_PUBLIC_KEY_FILE_NAME = "src/test/resources/eitch@eitchnet.ch.asc";
	public static final String SIGNING_KEY_FILE_NAME = "src/test/resources/strolch_example.key";
	public static final char[] CHAR_ARRAY = "example".toCharArray();

	@Test
	public void shouldSign() throws Exception {

		// input
		String plainText = "hello world";
		byte[] plainBytes = plainText.getBytes(StandardCharsets.UTF_8);
		ByteArrayInputStream inputStream = new ByteArrayInputStream(plainBytes);

		// get secret key (sender/signer)
		OpenPGPKey signingKey;
		try (FileInputStream in = new FileInputStream(SIGNING_KEY_FILE_NAME)) {
			signingKey = PGPainless.getInstance().readKey().parseKey(in);
		}
		if (signingKey == null)
			throw new IllegalStateException("No secret key found for signing key file " + SIGNING_KEY_FILE_NAME);

		ByteArrayOutputStream signatureResult = new ByteArrayOutputStream();

		SecretKeyRingProtector secretKeyDecryptor = SecretKeyRingProtector.unlockAnyKeyWith(new Passphrase(CHAR_ARRAY));
		EncryptionStream encryptionStream = PGPainless.getInstance()
				.generateMessage()
				.onOutputStream(signatureResult)
				.withOptions(ProducerOptions
						.sign(SigningOptions.get(PGPainless.getInstance())
								.addDetachedSignature(secretKeyDecryptor, signingKey)
								.overrideHashAlgorithm(HashAlgorithm.SHA256))
						.setCleartextSigned()
						.setVersion("")
						.setFileName("hello_world.txt"));

		Streams.pipeAll(inputStream, encryptionStream);
		encryptionStream.close();

		// Information about the encryption (algorithms, detached signatures etc.)
		EncryptionResult result = encryptionStream.getResult();
		logger.info("{}: encoding:{}:\n{}", result.getFileName(), result.getFileEncoding().name(), signatureResult);
	}

	@Test
	public void shouldEncryptAndSign() throws Exception {

		// input
		String plainText = "hello world";
		byte[] plainBytes = plainText.getBytes(StandardCharsets.UTF_8);
		ByteArrayInputStream inputStream = new ByteArrayInputStream(plainBytes);

		// get public key (recipient)
		OpenPGPCertificate recipientCertificate;
		try (FileInputStream in = new FileInputStream(RECIPIENT_PUBLIC_KEY_FILE_NAME)) {
			recipientCertificate = PGPainless.getInstance().readKey().parseCertificate(in);
		}
		if (recipientCertificate == null)
			throw new IllegalStateException(
					"No public certificate found for recipient key file " + RECIPIENT_PUBLIC_KEY_FILE_NAME);

		// get secret key (sender/signer)
		OpenPGPKey signingKey;
		try (FileInputStream in = new FileInputStream(SIGNING_KEY_FILE_NAME)) {
			signingKey = PGPainless.getInstance().readKey().parseKey(in);
		}
		if (signingKey == null)
			throw new IllegalStateException("No secret key found for signing key file " + SIGNING_KEY_FILE_NAME);

		ByteArrayOutputStream signatureResult = new ByteArrayOutputStream();

		// If you use a single passphrase for all (sub-) keys, take this:
		SecretKeyRingProtector secretKeyDecryptor = SecretKeyRingProtector.unlockAnyKeyWith(new Passphrase(CHAR_ARRAY));
		EncryptionStream encryptionStream = PGPainless.getInstance()
				.generateMessage()
				.onOutputStream(signatureResult)
				.withOptions(ProducerOptions
						.signAndEncrypt(EncryptionOptions.get(PGPainless.getInstance())
								.addRecipient(recipientCertificate)
								// optionally override symmetric encryption algorithm
								.overrideEncryptionMechanism(MessageEncryptionMechanism.integrityProtected(
										SymmetricKeyAlgorithm.AES_256.getAlgorithmId())),
								SigningOptions.get(PGPainless.getInstance())
								// Sign in-line (using one-pass-signature packet)
								.addInlineSignature(secretKeyDecryptor, signingKey,
										DocumentSignatureType.CANONICAL_TEXT_DOCUMENT)
								// optionally override hash algorithm
								.overrideHashAlgorithm(HashAlgorithm.SHA256))
						.setAsciiArmor(true)
						.setVersion("")
						.setFileName("hello_world.txt"));

		Streams.pipeAll(inputStream, encryptionStream);
		encryptionStream.close();

		// Information about the encryption (algorithms, detached signatures etc.)
		EncryptionResult result = encryptionStream.getResult();
		logger.info("{}: encoding:{}:\n{}", result.getFileName(), result.getFileEncoding().name(), signatureResult);
	}
}
