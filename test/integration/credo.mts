import { transformPrivateKeyToPrivateJwk } from "@credo-ts/askar";
import { Kms, TypedArrayEncoder } from "@credo-ts/core";
import { AnonCredsRegistry, DidCommCredentialV1Protocol, LegacyIndyDidCommCredentialFormatService } from "@credo-ts/anoncreds";
import { IndyVdrAnonCredsRegistry } from "@credo-ts/indy-vdr";
import { ExtractCredentialFormats, DidCommCredentialFormatPayload, CredentialProtocolOptions } from "@credo-ts/didcomm";

// The input discriminant determines the literal in the resulting type.
const key = transformPrivateKeyToPrivateJwk({
  type: { kty: "OKP", crv: "Ed25519" },
  privateKey: TypedArrayEncoder.fromUtf8String("example"),
});
const valid: Kms.KmsJwkPrivate = key.privateJwk;
const curve: "Ed25519" = key.privateJwk.crv;
const wrongCurve: "P-256" = key.privateJwk.crv; // TS2322

// An implementation can narrow the result of an inherited method.
const registry: AnonCredsRegistry = new IndyVdrAnonCredsRegistry();
const method: AnonCredsRegistry["getSchema"] = registry.getSchema;
const invalidMethod: number = registry.getSchema; // TS2322

// Resolve both a direct tuple of services and an inferred protocol payload.
type Direct = ExtractCredentialFormats<[LegacyIndyDidCommCredentialFormatService]>;
type Formats = CredentialProtocolOptions.CredentialFormatsFromProtocols<DidCommCredentialV1Protocol[]>;
declare const direct: Direct;
declare const formats: Formats;
const format: "indy" = formats[0].formatKey;
const directFormat: "indy" = direct[0].formatKey;
const wrongFormat: "other" = formats[0].formatKey; // TS2322
const wrongDirect: "other" = direct[0].formatKey; // TS2322
declare const payload: DidCommCredentialFormatPayload<Formats, "createOffer">;
const present = payload.indy;
const missing = payload.unknownFormat; // TS2339
const invalidKey = payload.formatKey; // TS2339
