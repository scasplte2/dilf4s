package xyz.kd5ujc.accumulators.merkle

import cats.syntax.all._

import xyz.kd5ujc.accumulators.{ProofInput, ValueCommitment}
import xyz.kd5ujc.core.canonical.{Canonical, CanonicalError, CanonicalValue, DecodeFailure}
import xyz.kd5ujc.core.hash.{Digest, Hasher}
import xyz.kd5ujc.models.merkle.{MerkleConsistency, MerkleInclusion}

import scodec.bits.ByteVector

/**
 * Canonical encodings of Merkle proofs: the generated codecs of shared/schemas/merkle.cddl fix the shape; this adds
 * what the schema cannot state (digest lengths for `H`, `index < size`, `old <= new`).
 */
object MerkleCodec {

  private def decoding(e:        DecodeFailure): MerkleError = MerkleError.Encoding(MerkleError.EncodingReason.Decode(e))
  private def proofWeight(limit: Long): MerkleError = MerkleError.Encoding(MerkleError.EncodingReason.ProofWeight(limit))
  private def encoding(e:        CanonicalError): MerkleError = MerkleError.Encoding(MerkleError.EncodingReason.Canonical(e))

  /** `d` as a digest of `H`, or `Encoding` naming `subject` and retaining the length refusal. */
  private def digest[H: Hasher](subject: MerkleError.DigestSubject)(d: ByteVector): Either[MerkleError, Digest[H]] =
    Digest.fromBytes[H](d).leftMap(e => MerkleError.Encoding(MerkleError.EncodingReason.InvalidDigest(subject, e)))

  /** Each of `ds` as a digest of `H`, stopping at the first that is not, named by `subject` of its index. */
  private def digests[H: Hasher](subject: Int => MerkleError.DigestSubject)(
    ds: Vector[ByteVector]
  ): Either[MerkleError, Vector[Digest[H]]] =
    ds.foldLeftM(Vector.empty[Digest[H]])((done, d) => digest[H](subject(done.size))(d).map(done :+ _))

  private def inclusionValue[H](p: InclusionProof[H]): Either[CanonicalError, CanonicalValue] =
    MerkleInclusion.codec.encode(MerkleInclusion(p.index, p.size, p.path.map(_.bytes)))

  private def consistencyValue[H](p: ConsistencyProof[H]): Either[CanonicalError, CanonicalValue] =
    MerkleConsistency.codec.encode(MerkleConsistency(p.oldSize, p.newSize, p.path.map(_.bytes)))

  def encodeInclusion[H](p: InclusionProof[H]): Either[MerkleError, CanonicalValue] = inclusionValue(p).leftMap(encoding)

  def encodeConsistency[H](p: ConsistencyProof[H]): Either[MerkleError, CanonicalValue] = consistencyValue(p).leftMap(encoding)

  /** A proof heavier than `ProofInput.MaxProofWeight` is `Encoding`, refused before it is decoded. */
  def decodeInclusion[H: Hasher](v: CanonicalValue): Either[MerkleError, InclusionProof[H]] =
    for {
      _     <- ProofInput.bounded(v)(proofWeight)
      w     <- MerkleInclusion.codec.decoder.decode(v).leftMap(decoding)
      path  <- digests[H](MerkleError.DigestSubject.Path(_))(w.path)
      proof <- InclusionProof.from(w.index, w.size, path)
    } yield proof

  /** A proof heavier than `ProofInput.MaxProofWeight` is `Encoding`, refused before it is decoded. */
  def decodeConsistency[H: Hasher](v: CanonicalValue): Either[MerkleError, ConsistencyProof[H]] =
    for {
      _     <- ProofInput.bounded(v)(proofWeight)
      w     <- MerkleConsistency.codec.decoder.decode(v).leftMap(decoding)
      path  <- digests[H](MerkleError.DigestSubject.Path(_))(w.path)
      proof <- ConsistencyProof.from(w.old, w.`new`, path)
    } yield proof

  /**
   * `merkle_verify [head, leaf, proof]` under `M` (docs/specs/jlvm.md §6): whether `leaf`, committed by `commit(v)`, is
   * at the proof's index of the tree `(root, size)`. The leaf is a claim: heavier than `ProofInput.MaxProofWeight` it is
   * `TooLarge`, before the proof is decoded. A proof of another size or root is `false`; a malformed one an error.
   */
  def verifyLeaf[H](root: Digest[H], size: Long, leaf: CanonicalValue, proof: CanonicalValue)(
    implicit H: Hasher[H],
    M:          MerkleHashing[H]
  ): Either[MerkleError, Boolean] =
    for {
      // the head first, as every SDK checks it: a size outside the tree-index range is malformed, not a verdict
      _ <- Either.cond(size >= 0, (), MerkleError.Encoding(MerkleError.EncodingReason.HeadSize(MerkleHead.Head, size)))
      _ <- ProofInput.claimed(List(leaf))(MerkleError.TooLarge(_))
      p <- decodeInclusion[H](proof)
      c <- ValueCommitment.source(leaf).leftMap(e => MerkleError.TooLarge(e.limit))
      verdict <-
        if (p.size != size) false.asRight
        else
          MerkleVerifier.inclusion(root, M.leafOf(c), p) match {
            case Right(())                                                          => true.asRight
            case Left(MerkleError.InvalidProof(_) | MerkleError.RootMismatch(_, _)) => false.asRight
            case Left(other)                                                        => other.asLeft
          }
    } yield verdict

  implicit def inclusionCanonical[H]: Canonical[InclusionProof[H]] =
    Canonical.instance(inclusionValue)

  implicit def consistencyCanonical[H]: Canonical[ConsistencyProof[H]] =
    Canonical.instance(consistencyValue)
}
