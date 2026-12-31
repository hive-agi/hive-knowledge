(ns hive-knowledge.protocols
  "Core protocols for autopoietic knowledge emergence.
   
   Licence: see LICENSE.")

(defprotocol IAutopoiesis
  "Self-organizing knowledge system that learns from observations."
  (observe [this event] "Record observation into the knowledge graph")
  (trust? [this entry] "Compute trust score for an entry (0.0-1.0)")
  (emerge [this scope] "Detect emergent patterns within scope")
  (learn [this feedback] "Update models from feedback (helpful/unhelpful)")
  (decay [this] "Apply staleness decay to all entries"))

(defprotocol IKnowledgeEnhancer
  "Enhances memory queries with ML-derived insights."
  (enhance-query [this query opts]
    "Enhance a memory query with semantic understanding and trust scores")
  (compute-trust [this entry]
    "Compute trust probability P(useful|entry, context)")
  (detect-emergence [this scope]
    "Identify emergent patterns that transcend individual entries")
  (suggest-cross-pollination [this entry-id]
    "Suggest related entries from other projects/scopes")
  (extract-learnings [this exploration-result]
    "Extract reusable knowledge from exploration results"))
