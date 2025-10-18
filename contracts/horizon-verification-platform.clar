;; horizon-verification-platform - Ledger System for Tracked Information Nodes

(define-constant system-administrator tx-sender)

(define-constant RESPONSE_NODE_UNAVAILABLE (err u401))
(define-constant RESPONSE_NODE_ALREADY_EXISTS (err u402)) 
(define-constant RESPONSE_PARAMETER_SIZE_INVALID (err u403))
(define-constant RESPONSE_VALUE_OUT_OF_RANGE (err u404))
(define-constant RESPONSE_PERMISSION_DENIED (err u405))
(define-constant RESPONSE_CONTROLLER_MISMATCH (err u406))
(define-constant RESPONSE_REQUIRES_ADMIN (err u400))
(define-constant RESPONSE_LABEL_FORMAT_ERROR (err u407))
(define-constant RESPONSE_AUTHORIZATION_FAILED (err u408))

(define-data-var node-count-global uint u0)
(define-data-var checkpoint-counter uint u0)
(define-data-var lockdown-record-total uint u0)

(define-map information-nodes
  { node-number: uint }
  {
    resource-name: (string-ascii 64),
    controller-principal: principal,
    byte-capacity: uint,
    registration-height: uint,
    descriptive-text: (string-ascii 128),
    category-labels: (list 10 (string-ascii 32))
  }
)

(define-map checkpoint-ledger
  { checkpoint-number: uint }
  {
    target-node: uint,
    operation-name: (string-ascii 32),
    executor-principal: principal,
    execution-height: uint,
    prior-hash: (buff 32),
    current-hash: (buff 32),
    supplementary-info: (string-ascii 128)
  }
)

(define-map lockdown-records
  { node-number: uint }
  { 
    locked-state: bool,
    lockdown-height: uint,
    lockdown-principal: principal,
    lockdown-justification: (string-ascii 64)
  }
)

(define-map authorization-table
  { node-number: uint, accessor-principal: principal }
  { access-enabled: bool }
)

(define-private (is-node-present (node-number uint))
  (is-some (map-get? information-nodes { node-number: node-number }))
)

(define-private (confirm-controller-match (node-number uint) (controller-principal principal))
  (match (map-get? information-nodes { node-number: node-number })
    node-info (is-eq (get controller-principal node-info) controller-principal)
    false
  )
)

(define-private (fetch-byte-capacity (node-number uint))
  (default-to u0
    (get byte-capacity
      (map-get? information-nodes { node-number: node-number })
    )
  )
)

(define-private (is-label-valid (label (string-ascii 32)))
  (and 
    (> (len label) u0)
    (< (len label) u33)
  )
)

(define-private (are-labels-valid (labels (list 10 (string-ascii 32))))
  (and
    (> (len labels) u0)
    (<= (len labels) u10)
    (is-eq (len (filter is-label-valid labels)) (len labels))
  )
)

(define-private (assess-label-patterns (target-label (string-ascii 32)))
  true
)

(define-private (confirm-node-integrity (node-number uint))
  (is-node-present node-number)
)

(define-private (trigger-node-isolation (node-number uint))
  true
)

(define-private (track-accessor-behavior (node-number uint) (accessor-principal principal))
  true
)

(define-private (apply-enhanced-protection (node-number uint))
  true
)

(define-private (assess-system-wellness)
  true
)

(define-private (enhance-ledger-efficiency)
  true
)

(define-private (run-maintenance-cycle)
  true
)

(define-private (execute-preservation-routine)
  true
)

(define-private (activate-multichain-bridge)
  true
)

(define-public (register-information-node 
  (resource-name (string-ascii 64))
  (byte-capacity uint)
  (descriptive-text (string-ascii 128))
  (category-labels (list 10 (string-ascii 32)))
)
  (let
    (
      (next-node-number (+ (var-get node-count-global) u1))
    )
    (asserts! (> (len resource-name) u0) RESPONSE_PARAMETER_SIZE_INVALID)
    (asserts! (< (len resource-name) u65) RESPONSE_PARAMETER_SIZE_INVALID)
    (asserts! (> byte-capacity u0) RESPONSE_VALUE_OUT_OF_RANGE)
    (asserts! (< byte-capacity u1000000000) RESPONSE_VALUE_OUT_OF_RANGE)
    (asserts! (> (len descriptive-text) u0) RESPONSE_PARAMETER_SIZE_INVALID)
    (asserts! (< (len descriptive-text) u129) RESPONSE_PARAMETER_SIZE_INVALID)
    (asserts! (are-labels-valid category-labels) RESPONSE_LABEL_FORMAT_ERROR)

    (map-insert information-nodes
      { node-number: next-node-number }
      {
        resource-name: resource-name,
        controller-principal: tx-sender,
        byte-capacity: byte-capacity,
        registration-height: block-height,
        descriptive-text: descriptive-text,
        category-labels: category-labels
      }
    )

    (map-insert authorization-table
      { node-number: next-node-number, accessor-principal: tx-sender }
      { access-enabled: true }
    )

    (var-set node-count-global next-node-number)
    (ok next-node-number)
  )
)

(define-public (alter-node-properties 
  (node-number uint)
  (updated-resource-name (string-ascii 64))
  (updated-byte-capacity uint)
  (updated-descriptive-text (string-ascii 128))
  (updated-category-labels (list 10 (string-ascii 32)))
)
  (let
    (
      (current-node (unwrap! (map-get? information-nodes { node-number: node-number }) RESPONSE_NODE_UNAVAILABLE))
    )
    (asserts! (is-node-present node-number) RESPONSE_NODE_UNAVAILABLE)
    (asserts! (is-eq (get controller-principal current-node) tx-sender) RESPONSE_PERMISSION_DENIED)
    (asserts! (> (len updated-resource-name) u0) RESPONSE_PARAMETER_SIZE_INVALID)
    (asserts! (< (len updated-resource-name) u65) RESPONSE_PARAMETER_SIZE_INVALID)
    (asserts! (> updated-byte-capacity u0) RESPONSE_VALUE_OUT_OF_RANGE)
    (asserts! (< updated-byte-capacity u1000000000) RESPONSE_VALUE_OUT_OF_RANGE)
    (asserts! (> (len updated-descriptive-text) u0) RESPONSE_PARAMETER_SIZE_INVALID)
    (asserts! (< (len updated-descriptive-text) u129) RESPONSE_PARAMETER_SIZE_INVALID)
    (asserts! (are-labels-valid updated-category-labels) RESPONSE_LABEL_FORMAT_ERROR)

    (map-set information-nodes
      { node-number: node-number }
      (merge current-node { 
        resource-name: updated-resource-name, 
        byte-capacity: updated-byte-capacity, 
        descriptive-text: updated-descriptive-text, 
        category-labels: updated-category-labels 
      })
    )
    (ok true)
  )
)

(define-public (reassign-node-controller (node-number uint) (new-controller-principal principal))
  (let
    (
      (current-node (unwrap! (map-get? information-nodes { node-number: node-number }) RESPONSE_NODE_UNAVAILABLE))
    )
    (asserts! (is-node-present node-number) RESPONSE_NODE_UNAVAILABLE)
    (asserts! (is-eq (get controller-principal current-node) tx-sender) RESPONSE_PERMISSION_DENIED)

    (map-set information-nodes
      { node-number: node-number }
      (merge current-node { controller-principal: new-controller-principal })
    )
    (ok true)
  )
)

(define-public (enable-node-access (node-number uint) (accessor-principal principal))
  (let
    (
      (current-node (unwrap! (map-get? information-nodes { node-number: node-number }) RESPONSE_NODE_UNAVAILABLE))
    )
    (asserts! (is-eq (get controller-principal current-node) tx-sender) RESPONSE_PERMISSION_DENIED)

    (ok true)
  )
)

(define-public (disable-node-access (node-number uint) (accessor-principal principal))
  (let
    (
      (current-node (unwrap! (map-get? information-nodes { node-number: node-number }) RESPONSE_NODE_UNAVAILABLE))
    )
    (asserts! (is-eq (get controller-principal current-node) tx-sender) RESPONSE_PERMISSION_DENIED)

    (ok true)
  )
)

(define-public (log-checkpoint-event 
  (target-node uint)
  (operation-name (string-ascii 32))
  (prior-hash (buff 32))
  (current-hash (buff 32))
  (supplementary-info (string-ascii 128))
)
  (let
    (
      (next-checkpoint-number (+ (var-get checkpoint-counter) u1))
      (current-node (unwrap! (map-get? information-nodes { node-number: target-node }) RESPONSE_NODE_UNAVAILABLE))
    )
    (asserts! (is-node-present target-node) RESPONSE_NODE_UNAVAILABLE)
    (asserts! 
      (or 
        (is-eq (get controller-principal current-node) tx-sender)
        (is-some (map-get? authorization-table { node-number: target-node, accessor-principal: tx-sender }))
        (is-eq system-administrator tx-sender)
      ) 
      RESPONSE_PERMISSION_DENIED
    )
    (asserts! (> (len operation-name) u0) RESPONSE_PARAMETER_SIZE_INVALID)
    (asserts! (< (len operation-name) u33) RESPONSE_PARAMETER_SIZE_INVALID)
    (asserts! (is-eq (len prior-hash) u32) RESPONSE_PARAMETER_SIZE_INVALID)
    (asserts! (is-eq (len current-hash) u32) RESPONSE_PARAMETER_SIZE_INVALID)
    (asserts! (< (len supplementary-info) u129) RESPONSE_PARAMETER_SIZE_INVALID)

    (asserts! 
      (or 
        (is-eq operation-name "CREATE")
        (is-eq operation-name "MODIFY")
        (is-eq operation-name "TRANSFER")
        (is-eq operation-name "ACCESS_GRANT")
        (is-eq operation-name "ACCESS_REVOKE")
        (is-eq operation-name "FREEZE")
        (is-eq operation-name "UNFREEZE")
      ) 
      RESPONSE_LABEL_FORMAT_ERROR
    )

    (map-insert checkpoint-ledger
      { checkpoint-number: next-checkpoint-number }
      {
        target-node: target-node,
        operation-name: operation-name,
        executor-principal: tx-sender,
        execution-height: block-height,
        prior-hash: prior-hash,
        current-hash: current-hash,
        supplementary-info: supplementary-info
      }
    )

    (var-set checkpoint-counter next-checkpoint-number)
    (ok next-checkpoint-number)
  )
)

(define-public (modify-lockdown-state 
  (node-number uint)
  (activate-lock bool)
  (lockdown-justification (string-ascii 64))
)
  (let
    (
      (current-node (unwrap! (map-get? information-nodes { node-number: node-number }) RESPONSE_NODE_UNAVAILABLE))
      (existing-lockdown (map-get? lockdown-records { node-number: node-number }))
    )
    (asserts! (is-node-present node-number) RESPONSE_NODE_UNAVAILABLE)
    (asserts! (or 
      (is-eq (get controller-principal current-node) tx-sender)
      (is-eq system-administrator tx-sender)
    ) RESPONSE_PERMISSION_DENIED)
    (asserts! (> (len lockdown-justification) u0) RESPONSE_PARAMETER_SIZE_INVALID)
    (asserts! (< (len lockdown-justification) u65) RESPONSE_PARAMETER_SIZE_INVALID)

    (if activate-lock
      (begin
        (asserts! 
          (or 
            (is-none existing-lockdown)
            (not (get locked-state (unwrap-panic existing-lockdown)))
          ) 
          RESPONSE_NODE_ALREADY_EXISTS
        )
        (map-set lockdown-records
          { node-number: node-number }
          {
            locked-state: true,
            lockdown-height: block-height,
            lockdown-principal: tx-sender,
            lockdown-justification: lockdown-justification
          }
        )
        (ok { action: "frozen", entry-id: node-number })
      )
      (begin
        (asserts! 
          (and 
            (is-some existing-lockdown)
            (get locked-state (unwrap-panic existing-lockdown))
          ) 
          RESPONSE_NODE_UNAVAILABLE
        )
        (map-set lockdown-records
          { node-number: node-number }
          {
            locked-state: false,
            lockdown-height: block-height,
            lockdown-principal: tx-sender,
            lockdown-justification: lockdown-justification
          }
        )
        (ok { action: "unfrozen", entry-id: node-number })
      )
    )
  )
)

(define-public (retrieve-node-labels (node-number uint))
  (let
    (
      (node-info (unwrap! (map-get? information-nodes { node-number: node-number }) RESPONSE_NODE_UNAVAILABLE))
    )
    (ok (get category-labels node-info))
  )
)

(define-public (retrieve-node-controller (node-number uint))
  (let
    (
      (node-info (unwrap! (map-get? information-nodes { node-number: node-number }) RESPONSE_NODE_UNAVAILABLE))
    )
    (ok (get controller-principal node-info))
  )
)

(define-public (retrieve-registration-height (node-number uint))
  (let
    (
      (node-info (unwrap! (map-get? information-nodes { node-number: node-number }) RESPONSE_NODE_UNAVAILABLE))
    )
    (ok (get registration-height node-info))
  )
)

(define-public (retrieve-total-nodes)
  (ok (var-get node-count-global))
)

(define-public (retrieve-byte-capacity (node-number uint))
  (let
    (
      (node-info (unwrap! (map-get? information-nodes { node-number: node-number }) RESPONSE_NODE_UNAVAILABLE))
    )
    (ok (get byte-capacity node-info))
  )
)

(define-public (retrieve-descriptive-text (node-number uint))
  (let
    (
      (node-info (unwrap! (map-get? information-nodes { node-number: node-number }) RESPONSE_NODE_UNAVAILABLE))
    )
    (ok (get descriptive-text node-info))
  )
)

(define-public (verify-accessor-authorization (node-number uint) (accessor-principal principal))
  (let
    (
      (authorization-info (unwrap! (map-get? authorization-table { node-number: node-number, accessor-principal: accessor-principal }) RESPONSE_AUTHORIZATION_FAILED))
    )
    (ok (get access-enabled authorization-info))
  )
)

