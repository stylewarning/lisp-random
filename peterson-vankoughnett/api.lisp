(cl:defpackage #:peterson-vankoughnett
  (:nicknames #:pv)
  (:documentation "Public API for exploring and verifying the height-two Bockstein calculations of Peterson and VanKoughnett.")
  (:use #:coalton #:coalton-prelude)
  (:local-nicknames (#:ff #:coalton/xmath/finite-field)
                    (#:types #:coalton/types))
  (:import-from #:peterson-vankoughnett/action
                #:ActionJet
                #:action-jet
                #:jet-coefficients
                #:NeedJet
                #:coboundary-coefficient)
  (:import-from #:peterson-vankoughnett/lift
                #:Repair
                #:LiftResult
                #:LiftedThrough
                #:ObstructedAt
                #:lift-invariant)
  (:import-from #:peterson-vankoughnett/height-two
                #:P7
                #:GF25
                #:GF49
                #:Model
                #:LubinTate
                #:Translation
                #:height-two-jet
                #:analyze-v-power)
  (:import-from #:peterson-vankoughnett/symbolic
                #:PrimeDegree
                #:SymbolicDigit
                #:PlainDigit
                #:ConjugateDigit
                #:SymbolicConclusion
                #:SymbolicObstruction
                #:SymbolicLiftedThrough
                #:ElasticCertificate
                #:certify-first-elastic
                #:replay-first-elastic)
  (:import-from #:peterson-vankoughnett/families
                #:Generator
                #:VClass
                #:HPlus
                #:HMinus
                #:GPlus
                #:GMinus
                #:Rho
                #:Seed
                #:HMinusSeed
                #:ShortPlusSeed
                #:MediumPlusSeed
                #:LongPlusSeed
                #:ShortGPlusSeed
                #:MediumGMinusSeed
                #:FamilyRoute
                #:Outgoing
                #:Incoming
                #:FreeTower
                #:positive-route)
  (:import-from #:peterson-vankoughnett/one-line
                #:Certificate)
  (:import-from #:peterson-vankoughnett/positive
                #:certify-seed
                #:replay-certificate
                #:witness-residual
                #:medium-scalar-law
                #:positive-calculation
                #:PositiveResult
                #:IncomingFrom
                #:PermanentTower
                #:CochainChecked
                #:ByInduction)
  (:export #:ActionJet
           #:action-jet
           #:jet-coefficients
           #:NeedJet
           #:coboundary-coefficient
           #:Repair
           #:LiftResult
           #:LiftedThrough
           #:ObstructedAt
           #:lift-invariant
           #:P7
           #:GF25
           #:GF49
           #:Model
           #:LubinTate
           #:Translation
           #:height-two-jet
           #:analyze-v-power
           #:PrimeDegree
           #:SymbolicDigit
           #:PlainDigit
           #:ConjugateDigit
           #:SymbolicConclusion
           #:SymbolicObstruction
           #:SymbolicLiftedThrough
           #:ElasticCertificate
           #:certify-first-elastic
           #:replay-first-elastic
           #:Generator
           #:VClass
           #:HPlus
           #:HMinus
           #:GPlus
           #:GMinus
           #:Rho
           #:Seed
           #:HMinusSeed
           #:ShortPlusSeed
           #:MediumPlusSeed
           #:LongPlusSeed
           #:ShortGPlusSeed
           #:MediumGMinusSeed
           #:FamilyRoute
           #:Outgoing
           #:Incoming
           #:FreeTower
           #:positive-route
           #:Certificate
           #:certify-seed
           #:replay-certificate
           #:witness-residual
           #:medium-scalar-law
           #:positive-calculation
           #:PositiveResult
           #:IncomingFrom
           #:PermanentTower
           #:CochainChecked
           #:ByInduction))
