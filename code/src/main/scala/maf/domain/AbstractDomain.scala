package maf.domain

import maf.domain.lattice.*

trait AbstractDomain:
    type Value
    implicit lazy val lattice: Lattice[Value]
    def domainName: String = "abstract domain"
