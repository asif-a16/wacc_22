package wacc.decompiler.backend.post

import wacc.decompiler.backend.map.WaccStmt

def postStmts(stmts: Seq[WaccStmt]): Seq[WaccStmt] =
  repeatSimplify(stmts.toList)
  // stmts.toList
