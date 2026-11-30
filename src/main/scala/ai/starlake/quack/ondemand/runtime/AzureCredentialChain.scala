package ai.starlake.quack.ondemand.runtime

import ai.starlake.quack.model.SqlLiterals

/** How an Azure data path signs when the manager holds no `QOD_AZURE_CONNECTION_STRING`: the
  * instance's own identity (AKS workload identity, a VM's managed identity) through the azure
  * extension's `PROVIDER credential_chain`. The spawn scripts apply the same two rules to the same
  * two settings (`NodeSecretFiles.CloudSettingKeys`); DuckDB itself accepts any `CHAIN` text at
  * CREATE and fails only at the first read, so the rules are checked here, at boot.
  */
object AzureCredentialChain:

  val ChainEnv   = "QOD_AZURE_CREDENTIAL_CHAIN"
  val AccountEnv = "QOD_AZURE_ACCOUNT_NAME"

  /** Used when [[ChainEnv]] is unset or blank. */
  val Default = "workload_identity;managed_identity"

  private val Token   = "(cli|managed_identity|workload_identity|env|default)"
  private val ChainRe = s"^$Token(;$Token)*$$".r
  private val Account = "^[a-z0-9]{3,24}$".r

  /** The chain to use for a raw setting: [[Default]] when blank. */
  def chainOf(raw: Option[String]): String = raw.map(_.trim).filter(_.nonEmpty).getOrElse(Default)

  /** Why `raw` is no chain the azure extension reads, naming the variable, never the value. */
  def chainError(raw: Option[String]): Option[String] =
    Option.when(ChainRe.findFirstIn(chainOf(raw)).isEmpty)(
      s"$ChainEnv must be ';'-separated tokens of cli, managed_identity, workload_identity, env, " +
        "default"
    )

  /** Why `raw` is no storage account name, naming the variable, never the value. */
  def accountError(raw: Option[String]): Option[String] =
    raw
      .map(_.trim)
      .filter(_.nonEmpty)
      .filter(Account.findFirstIn(_).isEmpty)
      .map(_ => s"$AccountEnv must be 3 to 24 lowercase letters or digits")

  /** The manager's own `CREATE OR REPLACE SECRET quack_azure` on the credential chain, unscoped
    * like its connection-string twin (its embedded DuckDB reads no user URL); nodes build theirs,
    * scoped, in the spawn scripts. `account` blank omits `ACCOUNT_NAME` (an
    * `abfss://c@acct.dfs.core.windows.net/` URL names it).
    */
  def secretSql(chain: String, account: String): String =
    val lines =
      List(
        "TYPE azure",
        "PROVIDER credential_chain",
        s"CHAIN ${SqlLiterals.duckdbLiteral(chain)}"
      ) ++
        Option(account)
          .map(_.trim)
          .filter(_.nonEmpty)
          .map(a => s"ACCOUNT_NAME ${SqlLiterals.duckdbLiteral(a)}")
    "CREATE OR REPLACE SECRET quack_azure (\n" + lines.map("  " + _).mkString(",\n") + "\n)"
