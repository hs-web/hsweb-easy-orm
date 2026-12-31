# 一个简单的orm工具

[![Maven Central](https://img.shields.io/maven-central/v/org.hswebframework/hsweb-easy-orm.svg?style=plastic)](http://search.maven.org/#search%7Cga%7C1%7Chsweb-easy-orm)
![GitHub Workflow Status](https://img.shields.io/github/actions/workflow/status/hs-web/hsweb-easy-orm/unit-test.yml?branch=master)
[![codecov](https://codecov.io/gh/hs-web/hsweb-easy-orm/branch/master/graph/badge.svg)](https://codecov.io/gh/hs-web/hsweb-easy-orm)


# 场景

## 按主键批量更新

同步和响应式仓储都支持 `updateById(Collection<T>)`，响应式仓储还可传入逐个发出实体的 `Publisher<T>`。原有 `updateById(id, data)` 保持不变。默认实现通过实体映射读取主键，无需调用方构造键值对。空输入返回零，缺少主键值时拒绝该批，重复主键依次更新。非空可更新属性参与写入，主键、未提交属性和不可更新列保持原值。缺失行不会新增。返回值沿用驱动报告的更新数，驱动可能只统计值发生变化的行。调用方需要原子性时使用同一事务。

映射监听器可通过 `EventListener.requiresBatchUpdateSnapshot` 请求批量修改前的旧实体，默认关闭。仓储按页使用普通实体查询的 `IN` 条件加载旧行，主键全部精确命中时直接用它们确定更新目标。首个分组可通过 `MappingContextKeys.BATCH_UPDATE_SNAPSHOT` 获取快照提供者。附加过滤条件、快照不完整或已执行过其他分组时，监听器应按实际条件重新查旧值。快照不跨订阅或批次共享。

未请求快照或主键无法精确匹配时，`BatchUpdateSqlBuilder.selectKeys` 只加载持久主键及对应输入位置，比较规则由数据库目标列决定。无映射监听器时，单个输入、同类型标准整数主键或显式声明精确比较且无转换的变长字符串主键可直接写入。普通字符串、自定义编码或字典转换仍按列匹配。重复目标依次执行，调用方主键不变。查询和写入均遵循方言参数限制。更新监听器调用 `excludes` 时，逐行赋值、表达式和公共补列同时遵循列排除规则。

默认映射仓储还支持 `updateById(rows, (row, set) -> ...)`。回调为每行追加赋值，最后一次显式赋值覆盖实体中的同名属性。实体属性或 `set` 传入 Java `null` 表示省略，清空列请调用 `setNull`。例如每行只提供主键，再按需指定更新列。

```java
repository.updateById(rows, (row, set) -> set
    .increment(Counter::getCount, 1)
    .setIfNull(Counter::getName, row.getId())
    .setNull(Counter::getNote));
```

普通更新和批量更新使用相同的列编码和赋值规则。`increment` 在数据库中按当前值累加，空值加数仍为空。`setIfNull` 仅在当前值为空时写入。`set` 和 `setIfNull` 都可以接收 `NativeSql`，例如 `set.set("amount", NativeSql.of("amount + ?", delta))`。SQL 片段由应用提供，值通过参数传入。批量入口仍拒绝嵌套赋值指令及对主键或只读列的显式赋值。响应式回调在每次订阅中执行。独立实现仓储接口的扩展需实现新重载才能接受逐行赋值，原有重载的委托方式不变。

默认关系型仓储要求单列主键。按更新列集合分组，响应式写入有界缓冲并串行执行。Prepare 完成后按实际绑定参数量拆分 SQL，方言可覆盖 `maxParameters()`。物理拆分不重复发布事件。由 `BatchUpdateSqlBuilder` 生成每批 SQL。PostgreSQL 和 openGauss 使用 `UPDATE ... FROM (VALUES ...)`，SQL Server 使用 `UPDATE ... FROM ... JOIN (VALUES ...)`，MySQL 5.7、8 和 KingbaseES MySQL 兼容模式使用 `UPDATE ... JOIN (SELECT ... UNION ALL ...)`。Oracle 仅生成 `MERGE ... WHEN MATCHED THEN UPDATE`，使用 `FROM DUAL` 构造数据源，跳过不存在的主键。H2 和未注册专用实现的方言默认使用参数化 `CASE` 与 `IN`。可在 Schema 或表上注册同一 Feature 扩展方言。

原生连接要求各行更新列一致、同一列的操作一致，且唯一条件为原始主键集合。同一列各行的 `NativeSql` 文本、参数个数与对应的绑定类型一致时，可复用同一个 SET 表达式。每个占位符对应派生表中的一列，参数按原顺序逐行绑定。表达式仍在目标行上计算，支持直接赋值和 `setIfNull`。同列混合操作、不同 SQL 文本、占位符不匹配、无类型的空参数或存在表名及别名歧义时，保留逐行 CASE。按最终参数总数拆批。原生表达式须符合当前方言的标量表达式语法。Oracle 的 LOB 列不参与 `UNION ALL`，相关批次使用通用更新。监听器追加条件、额外赋值或只为部分行补列时，该批复用普通 UPDATE 的条件和参数化 `CASE` 赋值。映射事件按批发布，监听器可通过 `MappingContextKeys.BATCH_UPDATE_VALUES` 对应的函数按旧行获取可编辑赋值，不依赖查询结果顺序。自定义仓储的默认方法按 `id` 属性委托已有的单行更新，使用其他键名且不继承默认映射仓储时需覆盖批量入口。配置专用响应式 CRUD 拦截器的表保留单行执行，以保留虚拟列及替代写入逻辑。

`save` 仍是新增或更新。运行时默认值按行回填，按需要忽略的更新列分组，保留显式提交的同列值和整个保存操作的事件边界。自定义 Upsert 操作器遇到混合默认值时需通过 `copyOptions()` 复制冲突策略和过滤条件。

## 数据库时间

`ReactiveDatabaseTime.currentTimeMillis(repository)` 每次订阅时从仓储绑定的表、Schema 或数据库查找时钟 Feature，使用当前执行器读取 Unix 毫秒。在等待行锁的操作中，应在取得锁后再取时。它不保证单调性，读取时间和修改数据仍需调用方保证并发安全。

PostgreSQL、openGauss、MySQL、H2 2.x、SQL Server 2016 及以上、Oracle 的 Schema 提供对应实现。通用 Schema 可用 `addFeature` 注册或覆盖。选择 Dialect 不会自动启用时钟。时钟应返回本次语句的时间，不能沿用事务起点，也不能将无时区日期按 JVM 时区转换。缺少能力时明确失败。

## 响应式更新## 响应式更新

普通响应式更新和只生成一个请求的原生 UPSERT 在每次订阅时生成请求并调用 `ReactiveSqlExecutor.update(SqlRequest)`。只实现流式入口的执行器继续使用接口默认委托。具体事务策略由执行器决定。

## 有限条件更新与返回值

`hsweb-easy-orm-rdb` 的 `ReactiveConditionalUpdateReturning` 负责在调用方事务中有序、限量选择候选，按条件更新并返回成功行。通过 `table.findFeatureNow(ReactiveConditionalUpdateReturning.ID)` 获取实现。使用 `ConditionalUpdateReturningRequest` 指定单表条件、排序、包含完整主键的标识列、修改和返回列。标识列不可修改。返回值按请求列名映射，保持修改前的候选顺序。调用方负责事务、业务身份、租约和重试。

- PostgreSQL 和 openGauss 行存通过一条语句锁定、更新并返回，跳过已锁行。
- MySQL 5.7/8（InnoDB）和 Oracle 的单列非数组主键请求只选取并锁定一次候选。按实际命中顺序每批最多 1000 个标识，在同一事务中串行复核更新、回读并恢复原顺序。MySQL 等待行锁。Oracle 先限量再跳过已锁行，可能返回不足一批。请为过滤与排序列建立合适索引以限制锁扫描范围。
- 其他方言和不适用的请求按原生分页选取候选，逐行按标识和原条件复核更新，仅回读命中的行。

调用方须让所有语句使用同一事务连接，异常时回滚。批量更新需要驱动返回匹配行数。更新数或回读标识与锁定记录不符时，整次操作失败，调用方须回滚所有批次，不自动重发。

## 列更新表达式

同步、响应式仓储的 `createUpdate()` 和底层 `UpdateOperator` 共用 `setIfNull`、`increment`。例如 `update.setIfNull(Task::getStartedAt, now).increment(Task::getAttempt, 1)` 仅在数据库列为 NULL 时初始化起点，每次都增加计数。也可按属性名或真实列名赋值。条件批量更新可以用 `BuildParameterUpdateOperator` 描述相同操作，再传入 `getParameter()`。表达式在生成 SQL 时按表元数据解析列、编码并绑定参数，沿用普通更新的列去重规则。

逐列更新按有效赋值的声明顺序生成 SET 子句。重复指定同一列时以最后一次显式赋值为准。响应式订阅复制及事件回填保留该顺序，监听器修改已有字段时只改变值，新增字段追加在原有赋值之后。跨列引用的求值顺序由数据库决定。

`excludes` 同时接受实体属性名和物理列名。可编辑的 `updateColumnInstance` 仅包含本次有效的普通赋值，排除的列和原子列均不会由事件回写。原始提交快照仍保留显式提交的值。事件上下文的可选键 `MappingContextKeys.UPDATE_EXPRESSIONS` 提供从物理列名到 `UnaryOperator<Object>` 的只读映射。排除列返回原值，原子列按旧值计算预期值。旧监听器可以继续回填普通字段。

仓储创建的响应式更新在启用映射事件或 CRUD 执行拦截器时，按订阅隔离赋值、条件和事件上下文。直接构造 `DefaultReactiveUpdate` 时，普通更新沿用传入的操作器和 `doExecute()` 扩展点。仅执行拦截器需要该操作器支持 `copy()`。事件通过属性名或列名回填同一字段时只保留一项，已编辑字段优先于实体原值。先 `set(entity)` 再对同一列赋值时，后续的普通值、`setNull` 和表达式都优先于实体回填。未覆盖列仍可由监听器直接修改实体。

`UpdateAssignments.Expression.apply(current)` 可按每行旧值推算更新事件中的预期值。仅当列为空时 `IfNull` 使用新值，`Increment` 对数值按十进制相加，空值仍为空。事件处理器应保留提交的表达式，不能用预期值替换 SQL 中的原子更新。并发修改、数据库转换或触发器可能影响实际结果。

## 响应式事务键锁

`ReactiveKeyLock.acquire(slots, keys)` 在当前事务内锁定一组非空的 64 位键。传入同库的整数主键仓储和全部键。按订阅查找原生 Feature，按实际锁标识排序去重，确认全部获取后才完成。调用方须在同一事务连接中继续操作，失败时回滚。锁由最外层事务提交或回滚释放。

- PostgreSQL 和 openGauss 使用一条查询按序获取事务级 advisory lock，保留完整有符号 64 位。该锁在数据库内共享，与双整数锁和行锁互不排斥。
  - PostgreSQL 整批共用当前 `lock_timeout`，零值（无限等待）按 5 秒处理。仅在竞争时临时设置剩余等待时间，获取后恢复原值。已有 `statement_timeout` 仍生效。取消订阅后，回滚可能需等待当前查询返回。
  - openGauss 直接调用 `pg_advisory_xact_lock(bigint)`，沿用数据库的等待策略。
- SQL Server 将全部有符号键绑定为一个参数，在同一批次内按序调用 `sys.sp_getapplock`。资源名为 `easyorm:key:` 加十进制键，使用当前数据库的 public 主体和事务级排他锁。整批共用当前会话的 `LOCK_TIMEOUT`，负值（无限等待）按 5 秒处理，零或剩余时间耗尽时只尝试立即获取，不改写会话设置。过程返回负数即停止，未获取全部键时调用方必须回滚事务。取消订阅后，回滚可能需等待当前批次返回。
- MySQL、H2、Oracle 和 Kingbase MySQL 模式沿用锁表。未注册原生 Feature 时取低 16 位，通过仓储的 `forUpdate()` 每批最多锁定 500 行。专用锁表须预置整数主键 `id` 为 0 至 65535 的所有行，不能过滤或改写查询结果。缺行会失败。

在自动建表等尚无锁表的阶段，从 schema 取 `ReactiveKeyLock.ID`，仅在原生实现存在时调用 `lock.acquireNative(table, keys)`。传入同一 schema 的待建表元数据即可定位执行器，不会读取该表或降级到行锁。锁与后续操作必须使用同一事务连接。锁等待仍遵循上述各方言的超时规则。

对照建表声明和数据库目录时，使用表或视图的 `catalogName()`。未引用的标识符按方言折叠，显式引用的标识符保留大小写，已从目录读取的实际名称原样返回。

所有写入方须统一键映射和锁协议。原生加锁失败不会切换到锁表。已使用锁表的 openGauss 或 SQL Server 部署须先暂停相关写入，排空旧事务并统一升级后再恢复，混用两种锁无法互斥。

## 事务中的写前读取

业务已按同一资源串行写入时，可用 `ReactiveRepository.requiresLockingRead()` 判断当前事务是否需要锁定读取。检查本身不加锁，也不启动事务。执行器从同一事务连接读取隔离级别并转换为 `TransactionIsolation`。JDBC 明确不支持事务时返回 `NONE`，未识别的厂商级别返回 `UNKNOWN`。

`LockingRead` 分别判断当前读和锁定聚合能力。通过 `addFeature` 注册，按表、Schema、数据库的顺序查找。未注册时仅允许读已提交下的普通读取，不支持锁定聚合。无法保证可见性时明确报错。

| 内置 Schema | 登记锁内可直接读取 | 需要显式锁定读 | 锁定聚合 |
| --- | --- | --- | --- |
| MySQL InnoDB | 读已提交 | 可重复读、可串行化 | 支持 |
| PostgreSQL、openGauss 行存 | 读已提交、等效于读已提交的读未提交 | 无 | 不支持 |
| SQL Server 常规磁盘表 | 读已提交、可重复读、可串行化 | 无 | 支持 `UPDLOCK` |
| 其他或未注册 | 读已提交 | 无 | 不支持 |

表中未列出的隔离级别无法保证锁后可见性，调用 `requiresLockingRead()` 时会明确报错。使用通用 Schema 时，仅选择方言不会启用对应的读取能力。确认存储引擎支持后可显式注册，例如 `schema.addFeature(new MysqlLockingRead())`。

对已存在的行用 `forUpdate().fetchOne()`，对聚合用 `countForUpdate()`。锁定计数会锁定扫描范围，应有合适索引，尤其要避免先锁定空区间再并发插入。普通 `count()` 和 `countLong()` 行为不变。

## 表绑定

查询可通过 `query.bindTables(new QueryTableBindings(tables))` 在服务端显式绑定本次操作的表映射，
JOIN 继续通过 `query.join(...)` 声明。FROM、JOIN、条件、投影和排序共用该映射，不替换共享 schema；
没有绑定时沿用原查找行为。绑定只保留在查询操作和其 clone 中，不进入 `QueryParam.context`，
普通 context 赋值不会安装映射或改变 JOIN。绑定不授权访问、不执行 DDL，调用方负责权限及映射生命周期。

追加查询结构时，可通过 `query.getTableReferences()` 的不可变快照避让 FROM、JOIN 和已有绑定的引用名，
使用 `query.getTableBindings().merge(additional)` 保留已有映射；同名不同映射的合并明确失败。
`bindTables(...)` 仍是显式替换，传 null 仍清除绑定，不修改既有查询参数或共享 schema。

1. 轻SQL,重java.
2. 动态表单: 动态维护表结构,增删改查.
3. 参数驱动动态条件, 前端也能透传动态条件,无SQL注入.
4. 通用条件可拓展, 不再局限`=,>,like...`. `where("userId","user-in-org",orgId)//查询指定机构下用户的数据`
5. 真响应式支持, 封装r2dbc. reactor真香.

# 🌰

```java

DatabaseOperator operator = ...;
//DDL
operator.ddl()
        .createOrAlter("test_table")
        .addColumn().name("id").number(32).primaryKey().comment("ID").commit()
        .addColumn().name("name").varchar(128).comment("名称").commit()
        .commit()
        .sync(); // reactive
     
//Query   
List<Map<String,Object>> dataList= operator.dml().query()
         .select("id")
         .from("test_table")
         .where(dsl->dsl.is("name","张三"))
         .fetch(mapList())
         .sync(); // reactive

```

# 使用

通用 UPDATE-then-INSERT 使用完整复合主键识别记录，主键列不作为普通列赋值；键不完整时只走新增及数据库约束，
不按部分主键更新已有数据。Oracle／SQL Server 的 MERGE 实现遇到复合主键或附加 WHERE 时复用通用路径，
使条件参与实际更新。该路径可能执行存在性查询，SaveResult 按实际新增／更新分别计数。

`upsert.updateIfNewer("revision", "sequence")` 按声明顺序进行字典序比较，仅在传入值较新或相等时更新；
相等允许更正，已有 NULL 排在非空值之前，传入排序值必须非空且对应可更新、实际提供的列。
排序列不能是主键、忽略更新列或函数赋值列。以下分流仅对显式设置排序列的调用生效；
未设置排序列（包括空列表）时仍走原执行路径，保留原NULL选项分流及SaveResult计数口径。
有序请求的排序条件与更新在同一 SQL 中执行，
PostgreSQL、openGauss 的批量冲突更新使用原生 WHERE；Oracle 使用 MERGE 更新分支的 WHERE，
SQL Server 使用 WHEN MATCHED AND，匹配 ON 只判断记录身份。MERGE 仅在现有单主键且无附加 WHERE 的形态使用原生路径，
其他形态复用通用条件更新，不丢失调用方条件。MySQL 及其兼容模式继续使用通用路径，避免条件赋值仍触发 UPDATE 的语义差异。
未声明支持的 provider 同样回到既有逐行更新路径；有序请求按完整主键识别记录，不承诺额外唯一键的原生冲突行为。
无法识别记录主键时拒绝有序回退；显式 `nativeConflict(true)` 与未支持的有序更新组合也明确拒绝，不静默切换冲突目标。
该接口不改变默认 upsert 行为，也不新增并发首次插入的重试或锁策略；冲突仍按原异常报告。

建议配合[hsweb4](https://github.com/hs-web/hsweb-framework/tree/4.0.x)使用.

## 版本分支

`4.2.3` 维护 `4.2.3-SNAPSHOT`，`4.2` 继续开发后续补丁版本。根 POM 和 core、RDB 的父版本需同步更新；模块间依赖使用 `${project.version}`。

自动发布工作流仅监听 `4.2` 和 `4.2.3` 的 push，使用分支 POM 中的版本部署到 Maven 仓库；Pull Request 沿用全量测试工作流。切分维护分支时，应先保留当前版本和对应发布触发，再升级开发分支版本。

## 实体字段类型

带数值参数的类型声明继续经过既有 `convertDataType(type, length, scale)` 扩展点；解析入口在保留未知类型完整声明的同时，不能绕过方言对子类型、长度和精度的映射。通用方言回归覆盖旧扩展分派，提供方负责验证其原生数值支持域。

数值列可通过 `RDBColumnMetadata.setUnconstrainedNumeric(true)` 或 `@ColumnType(jdbcType = JDBCType.NUMERIC, unconstrainedNumeric = true)` 声明不固定精度和小数位，Java 精确小数使用 `BigDecimal`。标准 NUMERIC／DECIMAL 类型及 number 别名只解析类型语义；注解、动态列及表结构反读共用方言注册的 `DataTypeBuilder`，在构造类型时读取列声明并补齐该方言的默认精度，不改写列元数据。PostgreSQL 使用裸 `numeric`／`decimal` 表示无约束，其他方言明确拒绝；不需要 columnDefinition 或专用方言方法。显式自定义类型构造器仍优先，由其负责解释列声明。自动建表／变更支持从固定精度放宽为无约束数值，不自动将无约束列收窄为固定精度。未开启时按固定精度构造；`precision=0` 保持由 ORM 推断的语义，不能代替显式无约束声明。

JSON 文本标量使用既有 `FunctionFragmentBuilder` 扩展点：从列元数据查找 `FunctionFragmentBuilder.createFeatureId(JsonTermType.value)`，以 `opts.path` 指定路径。PostgreSQL、MySQL、Oracle 和 SQL Server 的 schema 注册函数，与各自 JSON 条件算子共用提取器、路径校验和参数绑定；文本 JSON 列无需改变存储类型。可用于标准 SELECT／排序函数及 SELECT、JOIN、COALESCE 的表达式组合；缺少所需函数时明确报告能力缺失。

LIKE 的 `literal` 选项由既有 `LikeTermFragmentBuilder` 处理参数中的字面通配符，使用 `!` 转义并输出对应 ESCAPE 子句；`startWith`／`endWith` 在转义后添加两侧通配符。SQL Server 通过条件构造器处理额外的 `[`，原 LIKE 模式和 reversal 行为保持。显式 NULL 顺序由排序 Feature 解释 `opts.nulls=first/last`：通用实现使用 CASE，PostgreSQL 表注册原生 NULLS 排序实现；方向、函数参数与关联列解析沿用标准排序入口。

可选的 `DerivedQueryFragmentBuilder` Feature 接收纯 SELECT，供调用方继续包裹派生表括号和别名。通过表元数据的 `findFeature(DerivedQueryFragmentBuilder.ID)` 查找，沿表、schema、数据库的既有优先级扩展或覆盖，无需继承 Dialect；未注册时保留原查询。PostgreSQL schema 注册独立实现，使用查询层和 `OFFSET 0` 避免投影合并，兼容不支持 `AS MATERIALIZED` 的版本。调用前应在输入查询内应用来源范围和权限；这是当前派生表位置的优化偏好，不保证物化或多个引用只计算一次，不应应用于依赖外层条件下推的大结果集。

列 codec 可以将值编码为 `NativeSql`：DML 写入器通过 `SqlFragments.encodeValue(column, value)` 编码普通值、保留显式 SQL，再由 `AppendableSqlFragments.addValue(value)` 统一追加表达式及参数或普通占位符。列参与、默认值、方言语法和更新策略由各写入器负责；批量 INSERT 保留行参数数组复用，Oracle 保留 CLOB 空值处理，MERGE 保留显式 SQL 能力限制。PostgreSQL 原生 JSON/JSONB 将 SQL NULL 编码为 `null` 表达式，避免 R2DBC 按 String 绑定空值；其他 JSON 类型保留原有空参数绑定，JSON 文档 `"null"` 仍是非空文本。Java null 在 UPDATE 中仍表示省略，显式清空使用 `NullValue`；原生 upsert 的 COALESCE 保留旧值语义保持不变，不能替代 UPDATE 的显式清空。

逐行 INSERT（`MultiInsertSqlBuilder`）按输入列的原始位置读取行值和函数配置，过滤未知或不可插入列不改变其他列的对应关系。函数片段替代该列的原值，不再执行普通值编码或运行时默认值；普通列继续处理缺少的行值、默认值和显式 SQL。回归验证覆盖过滤列、函数位置及短行与表达式的组合，集中运行 INSERT、UPDATE、结果映射和原生 JSON 用例。

查询操作器按列元数据解码后，通过 `ColumnWrapperContext.getDecodedColumn()` 记录完成解码的列映射；`decode(targetColumn)` 统一判断实体、嵌套实体和 Record 的解码身份，仅跳过同一列映射，目标 DTO 使用不同列映射时仍执行其 codec。无 codec 且结果未变化时直接复用上下文。自定义结果包装器、Map 和查询列事件继续收到查询层解码后的值。直接 SQL executor 不自动补充元数据转换，带映射的包装器仍自行解码。原四参数上下文构造器保留；包装器派生上下文可使用 `DefaultColumnWrapperContext.copyOf(context)` 保留列身份和值，修改派生上下文的行实例后应回传给来源上下文。手工构造时通过第五参数透传 `getDecodedColumn()`。单列 decoder 的直接查询及组合包装行为保持原有规则。

JPA 实体属性从属性描述符、getter 返回类型和 setter 参数类型解析 Java 类型；`Object` 属性保持 `Object`，支持只有 getter 或 setter 的属性。通过 `@ColumnType(type = ...)` 指定且实现 `ValueCodec` 的自定义数据类型可提供默认编解码器，显式 `@JsonCodec` 等编解码注解仍按现有规则优先生效。

`@ColumnType(exactString = true)` 显式要求字符串按大小写、重音及尾空格精确比较，方言负责列级 DDL：PostgreSQL 沿用数据库默认的确定性排序规则，保持与现有列关联时的索引兼容；MySQL 8.0+ 使用 `utf8mb4_0900_bin`，H2 沿用其 VARCHAR 比较。其他方言若未实现则明确拒绝。默认 false 不改变已有列；它是建表 / 迁移元数据，不会在查询中插入 LOWER 或临时 CAST，也不会自动迁移已有列排序规则。

`@JsonCodec(includeNulls = true)` 为当前列保留显式嵌套 null；配置使用当前 codec 的独立 mapper，不修改共享默认配置。默认 false 保持原行为。JSON 编解码与物理列类型独立，可组合标准 LONGVARCHAR。
`@JsonCodec(useBigDecimalForFloats = true)` 将无具体 Java 数字类型的 JSON 小数解码为 BigDecimal，避免高精度正文读回时变成 Double；默认 false 保留原解码行为，可与 includeNulls 组合。

标准列 codec 提供只读配置，供映射检查或描述工具读取实际安装的实例：日期格式/目标类型、数字目标类型、布尔 SQL 类型、枚举类型/属性，以及 JSON 泛型/目标类型/null 与小数选项。数字函数构造器的 `getJavaType()` 为 null；JSON 的 `isCustomMapper()` 标明显式设置的外部 mapper，标准选项派生副本仍继承共享默认配置。这些配置不包含可执行函数、任意 Jackson 模块或共享 mapper 的完整状态，不能替代调用方对可重建范围的判断。

枚举位集合的 `in$any` 判断 `(M & Q) <> 0`，新增 `in$all` 判断 `(M & Q) = Q`（存储集合包含全部查询项），`nin` 使用对应否定。没有 any/all 的原 `in` 仍是 `(M & Q) = M`（存储集合是查询集合的子集）。通用 EnumInFragmentBuilder 同时接受枚举和已编码的 BIGINT mask，不要求业务选项映射到 Java ordinal。
`EnumInFragmentBuilder.of/ofNot` 统一选择数据库实现，包括 H2 的参数化 `BITAND`；调用方无需自行判断方言。

## 无有效更新列的保存

默认 UPDATE-then-INSERT 保存器对只有主键、不可更新列或省略值的输入，使用主键与原有 WHERE 条件查询存在性：匹配则作为已有记录完成保存，计入 `SaveResult.updated`，不发出物理 UPDATE；未匹配则沿用 INSERT 和唯一键冲突行为。Java null 仍表示省略，`NullValue` 仍表示显式清空。同步与响应式执行一致，不改变普通 UPDATE 的空列保护、原生数据库 upsert 或默认回退的并发保证。

## 无参数条件

RDB 查询、更新和删除根据列上实际注册的 `TermFragmentBuilder.supportsNullValue()` 判断是否编译值为 null 的条件。
`isnull`、`notnull`、`empty` 和 `nempty` 可省略值，已有 DSL 调用保持有效。其他操作符默认忽略空值，
例如 `eq` 传 null 仍不会产生 `IS NULL`。自定义操作符可覆写该方法并处理空值。跳过当前比较时仍保留子条件。
外键条件在目标表及其别名下整体编译。忽略父比较时，子条件仍属于目标表。没有有效筛选时省略整个关联条件，更新和删除继续执行无条件保护。

## 查询页码

`QueryParam` 的内部页偏移从 0 开始。省略页码时始终查询首页，`easyorm.page.fist.index` 指定调用方的首页编号。
显式页码通过 `setPageIndex` 或 `doPaging` 换算，`getThinkPageIndex()` 返回调用方页码。

## 已有条件分组

`Conditional.group()` 将已有条件整体分组，随后可继续追加条件。例如
`query.is("a", 1).or("b", 2).group().nest().is("c", 3).end()`
表示 `(a = 1 OR b = 2) AND (c = 3)`。空条件和单个条件不额外增加嵌套层级，
连续分组不会重复包裹；原 `nest()` / `orNest()` 仍只追加新分组。
`NestConditional.group()` 在当前嵌套层提供相同能力，例如
`query.nest().is("a", 1).or("b", 2).group().and("c", 3).end()`
表示 `((a = 1 OR b = 2) AND c = 3)`。仅重组当前层已有子条件，保留外层连接符、
承载条件的字段和值，以及 `end()` 返回的原父级构造器；支持多层嵌套。
内置 core、同步及响应式 Query/Update/Delete 均支持此能力，分组保留字段、分页及更新内容，
兼容只读条件列表。自定义构造器或代理需显式实现或委托 `group()`；默认实现抛出
`UnsupportedOperationException`，不会静默忽略分组。调用新方法的下游须同步使用支持该接口的 core/RDB 版本。

## 同步 CRUD 事件上下文

`hsweb-easy-orm-rdb` 的同步 Update/Delete DSL 携带 Repository 的 repository、columnMapping 等默认上下文。每次同步执行使用独立的 `EventContext`，before 写入的快照可在同次 after/error 中读取，SQL 结果或原异常也进入该上下文。错误通知再次失败时保留原异常，将通知异常附加为 suppressed。复用 DSL 或结果操作器再次执行时不会残留前次快照、结果或错误；未配置异常转换器时保留 JDBC 原异常。

实现入口为 `mapping/defaults/DefaultSyncRepository`、`DefaultSyncDelete`、`DefaultSyncUpdate`、`mapping/events/EventResultOperator` 和 `metadata/TableOrViewMetadata`。保留已发布的同步 DSL 构造签名及已有事件分发入口，新增重载；Reactive 事件链保持现有行为，不在上层树服务补发实体事件。

`SyncCrudEventContextIntegrationTest` 使用 H2 和正式 JDBC 执行器验证普通同步 Update/Delete 的 before/after/error、默认上下文、真实 SQL、监听器失败与调用方写入的事务回滚，以及重复执行隔离。`EventResultOperator` 还供 `DefaultRepository.doInsert` 和 `doSave` 使用，因此同一夹具直接验证单条/批量 insert/save 的真实 SQL、默认 keys 和 before/result/after 上下文。hsweb-framework 的严格树回归另行验收正式实体事件和监听器失败回滚，再重验下游资产维度完整链路。

集中验证入口：`mvn -pl hsweb-easy-orm-rdb -am -Dtest=SyncCrudEventContextIntegrationTest,DefaultSyncRepositoryTest,DefaultReactiveRepositoryTest,DefaultQueryUpdateCoverageTest,DefaultSyncQueryTest -Dsurefire.failIfNoSpecifiedTests=false test`。旧 CRUD 用例验证查询及操作兼容性，新用例验证 Update/Delete/insert/save 的正式事件代理路径；hsweb-framework 的 `SyncTreeCrudRegressionTest`、`ReactiveTreeCrudCoverageTest` 验证 insert/save/delete 的实体事件和事务链路。本修复基于 `4.2`，坐标为 `org.hswebframework:hsweb-easy-orm-rdb:4.2.2-SNAPSHOT`；交付时须先合入并发布可消费的 easy-orm 依赖，再发布 hsweb-framework 及下游 components。修复后的上游 snapshot 尚未正式发布，干净 CI 须先发布或从该上游源码正式构建依赖，不能依赖开发机的本地安装结果。

## 按条件批量更新并返回结果

`ReactiveRepository.updateReturning(candidates, mutation, identity, returning, limit)` 在调用方事务内按范围和顺序更新候选，返回实际写入的行。候选条件和排序由 `QueryParam` 提供。只支持首页，分页时以页大小和 `limit` 的较小值为准。仅使用 `limit` 时可通过 `Query.of().noPaging()` 构造条件。每次订阅独立执行 `select_before`（操作名 `updateReturning`），等待同步与异步过滤完成后才限量。它复用原生条件批量更新或逐行条件更新，不触发实体逐行修改事件。仓储装饰器需按写权限注入条件。直接执行底层 `ConditionalUpdateReturningRequest` 时由调用方提供完整的范围条件。

## 聚合计数

`ReactiveQuery.aggregate(query -> ...)` 用于单结果聚合。回调接收已绑定实体表、应用查询条件的 `QueryOperator`，可返回查询结果或带绑定参数的 `SqlRequest` 以组成子查询。每次订阅独立执行 `select_before` 和异步过滤，操作名为 `aggregate`。实体投影、排序、分页和结果增强不参与聚合。查询显式要求锁定时，沿用表的锁定聚合能力。

内置 `count` 函数默认生成 `count(列)`。查询方可通过 `SelectColumn.option("countRows", true)` 显式请求行数计数；表元数据确认目标列非空时生成 `count(*)`，此时 `countRows` 优先于 `distinct`、`arg` 等选项，其他情况沿用原有生成逻辑。调用方需确保关联查询不会将目标列扩展为 NULL。自定义 `count` 函数仍按其自身实现处理该选项；旧版本不识别 `countRows` 时继续按原有选项生成 SQL。实际性能取决于索引和执行计划。

## 响应式实体执行扩展

通过实体表元数据的 `addFeature(...)` 可按表注册以下可选 SPI，未注册的表保留已有 CRUD 行为及 before 事件触发时机：

- `ReactiveQueryResultTransformer` 在普通实体 `fetch` / `fetchOne` 的异步查询准备完成后变换结果流。每次订阅隔离查询参数和准备状态，`select_before` 监听器通过 `MappingContextKeys.reactiveQueryResultContext` 取得同次执行上下文，并可使用 `reactiveResultHolder.before(...)` 等待异步准备。该私有上下文的 `queryParam.sorts` 按原顺序包含参数排序和 DSL `orderBy(...)` 排序，保留函数、指定值及选项；准备阶段可统一校验、消费或改写，原查询不受影响。准备结果存入上下文的 `attributes`，供结果变换使用。`count` / `countLong` 参与准备但不变换聚合值；`fetchOne` 仍只消费一行且不应用列表分页偏移。
- `ReactiveCrudExecutionInterceptor` 在 INSERT/SAVE 的重复主键合并及 UPDATE/DELETE 的 SQL 构造前提供原始输入、修改值快照和执行条件。`proceed` 是保留正常 SQL 与生命周期事件的延迟调用，最多调用一次；拦截器可组合本地事务。UPDATE 的 `context.omitColumns(...)` 从物理更新中移除已消费的虚拟属性，不修改调用方实体；`context.executeVirtualUpdate(mutation)` 让仅虚拟字段的更新复用同一 prepare/before/after 事件链，等待 mutation 返回真实匹配行数，并避免主表 SQL。原生和虚拟 continuation 每次执行只能订阅其中一个一次，外层 UPDATE 重新订阅会创建新的执行上下文。启用拦截器的 UPDATE 事件通过 `MappingContextKeys.submittedValues` 保留移除虚拟字段前的只读提交值快照，`instance` 继续提供原实体引用。INSERT/UPDATE/DELETE 返回 `Integer`，SAVE 返回 `SaveResult`；集合输入是原始有序批次的只读快照，元素仍为调用方对象引用。

实现应组合并返回 Mono/Flux，保留订阅者 Reactor Context、权限条件、取消和错误，不自行 `subscribe()`。需要在同连接执行附加 SQL 的结果变换器可通过 `getBatchSize(context)` 返回正值，框架按段完整消费并释放当前 SQL Result 后再调用变换器，避免流式结果背压阻塞同事务后续查询。分段保留原排序并追加主键作为稳定顺序，保持调用方分页范围；每次订阅只准备一次，每段变换使用同一上下文。多段读取的可见性遵循当前事务隔离级别。默认返回 0 保持原单 SQL 和变换行为。聚合、自定义 SQL 和缺少实体标识的投影需使用独立的显式处理入口。CRUD SPI 不自动启动事务或补充权限，原始集合的批量边界也不代表上游 Publisher 自动流式分批；这些策略由注册方实现。

`save(Publisher)` 的输入流保留调用方 Context；Repository 的日志等 Context 扩展只应用于内部拦截器及原生持久化链，保留调用方已有的其他 key，拦截器也可在此基础上继续扩展。

接口位于 `hsweb-easy-orm-rdb` 的 `mapping` 包。`ReactiveQueryResultContext` 和 `ReactiveCrudExecutionContext` 均通过 `attributes` 保存单次执行状态；不要将请求状态保存在共享 Feature 实例中。

`ReactiveRepository.isResultCacheable()` 声明完整实体结果能否跨订阅进入仅按实体身份索引的共享缓存，默认 true。默认仓库委托已注册的 `ReactiveQueryResultTransformer.isResultCacheable()`，未注册时保留 true。转换器默认 false；仅当转换不依赖订阅者上下文，且其依赖数据更新能由既有缓存失效机制覆盖时，才可显式返回 true。缓存命中会跳过查询准备和转换；施加订阅者权限的仓库装饰器仍应返回 false，不能因目标仓库可缓存而放行。上层缓存服务负责缓存策略，不识别业务类型；该声明不控制数据库缓存或调用方显式划分范围的缓存。`GenericReactiveCacheSupportCrudServiceTest` 在下游 framework 验证纯转换的缓存命中、写后失效和上下文转换绕过缓存。

## 关联条件的查询构建上下文

`TermFragmentBuilder`、`ForeignKeyTermFragmentBuilder` 的查询参数重载提供本次 `QueryOperatorParameter`，供关联子查询沿用 `STRICT_TERM_KEY` 和显式表映射。参数归外层查询所有，扩展不得修改；子查询使用自己的 FROM、别名和条件，不复制父查询的 WHERE/JOIN。原三参数实现仍通过默认重载调用，普通扩展无需改造；需要构建子条件的扩展应接入参数重载并复用 `QueryTermsFragmentBuilder`。严格模式只按调用方现有设置生效，不自动为所有旧查询开启，也不替代数据授权。

标准条件遍历按节点复制 `Term` 及其选项、子条件列表，扩展可在本轮编译节点上归一化或消费嵌套条件，不改写调用方原节点。子节点逐层处理，值保持原引用，不递归复制整份查询或业务对象；`Term.clone()` 仍保留原深复制语义。`SimpleTermsFragmentBuilder.createByTable` 等单条件工具继续消费调用方提供的编译节点，不额外复制以免改变外层遍历语义。`QueryOperatorParameter` 继续归调用方所有，扩展不得通过它改写父查询。

核心查询参数转换为SQL构建上下文时使用 `QueryParam.copyContext()`：保留 `isStrictTerm()` 已解析的优先级，兼容旧Context键覆盖，同时复制Context映射而不复制值对象。默认非严格且无Context时仍返回null；`getContext()` 和原参数的字段声明不变。

## MySQL 原生批量冲突更新

`operator.dml().upsert(table).nativeConflict(true)` 显式请求 MySQL 的多行 `INSERT ... ON DUPLICATE KEY UPDATE`。默认 `false` 保留额外唯一索引场景下的保守回退。MySQL 会响应任一唯一键冲突，因此仅在所有唯一键冲突都应更新同一业务记录时启用；此选项不提供 PostgreSQL 式的冲突目标选择。显式原生模式不支持 UPDATE WHERE 条件，存在条件时直接报错。更新列、主键保留及传入 null 时的已有处理语义保持不变。
