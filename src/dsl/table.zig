//! Comptime typed table descriptors with collision-free columns.
//!
//! Everything is comptime-known borrowed names; no heap, no deinit.
//! Misuse is a compile error.

const std = @import("std");
const Column = @import("column.zig").Column;

/// Native all-columns marker, parameterized by source scope: the table name
/// (or alias) qualifier plus the source columns descriptor. `User.all()`
/// carries `"users"`; `u.all()` on an aliased table carries the alias.
/// Query builders expand a foreign scope's marker into that side's explicit
/// qualified column references (native `ColumnRef`s, never SQL text), while
/// a marker naming the builder's own scope keeps the mapped star. Bare
/// `.all` in scoped lists stays the root star (see `query_builder`).
/// Only produced by the synthesized `all()` call; a schema field named
/// `all` is a `Column`, never this struct.
pub fn AllProjection(comptime qualifier: []const u8, comptime Cols: type) type {
    return struct {
        /// Table name (or alias) this marker projects.
        pub const qualifierName = qualifier;
        /// Source columns descriptor, for scope-aware expansion.
        pub const Columns = Cols;
        pub const isAllProjection = true;
    };
}

/// True for any `AllProjection(qualifier, Columns)` marker instantiation.
pub fn isAllProjectionType(comptime T: type) bool {
    if (@typeInfo(T) != .@"struct") return false;
    return @hasDecl(T, "isAllProjection") and T.isAllProjection;
}

/// True for a synthesized `all` operation function pointer: `*const fn ()`
/// returning an `AllProjection` marker. Each table (or alias) value carries
/// its own instantiation, so the marker always knows its source scope.
pub fn isAllOpFn(comptime T: type) bool {
    const info = @typeInfo(T);
    if (info != .pointer or info.pointer.size != .one) return false;
    const fnInfo = @typeInfo(info.pointer.child);
    if (fnInfo != .@"fn") return false;
    if (fnInfo.@"fn".param_types.len != 0) return false;
    const Ret = fnInfo.@"fn".return_type orelse return false;
    return isAllProjectionType(Ret);
}

/// Build the per-value `all` operation returning a scope-carrying marker.
/// `qualifier` is the table name (or alias); `Cols` is that value's columns
/// descriptor type. The marker value itself is empty — all identity lives
/// in its type, so `query_builder` can expand it at comptime.
fn allOpFor(comptime qualifier: []const u8, comptime Cols: type) *const fn () AllProjection(qualifier, Cols) {
    return &struct {
        fn f() AllProjection(qualifier, Cols) {
            return .{};
        }
    }.f;
}

/// Number of synthesized metadata fields prepended to every table struct.
pub const metaCount = 5;

/// True when `T` is a `Column(...)` descriptor struct (has `isDslColumn`).
pub fn isColumnField(comptime T: type) bool {
    if (@typeInfo(T) != .@"struct") return false;
    return @hasDecl(T, "isDslColumn") and T.isDslColumn;
}

fn RowHolder(comptime R: type) type {
    return struct {
        pub const value: type = R;
    };
}

fn OptHolder(comptime o: anytype) type {
    return struct {
        pub const value = o;
    };
}

/// Define a typed table from a row struct (`struct { id: i64, ... }`).
/// Zig field names default to identical SQL names. Returns a table *value*.
pub fn table(comptime name: []const u8, comptime spec: anytype) TablePublic(name, spec, .{}) {
    return tableWith(name, spec, .{});
}

/// Table type for `table()`/`tableWith()`: metadata fields plus one `Column`
/// per schema field, plus a synthesized `all` operation (returning a
/// scope-carrying `AllProjection` marker) unless the schema
/// declares its own `all` column (collision rule).
pub fn TablePublic(comptime name: []const u8, comptime spec: anytype, comptime opts: anytype) type {
    if (@TypeOf(spec) == type) {
        return switch (@typeInfo(spec)) {
            .@"struct" => |info| TableTypeFor(name, spec, opts, info.field_names, info.field_types, null),
            else => @compileError("sqlite.table row must be a struct"),
        };
    }
    return DescribedTypeFor(name, spec, opts);
}

/// Define a typed table with options (e.g. strict/without-rowid flags).
/// `spec` is either a row struct or a descriptor struct of `column()` values.
pub fn tableWith(comptime name: []const u8, comptime spec: anytype, comptime opts: anytype) TablePublic(name, spec, opts) {
    if (@TypeOf(spec) == type) {
        return switch (@typeInfo(spec)) {
            .@"struct" => |info| buildTable(name, spec, opts, info.field_names, info.field_types, null),
            else => @compileError("sqlite.table row must be a struct"),
        };
    }
    return buildDescribed(name, spec, opts);
}

fn sqlNameFor(comptime zigName: []const u8, comptime mappings: anytype) []const u8 {
    if (mappings) |fields| {
        inline for (fields) |f| {
            if (f[0].len == zigName.len and comptimeStringEq(f[0], zigName)) return f[1];
        }
    }
    return zigName;
}

fn comptimeStringEq(comptime a: []const u8, comptime b: []const u8) bool {
    if (a.len != b.len) return false;
    for (a, b) |x, y| if (x != y) return false;
    return true;
}

fn TableTypeFor(
    comptime name: []const u8,
    comptime Row: type,
    comptime opts: anytype,
    comptime fieldNames: []const []const u8,
    comptime fieldTypes: []const type,
    comptime mappings: anytype,
) type {
    const N = fieldNames.len;
    const hasUserAll = @hasField(Row, "all");
    const Total = N + metaCount + (if (hasUserAll) 0 else 1);
    comptime var names: [Total][:0]const u8 = undefined;
    comptime var types: [Total]type = undefined;
    names[0] = "tableName";
    names[1] = "columnNames";
    names[2] = "rowType";
    names[3] = "tableOptions";
    names[4] = "tableAlias";
    types[0] = []const u8;
    types[1] = [N][]const u8;
    types[2] = RowHolder(Row);
    types[3] = OptHolder(opts);
    types[4] = []const u8;
    comptime var colNames: [N][:0]const u8 = undefined;
    comptime var colTypes: [N]type = undefined;
    inline for (fieldNames, fieldTypes, 0..) |fieldName, FieldType, i| {
        const buf = fieldName ++ [_]u8{0};
        names[metaCount + i] = buf[0..fieldName.len :0];
        types[metaCount + i] = Column(name, sqlNameFor(fieldName, mappings), FieldType);
        colNames[i] = names[metaCount + i];
        colTypes[i] = types[metaCount + i];
    }
    if (!hasUserAll) {
        names[metaCount + N] = "all";
        const ColsOnly = @Struct(.auto, null, &colNames, &colTypes, &@splat(.{}));
        types[metaCount + N] = *const fn () AllProjection(name, ColsOnly);
    }
    return @Struct(.auto, null, &names, &types, &@splat(.{}));
}

fn DescribedTypeFor(comptime tname: []const u8, comptime spec: anytype, comptime opts: anytype) type {
    const fieldNames = @typeInfo(@TypeOf(spec)).@"struct".field_names;
    const N = fieldNames.len;
    const hasUserAll = @hasField(@TypeOf(spec), "all");
    const Total = N + metaCount + (if (hasUserAll) 0 else 1);
    comptime var names: [Total][:0]const u8 = undefined;
    comptime var types: [Total]type = undefined;
    comptime var ftypes: [N]type = undefined;
    names[0] = "tableName";
    names[1] = "columnNames";
    names[2] = "rowType";
    names[3] = "tableOptions";
    names[4] = "tableAlias";
    types[0] = []const u8;
    types[1] = [N][]const u8;
    types[3] = OptHolder(opts);
    types[4] = []const u8;
    comptime var colNames: [N][:0]const u8 = undefined;
    comptime var colTypes: [N]type = undefined;
    inline for (fieldNames, 0..) |fieldName, i| {
        const VT = @TypeOf(@field(spec, fieldName));
        const zbuf = fieldName ++ [_]u8{0};
        names[metaCount + i] = zbuf[0..fieldName.len :0];
        types[metaCount + i] = Column(tname, VT.dslName, VT.fieldType);
        ftypes[i] = VT.fieldType;
        colNames[i] = names[metaCount + i];
        colTypes[i] = types[metaCount + i];
    }
    if (!hasUserAll) {
        names[metaCount + N] = "all";
        const ColsOnly = @Struct(.auto, null, &colNames, &colTypes, &@splat(.{}));
        types[metaCount + N] = *const fn () AllProjection(tname, ColsOnly);
    }
    comptime var fnames: [N][:0]const u8 = undefined;
    inline for (0..N) |i| {
        fnames[i] = names[metaCount + i];
    }
    const Row = @Struct(.auto, null, &fnames, &ftypes, &@splat(.{}));
    types[2] = RowHolder(Row);
    return @Struct(.auto, null, &names, &types, &@splat(.{}));
}

fn buildTable(
    comptime name: []const u8,
    comptime Row: type,
    comptime opts: anytype,
    comptime fieldNames: []const []const u8,
    comptime fieldTypes: []const type,
    comptime mappings: anytype,
) TableTypeFor(name, Row, opts, fieldNames, fieldTypes, mappings) {
    const N = fieldNames.len;
    const T = TableTypeFor(name, Row, opts, fieldNames, fieldTypes, mappings);
    var sqls: [N][]const u8 = undefined;
    inline for (fieldNames, 0..) |fieldName, i| {
        sqls[i] = sqlNameFor(fieldName, mappings);
    }
    var v: T = undefined;
    v.tableName = name;
    v.columnNames = sqls;
    v.rowType = .{};
    v.tableOptions = .{};
    v.tableAlias = "";
    const info = @typeInfo(T).@"struct";
    inline for (info.field_names, info.field_types) |fieldName, FieldType| {
        if (comptime isColumnField(FieldType)) {
            @field(v, fieldName) = .{};
        } else if (comptime isAllOpFn(FieldType)) {
            @field(v, fieldName) = allOpForType(FieldType);
        }
    }
    return v;
}

fn buildDescribed(comptime tname: []const u8, comptime spec: anytype, comptime opts: anytype) DescribedTypeFor(tname, spec, opts) {
    const T = DescribedTypeFor(tname, spec, opts);
    const fieldNames = @typeInfo(@TypeOf(spec)).@"struct".field_names;
    const N = fieldNames.len;
    var sqls: [N][]const u8 = undefined;
    inline for (fieldNames, 0..) |fieldName, i| {
        sqls[i] = @TypeOf(@field(spec, fieldName)).dslName;
    }
    var v: T = undefined;
    v.tableName = tname;
    v.columnNames = sqls;
    v.rowType = .{};
    v.tableOptions = .{};
    v.tableAlias = "";
    const info = @typeInfo(T).@"struct";
    inline for (info.field_names, info.field_types) |fieldName, FieldType| {
        if (comptime isColumnField(FieldType)) {
            @field(v, fieldName) = .{};
        } else if (comptime isAllOpFn(FieldType)) {
            @field(v, fieldName) = allOpForType(FieldType);
        }
    }
    return v;
}

/// True when `T` is a table *value* type (has all metadata + `all` fields).
pub fn isTableValue(comptime T: type) bool {
    if (@typeInfo(T) != .@"struct") return false;
    return @hasField(T, "tableName") and @hasField(T, "columnNames") and
        @hasField(T, "rowType") and @hasField(T, "tableOptions") and @hasField(T, "all") and
        @hasField(T, "tableAlias");
}

fn isMetaFieldName(comptime name: []const u8) bool {
    return comptimeStringEq(name, "tableName") or comptimeStringEq(name, "columnNames") or
        comptimeStringEq(name, "rowType") or comptimeStringEq(name, "tableOptions") or
        comptimeStringEq(name, "tableAlias");
}

/// Rebind a table value's columns to `aliasName` (for self-joins), keeping
/// field types and SQL names. `tableName` is preserved; `tableAlias` becomes
/// the alias. Comptime alias slice must outlive the result.
/// This free function (not a `User.as("u")` method) is the alias API by
/// necessity: table values are comptime-generated `@Struct` types, which
/// cannot carry methods, and an `as` field could not type its return on the
/// alias value. Never mutates the schema: the original value keeps its
/// identity, and only the rebound copy qualifies with the alias.
pub fn AliasedType(comptime T: type, comptime aliasName: []const u8) type {
    if (!isTableValue(T)) @compileError("aliased() takes a sqlite.table(...) value");
    if (aliasName.len == 0) @compileError("alias must not be empty");
    const info = @typeInfo(T).@"struct";
    comptime var types: [info.field_names.len]type = undefined;
    inline for (info.field_names, info.field_types, 0..) |fieldName, FieldType, i| {
        if (isMetaFieldName(fieldName)) {
            types[i] = FieldType;
        } else if (comptime isAllOpFn(FieldType)) {
            // The alias carries its own all-columns operation. Column fields
            // sit between the metadata prefix and the trailing `all` operation
            // (the same layout `columnsTypeOfValue` assumes); bundle the
            // rebound columns so `u.all()` expands to the alias's references.
            const n = @max(i, metaCount);
            const ColsOnly = @Struct(.auto, null, info.field_names[metaCount..n], types[metaCount..n], &@splat(.{}));
            types[i] = *const fn () AllProjection(aliasName, ColsOnly);
        } else {
            types[i] = Column(aliasName, FieldType.dslName, FieldType.fieldType);
        }
    }
    return @Struct(.auto, null, info.field_names, &types, &@splat(.{}));
}

/// Build the `all` operation value matching a specialized `all` field type
/// exactly. The marker value is empty; all identity lives in its type, so
/// `query_builder` can expand it into that scope's qualified references.
fn allOpForType(comptime Fn: type) Fn {
    const Child = @typeInfo(Fn).pointer.child;
    const fnInfo = @typeInfo(Child);
    if (fnInfo != .@"fn") @compileError("all operation field must be a function pointer");
    const Ret = fnInfo.@"fn".return_type orelse @compileError("all operation must return an AllProjection marker");
    return &struct {
        fn f() Ret {
            return .{};
        }
    }.f;
}

/// Build the aliased table value described by `AliasedType`.
pub fn aliased(tbl: anytype, comptime aliasName: []const u8) AliasedType(@TypeOf(tbl), aliasName) {
    const T = @TypeOf(tbl);
    const A = AliasedType(T, aliasName);
    const aInfo = @typeInfo(A).@"struct";
    var v: A = undefined;
    inline for (aInfo.field_names, aInfo.field_types, @typeInfo(T).@"struct".field_names) |aFieldName, aFieldType, tFieldName| {
        if (comptime isMetaFieldName(aFieldName)) {
            if (comptime comptimeStringEq(aFieldName, "tableAlias")) {
                @field(v, aFieldName) = aliasName;
            } else {
                @field(v, aFieldName) = @field(tbl, tFieldName);
            }
        } else if (comptime isAllOpFn(aFieldType)) {
            @field(v, aFieldName) = allOpForType(aFieldType);
        } else {
            // Column fields rebound to the alias; default-constructed values.
            @field(v, aFieldName) = .{};
        }
    }
    return v;
}

/// Borrowed SQL table name of a table value.
pub fn tableNameOfValue(source: anytype) []const u8 {
    return source.tableName;
}

/// Row struct type carried by a table value type.
pub fn rowTypeOfValue(comptime T: type) type {
    return @typeInfo(T).@"struct".field_types[2].value;
}

/// Options-holder type carried by a table value type.
pub fn tableOptionsField(comptime T: type) type {
    return @typeInfo(T).@"struct".field_types[3];
}

fn hasTrailingAllOp(comptime T: type) bool {
    const info = @typeInfo(T).@"struct";
    if (info.field_names.len <= metaCount) return false;
    const lastName = info.field_names[info.field_names.len - 1];
    const LastType = info.field_types[info.field_names.len - 1];
    return comptimeStringEq(lastName, "all") and isAllOpFn(LastType);
}

/// Columns-only struct type of a table value (metadata + trailing `all` op
/// stripped). Used by `query_builder` to map result columns positionally.
pub fn columnsTypeOfValue(comptime T: type) type {
    const info = @typeInfo(T).@"struct";
    const len = info.field_names.len - @intFromBool(hasTrailingAllOp(T));
    return @Struct(.auto, null, info.field_names[metaCount..len], info.field_types[metaCount..len], &@splat(.{}));
}

/// Number of column fields in a table value type (excludes metadata/`all`).
pub fn columnCount(comptime T: type) usize {
    const len = @typeInfo(T).@"struct".field_names.len;
    return len - metaCount - @intFromBool(hasTrailingAllOp(T));
}

test "typed table exposes columns directly" {
    const User = table("users", struct { id: i64, name: []const u8 });
    try std.testing.expectEqualStrings("users", User.tableName);
    try std.testing.expectEqualStrings("id", @TypeOf(User.id).name);
    try std.testing.expectEqualStrings("name", @TypeOf(User.name).name);
    try std.testing.expectEqualStrings("users", @TypeOf(User.id).table);
    try std.testing.expect(@TypeOf(User.id).fieldType == i64);
    try std.testing.expect(isTableValue(@TypeOf(User)));
    try std.testing.expectEqualStrings("users", tableNameOfValue(User));
    try std.testing.expectEqualStrings("id", User.columnNames[0]);
}

test "columns keep table identity across tables" {
    const User = table("t_users", struct { id: i64, name: []const u8 });
    const Order = table("t_orders", struct { id: i64, user_id: i64 });
    try std.testing.expectEqualStrings("t_users", @TypeOf(User.id).table);
    try std.testing.expectEqualStrings("t_orders", @TypeOf(Order.id).table);
    try std.testing.expect(@TypeOf(User.id).fieldType == i64);
}

test "descriptors map zig names onto sql names" {
    const col = @import("column.zig").column;
    const User = table("users", .{
        .firstName = col("first_name", []const u8),
        .ageYears = col("age_years", i64),
    });
    try std.testing.expectEqualStrings("first_name", @TypeOf(User.firstName).name);
    try std.testing.expect(@TypeOf(User.ageYears).fieldType == i64);
}

test "aliased tables rebind columns without losing types" {
    const User = table("users", struct { id: i64, name: []const u8 });
    const u = aliased(User, "u");
    try std.testing.expect(isTableValue(@TypeOf(u)));
    try std.testing.expectEqualStrings("users", u.tableName);
    try std.testing.expectEqualStrings("u", u.tableAlias);
    try std.testing.expectEqualStrings("u", @TypeOf(u.id).table);
    try std.testing.expectEqualStrings("id", @TypeOf(u.id).name);
    try std.testing.expect(@TypeOf(u.id).fieldType == i64);
    try std.testing.expectEqualStrings("name", @TypeOf(u.name).name);
}

test "all() builds the all-columns operation on collision-free tables" {
    const User = table("users", struct { id: i64, name: []const u8 });
    const proj = User.all();
    try std.testing.expect(isAllProjectionType(@TypeOf(proj)));
    try std.testing.expectEqualStrings("users", @TypeOf(proj).qualifierName);
    try std.testing.expect(isTableValue(@TypeOf(User)));
    try std.testing.expectEqual(@as(usize, 2), columnCount(@TypeOf(User)));
    // The alias keeps a working all-columns operation bound to the alias.
    const u = aliased(User, "u");
    try std.testing.expect(isAllProjectionType(@TypeOf(u.all())));
    try std.testing.expectEqualStrings("u", @TypeOf(u.all()).qualifierName);
    // The marker's columns describe the source scope for expansion.
    inline for (@typeInfo(@TypeOf(u.all()).Columns).@"struct".field_types) |FieldType| {
        try std.testing.expectEqualStrings("u", FieldType.table);
    }
    inline for (@typeInfo(@TypeOf(proj).Columns).@"struct".field_types) |FieldType| {
        try std.testing.expectEqualStrings("users", FieldType.table);
    }
}

test "columns named like dsl operations stay plain fields" {
    const WeirdRow = struct {
        id: i64,
        all: []const u8,
        count: i64,
        len: i64,
        select: []const u8,
        where: []const u8,
        join: []const u8,
        limit: i64,
        offset: i64,
        orderBy: []const u8,
        groupBy: []const u8,
        having: i64,
        insert: []const u8,
        update: []const u8,
        delete: []const u8,
        returning: []const u8,
    };
    const Weird = table("weird", WeirdRow);
    try std.testing.expect(isTableValue(@TypeOf(Weird)));
    // Every DSL-looking name is a real typed column descriptor here,
    // including `all`: no operation field shadows user schema.
    try std.testing.expectEqualStrings("all", @TypeOf(Weird.all).name);
    try std.testing.expect(@TypeOf(Weird.all).fieldType == []const u8);
    try std.testing.expectEqualStrings("count", @TypeOf(Weird.count).name);
    try std.testing.expect(@TypeOf(Weird.count).fieldType == i64);
    try std.testing.expectEqualStrings("len", @TypeOf(Weird.len).name);
    try std.testing.expectEqualStrings("select", @TypeOf(Weird.select).name);
    try std.testing.expectEqualStrings("where", @TypeOf(Weird.where).name);
    try std.testing.expectEqualStrings("join", @TypeOf(Weird.join).name);
    try std.testing.expectEqualStrings("limit", @TypeOf(Weird.limit).name);
    try std.testing.expectEqualStrings("offset", @TypeOf(Weird.offset).name);
    try std.testing.expectEqualStrings("orderBy", @TypeOf(Weird.orderBy).name);
    try std.testing.expectEqualStrings("groupBy", @TypeOf(Weird.groupBy).name);
    try std.testing.expectEqualStrings("having", @TypeOf(Weird.having).name);
    try std.testing.expectEqualStrings("insert", @TypeOf(Weird.insert).name);
    try std.testing.expectEqualStrings("update", @TypeOf(Weird.update).name);
    try std.testing.expectEqualStrings("delete", @TypeOf(Weird.delete).name);
    try std.testing.expectEqualStrings("returning", @TypeOf(Weird.returning).name);
    try std.testing.expectEqual(@as(usize, 16), columnCount(@TypeOf(Weird)));
    try std.testing.expectEqualStrings("weird", @TypeOf(Weird.limit).table);
    // Column expression methods still work on them: operations are methods
    // on the column value, so there is nothing to collide with.
    const pred = Weird.where.eq("x");
    try std.testing.expectEqualStrings("where", pred.column.name);
    try std.testing.expect(pred.operator == .equal);
    const ord = Weird.limit.desc();
    try std.testing.expect(ord.descending);
    try std.testing.expectEqualStrings("limit", ord.column.name);
    const total = Weird.count.sum();
    try std.testing.expectEqualStrings("SUM", total.function);
    // Aliases rebind even colliding columns without losing their identity.
    const w = aliased(Weird, "w");
    try std.testing.expect(isTableValue(@TypeOf(w)));
    try std.testing.expectEqualStrings("w", @TypeOf(w.all).table);
    try std.testing.expectEqualStrings("all", @TypeOf(w.all).name);
    try std.testing.expectEqualStrings("where", @TypeOf(w.where).name);
}

test "column order is declaration order and all() stays last" {
    const User = table("users", struct { c: i64, a: []const u8, b: f64 });
    // columnNames (and hence native projection order for selectAll) follows
    // declaration order, not alphabetical order.
    try std.testing.expectEqualStrings("c", User.columnNames[0]);
    try std.testing.expectEqualStrings("a", User.columnNames[1]);
    try std.testing.expectEqualStrings("b", User.columnNames[2]);
    try std.testing.expectEqual(@as(usize, 3), columnCount(@TypeOf(User)));
    // AllColumns marker is distinct from any column value, including a column
    // literally named `all` on another table.
    try std.testing.expect(isAllProjectionType(@TypeOf(User.all())));
    const Weird = table("weird", struct { all: []const u8, id: i64 });
    try std.testing.expect(@TypeOf(Weird.all).fieldType == []const u8);
    try std.testing.expectEqualStrings("all", Weird.columnNames[0]);
    try std.testing.expectEqualStrings("id", Weird.columnNames[1]);
}
