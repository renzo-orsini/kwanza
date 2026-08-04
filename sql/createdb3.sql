/*
 *
 * Artifacts: things associated to descriptions
 *
 */


drop table if exists artifacts cascade;
create table artifacts
 (id serial primary key,
  name text unique,
  base integer not null references bases on delete cascade,
  description text,
  reference text,
  search_description tsvector,
  base_desc integer references descriptions);

/* alter table artifacts add column search_description tsvector;
update artifacts set search_description = to_tsvector(description); */

CREATE INDEX artifacts_search_vector_idx ON artifacts USING gin(search_description);

create or replace function make_artifact (art_name text, art_desc text, ref text, base_id integer, cont_id integer)
  returns integer
  language plpgsql
  as $$
  declare artifact_id integer;
          bdesc_id integer;
  begin
    select id into bdesc_id from descriptions where name = art_name;
    insert into artifacts (name, description, reference, base, base_desc, contained_in, search_description)
           values (art_name, art_desc, ref, base_id, bdesc_id, cont_id, to_tsvector('english', art_desc))
    returning id into artifact_id;
    return artifact_id;
  end;
  $$;

create or replace function is_artifact (n text, base_id integer) returns boolean
  language plpgsql stable as $$
 begin
   perform 1 from artifacts where name = n and base = base_id;
   return found;
 end;
$$;

create or replace function get_artifact (artifact_name text, base_id integer)
  returns integer
  language sql
  as $$
    select id from artifacts where name = artifact_name and base = base_id
  $$;

-- create or replace function get_artifact_family (artifact_name text)
--   returns table (id integer, name text, description text, reference text, level integer)
--   language sql
--   as $$
--     with recursive arts(id, name, description, reference, level) AS (
--       select id, name, description, reference, 0
--       from artifacts
--       where name = artifact_name
--         union
--       select a.id, a.name, a.description, a.reference, level+1
--       from arts s join artifacts a on a.inside = s.id)
--     select id, name, description, reference, level
--     from arts;
--   $$;

create or replace function delete_artifact (artifact_to_delete integer, base_id integer)
  returns integer
  language sql
  as $$
    delete from artifacts
    where id = artifact_to_delete and base = base_id
    returning 1;
  $$;

drop table if exists logical_objects cascade;
create table logical_objects
 (id serial primary key,
  name text unique,
  description text,
  reference text,
  inside integer references logical_objects);

create or replace function make_logical_object (lo_name text, lo_desc text, ref text, ins integer)
  returns integer
  language plpgsql
  as $$
  declare logical_object_id integer;
  begin
    insert into logical_objects (name, description, reference, inside) values (lo_name, lo_desc, ref, ins)
    returning id into logical_object_id;
    return logical_object_id;
  end;
  $$;

create or replace function is_logical_object (n text) returns boolean
  language plpgsql stable as $$
 begin
   perform 1 from logical_objects where name = n;
   return found;
 end;
$$;

create or replace function get_logical_object (lo_name text)
  returns integer
  language sql
  as $$
    select id from logical_objects where name = lo_name;
  $$;

create or replace function delete_artifact (artifact_to_delete integer, base_id integer)
  returns integer
  language sql
  as $$
    delete from artifacts where id = artifact_to_delete and base = base_id returning 1;
  $$;

drop table if exists files cascade;
create table files
 (id serial primary key,
  name text not null unique,
  path text not null,
  type text not null,
  description text,
  base integer not null references bases on delete cascade);

create or replace function make_file (fname text, fdesc text, fpath text, ftype text, base_id integer)
  returns integer
  language plpgsql
  as $$
  declare file_id integer;
  begin
    insert into files (name, description, path, type, base) values (fname, fdesc, fpath, ftype, base_id)
    returning id into file_id;
    return file_id;
  end;
  $$;

create or replace function is_file (n text, base_id integer) returns boolean
  language plpgsql stable as $$
 begin
   perform 1 from files where name = n and base = base_id;
   return found;
 end;
$$;

create or replace function get_file_path (file_name text, base_id integer)
  returns text
  language sql
  as $$
    select path from files where name = file_name and base = base_id;
  $$;

create or replace function delete_file (file_to_delete integer, base_id integer)
  returns integer
  language sql
  as $$
    delete from files where id = file_to_delete and base = base_id returning 1;
  $$;

create or replace function delete_file_with_name (file_to_delete text, base_id integer)
  returns integer
  language sql
  as $$
    delete from files where name = file_to_delete and base = base_id returning 1;
  $$;

create or replace function delete_orphaned_files (base_id integer)
  returns integer
  language sql
  as $$
      delete from files
      where id in (select id from files except select file_id from artifact_files)
        and base = base_id
      returning 1;
  $$;

drop table if exists artifacts_artifacts cascade;
create table artifacts_artifacts
 (artifact1_id integer not null references artifacts on delete cascade,
  artifact2_id integer not null references artifacts on delete cascade,
  kind integer not null,
  primary key (artifact1_id, artifact2_id));

drop table if exists artifact_files cascade;
create table artifact_files
 (artifact_id integer not null references artifacts on delete cascade,
  file_id integer not null references files on delete cascade,
  primary key (artifact_id, file_id));

