/*
 *
 *
 * Gestione Utenti
 *
 *
 */

drop table if exists users cascade;
create table users (
  id serial primary key,
  email text not null unique,
  password text not null,
  level integer not null default 3,
  registered boolean not null default false
);

drop table if exists inviteds cascade;
create table inviteds (
  id serial primary key,
  email text not null unique,
  level integer not null default 3,
  invitation-code text);
  
/*
 * 
 * Procedure Gestione Utenti
 *
 */

create extension if not exists pgcrypto;

create or replace function make_user (address text, password text, level integer)
  returns integer
  language sql
  as $$
   insert into users (email, password, level, registered) values (address,
         crypt(password, gen_salt('bf')), level, true)
     returning id;
  $$;

create or replace function make_invited (address text, level integer, code text)
  returns integer
  language sql
  as $$
   insert into users (email, level, registered, invitation_code, password)
          values (address, level, false, code, crypt(gen_salt('bf'), gen_salt('bf')))
     returning id;
  $$;

create or replace function check_user (address text, given_pass tex)
  returns integer
  language sql
  as $$
   select id
   from users
   where email = address
     and password = crypt(given_pass, password);
  $$;

create or replace function chg_passwd (address text, old_pass text, new_pass text)
  returns integer
  language plpgsql
  as $$
   declare uid integer;
   begin
     select id into uid
     from users
     where email = address
       and password = crypt(old_pass, password);
     if (uid is not null) then
       update users
         set password = crypt(new_pass, password)
       where email = address;
     end if;
     return uid;
   end;
  $$;

create or replace function simple_chg_passwd (user_id integer, new_pass text)
  returns integer
  language plpgsql
  as $$
    begin
      update users
        set password = crypt(new_pass, password)
      where id = user_id;
      return user_id;
   end;
  $$;


select make_user('renzo.orsini@gmail.com', 'addomani', 1);

/*
 *
 *
 * Gestione Vocabolari
 *
 *
 */

drop table if exists vocabularies cascade;
create table vocabularies
  (id serial primary key,
   root integer,
   owned_by integer not null references user on delete cascade;
   name text not null unique);

drop table if exists descriptors cascade;
create table descriptors
  (id serial primary key,
   vocabulary integer not null references vocabularies on delete cascade,
   value text not null,
   unique (vocabulary, value));

alter table vocabularies
  add foreign key (root) references descriptors on delete set null on update set null;

drop table if exists subs cascade;
create table subs
  (idsup integer not null references descriptors on delete cascade on update cascade,
   idsub integer not null references descriptors on delete cascade on update cascade,
   primary key(idsub));

drop table if exists conts cascade;
create table conts
  (idcont integer not null references descriptors on delete cascade on update cascade,
   idin integer not null references descriptors on delete cascade on update cascade,
   primary key(idcont, idin));

drop materialized view if exists rec_subs cascade;
create materialized view rec_subs (idsup, idsub)
as with recursive sub_des (i1, i2) as (
	select idsup, idsub from subs
     union
	select sd.i1, s.idsub
	from sub_des sd join subs s on sd.i2 = s.idsup)
  select i1, i2 from sub_des
with no data;

drop index if exists idx_sup cascade;
create index on rec_subs (idsup);

drop index if exists idx_sub cascade;
create index on rec_subs (idsub);

drop materialized view if exists conts_subs cascade;
create materialized view conts_subs (idcont, idin)
as select c.idcont, c.idin from conts c
     union 
   select s.idsub, c.idin
   from conts c join rec_subs s on c.idcont = s.idsup
with no data;

drop materialized view if exists conts_subs2 cascade;
create materialized view conts_subs2 (idcont, idin)
as select c.idcont, c.idin
   from conts_subs c
     union
   select c.idcont, s.idsub as idin
   from conts_subs c
        join rec_subs s on c.idin = s.idsup
with no data;

drop index if exists idx_cont cascade;
create index on conts_subs2 (idcont);

drop index if exists idx_in cascade;
create index on conts_subs2 (idin);

create or replace function refresh_views ()
  returns integer
  language plpgsql
  as $$
  begin
    refresh materialized view rec_subs;
    refresh materialized view conts_subs;
    refresh materialized view conts_subs2;
    return 1;
  end;
  $$;

/*
 * 
 * Procedure Gestione Vocabolari
 *
 */

create or replace function make_vocabulary (vocabulary_name text, root_name text,
                                            owner integer)
  returns integer
  language plpgsql
  as $$
  declare vocid integer;
  	  desid integer;
  begin
    insert into vocabularies (name, owned_by) values (vocabulary_name, owner)
    returning id into vocid;
    insert into descriptors (vocabulary, value)
    values(vocid, root_name)
    returning id into desid;
    update vocabularies
    set root = desid
    where id = vocid;
    return vocid;
  end;
  $$;

create or replace function is_vocabulary (n text) returns boolean
  language plpgsql stable as $$
 begin
   perform 1 from vocabularies where name = n;
   return found;
 end;
$$;

create or replace function check_vocabulary (vocabulary_name text, vocabulary_id integer)
  returns integer
  language plpgsql
  as $$
  declare vid integer; rid integer; rname text;
    select root into rid from vocabularies where id = vocabulary_id;
    select value into rname from descriptors where id = rid;
    -- rules: 1. each descriptor has at most one superdescriptor
    -- this is true because of the key in the subs is idsub
    -- 2. each descriptor, except the root, has at least one container and can
    -- be traced up to the root
    -- 3. no containment loops are allowed
    return 1;
 end;
$$;

create or replace function copy_vocabulary (vocabulary_name text, vocabulary_id integer)
  returns integer
  language plpgsql
  as $$
  declare vid integer; rid integer; rname text;
  begin
    select root into rid from vocabularies where id = vocabulary_id;
    select value into rname from descriptors where id = rid;
    select make_vocabulary(vocabulary_name, rname) into vid;
    insert into descriptors (vocabulary, value)
      select vid, value
      from descriptors
      where vocabulary = vocabulary_id and id <> rid;
    create temporary table tempcorr as
	select old.id as oldid, new.id as newid
	from descriptors old
	     join descriptors new on old.value = new.value and old.vocabulary = vocabulary_id
	                             and new.vocabulary = vid;
    insert into subs (idsup, idsub)
       select corr1.newid, corr2.newid
         from subs oldsubs join tempcorr corr1 on oldsubs.idsup = corr1.oldid
       	      	      	   join tempcorr corr2 on oldsubs.idsub = corr2.oldid;
    insert into conts (idcont, idin)
       select corr1.newid, corr2.newid
         from conts oldconts join tempcorr corr1 on oldconts.idcont = corr1.oldid
       	      	      	     join tempcorr corr2 on oldconts.idin = corr2.oldid;
   drop table tempcorr;
   return vid;
  end;
  $$;
  
create or replace function get_vocabulary (vocabulary_name text)
  returns integer
  language sql
  as $$
    select id from vocabularies where name = vocabulary_name;
  $$;

create or replace function delete_vocabulary (vocabulary_to_delete integer)
  returns integer
  language sql
  as $$ /*
    update vocabularies set root = null where id = vocabulary_to_delete;
    delete from descriptors where vocabulary = vocabulary_to_delete; */
    delete from vocabularies where id = vocabulary_to_delete returning 1;
  $$;

create or replace function make_descriptor (vocabulary_id integer, descriptor text)
  returns integer
  language sql
  as $$
    insert into descriptors (vocabulary, value)
      values (vocabulary_id, descriptor)
      returning id;
  $$;

create or replace function make_descriptor (vocabulary_id integer, descriptor text, sup integer, cont integer)
  returns integer
  language plpgsql
  as $$
    declare did integer;
    begin
      select id into did from descriptors
        where value = descriptor and vocabulary = vocabulary_id;
      if (did is not null) then
        raise exception 'descriptor % already present', descriptor;
      end if;
      select make_descriptor (vocabulary_id, descriptor) into did;
      if (sup is not null) then
        insert into subs (idsup, idsub) values (sup, did);
      end if;
      if (cont is not null) then
        insert into conts (idcont, idin) values (cont, did);
      end if;
      return did;
    end;
  $$;

create or replace function is_descriptor (vocabulary_id integer, n text) returns boolean
  language plpgsql stable as $$
 begin
   perform 1 from descriptors where value = n and vocabulary = vocabulary_id;
   return found;
 end;
$$;

create or replace function is_description (base_id integer, n text) returns boolean
  language plpgsql stable as $$
 begin
   perform 1 from descriptions where name = n and base = base_id;
   return found;
 end;
$$;

create or replace function get_descriptor (vocabulary_id integer, descriptor text)
  returns integer
  language plpgsql
  as $$
    declare did integer;
    begin
      select id into did from descriptors
        where value = descriptor and vocabulary = vocabulary_id;
      if (did is null) then
        select make_descriptor(vocabulary_id, descriptor) into did;
      end if;
      return did;
    end;
  $$;

create or replace function descriptor_to_id (vocabulary_id integer, descriptor text)
  returns integer
  language plpgsql
  as $$
    declare did integer;
    begin
      select id into did from descriptors
        where value = descriptor and vocabulary = vocabulary_id;
      return did;
    end;
  $$;

create or replace function make_sub_descriptor (vocabulary_id integer, descriptor text, sup integer)
  returns integer
  language plpgsql
  as $$
    declare did integer;
    begin
      select id into did from descriptors
        where value = descriptor and vocabulary = vocabulary_id;
      if (did is not null) then
        raise exception 'descriptor % already present', descriptor;
      end if;
      select make_descriptor (vocabulary_id, descriptor) into did;
      insert into subs (idsup, idsub) values (sup, did);
      return did;
    end;
  $$;

create or replace function make_sub_descriptor_e (vocabulary_id integer, descriptor text, sup text)
  returns integer
  language plpgsql
  as $$
    declare supid integer;
    declare subid integer;
    begin
      select get_descriptor (vocabulary_id, sup) into supid;
      select get_descriptor (vocabulary_id, descriptor) into subid;
      insert into subs (idsup, idsub) values (supid, subid)
      on conflict do nothing;
      return subid;
    end;
  $$;

create or replace function make_in_descriptor (vocabulary_id integer, descriptor text, cont integer)
  returns integer
  language plpgsql
  as $$
    declare did integer;
    begin
      select id into did from descriptors
        where value = descriptor and vocabulary = vocabulary_id;
      if (did is not null) then
        raise exception 'descriptor % already present', descriptor;
      end if;
      select make_descriptor (vocabulary_id, descriptor) into did;
      insert into conts (idcont, idin) values (cont, did);
      return did;
    end;
  $$;

create or replace function make_in_descriptor_e (vocabulary_id integer, descriptor text, cont text)
  returns integer
  language plpgsql
  as $$
    declare contid integer;
    declare inid integer;
    begin
      select get_descriptor (vocabulary_id, cont) into contid;
      select get_descriptor (vocabulary_id, descriptor) into inid;
      insert into conts (idcont, idin) values (contid, inid)
      on conflict do nothing;
      return inid;
    end;
  $$;

create or replace function already_sub (vocabulary_id integer, descriptor text)
  returns integer
  language plpgsql
  as $$
    declare did integer;
    	    did2 integer;
    begin
      select id into did
      from descriptors
      where vocabulary = vocabulary_id and value = descriptor;
      if (did is null) then
        return null;
      else
         select idsup into did2 from subs where idsub = did;
         return did2;
      end if;
    end;
  $$;

create or replace function already_in (vocabulary_id integer, descriptor text)
  returns integer
  language plpgsql
  as $$
    declare did integer;
    	    did2 integer;
    begin
      select id into did
      from descriptors
      where vocabulary = vocabulary_id and value = descriptor;
      if (did is null) then
        return null;
      else
         select idcont into did2 from conts where idin = did;
         return did2;
      end if;
    end;
  $$;

create or replace function delete_descriptors (vocabulary_id integer)
  returns integer
  language plpgsql
  as $$
    declare rid integer;
            res integer;
    begin
      select root into rid from vocabularies where id = vocabulary_id;
      select count(*) into res from descriptors
      where vocabulary = vocabulary_id;
      delete from descriptors
      where vocabulary = vocabulary_id and id <> rid;
      return (res - 1);
    end;
  $$;

create or replace function is_rec_sub (d1 integer, d2 integer)
  returns boolean
  language plpgsql stable
  as $$
  begin
    perform 1 from rec_subs where idsup = d1 and idsub = d2;
    return found;
  end;
$$;

create or replace function is_rec_cont (d1 integer, d2 integer, uncertain boolean)
  returns integer
  language plpgsql stable
  as $$
  declare num integer;
  begin
    if (uncertain) then
     with supandsubs as (
	 select r.idsub as idall
	 from rec_subs r 
	 where r.idsup = d1 
	 union select d1)
     select count(*) into num
	 from supandsubs s join conts_subs2 c on s.idall = c.idcont
	 where c.idin = d2;
    else
      select count(*) into num from conts_subs2 where idcont = d1 and idin = d2;
    end if;
    return num;
  end;
$$;

/* Things associated to descriptions */


drop table if exists artifacts cascade;
create table artifacts
 (id serial primary key,
  name text unique,
  description text,
  reference text,
  inside integer references artifacts on delete cascade);

create or replace function make_artifact (art_name text, art_desc text, ref text, ins integer)
  returns integer
  language plpgsql
  as $$
  declare artifact_id integer;
  begin
    insert into artifacts (name, description, reference, inside) values (art_name, art_desc, ref, ins)
    returning id into artifact_id;
    return artifact_id;
  end;
  $$;

create or replace function is_artifact (n text) returns boolean
  language plpgsql stable as $$
 begin
   perform 1 from artifacts where name = n;
   return found;
 end;
$$;

create or replace function get_artifact (artifact_name text)
  returns integer
  language sql
  as $$
    select id from artifacts where name = artifact_name;
  $$;

create or replace function get_artifact_family (artifact_name text)
  returns table (id integer, name text, description text, reference text, level integer)
  language sql
  as $$
    with recursive arts(id, name, description, reference, level) AS (
      select id, name, description, reference, 0
      from artifacts
      where name = artifact_name
        union
      select a.id, a.name, a.description, a.reference, level+1
      from arts s join artifacts a on a.inside = s.id)
    select id, name, description, reference, level
    from arts;
  $$;

create or replace function delete_artifact (artifact_to_delete integer)
  returns integer
  language sql
  as $$
    delete from artifacts where id = artifact_to_delete returning 1;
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

create or replace function get_lo_family (lo_name text)
  returns table (id integer, name text, description text, reference text, level integer)
  language sql
  as $$
    with recursive logs(id, name, description, reference, level) AS (
      select id, name, description, reference, 0
      from logical_objects
      where name = lo_name
        union
      select a.id, a.name, a.description, a.reference, level+1
      from logs s join logical_objects a on a.inside = s.id)
    select id, name, description, reference, level
    from logs;
  $$;

create or replace function delete_lo (lo_to_delete integer)
  returns integer
  language sql
  as $$
    delete from logical_objects where id = lo_to_delete returning 1;
  $$;

drop table if exists files cascade;
create table files
 (id serial primary key,
  name text not null unique,
  description text,
  reference text);

create or replace function make_file (fname text, fdesc text, ref text)
  returns integer
  language plpgsql
  as $$
  declare file_id integer;
  begin
    insert into files (name, description, reference) values (fname, fdesc, ref)
    returning id into file_id;
    return file_id;
  end;
  $$;

create or replace function is_file (n text) returns boolean
  language plpgsql stable as $$
 begin
   perform 1 from files where name = n;
   return found;
 end;
$$;

create or replace function get_file_path (file_name text)
  returns text
  language sql
  as $$
    select reference from files where name = file_name;
  $$;

create or replace function delete_file (file_to_delete integer)
  returns integer
  language sql
  as $$
    delete from files where id = file_to_delete returning 1;
  $$;


drop table if exists artifacts_logical_objects cascade;
create table artifacts_logical_objects
 (artifact_id integer not null references artifacts,
  logical_object_id integer not null references logical_objects,
  primary key (artifact_id, logical_object_id));

drop table if exists logical_objects_files cascade;
create table logical_objects_files
 (logical_object_id integer not null references logical_objects,
  file_id integer not null references files,
  primary key (logical_object_id, file_id));

/* 
 *
 *
 * Gestione Basi Descrittive
 *
 *
 */

drop table if exists bases cascade;
create table bases
 (id serial primary key,
  vocabulary integer not null references vocabularies on delete cascade,
  name text not null unique,
  documents text not null,
  description text,
  prefix text,
  kind integer not null default 1,
  owned_by integer not null references users on delete cascade);

drop table if exists default_base cascade;
create table default_base
 (id integer default 1,
  default_base_id integer default null);
insert into default_base (id) values (1);

drop table if exists descriptions cascade;
create table descriptions
  (id serial primary key,
   base integer not null references bases on delete cascade,
   logical_object integer references logical_objects on delete set default on update set default,
   des_root integer,
   note text,
   unique(base, document));

drop table if exists description_elements cascade;
create table description_elements
  (id serial primary key,
   description integer not null references descriptions on delete cascade,
   descriptor integer not null references descriptors on delete no cascade,
   code integer,
   uncertain boolean DEFAULT null,
   part text); -- parte dell'immagine o del testo associato al descrittore

alter table descriptions
  add foreign key (des_root) references description_elements on delete set null on update set null;

drop table if exists contained cascade;
create table contained
  (iddescelcontext integer not null references description_elements on delete cascade,
   iddescelin integer not null references description_elements on delete cascade,
   ord integer not null);

drop table if exists collaborations cascade;
create table collaborations
  (user integer not null references users on delete cascade,
   base integer not null references bases on delete cascade,
   level integer not null default 4,
   primary key (user, base));

drop table if exists ddlinks cascade;
create table ddlink
  (dpiece integer not null references dpieces on delete cascade,
   description integer not null references descriptions on delete cascade,
   primary key (dpiece, description));

/*
 * 
 * Procedure Gestione Basi Descrittive
 *
 */

create or replace function make_base (vocabulary_id integer, name text, prefix text, description text, owner integer)
  returns integer
  language plpgsql as $$
  declare bid integer;
  begin
    insert into bases(vocabulary, name, prefix, description, owned_by)
           values (vocabulary_id, name, prefix, description, owner)
    returning id into bid;
    return bid;
  end
  $$;
  
create or replace function make_description (base_id integer, nam text)
  returns integer
  language plpgsql as $$
  declare did integer;
  begin
    insert into descriptions(base, name) values (base_id, nam)
    returning id into did;
    return did;
  end
  $$;
  
create or replace function is_document (base_id integer, doc_id text) returns boolean
  language plpgsql stable as $$
 begin
   perform 1 from descriptions where base = base_id and document = doc_id;
   return found;
 end;
$$;

create or replace function make_root_des_element (description_id integer, descriptor_id integer,
                               cod integer, part text, unc boolean)
  returns integer
  language plpgsql as $$
  declare deid integer;
  begin
    insert into description_elements(description, descriptor, code, part, uncertain)
                values (description_id, descriptor_id, cod, part, unc)
    returning id into deid;
    update descriptions set des_root = deid where id = description_id;
    return deid;
  end
  $$;

create or replace function make_cont_des_element (description_id integer, descriptor_id integer, 
                               cod integer, part text, unc boolean, cont_id integer, ord integer)
  returns integer
  language plpgsql as $$
  declare deid integer;
  begin
    insert into description_elements(description, descriptor, code, part, uncertain)
                values (description_id, descriptor_id, cod, part, unc)
    returning id into deid;
    insert into contained (iddescelcontext, iddescelin, ord) values (cont_id, deid, ord);
    return deid;
  end
  $$;
  
create or replace function is_base (n text) returns boolean
  language plpgsql stable as $$
 begin
   perform 1 from bases where name = n;
   return found;
 end;
$$;
