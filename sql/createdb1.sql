
/*
 *
 *
 * Gestione Vocabolari
 *
 *
 */

/* The function make_base has been moved in createdb4.sql */

/* A vocabulary has id, root descriptor (fk), name */
drop table if exists vocabularies cascade;
create table vocabularies
  (id serial primary key,
   root integer,
   name text not null unique);

/* A descriptors has id, vocabulary in which it exists (fk) value (name)*/
drop table if exists descriptors cascade;
create table descriptors
  (id serial primary key,
   vocabulary integer not null references vocabularies on delete cascade,
   value text not null,
   unique (vocabulary, value));

alter table vocabularies
  add foreign key (root) references descriptors on delete set null on update set null;

/* Subs (A, B) = A Superdescriptor of B 
   A descriptor can have multiple subdescriptors; each descriptor can have only one superdescriptor; */
drop table if exists subs cascade;
create table subs
  (idsup integer not null references descriptors on delete cascade on update cascade,
   idsub integer not null references descriptors on delete cascade on update cascade,
   primary key(idsub));

/* Conts (A, B) = A containts B 
   A descriptor can contain multiple descriptors and can be contained in other descriptors */
drop table if exists conts cascade;
create table conts
  (idcont integer not null references descriptors on delete cascade on update cascade,
   idin integer not null references descriptors on delete cascade on update cascade,
   primary key(idcont, idin));

/* Rec_Subs (A, B) = A is superdescriptor (at any level) of B
   Transitive closure of Subs(A, B) */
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

/* Conts_subs (B, C) = Cont(A, C), Rec_Subs(A, B) */
drop materialized view if exists conts_subs cascade;
create materialized view conts_subs (idcont, idin)
as select c.idcont, c.idin from conts c
     union 
   select s.idsub, c.idin
   from conts c
        join rec_subs s on c.idcont = s.idsup
with no data;

/* Conts_Subs2(A, C) = Conts_Subs(A, B), Rec_Subs(B, C) */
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

/* refresh all the materialized views */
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

/* n is a vocabulary */
create or replace function is_vocabulary (n text) returns boolean
  language plpgsql stable as $$
 begin
   perform 1 from vocabularies where name = n;
   return found;
 end;
$$;

/* check if a vocabulary respects all the rules */
create or replace function check_vocabulary (vocabulary_name text, vocabulary_id integer)
  returns integer
  language plpgsql
  as $$
  declare vid integer; rid integer; rname text;
  begin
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

/* clone a vocabulary */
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

create or replace function is_descriptorv (vocabulary_id integer, n text) returns boolean
  language plpgsql stable as $$
 begin
   perform 1 from descriptors where value like n and vocabulary = vocabulary_id;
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

