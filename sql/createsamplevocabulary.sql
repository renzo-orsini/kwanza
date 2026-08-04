
select make_vocabulary('voc1', 'documento');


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
