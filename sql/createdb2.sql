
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
  description text);

drop table if exists descriptions cascade;
create table descriptions
  (id serial primary key,
   base integer not null references bases on delete cascade,
   name text not null,
   des_root integer,
   note text,
   unique(base, name));

drop table if exists description_elements cascade;
create table description_elements
  (id serial primary key,
   description integer not null references descriptions on delete cascade,
   descriptor integer not null references descriptors on delete cascade,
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

/*
 * 
 * Procedure Gestione Basi Descrittive
 *
 */

/* The function make_base has been moved in createdb4.sql */
  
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
  
create or replace function is_description (base_id integer, n text) returns boolean
  language plpgsql stable as $$
 begin
   perform 1 from descriptions where name = n and base = base_id;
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
