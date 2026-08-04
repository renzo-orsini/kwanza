alter table vocabularies alter column owned_by set not null;

drop function make_vocabulary;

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

alter function make_vocabulary owner to icon;

In locale:
alter table bases add column owned_by integer not null references users on delete cascade default 1;

alter table bases alter column owned_by drop default;

Sul server:
alter table bases add column owned_by integer references users on delete cascade default 1;

alter table bases alter column owned_by drop default;

-- poi sul server:

alter table base alter column owned_by set not null;

alter table bases drop column kind;

alter table descriptions drop column document;

alter table descriptions add column note text;

drop table if exists documents cascade;
create table documents
 (id serial primary key,
  name text not null unique);

drop table if exists dpieces cascade;
create table dpieces
 (id serial primary key,
  document integer references documents on delete cascade,
  external_name text,
  stored boolean not null default false,
  file_path text,
  linked boolean not null default false,
  link text,
  type text);

drop table if exists ddlinks cascade;
create table ddlink
  (dpiece integer not null references dpieces on delete cascade,
   description integer not null references descriptions on delete cascade,
   primary key (dpiece, description));

drop function make_base;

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
  
alter function make_base owner to icon;

alter table users
    alter column password drop not null;
alter table users
    add column invitation_code text;

drop function make_user;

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

ALTER TABLE IF EXISTS public.description_elements DROP CONSTRAINT IF EXISTS description_elements_descriptor_fkey;

ALTER TABLE IF EXISTS public.description_elements
    ADD CONSTRAINT description_elements_descriptor_fkey FOREIGN KEY (descriptor)
    REFERENCES public.descriptors (id) MATCH SIMPLE
    ON UPDATE NO ACTION
    ON DELETE CASCADE;
CREATE INDEX IF NOT EXISTS fki_description_elements_descriptor_fkey
    ON public.description_elements(descriptor);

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

alter function chg_passwd owner to icon;

/* no */
/* da cancellare sul server */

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

alter function chg_passwd owner to icon;
/* */

