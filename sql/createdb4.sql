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
  invitation_code text,
  registered boolean not null default false
);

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

create or replace function make_user (address text, level integer, code text)
  returns integer
  language sql
  as $$
   insert into users (email, level, registered, invitation_code, password)
          values (address, level, false, code, crypt(gen_salt('bf'), gen_salt('bf')))
     returning id;
  $$;

create or replace function check_user (address text, given_pass text)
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

drop table if exists collaborations cascade;
create table collaborations
  (user_id integer not null references users on delete cascade,
   base_id integer not null references bases on delete cascade,
   level integer not null default 4,
   primary key (user_id, base_id));

/*
 *
 *
 *  Users own vocabularies and bases
 *
 *
 */

alter table vocabularies
add column owned_by integer not null references users on delete cascade;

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

alter table bases
add column owned_by integer not null references users on delete cascade;

create or replace function make_base (vocabulary_id integer, name text, description text, owner integer)
  returns integer
  language plpgsql as $$
  declare bid integer;
  begin
    insert into bases(vocabulary, name, description, owned_by)
           values (vocabulary_id, name, description, owner)
    returning id into bid;
    return bid;
  end
  $$;
  
