;;;; queries.lisp

(in-package #:mcimages2)

(declaim (optimize (speed 0) (space 0) (safety 3) (debug 3) (compilation-speed 0)))

(defun descriptor-to-id (voc-id des)
  (let ((id (caar (my-query "select descriptor_to_id ($1, $2)" voc-id des))))
    (when (not (eq id :null))
      id)))

(defun descriptor-value-from-id (des-id)
  (let ((val (caar (my-query "select value from descriptors where id = $1" des-id))))
    (when (not (eq val :null))
      val)))

(defun filter-descriptors (voc-id input-data)
  (setf input-data (format nil "%~a%" input-data))
  (my-query " select d0.id, d0.value
                from descriptors d0
                where d0.vocabulary = $1 and d0.value like $2
                order by d0.value"
	    voc-id input-data))

(defun get-obj-names (base-id)
  (my-query " select name from artifacts where base = $1" base-id))

(defun get-desc-names (base-id)
  (my-query " select name from descriptions where base = $1" base-id))

(defun get-file-names (base-id)
  (my-query "select name, type from files where base = $1" base-id))

(defun get-file-names-for-object (base-id obj-name)
  (my-query "select f.name from artifacts a join artifact_files af
                                on a.id = af.artifact_id
                                join files f on f.id = af.file_id
                                where a.base = $1 and a.name = $2" base-id obj-name))

(defun get-file-data (base-id file-name)
  (my-query "select name, type, path from files where base = $1 and name = $2" base-id file-name))

(defun get-descriptor-data-from-id (des-id)
  (car (my-query "select d0.value, ds0.id, ds0.value, 
                         array_agg(ds1.id), array_agg(ds1.value), array_agg(dc0.id), array_agg(dc0.value),
                         array_agg(dc1.id), array_agg(dc1.value)
                   from descriptors d0 
	                left join subs s0 on s0.idsub = d0.id        
                        left join descriptors ds0 on ds0.id = s0.idsup
                        left join subs s1 on s1.idsup = d0.id
                        left join descriptors ds1 on ds1.id = s1.idsub
                        left join conts c0 on c0.idcont = d0.id
                        left join descriptors dc0 on dc0.id = c0.idin
                        left join conts c1 on c1.idin = d0.id
                        left join descriptors dc1 on dc1.id = c1.idcont
                   where d0.id = $1
                 group by d0.value, ds0.id, ds0.value"
		 des-id)))

(defun get-descriptor-data-from-id-full (des-id)
  (car (my-query "select d0.value, ds0.id, ds0.value, 
                         array_agg(ds1.id), array_agg(ds1.value), array_agg(dc0.id), array_agg(dc0.value),
                         array_agg(dc1.id), array_agg(dc1.value)
                   from descriptors d0 
	                left join rec_subs s0 on s0.idsub = d0.id        
                        left join descriptors ds0 on ds0.id = s0.idsup
                        left join rec_subs s1 on s1.idsup = d0.id
                        left join descriptors ds1 on ds1.id = s1.idsub
                        left join conts_subs2 c0 on c0.idcont = d0.id
                        left join descriptors dc0 on dc0.id = c0.idin
                        left join conts_subs2 c1 on c1.idin = d0.id
                        left join descriptors dc1 on dc1.id = c1.idcont
                   where d0.id = $1
                 group by d0.value, ds0.id, ds0.value"
		 des-id)))

(defun co (lx)
  (loop for (x) in lx collect (list :val x)))

(defun is-descriptor (voc-id des)
  (caar (my-query "select is_descriptor($1, $2)" voc-id des)))

(defun is-descriptorv (voc-id des)
  (if (find #\* des)
      (caar (my-query "select is_descriptorv($1, $2)" voc-id (substitute #\% #\* des)))
      (caar (my-query "select is_descriptor($1, $2)" voc-id des))))

(defun get-descriptor-data-from-id-new (des-id)
  (let ((supers
	  (co (my-query "with recursive super (supervalue, superid) as (
               select value, id
                 from descriptors
                where id = $1
             union
               select d.value, d.id
                 from super d1 join subs s on s.idsub = d1.superid
                               join descriptors d on d.id = s.idsup)
           select supervalue from super where superid<>$1" des-id)))
	(direct-subs
	  (co (my-query "select value
	               from subs s join descriptors d on s.idsub = d.id
                      where s.idsup = $1" des-id)))
	(all-subs
	  (co (my-query "select value
	               from rec_subs s join descriptors d on s.idsub = d.id
                      where s.idsup = $1" des-id)))
	(direct-conts
	  (co (my-query "select value
                       from conts c join descriptors d on c.idcont = d.id
                      where c.idin = $1" des-id)))
	(all-conts
	  (co (my-query "select value
                       from conts_subs2 cs join descriptors d on cs.idcont = d.id
                      where cs.idin = $1" des-id)))
	(direct-ins 
	  (co (my-query "select value
                       from conts c join descriptors d on c.idin = d.id
                      where c.idcont = $1" des-id)))
	(all-ins
	  (co (my-query "select value
                       from conts_subs2 cs join descriptors d on cs.idin = d.id
                      where cs.idcont = $1" des-id))))
    (values supers
	    direct-subs (set-difference all-subs direct-subs :test #'string= :key #'cadr)
	    direct-conts (set-difference all-conts direct-conts :test #'string= :key #'cadr)
	    direct-ins   (set-difference all-ins direct-ins :test #'string= :key #'cadr))))

(defun over-specified-descriptors (voc-id)
  "Se cont(x,y) e z > y e conts_subs2 (x, z), allora si può cancellare cont(x, y)
   Se cont(x,y) e z > x e conts_subs2 (z, y), allora si può cancellare cont(x, y)
   Quindi, dato cont(x,y) si trova z, super di x se esiste, si vede se cont_sub2 (z, y) e si cancella cont(x,y)
                      poi si trova z, super di y se esiste, si vede se cont_sub2 (x, z) e si cancella cont(x,y)"
  (my-query "select d1.value, d2.value, d3.value, d4.value
               from conts c join descriptors d1 on d1.id = c.idcont
                            join descriptors d2 on d2.id = c.idin
                            join subs s1 on s1.idsub = c.idcont
                            join conts_subs2 cs on s1.idsup = cs.idcont and cs.idin = c.idin
	                    join descriptors d3 on d3.id = cs.idcont
	                    join descriptors d4 on d4.id = cs.idin
                    where d1.vocabulary = $1
             union
             select d1.value, d2.value, d3.value, d4.value
               from conts c join descriptors d1 on d1.id = c.idcont
                            join descriptors d2 on d2.id = c.idin
                            join subs s1 on s1.idsub = c.idin
                            join conts_subs2 cs on c.idcont = cs.idcont and cs.idin = s1.idsup
 	                    join descriptors d3 on d3.id = cs.idcont
	                    join descriptors d4 on d4.id = cs.idin
                   where d1.vocabulary = $1" voc-id))                    

(defun remove-over (voc-id)
  (my-query "with toremove as
               (select c.idcont, c.idin
                  from conts c join subs s1 on s1.idsub = c.idcont
                               join conts_subs2 cs on s1.idsup = cs.idcont and cs.idin = c.idin
	                       join descriptors d1 on d1.id = c.idcont
                 where d1.vocabulary = $1
                      union
               select c.idcont, c.idin
                 from conts c join subs s1 on s1.idsub = c.idin
                              join conts_subs2 cs on c.idcont = cs.idcont and cs.idin = s1.idsup
	                      join descriptors d1 on d1.id = c.idcont
                where d1.vocabulary = $1)
            delete from conts c
             using toremove
             where c.idcont = toremove.idcont and c.idin = toremove.idin" voc-id))                   
 
(defun voc-id-of-base (base-id)
  (caar (my-query "select vocabulary from bases where id = $1" base-id)))

(defun name-of-base (base-id)
  (caar (my-query "select name from bases where id = $1" base-id)))

(defun voc-name-of-base (base-id)
  (caar (my-query "select v.name from bases b join vocabularies v on v.id = b.vocabulary where b.id = $1" base-id)))

(defun root-id-of-voc (voc-id)
  (caar (my-query "select root from vocabularies v where v.id = $1" voc-id)))

(defun make-description (base-id doc)
  (caar (my-query "select make_description($1, $2)" base-id doc)))

(defun make-artifact (base-id doc obj-desc obj-link cont-id)
  (caar (my-query "select make_artifact ($1, $2, $3, $4, $5)"
		  doc obj-desc obj-link base-id cont-id)))

(defun is-artifact (name base-id)
  (caar (my-query "select is_artifact ($1, $2)" name base-id)))

(defun get-artifact-id (name base-id)
  (caar (my-query "select id from artifacts where name = $1 and base = $2" name base-id)))

(defun get-artifact-name-from-id (art-id)
  (caar (my-query "select name from artifacts where id = $1" art-id)))

(defun get-artifact-contained-in (art-id)
  (my-query "select name from artifacts where contained_in = $1" art-id))

(defun get-artifact-container-id (art-id)
  (caar (my-query "select contained_in from artifacts where id = $1" art-id)))

(defun get-artifact-data (base-id art-id)
  (let ((res
	  (car (my-query "select name, description, reference, ''
                          from artifacts where base = $1 and name = $2" base-id art-id))))
    (when (and res (not (equal (car (last res)) "")))
      (rplaca (last res) (caar (my-query "select name from artifacts where base = $1 and id = $2" base-id
					 (car (last res))))))
    res))

(defun empty-container-id (art-id)
  (my-query "update artifacts set contained_in = NULL where id = $1" art-id))

(defun set-container-id (art-id cont-id)
  (my-query "update artifacts set contained_in = $2 where id = $1" art-id cont-id))

(defun replace-artifact-desc (art-id new-desc)
  (my-query "update artifacts set description = $1 where id = $2" new-desc art-id))

(defun replace-artifact-reference (art-id new-code)
  (my-query "update artifacts set reference = $1 where id = $2" new-code art-id))

(defun remove-artifact (obj-id)
  (my-query "delete from artifacts where id = $1" obj-id))

(defun objects-contained-in (obj-id)
  (my-query "select name from artifacts where contained_in = $1" obj-id))

(defun make-file (fname fpath ftype base-id)
  (caar (my-query "select make_file ($1, $2, $3, $4, $5)"
		  fname "" (namestring fpath) ftype base-id)))

(defun get-all-filenames-for-obj-name (name base-id)
  (my-query "select files.id, files.name, files.path, files.type
             from artifact_files
                  join artifacts on artifacts.id = artifact_id
                  join files on files.id = file_id 
             where artifacts.name = $1 and artifacts.base = $2" name base-id))

(defun get-all-filenames (base-id)
  (my-query "select files.id, files.name as name, files.path, files.type, array_agg(artifacts.name)
             from artifact_files
                  join artifacts on artifacts.id = artifact_id
                  join files on files.id = file_id
             where files.base = $1
             group by files.id, files.name, files.path, files.type
                union
            select files.id, files.name as name, files.path, files.type, NULL
             from files
            where files.base = $1
              and not exists (select 1 from artifact_files af
                              where af.file_id = files.id)
            order by name" base-id))

(defun artifact-names-to-id (names base-id)
  (let ((query (format nil "select id from artifacts where name in (~{'~a' ~^, ~}) and base = $1" names)))
    (my-query query base-id)))

(defun get-raw-objs (base-id)
  (my-query "select a1.name, a1.description, a1.reference, a2.name
             from artifacts a1 left join artifacts a2 on a1.contained_in = a2.id
             where a1.base = $1" base-id))

(defun get-all-objs (base-id)
  (my-query "select a.name as name, a.description, a.reference, a.base_desc, a.contained_in, count(*)
             from artifact_files af
                  join artifacts a on a.id = artifact_id
             where a.base = $1
             group by a.name, a.description, a.reference, a.base_desc, a.contained_in
                union
             select a.name as name, a.description, a.reference, a.base_desc, a.contained_in, 0
             from artifacts a
             where a.base = $1
               and not exists (select 1 from artifact_files af
                               where af.artifact_id = a.id)
                order by name" base-id))

(defun filter-objects (base-id name)
  (setq name (format nil "%~a%" name))
  (my-query "select a.name as name, a.description, a.reference, a.base_desc, a.contained_in, count(*)
             from artifact_files af
                  join artifacts a on a.id = artifact_id
             where a.base = $1 and a.name like $2
             group by a.name, a.description, a.reference, a.base_desc, a.contained_in
                union
             select a.name as name, a.description, a.reference, a.base_desc, a.contained_in, 0
             from artifacts a
             where a.base = $1 and a.name like $2
               and not exists (select 1 from artifact_files af
                               where af.artifact_id = a.id)
                order by name" base-id name ))

(defun get-all-objs-with-files (base-id)
  (my-query "select a.name as name, a.description, a.reference, a.base_desc, a.contained_in,
                    array_agg(f.name), array_agg(path), array_agg(type)
             from artifact_files af
                  join artifacts a on a.id = artifact_id
                  join files f on f.id = file_id
             where a.base = $1
             group by a.name, a.description, a.reference, a.base_desc, a.contained_in
                union
             select a.name as name, a.description, a.reference, a.base_desc, a.contained_in, NULL, NULL, NULL
             from artifacts a
             where a.base = $1
               and not exists (select 1 from artifact_files af
                               where af.artifact_id = a.id)
                order by name" base-id))

(defun filter-objects-with-files (base-id name)
  (setf name (format nil "%~a%" name))
  (my-query "select a.name as name, a.description, a.reference, a.base_desc, a.contained_in,
             array_agg(f.name), array_agg(path), array_agg(type)
             from artifact_files af
                  join artifacts a on a.id = artifact_id
                  join files f on f.id = file_id
             where a.base = $1 and a.name like $2
             group by a.name, a.description, a.reference, a.base_desc, a.contained_in
                union
             select a.name as name, a.description, a.reference, a.base_desc, a.contained_in, NULL, NULL, NULL
             from artifacts a
             where a.base = $1 and a.name like $2
               and not exists (select 1 from artifact_files af
                               where af.artifact_id = a.id)
                order by name" base-id name ))

(defun search-objects-with-files (base-id search-field)
  (my-query "select a.name as name, a.description, a.reference, a.base_desc, a.contained_in,
             array_agg(f.name), array_agg(path), array_agg(type)
             from artifact_files af
                  join artifacts a on a.id = artifact_id
                  join files f on f.id = file_id
             where a.base = $1 and a.description @@ plainto_tsquery('english', $2)
             group by a.name, a.description, a.reference, a.base_desc, a.contained_in
                union
             select a.name as name, a.description, a.reference, a.base_desc, a.contained_in, NULL, NULL, NULL
             from artifacts a
             where a.base = $1 and a.description @@ plainto_tsquery('english', $2)
               and not exists (select 1 from artifact_files af
                               where af.artifact_id = a.id)
                order by name" base-id search-field))

(defun get-artifact-data-with-files (base-id name)
  (car (my-query "select a.id, a.description, a.reference, a.base_desc, a.contained_in, array_agg(f.name), array_agg(path), array_agg(type)
             from artifact_files af
                  join artifacts a on a.id = artifact_id
                  join files f on f.id = file_id
                  where a.base = $1 and a.name = $2
                  group by a.id, a.description, a.reference, a.base_desc, a.contained_in
                      union
                  select a.id, a.description, a.reference, a.base_desc, a.contained_in, NULL, NULL, NULL
                  from artifacts a
                  where a.base = $1 and a.name = $2
                  and not exists (select 1 from artifact_files af
                                  where af.artifact_id = a.id)"
		 base-id name )))

(defun make-file-artifact (art-id file-id)
  (caar (my-query "insert into artifact_files (artifact_id, file_id)
                   values ($1, $2)" art-id file-id)))

(defun delete-file-artifact (art-id file-id)
  (my-query "delete from artifact_files where artifact_id = $1 and file_id = $2" art-id file-id))

(defun file-exists (file-name base-id)
  (caar (my-query "select is_file ($1, $2)" file-name base-id)))

(defun get-file-id (file-name base-id)
  (caar (my-query "select id from files where name = $1 and base = $2" file-name base-id)))

(defun get-all-file-names (base-id)
  (loop for (x) in (my-query "select name from files where base = $1 order by name" base-id) collect x))

(defun get-all-object-names (base-id)
  (loop for (x) in (my-query "select name from artifacts where base = $1 order by name" base-id) collect x))

(defun delete-file-with-name (file-name base-id)
  (caar (my-query "select delete_file_with_name ($1, $2)" file-name base-id)))

(defun delete-orphaned-files (base-id)
  (caar (my-query "select delete_orphaned_files ($1)" base-id)))

(defun make-base (voc-id base-name project-description user-id)
  (caar (my-query "select make_base ($1, $2, $3, $4)"
		  voc-id base-name project-description user-id)))

(defun make-root-des-element (des-id des num unc)
  (unless num (setf num :null))
  (unless unc (setf unc :null))
  (caar (my-query "select make_root_des_element($1, $2, $3, null, $4)"
		  des-id des num unc)))

(defun make-cont-des-element (des-id des num unc cont-id ord)
  (unless num (setf num :null))
  (unless unc (setf unc :null))
  (caar (my-query "select make_cont_des_element($1, $2, $3, null, $4, $5, $6)"
		  des-id des num unc cont-id ord)))

(defun is-rec-sub (d1-id d2-id)
  (caar (my-query "select is_rec_sub($1, $2)" d1-id d2-id)))

(defun is-rec-cont (d1-id d2-id unc)
  (<= 1 (caar (my-query "select is_rec_cont($1, $2, $3)" d1-id d2-id unc))))

(defun get-all-vocs (&optional user-id)
  (if user-id
      (my-query "select v.name, v.owned_by, count(*)
                 from descriptors join vocabularies v on v.id = vocabulary
                 where v.owned_by = $1
                 group by v.name, v.owned_by
                 order by v.name" user-id)
      (my-query "select v.name, v.owned_by, count(*)
                 from descriptors join vocabularies v on v.id = vocabulary
                 group by v.name, v.owned_by
                 order by v.name, v.owned_by")))

(defun get-all-bases (&optional user-id)
  (if user-id
      (my-query "select b.name, v.name, b.owned_by, count(distinct d.id)
                 from bases b join vocabularies v on b.vocabulary = v.id
                    left join descriptions d on b.id = base
                 where b.owned_by = $1
                 group by b.name, v.name, b.owned_by
                 order by b.name" user-id)
      (my-query "select b.name, v.name, b.owned_by, count(distinct d.id)
                 from bases b join vocabularies v on b.vocabulary = v.id
                    left join descriptions d on b.id = base
                 group by b.name, v.name, b.owned_by
                 order by b.name, b.owned_by")))

(defun load-all-descriptions-raw (base-id &optional des-name)
  "If des-name is absent returns all the descriptions of the base-id in order,
   otherwise return only the descriptor with name des-name. Each description is:
   (id, description-name, description-root, element-id, element-name, element-number
    element-part, element-uncertain, element-context, element-order)"
  (when des-name (setf des-name (format nil "%~a%" des-name)))
  (if des-name
      (my-query "select d.id, d.name, d.des_root, e.id, s.value, e.code, e.part, e.uncertain, c.iddescelcontext, c.ord
             from descriptions d left join
                  description_elements e on e.description = d.id left join
                  descriptors s on e.descriptor = s.id left join
                  contained c on e.id = c.iddescelin
             where d.base = $1 and d.name like $2" base-id des-name)
      (my-query "select d.id, d.name, d.des_root, e.id, s.value, e.code, e.part, e.uncertain, c.iddescelcontext, c.ord
             from descriptions d left join
                  description_elements e on e.description = d.id left join
                  descriptors s on e.descriptor = s.id left join
                  contained c on e.id = c.iddescelin
             where d.base = $1 order by d.name, c.iddescelcontext, c.ord" base-id)))

(defun get-description-root-id (did)
  "get the description element id of the root of a description id.
   It is the descriptor of the vocabulary root.
   There should be only one for each description."
  (caar (my-query "select des_root from descriptions where id = $1" did)))

(defun get-des-id (dname)
  (caar (my-query "select id from descriptions where name = $1" dname)))

(defun get-des-name (did)
  (caar (my-query "select name from descriptions where id = $1" did)))

(defun get-file-path(fname base-id)
  (caar (my-query "select path from files where name = $1 and base = $2" fname base-id)))

(defun get-all-base-id-of-voc (voc-id)
  (my-query "select id from bases where vocabulary = $1" voc-id))

(defun refresh-views ()
  (my-query "select refresh_views()"))

(defun descriptors-not-connected (voc-id root-id)
  (my-query "with recursive sub_all (i1, i2) as (
  select idsup, idsub from rec_subs
    union
  select idcont, idin from conts_subs2
    union
  select a.i1, c.idin
  from sub_all a join conts_subs2 c on a.i2 = c.idcont),
  returned as (select distinct id from descriptors where vocabulary = $1
	         except
               select distinct i2 from sub_all where i1=$2 )
  select value from descriptors where id in (select * from returned) and id <> $2"  voc-id root-id))

(defun recursive-subs (voc-id)
  (my-query "select d.value
               from descriptors d join rec_subs r on d.id = idsup
               where idsup = idsub and d.vocabulary = $1" voc-id))

(defun recursive-conts (voc-id)
    (my-query "select d.value
               from descriptors d join conts_subs r on d.id = idcont
               where idcont = idin and d.vocabulary = $1" voc-id))

(defun get-default-base-id ()
  (caar (my-query "select default_base_id from default_base where id = 1")))

(defun set-default-base-id ()
  (my-query "update default_base set default_base_id = $1 where id = 1" (get-current-base-id)))

(defun null-default-base-id ()
  (my-query "update default_base set default_base_id = null where id = 1"))
