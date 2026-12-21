create table p(id integer primary key, shade integer, name text);
with recursive seq(n) as (select 1 union all select n+1 from seq where n<20000)
  insert into p select n, (n*7919)%97, printf('item-%06d', n) from seq;
create index p_shade on p(shade);
select shade, count(*), min(name), max(name) from p group by shade order by shade limit 5;
select count(*) from p where name like 'item-01%';
delete from p where id % 3 = 0;
select count(*), sum(shade) from p;
pragma integrity_check;
