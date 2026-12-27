-- Seed: 15740054077712504963,18332943743717102771

entity mib is
  port (gvsq : in real; jt : buffer time; p : out bit);
end mib;

architecture x of mib is
  
begin
  -- Single-driven assignments
  p <= p;
end x;

library ieee;
use ieee.std_logic_1164.all;

entity aai is
  port (ya : in std_logic_vector(3 downto 2); r : out integer);
end aai;

architecture dg of aai is
  signal testrcta : bit;
  signal wy : time;
  signal z : bit;
  signal v : time;
  signal dcqlqphnz : bit;
  signal tqh : time;
  signal c : real;
  signal zqtmrs : bit;
  signal fgzib : time;
  signal lxs : real;
begin
  ofckt : entity work.mib
    port map (gvsq => lxs, jt => fgzib, p => zqtmrs);
  nbhpcyqixh : entity work.mib
    port map (gvsq => c, jt => tqh, p => dcqlqphnz);
  cb : entity work.mib
    port map (gvsq => lxs, jt => v, p => z);
  uq : entity work.mib
    port map (gvsq => c, jt => wy, p => testrcta);
  
  -- Single-driven assignments
  c <= c;
  lxs <= 3.10040;
  r <= r;
end dg;



-- Seed after: 1153838681754029322,18332943743717102771
