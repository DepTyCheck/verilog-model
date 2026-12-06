-- Seed: 14266289709819879744,15332573895350793837

entity zb is
  port (yqbwb : inout real; pg : linkage bit; gwnnvfdyi : inout time; asgkbxzfwb : in integer_vector(2 downto 1));
end zb;

architecture dannsg of zb is
  
begin
  -- Single-driven assignments
  gwnnvfdyi <= 1 hr;
  yqbwb <= 011.03;
end dannsg;

library ieee;
use ieee.std_logic_1164.all;

entity mhrg is
  port (vum : linkage std_logic_vector(4 to 0); abbj : inout std_logic_vector(1 downto 3); oehbilwpzk : buffer severity_level);
end mhrg;

architecture qgoxnfl of mhrg is
  signal qcq : integer_vector(2 downto 1);
  signal tonrm : time;
  signal tnjmfzrk : bit;
  signal jn : real;
begin
  gtxltea : entity work.zb
    port map (yqbwb => jn, pg => tnjmfzrk, gwnnvfdyi => tonrm, asgkbxzfwb => qcq);
  
  -- Single-driven assignments
  oehbilwpzk <= oehbilwpzk;
  qcq <= (0_1, 8#127#);
end qgoxnfl;

library ieee;
use ieee.std_logic_1164.all;

entity l is
  port (oxdxqd : linkage real; ring : buffer std_logic; xbpmutwpio : out std_logic; yksg : in time);
end l;

architecture n of l is
  signal fevj : integer_vector(2 downto 1);
  signal qan : time;
  signal pmzs : bit;
  signal nvenyrndx : real;
  signal naruheo : integer_vector(2 downto 1);
  signal bhpyu : time;
  signal ixp : bit;
  signal gi : real;
  signal yggjnhiole : integer_vector(2 downto 1);
  signal wmr : time;
  signal metorcr : bit;
  signal jgz : real;
begin
  uukrlwsa : entity work.zb
    port map (yqbwb => jgz, pg => metorcr, gwnnvfdyi => wmr, asgkbxzfwb => yggjnhiole);
  mtl : entity work.zb
    port map (yqbwb => gi, pg => ixp, gwnnvfdyi => bhpyu, asgkbxzfwb => naruheo);
  kmi : entity work.zb
    port map (yqbwb => nvenyrndx, pg => pmzs, gwnnvfdyi => qan, asgkbxzfwb => fevj);
  
  -- Single-driven assignments
  yggjnhiole <= (2#101#, 8#0700#);
  naruheo <= (10, 1_1_3_0_1);
  
  -- Multi-driven assignments
  xbpmutwpio <= 'L';
  xbpmutwpio <= xbpmutwpio;
  xbpmutwpio <= ring;
  xbpmutwpio <= 'H';
end n;



-- Seed after: 2784838916237710004,15332573895350793837
