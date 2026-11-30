-- Seed: 15390571178064992294,14900487057628503029

library ieee;
use ieee.std_logic_1164.all;

entity kqouc is
  port (vzabpbxng : out boolean_vector(3 to 3); d : out boolean; vhohxdmn : in std_logic_vector(4 downto 1));
end kqouc;

architecture zdsezlrq of kqouc is
  
begin
  -- Single-driven assignments
  vzabpbxng <= vzabpbxng;
  d <= FALSE;
end zdsezlrq;

library ieee;
use ieee.std_logic_1164.all;

entity ynalcqre is
  port (lyjcpf : in std_logic; njml : inout boolean; czvszr : buffer time; udv : inout std_logic);
end ynalcqre;

library ieee;
use ieee.std_logic_1164.all;

architecture mjr of ynalcqre is
  signal vgvtueynl : boolean_vector(3 to 3);
  signal fkbzm : std_logic_vector(4 downto 1);
  signal epg : boolean;
  signal miud : boolean_vector(3 to 3);
begin
  qagzvjp : entity work.kqouc
    port map (vzabpbxng => miud, d => epg, vhohxdmn => fkbzm);
  zmatehmudb : entity work.kqouc
    port map (vzabpbxng => vgvtueynl, d => njml, vhohxdmn => fkbzm);
  
  -- Multi-driven assignments
  udv <= udv;
  udv <= udv;
  udv <= udv;
  fkbzm <= fkbzm;
end mjr;

library ieee;
use ieee.std_logic_1164.all;

entity hes is
  port (oefm : buffer std_logic; x : linkage bit; otrasj : in std_logic_vector(0 downto 3));
end hes;

library ieee;
use ieee.std_logic_1164.all;

architecture khfekobtap of hes is
  signal wqmwke : std_logic_vector(4 downto 1);
  signal slh : boolean;
  signal vpjek : boolean_vector(3 to 3);
  signal eykp : std_logic_vector(4 downto 1);
  signal vy : boolean;
  signal zqmnqulbn : boolean_vector(3 to 3);
begin
  vilsgxbdu : entity work.kqouc
    port map (vzabpbxng => zqmnqulbn, d => vy, vhohxdmn => eykp);
  myyqc : entity work.kqouc
    port map (vzabpbxng => vpjek, d => slh, vhohxdmn => wqmwke);
  
  -- Multi-driven assignments
  oefm <= '0';
  oefm <= 'Z';
  oefm <= '0';
end khfekobtap;

entity lw is
  port (ubkxd : inout boolean; hdp : linkage time);
end lw;

library ieee;
use ieee.std_logic_1164.all;

architecture lhniulitt of lw is
  signal jdbgngpab : std_logic_vector(4 downto 1);
  signal uvzx : boolean;
  signal jrqn : boolean_vector(3 to 3);
  signal bz : time;
  signal c : std_logic;
begin
  t : entity work.ynalcqre
    port map (lyjcpf => c, njml => ubkxd, czvszr => bz, udv => c);
  ppyxwbir : entity work.kqouc
    port map (vzabpbxng => jrqn, d => uvzx, vhohxdmn => jdbgngpab);
end lhniulitt;



-- Seed after: 11946260099324932841,14900487057628503029
