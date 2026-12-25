-- Seed: 5195641801619846694,15087613411792430773

library ieee;
use ieee.std_logic_1164.all;

entity gvdeo is
  port (eko : out std_logic; puofuaxm : inout time);
end gvdeo;

architecture xjere of gvdeo is
  
begin
  -- Single-driven assignments
  puofuaxm <= 1 hr;
  
  -- Multi-driven assignments
  eko <= 'X';
  eko <= eko;
end xjere;

entity jr is
  port (giccmdyx : out boolean_vector(2 to 4); ppiwzsx : out character; ryfy : linkage time);
end jr;

library ieee;
use ieee.std_logic_1164.all;

architecture akiz of jr is
  signal tvdgsav : time;
  signal dglprzmrx : std_logic;
  signal wf : time;
  signal vqbpdy : time;
  signal oe : time;
  signal jty : std_logic;
begin
  pta : entity work.gvdeo
    port map (eko => jty, puofuaxm => oe);
  gcoweqbvm : entity work.gvdeo
    port map (eko => jty, puofuaxm => vqbpdy);
  znmqeos : entity work.gvdeo
    port map (eko => jty, puofuaxm => wf);
  yimp : entity work.gvdeo
    port map (eko => dglprzmrx, puofuaxm => tvdgsav);
end akiz;

entity mryrkjd is
  port (vqlkmkxncm : in string(1 downto 1); dsehujgaon : out time);
end mryrkjd;

library ieee;
use ieee.std_logic_1164.all;

architecture vznae of mryrkjd is
  signal ydvjkpeqf : time;
  signal vyl : character;
  signal rh : boolean_vector(2 to 4);
  signal yvencnuxq : std_logic;
  signal mwodjz : time;
  signal u : character;
  signal l : boolean_vector(2 to 4);
begin
  verw : entity work.jr
    port map (giccmdyx => l, ppiwzsx => u, ryfy => mwodjz);
  wowg : entity work.gvdeo
    port map (eko => yvencnuxq, puofuaxm => dsehujgaon);
  rfgr : entity work.jr
    port map (giccmdyx => rh, ppiwzsx => vyl, ryfy => ydvjkpeqf);
  
  -- Multi-driven assignments
  yvencnuxq <= yvencnuxq;
  yvencnuxq <= 'W';
end vznae;



-- Seed after: 3188964642405093831,15087613411792430773
