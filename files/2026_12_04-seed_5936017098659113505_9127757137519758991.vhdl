-- Seed: 5936017098659113505,9127757137519758991

entity bwmodgsg is
  port (b : buffer time_vector(3 downto 0); qakmgqun : buffer time_vector(4 to 0));
end bwmodgsg;

architecture gfup of bwmodgsg is
  
begin
  -- Single-driven assignments
  qakmgqun <= qakmgqun;
end gfup;

entity qgry is
  port (fiahfqqsbq : buffer time; laz : linkage time);
end qgry;

architecture donoxfvd of qgry is
  signal itecns : time_vector(4 to 0);
  signal b : time_vector(3 downto 0);
begin
  wrlnbqlxc : entity work.bwmodgsg
    port map (b => b, qakmgqun => itecns);
  
  -- Single-driven assignments
  fiahfqqsbq <= fiahfqqsbq;
end donoxfvd;

entity iedvznc is
  port (ynsbuip : out severity_level; jzflqkt : buffer severity_level);
end iedvznc;

architecture yhbnmcphq of iedvznc is
  
begin
  
end yhbnmcphq;

library ieee;
use ieee.std_logic_1164.all;

entity h is
  port (yyejfc : out std_logic_vector(2 downto 4); zilgwa : buffer character; aqdsvj : out boolean; ugq : inout real);
end h;

architecture jldc of h is
  signal trzcwdfp : time;
  signal xw : time;
  signal tjrchwfzf : severity_level;
  signal vmtovcosx : severity_level;
  signal igmzmwizbi : time_vector(4 to 0);
  signal reaaflky : time_vector(3 downto 0);
begin
  uo : entity work.bwmodgsg
    port map (b => reaaflky, qakmgqun => igmzmwizbi);
  srpshaz : entity work.iedvznc
    port map (ynsbuip => vmtovcosx, jzflqkt => tjrchwfzf);
  smvgmqkfy : entity work.qgry
    port map (fiahfqqsbq => xw, laz => trzcwdfp);
  
  -- Single-driven assignments
  ugq <= 01143.0;
  zilgwa <= 'a';
  aqdsvj <= aqdsvj;
end jldc;



-- Seed after: 11819699725844591583,9127757137519758991
