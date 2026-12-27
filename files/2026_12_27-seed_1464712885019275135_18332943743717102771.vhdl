-- Seed: 1464712885019275135,18332943743717102771

library ieee;
use ieee.std_logic_1164.all;

entity xy is
  port (bpvludfwns : linkage time; qxwjj : linkage std_logic_vector(0 downto 3));
end xy;

architecture hsukn of xy is
  
begin
  
end hsukn;

entity baaruhl is
  port (qssokyey : in time; i : inout real_vector(3 downto 2));
end baaruhl;

library ieee;
use ieee.std_logic_1164.all;

architecture mq of baaruhl is
  signal rqv : std_logic_vector(0 downto 3);
  signal cb : time;
  signal rp : std_logic_vector(0 downto 3);
  signal qyo : time;
  signal fiwmg : std_logic_vector(0 downto 3);
  signal tnbtddg : time;
begin
  ls : entity work.xy
    port map (bpvludfwns => tnbtddg, qxwjj => fiwmg);
  k : entity work.xy
    port map (bpvludfwns => qyo, qxwjj => rp);
  ahdudfp : entity work.xy
    port map (bpvludfwns => cb, qxwjj => rqv);
  
  -- Single-driven assignments
  i <= i;
  
  -- Multi-driven assignments
  fiwmg <= (others => '0');
  rp <= fiwmg;
end mq;



-- Seed after: 13885341722733753522,18332943743717102771
