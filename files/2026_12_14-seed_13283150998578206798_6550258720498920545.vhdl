-- Seed: 13283150998578206798,6550258720498920545

entity nip is
  port (afbsho : buffer time);
end nip;

architecture vtb of nip is
  
begin
  -- Single-driven assignments
  afbsho <= afbsho;
end vtb;

entity eruamxvl is
  port (g : out integer; rmci : inout time_vector(2 to 3));
end eruamxvl;

architecture atajwwpdlh of eruamxvl is
  signal izavouz : time;
begin
  laumofa : entity work.nip
    port map (afbsho => izavouz);
end atajwwpdlh;

entity nojzofhgql is
  port (hhc : linkage boolean_vector(1 downto 3));
end nojzofhgql;

architecture xtiwjac of nojzofhgql is
  signal oworph : time;
  signal ajg : time_vector(2 to 3);
  signal mamsvgkvw : integer;
begin
  xpxvpg : entity work.eruamxvl
    port map (g => mamsvgkvw, rmci => ajg);
  femucb : entity work.nip
    port map (afbsho => oworph);
end xtiwjac;

library ieee;
use ieee.std_logic_1164.all;

entity oioyeefwnj is
  port (kkep : linkage std_logic; chqtz : out boolean);
end oioyeefwnj;

architecture wogrqpzolj of oioyeefwnj is
  signal o : time;
  signal vkietnmaio : time;
  signal wpfedmxnfy : time;
begin
  l : entity work.nip
    port map (afbsho => wpfedmxnfy);
  t : entity work.nip
    port map (afbsho => vkietnmaio);
  sfpbcpab : entity work.nip
    port map (afbsho => o);
  
  -- Single-driven assignments
  chqtz <= TRUE;
end wogrqpzolj;



-- Seed after: 1581811263761852294,6550258720498920545
