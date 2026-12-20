-- Seed: 17610714568200956362,14388069477362555709

library ieee;
use ieee.std_logic_1164.all;

entity xhuwnerhqz is
  port (fpmasogc : buffer std_logic_vector(3 downto 1); iiwyqvurm : buffer bit);
end xhuwnerhqz;

architecture w of xhuwnerhqz is
  
begin
  -- Single-driven assignments
  iiwyqvurm <= '1';
end w;

entity gawuevi is
  port (eixaoqqln : in time; xodpud : linkage boolean_vector(2 downto 1); xjuallqzmp : out real);
end gawuevi;

library ieee;
use ieee.std_logic_1164.all;

architecture yajbbu of gawuevi is
  signal uupycwiv : bit;
  signal wxp : std_logic_vector(3 downto 1);
begin
  vbzp : entity work.xhuwnerhqz
    port map (fpmasogc => wxp, iiwyqvurm => uupycwiv);
  
  -- Single-driven assignments
  xjuallqzmp <= 8#2.456#;
end yajbbu;

library ieee;
use ieee.std_logic_1164.all;

entity udjvnpnupj is
  port (l : in time; qwoonda : out std_logic_vector(3 to 0));
end udjvnpnupj;

library ieee;
use ieee.std_logic_1164.all;

architecture uakwb of udjvnpnupj is
  signal zfbid : real;
  signal kzqshnvwx : boolean_vector(2 downto 1);
  signal jbiw : time;
  signal xzstpton : bit;
  signal k : bit;
  signal pfjs : std_logic_vector(3 downto 1);
begin
  adxoo : entity work.xhuwnerhqz
    port map (fpmasogc => pfjs, iiwyqvurm => k);
  umjkiavmw : entity work.xhuwnerhqz
    port map (fpmasogc => pfjs, iiwyqvurm => xzstpton);
  hskeokrqyv : entity work.gawuevi
    port map (eixaoqqln => jbiw, xodpud => kzqshnvwx, xjuallqzmp => zfbid);
  
  -- Single-driven assignments
  jbiw <= l;
  
  -- Multi-driven assignments
  qwoonda <= "";
  qwoonda <= "";
  pfjs <= ('H', 'H', 'H');
  qwoonda <= (others => '0');
end uakwb;

library ieee;
use ieee.std_logic_1164.all;

entity mduqwjsif is
  port (mwqa : out real; qfflddgxg : in bit_vector(4 to 2); nkaxuryibe : inout std_logic; xhaq : linkage std_logic);
end mduqwjsif;

library ieee;
use ieee.std_logic_1164.all;

architecture ike of mduqwjsif is
  signal ejttfhxjt : std_logic_vector(3 to 0);
  signal ibtrzwxves : time;
  signal piivaeqdy : std_logic_vector(3 to 0);
  signal lmnprpju : time;
  signal ced : time;
  signal zldc : std_logic_vector(3 to 0);
  signal gdyemomvtt : time;
begin
  ertdvma : entity work.udjvnpnupj
    port map (l => gdyemomvtt, qwoonda => zldc);
  iscwxfkrni : entity work.udjvnpnupj
    port map (l => ced, qwoonda => zldc);
  raveld : entity work.udjvnpnupj
    port map (l => lmnprpju, qwoonda => piivaeqdy);
  ffo : entity work.udjvnpnupj
    port map (l => ibtrzwxves, qwoonda => ejttfhxjt);
  
  -- Single-driven assignments
  mwqa <= 8#110.0#;
  lmnprpju <= gdyemomvtt;
  ced <= 2 sec;
  gdyemomvtt <= 111 ps;
  
  -- Multi-driven assignments
  nkaxuryibe <= 'L';
end ike;



-- Seed after: 14375641774597215041,14388069477362555709
