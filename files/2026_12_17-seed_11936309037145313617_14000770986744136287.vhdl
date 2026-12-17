-- Seed: 11936309037145313617,14000770986744136287

library ieee;
use ieee.std_logic_1164.all;

entity baobx is
  port (vfhk : buffer integer; day : inout bit_vector(2 downto 2); dn : buffer std_logic; utzk : linkage time);
end baobx;

architecture wijtywo of baobx is
  
begin
  -- Single-driven assignments
  day <= (others => '1');
  vfhk <= vfhk;
  
  -- Multi-driven assignments
  dn <= dn;
  dn <= 'H';
  dn <= dn;
  dn <= dn;
end wijtywo;

library ieee;
use ieee.std_logic_1164.all;

entity upfwiu is
  port (rqujohb : linkage std_logic_vector(3 downto 2));
end upfwiu;

library ieee;
use ieee.std_logic_1164.all;

architecture zpwzih of upfwiu is
  signal j : time;
  signal hjrmepyoba : bit_vector(2 downto 2);
  signal l : integer;
  signal avktdqdm : time;
  signal xiwikkde : bit_vector(2 downto 2);
  signal bu : integer;
  signal dykmevsrc : time;
  signal xazaq : std_logic;
  signal yeenlzg : bit_vector(2 downto 2);
  signal zqkwwf : integer;
  signal kcverup : time;
  signal xbimladen : std_logic;
  signal ldubno : bit_vector(2 downto 2);
  signal agakzpvlq : integer;
begin
  z : entity work.baobx
    port map (vfhk => agakzpvlq, day => ldubno, dn => xbimladen, utzk => kcverup);
  kpcltfbp : entity work.baobx
    port map (vfhk => zqkwwf, day => yeenlzg, dn => xazaq, utzk => dykmevsrc);
  qhatjmr : entity work.baobx
    port map (vfhk => bu, day => xiwikkde, dn => xbimladen, utzk => avktdqdm);
  jswxn : entity work.baobx
    port map (vfhk => l, day => hjrmepyoba, dn => xbimladen, utzk => j);
end zpwzih;



-- Seed after: 14403453104197664549,14000770986744136287
