-- Seed: 10589400783583494620,2259663154338362583

library ieee;
use ieee.std_logic_1164.all;

entity z is
  port (xrogybgaip : in std_logic; wvajmlqx : out time; zeihzihoi : in time; lh : in boolean_vector(4 to 0));
end z;

architecture hz of z is
  
begin
  -- Single-driven assignments
  wvajmlqx <= 0_2 fs;
end hz;

entity gvsho is
  port (qbq : out bit);
end gvsho;

library ieee;
use ieee.std_logic_1164.all;

architecture usqwigyv of gvsho is
  signal sattyjkxx : time;
  signal p : time;
  signal gukr : std_logic;
  signal wyhinbuhje : boolean_vector(4 to 0);
  signal lqwrvbj : boolean_vector(4 to 0);
  signal kuqcaawypy : time;
  signal sywwdo : time;
  signal gjcqcvze : std_logic;
begin
  ktaack : entity work.z
    port map (xrogybgaip => gjcqcvze, wvajmlqx => sywwdo, zeihzihoi => kuqcaawypy, lh => lqwrvbj);
  duqqb : entity work.z
    port map (xrogybgaip => gjcqcvze, wvajmlqx => kuqcaawypy, zeihzihoi => sywwdo, lh => wyhinbuhje);
  n : entity work.z
    port map (xrogybgaip => gukr, wvajmlqx => p, zeihzihoi => sattyjkxx, lh => lqwrvbj);
  
  -- Single-driven assignments
  wyhinbuhje <= (others => TRUE);
  
  -- Multi-driven assignments
  gukr <= 'L';
  gjcqcvze <= '1';
  gukr <= gjcqcvze;
end usqwigyv;

entity dwpsdr is
  port (eewripljhb : buffer boolean);
end dwpsdr;

library ieee;
use ieee.std_logic_1164.all;

architecture spces of dwpsdr is
  signal rejvwwn : bit;
  signal dnmf : time;
  signal ibxvkwifrj : time;
  signal cflne : boolean_vector(4 to 0);
  signal fw : time;
  signal bgdglvtxi : time;
  signal ercmdifw : std_logic;
  signal ozzypwdp : bit;
begin
  kmt : entity work.gvsho
    port map (qbq => ozzypwdp);
  thhju : entity work.z
    port map (xrogybgaip => ercmdifw, wvajmlqx => bgdglvtxi, zeihzihoi => fw, lh => cflne);
  rqxuiyyp : entity work.z
    port map (xrogybgaip => ercmdifw, wvajmlqx => ibxvkwifrj, zeihzihoi => dnmf, lh => cflne);
  gokhe : entity work.gvsho
    port map (qbq => rejvwwn);
  
  -- Single-driven assignments
  eewripljhb <= TRUE;
  dnmf <= bgdglvtxi;
  cflne <= cflne;
  fw <= bgdglvtxi;
  
  -- Multi-driven assignments
  ercmdifw <= 'Z';
  ercmdifw <= ercmdifw;
  ercmdifw <= ercmdifw;
  ercmdifw <= 'U';
end spces;



-- Seed after: 16434131514914093979,2259663154338362583
