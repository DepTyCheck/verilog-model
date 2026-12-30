-- Seed: 15340618475149404983,10066901863146277547

entity jabskbykwb is
  port (vuj : linkage real_vector(4 to 0));
end jabskbykwb;

architecture glpdejmdi of jabskbykwb is
  
begin
  
end glpdejmdi;

entity helobiy is
  port (llrs : in time_vector(1 downto 2));
end helobiy;

architecture ugyzhyvvi of helobiy is
  signal wgnwot : real_vector(4 to 0);
  signal d : real_vector(4 to 0);
begin
  yhhikc : entity work.jabskbykwb
    port map (vuj => d);
  ujo : entity work.jabskbykwb
    port map (vuj => wgnwot);
end ugyzhyvvi;

library ieee;
use ieee.std_logic_1164.all;

entity zntzr is
  port (ifyg : out std_logic; nwxdmw : in boolean_vector(3 to 0));
end zntzr;

architecture dlst of zntzr is
  signal elkvhycsq : real_vector(4 to 0);
  signal pdkqsi : real_vector(4 to 0);
begin
  ezfn : entity work.jabskbykwb
    port map (vuj => pdkqsi);
  xsp : entity work.jabskbykwb
    port map (vuj => elkvhycsq);
end dlst;

library ieee;
use ieee.std_logic_1164.all;

entity ufbws is
  port (zaaffocg : out std_logic_vector(4 to 3));
end ufbws;

library ieee;
use ieee.std_logic_1164.all;

architecture lmqz of ufbws is
  signal qbltlne : time_vector(1 downto 2);
  signal cdf : std_logic;
  signal ola : boolean_vector(3 to 0);
  signal iiwzckegpx : std_logic;
begin
  b : entity work.zntzr
    port map (ifyg => iiwzckegpx, nwxdmw => ola);
  psno : entity work.zntzr
    port map (ifyg => iiwzckegpx, nwxdmw => ola);
  vurw : entity work.zntzr
    port map (ifyg => cdf, nwxdmw => ola);
  coasxm : entity work.helobiy
    port map (llrs => qbltlne);
  
  -- Multi-driven assignments
  zaaffocg <= zaaffocg;
  zaaffocg <= (others => '0');
end lmqz;



-- Seed after: 5074735344857431456,10066901863146277547
