-- Seed: 16354045541246112164,16975599239068076935

library ieee;
use ieee.std_logic_1164.all;

entity zuihmaklnn is
  port (nqogdrj : inout real_vector(4 to 2); jb : linkage std_logic_vector(2 to 2));
end zuihmaklnn;

architecture tkukxun of zuihmaklnn is
  
begin
  -- Single-driven assignments
  nqogdrj <= (others => 0.0);
end tkukxun;

library ieee;
use ieee.std_logic_1164.all;

entity fhd is
  port (teukhx : linkage std_logic_vector(4 to 2); ieuden : buffer real; bwcexjfu : out std_logic);
end fhd;

library ieee;
use ieee.std_logic_1164.all;

architecture deprhm of fhd is
  signal gqvz : std_logic_vector(2 to 2);
  signal prdxvdnxr : real_vector(4 to 2);
begin
  ltypzipe : entity work.zuihmaklnn
    port map (nqogdrj => prdxvdnxr, jb => gqvz);
  
  -- Single-driven assignments
  ieuden <= 2#0_1_0_0.1000#;
  
  -- Multi-driven assignments
  bwcexjfu <= bwcexjfu;
  bwcexjfu <= '0';
  bwcexjfu <= bwcexjfu;
end deprhm;

entity craqcdg is
  port (td : inout real; ok : linkage real);
end craqcdg;

library ieee;
use ieee.std_logic_1164.all;

architecture mdbonvk of craqcdg is
  signal ufhfeley : std_logic_vector(2 to 2);
  signal vff : real_vector(4 to 2);
  signal ybggvqju : real_vector(4 to 2);
  signal yzosfmp : real_vector(4 to 2);
  signal g : std_logic_vector(2 to 2);
  signal hyrgrmyiq : real_vector(4 to 2);
begin
  tsjsyhnpxd : entity work.zuihmaklnn
    port map (nqogdrj => hyrgrmyiq, jb => g);
  ubtelvql : entity work.zuihmaklnn
    port map (nqogdrj => yzosfmp, jb => g);
  icmd : entity work.zuihmaklnn
    port map (nqogdrj => ybggvqju, jb => g);
  m : entity work.zuihmaklnn
    port map (nqogdrj => vff, jb => ufhfeley);
  
  -- Single-driven assignments
  td <= td;
end mdbonvk;

entity x is
  port (ctesbzec : inout time);
end x;

library ieee;
use ieee.std_logic_1164.all;

architecture djmnlfx of x is
  signal wvnbzndxqg : real;
  signal ks : real;
  signal vduxa : real;
  signal yj : real;
  signal osnm : std_logic_vector(2 to 2);
  signal zgafe : real_vector(4 to 2);
begin
  hv : entity work.zuihmaklnn
    port map (nqogdrj => zgafe, jb => osnm);
  g : entity work.craqcdg
    port map (td => yj, ok => vduxa);
  vewyac : entity work.craqcdg
    port map (td => ks, ok => wvnbzndxqg);
  
  -- Single-driven assignments
  ctesbzec <= 2#1_1_0_1.0# fs;
  
  -- Multi-driven assignments
  osnm <= "1";
  osnm <= (others => 'U');
end djmnlfx;



-- Seed after: 2414512429121940013,16975599239068076935
