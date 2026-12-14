-- Seed: 14918854646025188900,6550258720498920545

entity fapgqbnfbu is
  port (rdwnug : out integer; siofc : linkage integer_vector(1 to 4); felpa : linkage real; skoks : out real);
end fapgqbnfbu;

architecture qk of fapgqbnfbu is
  
begin
  -- Single-driven assignments
  skoks <= skoks;
  rdwnug <= rdwnug;
end qk;

library ieee;
use ieee.std_logic_1164.all;

entity po is
  port (zrx : out std_logic_vector(3 to 4); alhlvtcgk : out integer);
end po;

architecture umiojgm of po is
  signal uswtmofakj : real;
  signal sv : real;
  signal wywjybqp : integer_vector(1 to 4);
  signal kxihdmfnl : integer;
  signal c : real;
  signal pemcslkzm : real;
  signal mlidrtmxv : integer_vector(1 to 4);
  signal bwqtq : real;
  signal pegrpbjoz : real;
  signal hyoebyvd : integer_vector(1 to 4);
  signal ahvvn : integer;
begin
  vylx : entity work.fapgqbnfbu
    port map (rdwnug => ahvvn, siofc => hyoebyvd, felpa => pegrpbjoz, skoks => bwqtq);
  qntdflgjry : entity work.fapgqbnfbu
    port map (rdwnug => alhlvtcgk, siofc => mlidrtmxv, felpa => pemcslkzm, skoks => c);
  vmbvrn : entity work.fapgqbnfbu
    port map (rdwnug => kxihdmfnl, siofc => wywjybqp, felpa => sv, skoks => uswtmofakj);
  
  -- Multi-driven assignments
  zrx <= ('L', 'Z');
  zrx <= ('U', '1');
  zrx <= "-Z";
  zrx <= zrx;
end umiojgm;

entity oh is
  port (tqpxnrybqu : linkage boolean_vector(4 downto 2); vdbffqvdt : buffer time; djixfrh : inout boolean; l : in integer);
end oh;

architecture zm of oh is
  signal egivjhw : real;
  signal d : real;
  signal ir : integer_vector(1 to 4);
  signal phrzslu : integer;
begin
  xbbldszl : entity work.fapgqbnfbu
    port map (rdwnug => phrzslu, siofc => ir, felpa => d, skoks => egivjhw);
  
  -- Single-driven assignments
  djixfrh <= djixfrh;
  vdbffqvdt <= 16#C_9_D# fs;
end zm;

library ieee;
use ieee.std_logic_1164.all;

entity etb is
  port (ksynyy : inout std_logic; thjr : buffer integer);
end etb;

library ieee;
use ieee.std_logic_1164.all;

architecture bhtsysbjg of etb is
  signal phszoaj : std_logic_vector(3 to 4);
  signal aswxdzuzlg : real;
  signal haopoa : real;
  signal fv : integer_vector(1 to 4);
  signal smlftcj : integer;
  signal pgohx : boolean;
  signal q : time;
  signal tozabka : boolean_vector(4 downto 2);
begin
  ujkxpvm : entity work.oh
    port map (tqpxnrybqu => tozabka, vdbffqvdt => q, djixfrh => pgohx, l => thjr);
  ugiajt : entity work.fapgqbnfbu
    port map (rdwnug => smlftcj, siofc => fv, felpa => haopoa, skoks => aswxdzuzlg);
  ckbolwrz : entity work.po
    port map (zrx => phszoaj, alhlvtcgk => thjr);
  
  -- Multi-driven assignments
  ksynyy <= 'L';
end bhtsysbjg;



-- Seed after: 7952602528233164062,6550258720498920545
