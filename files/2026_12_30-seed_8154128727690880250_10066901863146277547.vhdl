-- Seed: 8154128727690880250,10066901863146277547

entity vw is
  port (kfoup : out time; vbcralbjz : out time);
end vw;

architecture egft of vw is
  
begin
  -- Single-driven assignments
  vbcralbjz <= 2#01# ns;
  kfoup <= vbcralbjz;
end egft;

entity osflda is
  port (azwre : inout real; fzojxxuyh : linkage real; pgv : buffer real; ox : out bit_vector(1 to 1));
end osflda;

architecture rjj of osflda is
  signal rrvlsqpgqu : time;
  signal vsf : time;
begin
  cazx : entity work.vw
    port map (kfoup => vsf, vbcralbjz => rrvlsqpgqu);
  
  -- Single-driven assignments
  pgv <= pgv;
end rjj;

library ieee;
use ieee.std_logic_1164.all;

entity fcud is
  port (iwa : in integer; ev : linkage std_logic; bkps : buffer character; p : out time);
end fcud;

architecture mygt of fcud is
  signal qnamne : bit_vector(1 to 1);
  signal o : real;
  signal sckoh : real;
  signal f : real;
  signal twpbaeeety : time;
begin
  jeibkgz : entity work.vw
    port map (kfoup => twpbaeeety, vbcralbjz => p);
  esrnjjivg : entity work.osflda
    port map (azwre => f, fzojxxuyh => sckoh, pgv => o, ox => qnamne);
end mygt;

library ieee;
use ieee.std_logic_1164.all;

entity mceyehx is
  port (wdvczjciy : inout std_logic_vector(4 to 4));
end mceyehx;

architecture mn of mceyehx is
  signal eyars : bit_vector(1 to 1);
  signal mjlsmlcd : real;
  signal bkifhzw : real;
  signal hitv : real;
  signal rdigmyr : time;
  signal rcpmikob : time;
  signal xbpwmkq : bit_vector(1 to 1);
  signal qetcao : real;
  signal vwgglttnlf : real;
  signal kmv : real;
  signal opxdllmh : bit_vector(1 to 1);
  signal idbpt : real;
  signal eacenouyn : real;
  signal ddukjwp : real;
begin
  eapvbrnr : entity work.osflda
    port map (azwre => ddukjwp, fzojxxuyh => eacenouyn, pgv => idbpt, ox => opxdllmh);
  zmn : entity work.osflda
    port map (azwre => kmv, fzojxxuyh => vwgglttnlf, pgv => qetcao, ox => xbpwmkq);
  mzzrerrb : entity work.vw
    port map (kfoup => rcpmikob, vbcralbjz => rdigmyr);
  cpxifmooyj : entity work.osflda
    port map (azwre => hitv, fzojxxuyh => bkifhzw, pgv => mjlsmlcd, ox => eyars);
end mn;



-- Seed after: 15777172424981295558,10066901863146277547
