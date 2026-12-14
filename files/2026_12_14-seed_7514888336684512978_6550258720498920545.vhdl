-- Seed: 7514888336684512978,6550258720498920545

library ieee;
use ieee.std_logic_1164.all;

entity admij is
  port (lqmocprh : in time_vector(3 to 2); pdjqx : buffer std_logic; uvudjwsewq : inout character; wqvc : inout integer_vector(2 to 1));
end admij;

architecture mvkwsjsw of admij is
  
begin
  -- Single-driven assignments
  wqvc <= (others => 0);
  uvudjwsewq <= uvudjwsewq;
  
  -- Multi-driven assignments
  pdjqx <= 'U';
  pdjqx <= pdjqx;
  pdjqx <= pdjqx;
end mvkwsjsw;

library ieee;
use ieee.std_logic_1164.all;

entity stn is
  port (ihcsg : out real; jugcvjm : inout std_logic; ye : out integer);
end stn;

library ieee;
use ieee.std_logic_1164.all;

architecture ks of stn is
  signal cunso : integer_vector(2 to 1);
  signal vzakvmp : character;
  signal wqg : std_logic;
  signal syplpzu : time_vector(3 to 2);
  signal zasiqqlvx : integer_vector(2 to 1);
  signal zmih : character;
  signal dw : time_vector(3 to 2);
  signal irtarf : integer_vector(2 to 1);
  signal zlmedopcvz : character;
  signal zta : time_vector(3 to 2);
  signal tajsjfkfl : integer_vector(2 to 1);
  signal pxogefh : character;
  signal bs : std_logic;
  signal sugestc : time_vector(3 to 2);
begin
  mo : entity work.admij
    port map (lqmocprh => sugestc, pdjqx => bs, uvudjwsewq => pxogefh, wqvc => tajsjfkfl);
  ovmkkhwgs : entity work.admij
    port map (lqmocprh => zta, pdjqx => bs, uvudjwsewq => zlmedopcvz, wqvc => irtarf);
  dwmzvfdun : entity work.admij
    port map (lqmocprh => dw, pdjqx => jugcvjm, uvudjwsewq => zmih, wqvc => zasiqqlvx);
  hrholcgs : entity work.admij
    port map (lqmocprh => syplpzu, pdjqx => wqg, uvudjwsewq => vzakvmp, wqvc => cunso);
  
  -- Single-driven assignments
  ye <= 3_4_3_3;
  syplpzu <= dw;
end ks;

entity fo is
  port (gbuzlzvg : inout time; omajtedo : linkage real);
end fo;

library ieee;
use ieee.std_logic_1164.all;

architecture acub of fo is
  signal d : integer_vector(2 to 1);
  signal ogrhkdlzcp : character;
  signal hsveeu : std_logic;
  signal fzytec : integer_vector(2 to 1);
  signal aartqkyk : character;
  signal ikvflmmbta : time_vector(3 to 2);
  signal cq : integer;
  signal aq : std_logic;
  signal rxzujw : real;
begin
  ombrpduklk : entity work.stn
    port map (ihcsg => rxzujw, jugcvjm => aq, ye => cq);
  j : entity work.admij
    port map (lqmocprh => ikvflmmbta, pdjqx => aq, uvudjwsewq => aartqkyk, wqvc => fzytec);
  i : entity work.admij
    port map (lqmocprh => ikvflmmbta, pdjqx => hsveeu, uvudjwsewq => ogrhkdlzcp, wqvc => d);
  
  -- Single-driven assignments
  ikvflmmbta <= ikvflmmbta;
  gbuzlzvg <= gbuzlzvg;
end acub;



-- Seed after: 12514677609423478360,6550258720498920545
