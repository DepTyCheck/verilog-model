-- Seed: 13246311373360627793,13336116871805595947

entity tma is
  port (rdzvbmsgh : inout bit_vector(0 to 2); fdrkfj : inout severity_level; stvt : out time; cg : out time);
end tma;

architecture ihqnanc of tma is
  
begin
  -- Single-driven assignments
  cg <= stvt;
end ihqnanc;

library ieee;
use ieee.std_logic_1164.all;

entity g is
  port (hrmcokdy : out std_logic_vector(0 downto 4); opwdwo : inout real);
end g;

architecture yf of g is
  signal qey : time;
  signal liw : time;
  signal mrnx : severity_level;
  signal ghon : bit_vector(0 to 2);
  signal akhjxzrg : time;
  signal pwkkrqzlrn : time;
  signal jhsapr : severity_level;
  signal yebtdekz : bit_vector(0 to 2);
  signal gvtgrz : time;
  signal frfnsufqx : time;
  signal bjnsherp : severity_level;
  signal llonrcspf : bit_vector(0 to 2);
begin
  vrgpl : entity work.tma
    port map (rdzvbmsgh => llonrcspf, fdrkfj => bjnsherp, stvt => frfnsufqx, cg => gvtgrz);
  zof : entity work.tma
    port map (rdzvbmsgh => yebtdekz, fdrkfj => jhsapr, stvt => pwkkrqzlrn, cg => akhjxzrg);
  jj : entity work.tma
    port map (rdzvbmsgh => ghon, fdrkfj => mrnx, stvt => liw, cg => qey);
  
  -- Single-driven assignments
  opwdwo <= opwdwo;
  
  -- Multi-driven assignments
  hrmcokdy <= hrmcokdy;
end yf;



-- Seed after: 7077928159585277060,13336116871805595947
