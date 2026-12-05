-- Seed: 16687890379496809913,2367547912866441307

entity ydy is
  port (t : out severity_level);
end ydy;

architecture r of ydy is
  
begin
  -- Single-driven assignments
  t <= t;
end r;

entity mduhlvjcvy is
  port (meoze : linkage real; yvbglbxyd : out boolean_vector(4 to 2));
end mduhlvjcvy;

architecture kwiyrwz of mduhlvjcvy is
  signal hsgjtw : severity_level;
  signal awhczfgc : severity_level;
begin
  vr : entity work.ydy
    port map (t => awhczfgc);
  yeuyx : entity work.ydy
    port map (t => hsgjtw);
  
  -- Single-driven assignments
  yvbglbxyd <= (others => TRUE);
end kwiyrwz;



-- Seed after: 8713191426396955812,2367547912866441307
