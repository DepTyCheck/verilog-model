-- Seed: 8927264423206508522,11309814752796497745

entity ogjglefnjr is
  port (nies : buffer string(1 downto 4); cqsnpzvv : linkage severity_level; vxli : out boolean; gef : buffer real);
end ogjglefnjr;

architecture vytv of ogjglefnjr is
  
begin
  -- Single-driven assignments
  gef <= 1_2.4_3_1_1;
  nies <= "";
  vxli <= FALSE;
end vytv;

entity usot is
  port (tbuwaizr : in boolean_vector(2 downto 2));
end usot;

architecture cioulvyo of usot is
  signal fzpxxl : real;
  signal nekrfuolxn : boolean;
  signal ihqzgl : severity_level;
  signal jezgixi : string(1 downto 4);
begin
  oqyu : entity work.ogjglefnjr
    port map (nies => jezgixi, cqsnpzvv => ihqzgl, vxli => nekrfuolxn, gef => fzpxxl);
end cioulvyo;

entity ontzi is
  port (bbsbty : out real; snxx : linkage boolean; nyl : in bit; wpdilkqv : linkage real);
end ontzi;

architecture sckvbx of ontzi is
  signal hvu : boolean;
  signal ek : severity_level;
  signal otqxapf : string(1 downto 4);
  signal gapzyfzss : boolean_vector(2 downto 2);
begin
  bf : entity work.usot
    port map (tbuwaizr => gapzyfzss);
  juva : entity work.usot
    port map (tbuwaizr => gapzyfzss);
  zjl : entity work.ogjglefnjr
    port map (nies => otqxapf, cqsnpzvv => ek, vxli => hvu, gef => bbsbty);
  
  -- Single-driven assignments
  gapzyfzss <= (others => FALSE);
end sckvbx;



-- Seed after: 13683672016785565649,11309814752796497745
