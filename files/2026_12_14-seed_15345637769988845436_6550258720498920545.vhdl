-- Seed: 15345637769988845436,6550258720498920545

entity lvrmgro is
  port (ta : out real; dvwk : buffer time; yno : linkage bit; awi : buffer boolean_vector(1 downto 4));
end lvrmgro;

architecture qc of lvrmgro is
  
begin
  -- Single-driven assignments
  awi <= awi;
  ta <= 2#0.1111#;
  dvwk <= 04412.430 ps;
end qc;



-- Seed after: 14594043853031695677,6550258720498920545
