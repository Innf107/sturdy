package sturdy.values.adts

trait TypedTop[VType, Value] {
  def apply(valueType: VType): Value
}
