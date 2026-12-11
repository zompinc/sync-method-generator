namespace Zomp.SyncMethodGenerator.Helpers;

/// <summary>
/// Finds the ways out of a loop body. Code which runs somewhere else, in a lambda or a local
/// function, is skipped, and a <c>break</c> only counts when it belongs to the loop itself.
/// </summary>
/// <param name="methodsWhichNeverReturn">Names of the methods whose calls never return.</param>
internal sealed class LoopExitWalker(ISet<string> methodsWhichNeverReturn) : CSharpSyntaxWalker
{
    private int nestedBreakTargets;
    private SyntaxNode? root;

    /// <summary>
    /// Gets a value indicating whether a <c>break</c> leaves the loop.
    /// </summary>
    public bool Breaks { get; private set; }

    /// <summary>
    /// Gets a value indicating whether the loop contains a <c>goto</c>, which may leave it.
    /// </summary>
    public bool Jumps { get; private set; }

    /// <summary>
    /// Gets a value indicating whether the loop can leave the method: <c>return</c>,
    /// <c>throw</c>, <c>yield break</c>, or a call which never returns.
    /// </summary>
    public bool LeavesMethod { get; private set; }

    /// <summary>
    /// Gets a value indicating whether a labeled <c>break</c> or <c>continue</c> names a statement
    /// around the loop. It leaves the loop, but does not reach the statements after it.
    /// </summary>
    public bool LeavesOuterStatement { get; private set; }

    /// <inheritdoc/>
    public override void Visit(SyntaxNode? node)
    {
        root ??= node;
        base.Visit(node);
    }

    /// <inheritdoc/>
    public override void VisitBreakStatement(BreakStatementSyntax node)
    {
        if (GetLabel(node) is { } label)
        {
            LeavesOuterStatement |= !IsLabeledWithinRoot(node, label);
        }
        else
        {
            Breaks |= nestedBreakTargets == 0;
        }
    }

    /// <inheritdoc/>
    public override void VisitContinueStatement(ContinueStatementSyntax node)
    {
        if (GetLabel(node) is { } label)
        {
            LeavesOuterStatement |= !IsLabeledWithinRoot(node, label);
        }
    }

    /// <inheritdoc/>
    public override void VisitGotoStatement(GotoStatementSyntax node) => Jumps = true;

    /// <inheritdoc/>
    public override void VisitReturnStatement(ReturnStatementSyntax node) => LeavesMethod = true;

    /// <inheritdoc/>
    public override void VisitThrowStatement(ThrowStatementSyntax node) => LeavesMethod = true;

    /// <inheritdoc/>
    public override void VisitThrowExpression(ThrowExpressionSyntax node) => LeavesMethod = true;

    /// <inheritdoc/>
    public override void VisitYieldStatement(YieldStatementSyntax node) => LeavesMethod |= node.IsKind(SyntaxKind.YieldBreakStatement);

    /// <inheritdoc/>
    public override void VisitInvocationExpression(InvocationExpressionSyntax node)
    {
        var name = node.Expression switch
        {
            MemberAccessExpressionSyntax member => member.Name.Identifier.ValueText,
            SimpleNameSyntax simple => simple.Identifier.ValueText,
            _ => null,
        };

        // A static call is rewritten into one qualified identifier, so only its last part names the method
        if (name is not null && methodsWhichNeverReturn.Contains(name[(name.LastIndexOf('.') + 1)..]))
        {
            LeavesMethod = true;
        }

        base.VisitInvocationExpression(node);
    }

    /// <inheritdoc/>
    public override void VisitWhileStatement(WhileStatementSyntax node) => VisitBreakTarget(node, base.VisitWhileStatement);

    /// <inheritdoc/>
    public override void VisitDoStatement(DoStatementSyntax node) => VisitBreakTarget(node, base.VisitDoStatement);

    /// <inheritdoc/>
    public override void VisitForStatement(ForStatementSyntax node) => VisitBreakTarget(node, base.VisitForStatement);

    /// <inheritdoc/>
    public override void VisitForEachStatement(ForEachStatementSyntax node) => VisitBreakTarget(node, base.VisitForEachStatement);

    /// <inheritdoc/>
    public override void VisitForEachVariableStatement(ForEachVariableStatementSyntax node) => VisitBreakTarget(node, base.VisitForEachVariableStatement);

    /// <inheritdoc/>
    public override void VisitSwitchStatement(SwitchStatementSyntax node) => VisitBreakTarget(node, base.VisitSwitchStatement);

    /// <inheritdoc/>
    public override void VisitSimpleLambdaExpression(SimpleLambdaExpressionSyntax node)
    {
    }

    /// <inheritdoc/>
    public override void VisitParenthesizedLambdaExpression(ParenthesizedLambdaExpressionSyntax node)
    {
    }

    /// <inheritdoc/>
    public override void VisitAnonymousMethodExpression(AnonymousMethodExpressionSyntax node)
    {
    }

    /// <inheritdoc/>
    public override void VisitLocalFunctionStatement(LocalFunctionStatementSyntax node)
    {
    }

    /// <summary>
    /// Gets the label a C# 15 <c>break</c> or <c>continue</c> names, if any. Its <c>Name</c>
    /// property is read as a child node because the generator builds against a Roslyn which
    /// predates the syntax.
    /// </summary>
    private static string? GetLabel(StatementSyntax jump)
        => jump.ChildNodes().OfType<IdentifierNameSyntax>().FirstOrDefault()?.Identifier.ValueText;

    private bool IsLabeledWithinRoot(SyntaxNode jump, string label)
    {
        foreach (var ancestor in jump.Ancestors())
        {
            if (ancestor is LabeledStatementSyntax labeled && labeled.Identifier.ValueText == label)
            {
                return true;
            }

            if (ancestor == root)
            {
                break;
            }
        }

        return false;
    }

    private void VisitBreakTarget<TNode>(TNode node, Action<TNode> visit)
    {
        ++nestedBreakTargets;
        visit(node);
        --nestedBreakTargets;
    }
}
